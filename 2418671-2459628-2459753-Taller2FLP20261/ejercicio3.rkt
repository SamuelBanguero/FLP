#lang eopl
(require "ejercicio1.rkt")
(require "ejercicio2.rkt")
;***************************************************
;; Taller 2
;; Docentes: Robinson Duque 
;; Estudiante 1: Samuel Banguero Ortega - 2418671-3743
;; Estudiante 2: Sebastian Rubio Piedrahita - 2459628-3743 
;; Estudiante 3: Camilo Riscanevo - 2459753-3743

;;EVALUARSAT



(define helper-count-vars (lambda (x cls)(
  cond
  [(null? cls) 1]
  [(equal? x (car cls)) 0]
  [else (helper-count-vars x (cdr cls))]
)))

(define count-vars (lambda (cls [ct 0])(
  cond
  [(null? cls) ct]
  [else (count-vars (cdr cls) (+ ct (helper-count-vars (car cls) (cdr cls))))]
)))

(define find-if-exist (lambda (x cls)(
  cond
  [(null? cls) #f]
  [(or (equal? x (car cls)) (equal? (* x -1) (car cls))) #t]
  [else (find-if-exist x (cdr cls))]
)))

(define convert-positive (lambda (x)(
  if (> x 0) x (* x -1)
)))

(define get-unique-vars-helper (lambda (cls [lst empty])(
  cond
  [(null? cls) lst]
  [else (get-unique-vars-helper (cdr cls) (if (find-if-exist (convert-positive (car cls)) lst) lst (append lst (list (convert-positive (car cls))))))]
)))

(define get-unique-vars (lambda (list-clausulas [lst empty])(
  cond
  [(null? list-clausulas) (get-unique-vars-helper lst)]
  [else (get-unique-vars (cdr list-clausulas) (append lst (get-unique-vars-helper (car list-clausulas))))]
)))


(define n-posibilities(lambda (n [lst '()])(
  cond
  [(<= n 0) lst]
  [else (n-posibilities (- n 1)  (cons '(#t #f) lst))]
)))


(define product-cartesian-helper (lambda (x lst)(
  cond
  [(null? lst) empty]
  [(list? (car lst)) (cons (append (list x) lst) (product-cartesian-helper x (cdr lst)))]
  [else (cons (list x (car lst)) (product-cartesian-helper x (cdr lst)))]
)))

(define product-cartesian (lambda (l1 l2)(
  cond
  [(null? l1) empty]
  [else (append (product-cartesian-helper (car l1) l2) (product-cartesian (cdr l1) l2))]
)))

(define flat (lambda (lst)(
  cond
  [(null? lst) empty]
  [(not (list? lst)) (list lst)]
  [else (append (flat (car lst)) (flat (cdr lst)))]
)))

(define multiproduct-cartesian (lambda (lst [res empty])(
  cond
  [(null? lst) (map flat res)]
  [(null? res) (multiproduct-cartesian (cddr lst) (product-cartesian (car lst) (cadr lst)))]
  [else (multiproduct-cartesian (cdr lst) (product-cartesian  res (car lst)))]
)))

; map
; values = 

; list a, list list n
; ((key1a value1n) (key2a value2n))
;
; same length
(define zip (lambda (l1 l2)(
  cond
  [(null? l1) empty]
  [else (cons (list (car l1) (car l2)) (zip (cdr l1) (cdr l2)))]
)))

(define make-map-helper(lambda (unique-values cartesian [res empty])(
  cond
  [(null? cartesian) empty]
  [else (make-map-helper unique-values cartesian)]
)))

(define make-map-lambda (lambda (unique-values)(
  lambda(product-cartesian)(
        zip unique-values product-cartesian
  )
)))

(define my-map (lambda (func lst)(
  cond
  [(null? lst) empty]
  [else (cons (func (car lst)) (my-map func (cdr lst)))]
)))

(define make-map (lambda (unique-values product-cartesian)(
  my-map (make-map-lambda unique-values) product-cartesian
)))

; value = #f || #ŧ
; ((key value))
; (())
(define get-value (lambda (get-key mapped-values)
    (
    if(null? mapped-values) empty ( 
    let*(
    [actual-pair (car mapped-values)] ; (key value)
    [key (car actual-pair)]
    [actual-value (cadr actual-pair)]
    )
  (cond
  [(equal? key get-key) actual-value]
  [(equal? key (* get-key -1) ) (not actual-value)]
  [else (get-value get-key (cdr mapped-values))]
  )
)
)))

(define evaluate-clausula (lambda (cls mapped-values)(
  if(null? cls) #f (
      let* (
        [var (car cls)]
        [actual-value (get-value var mapped-values)]
      )
      (cond
      [(equal? actual-value #t) #t]
      [else (evaluate-clausula (cdr cls) mapped-values)]
  )
)
)))

(define evaluate-clausulas (lambda (list-clausula mapped-values)(
  cond  [(null? list-clausula) #t]
  [else (and (evaluate-clausula (car list-clausula) mapped-values) (evaluate-clausulas (cdr list-clausula) mapped-values))]
)))

(define EVALUARSAT-helper (lambda (lst-clausulas mapped-values)(
  cond
  [(null? mapped-values) '(insatisfactible ())]
  [(evaluate-clausulas lst-clausulas (car mapped-values)) (list 'satisfactible (my-map (lambda(x)(cadr x)) (car mapped-values)))]
  [else (EVALUARSAT-helper lst-clausulas (cdr mapped-values))]
)))
; resultado asumido que pasaron las variables ordenadas
(define EVALUARSAT (lambda (my-fnc)(
  let*(
    [parsed-fnc (PARSEBNF my-fnc)]
    [lst-clausulas (fnc->clausulas parsed-fnc)]
    [unique-vars (get-unique-vars lst-clausulas)]
    [posibilities (n-posibilities (length unique-vars))]
    [cartesian (multiproduct-cartesian posibilities)]
    [mapped-values (make-map unique-vars cartesian)]
  )
  (EVALUARSAT-helper lst-clausulas mapped-values)
)))

(EVALUARSAT '(FNC 4 ((1 or -2 or 3 or 4) and (-2 or 3) and (-1 or -2 or -3) and (3 or 4) and (2))))
