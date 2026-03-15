#lang eopl
(require "ejercicio1.rkt")
;***************************************************
;; Taller 2
;; Docentes: Robinson Duque 
;; Estudiante 1: Samuel Banguero Ortega - 2418671-3743
;; Estudiante 2: Sebastian Rubio Piedrahita - 2459628-3743 
;; Estudiante 3: Camilo Riscanevo - 2459753-3743

;;PARSE

; <number> empty
; <number> or ....
; ((1 or 2  or 3)

(define parse-clausula (lambda (cls)
  (cond
    [(is-clausula? cls) (clausula->varbools cls)]
    [else empty]
    )
))

; ((1 or 2) and (3 or 4))
; ((1 2) (3 4))
(define parse-clausulas (lambda (cls)
(
 cond
 [(null? (cdr cls)) (list (parse-clausula (car cls)))]
 [else (cons (parse-clausula (car cls)) (parse-clausulas (cddr cls)))]
)))

(define PARSEBNF (lambda (fnc)
  (list 'FNC (fnc->numvars fnc) (parse-clausulas (fnc->clausulas fnc)))))

(define unparse-clausulas (lambda (cls)
(
  cond
  [(null? (cdr cls)) (constructor-clausula (car cls))]
  [else (cons (constructor-clausula (car cls)) (cons 'and (unparse-clausulas (cdr cls))))]
)))

(define UNPARSEBNF (lambda (lst)
  (list 'FNC (fnc->numvars lst) (unparse-clausulas (fnc->clausulas lst)))))


(provide PARSEBNF UNPARSEBNF)