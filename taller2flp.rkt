#lang eopl

;;PUNTO 1,1
;;GRAMATICA BASADA EN LISTAS

;;(define varbool
;; (lambda (n) n))

(define clausula
  (lambda (vars)
    (cond
      [(null? (cdr vars)) (list (car vars))]
      [else (cons (car vars)(cons 'or (clausula (cdr vars))))])))

(define clausulas
  (lambda (cls)
    (cond
      [(null? (cdr cls)) (list (car cls))]
      [else (cons (car cls)(cons 'and (clausulas (cdr cls))))])))

(define FNC
  (lambda (numvars clausulas)
    (list 'FNC numvars clausulas)))


;;EXTRACTORES
(define fnc->numvars
  (lambda (fnc)
    (car(cdr fnc))))

(define fnc->clausulas
  (lambda (fnc)
    (car(cddr fnc))))

(define clausulas->clausula
  (lambda (clausulas)
    (cdr clausulas)))

(define clausula->varbools
  (lambda (clausula)
    (car(cdr clausula))))

;;PREDICADOS
(define fnc?
  (lambda(fnc)
      (equal? (car fnc)'FNC)))

(define clausula?
  (lambda (clausula)
    (eqv? (car clausula) 'clausula)))

(define clausulas?
  (lambda (clausulas)
    (eqv? (car clausulas) 'clausulas)))


;;PARSE

;; CONSTRUCTORES DE NUEVO

