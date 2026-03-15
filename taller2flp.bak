#lang eopl

;;PUNTO 1,1
;;GRAMATICA BASADA EN LISTAS
(define constructor-clausula
  (lambda (vars)
    (cond
      [(null? (cdr vars)) (list (car vars))]
      [else (cons (car vars)(cons 'or (constructor-clausula (cdr vars))))])))

(define constructor-clausulas
  (lambda (cls)
    (cond
      [(null? (cdr cls)) (list (car cls))]
      [else (cons (car cls)(cons 'and (constructor-clausulas (cdr cls))))])))

(define constructor-FNC
  (lambda (numvars cls)
    (list 'FNC numvars cls)))



;;EXTRACTORES
(define fnc->numvars
  (lambda (fnc)
    (car(cdr fnc))))

(define fnc->clausulas
  (lambda (fnc)
    (car(cddr fnc))))

(define clausulas->primera-clausula
  (lambda (clausulas)
    (car clausulas)))

(define clausulas->resto-clausulas
  (lambda (cls)
    (cddr cls)))

(define clausula->varbools
  (lambda (cl)
    (cond
      [(null? cl) empty]
      [(equal? (car cl) 'or) (clausula->varbools (cdr cl))]
      [else (cons (car cl)(clausula->varbools (cdr cl)))])))

;;PREDICADOS
(define is-clausula?
  (lambda (cl)
    (cond
      [(null? cl) #f]
      [(and (null? (cdr cl)) (number? (car cl))) #t]
      [(and (number? (car cl)) (equal? (cadr cl) 'or)) (is-clausula? (cddr cl))]
      [else #f])))

(define is-clausulas?
  (lambda (cls)
    (cond
      [(null? cls) #f]
      [(and (clausula? (car cls))(null? (cdr cls))) #t]
      [(and (clausula? (car cls)) (equal? (cadr cls) 'and)) (is-clausulas? (cddr cls))]
      [else #f])))

(define is-fnc?
  (lambda(fnc)
    (and (equal? (car fnc)'FNC) (is-clausulas? (caddr fnc)))))

;;DATATYPE
; <clausula> := <numero>
             := <numero> or <clausula>
(define-datatype clausula clausula?
  (un-varbool (var is-clausula?))
  (or-var (var number?)(resto clausula?)))

(define-datatype clausulas clausulas?
  (una-clausula (cl clausula?))
  (and-var (cl clausula?)(resto clausulas?)))

(define-datatype fnc fnc?
  (fcn-exp (numvars number?) (clausulas (listof clausulas?))))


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

(define PARSEBNF(lambda (fnc)(
  list (car fnc) (cadr fnc) (parse-clausulas (caddr fnc))
)))

(define unparse-clausulas (lambda (cls)
(
  cond
  [(null? (cdr cls)) (constructor-clausula (car cls))]
  [else (cons (constructor-clausula (car cls)) (cons 'and (unparse-clausulas (cdr cls))))]
)))

(define UNPARSEBNF(lambda (lst)
(
 list (car lst) (cadr lst) (unparse-clausulas (caddr lst)) 
)))


(define aux2 (lambda(lst elem)(
  cond
  [(null? lst) #t]
  [(equal? (car lst) elem) #f]
  [else (aux2 (cdr lst) elem)]
)))
(define aux1 (lambda (lst)(
  cond
  [(null? lst) #t]
  [(aux2 lst (car lst)) (aux1 (cdr lst))]
  []
)))
; 


;;EVALUARSAT
