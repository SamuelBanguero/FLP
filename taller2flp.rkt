#lang eopl

;;PUNTO 1,1
;;GRAMATICA BASADA EN LISTAS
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
(define clausula?
  (lambda (cl)
    (cond
      [(null? cl) #f]
      [(and (null? (cdr cl)) (number? (car cl))) #t]
      [(and (number? (car cl)) (equal? (cadr cl) 'or)) (clausula? (cddr cl))]
      [else #f])))

(define clausulas?
  (lambda (cls)
    (cond
      [(null? cls) #f]
      [(and (clausula? (car cls))(null? (cdr cls))) #t]
      [(and (clausula? (car cls)) (equal? (cadr cls) 'and)) (clausulas? (cddr cls))]
      [else #f])))

(define fnc?
  (lambda(fnc)
    (and (equal? (car fnc)'FNC) (clausulas? (caddr fnc)))))

;;DATATYPE
(define-datatype clausula clausula?
  (un-varbool (var number?))
  (or (var number?)(resto number?)))

(define-datatype clausulas clausulas?
  (una-clausula (cl clausula?))
  (and (cl clusula?)(resto clausulas?)))

(define-datatype fnc fnc?
  (fcn-exp (numvars number?) (clausulas (listof clausulas?))))


;;PARSE


;;EVALUARSAT