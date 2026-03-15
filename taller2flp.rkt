#lang eopl
;***************************************************
;; Taller 1
;; Docentes: Robinson Duque 
;; Estudiante 1: Samuel Banguero Ortega - 2418671-3743
;; Estudiante 2: Sebastian Rubio Piedrahita - 2459628-3743 
;; Estudiante 3: Camilo Riscanevo - 2459753-3743


;;***************************************************
;; PUNTO 1.1 - GRAMATICA BASADA EN LISTAS
;;***************************************************
;; Gramatica BNF utilizada:
;; <clausula> ::= (<varbool>)
;;              |  (<varbool> or <clausula>)
;;
;; <clausulas> ::= (<clausula>)
;;              |  (<clausula> and <clausulas>)
;;
;; <fnc> ::=  (FNC <numvars> <clausulas>)
;;
;; <varbool> ::= <int>
;;            |  <-int>
;;
; ;<numvars> ::= <int>
;;
;;EJEMPLO DE INSTANCIA
;; C = (x ∨ ¬y ∨ z) ∧ (¬x ∨ y) ∧ (z)
;;   x=1, y=2, z=3
;;  (FNC 3 ((1 or -2 or 3) and (-1 or 2) and (3)))


;;***************************************************
;; CONSTRUCTORES
;;***************************************************

;; constructor-clausula: Lista<numero> -> clausula
;;
;; Qué hace: Recibe una lista de números y construye
;; una cláusula en representación de lista, insertando el símbolo 'or
;; entre cada variable
;;
;; Casos de prueba:
;; (constructor-clausula '(1 -2 3)) => (1 or -2 or 3)
;; (constructor-clausula '(2))      => (2)

(define constructor-clausula
  (lambda (vars)
    (cond
      [(and (null? (cdr vars)) (number? (car vars))) (list (car vars))]
      [(number? (car vars)) (cons (car vars)(cons 'or (constructor-clausula (cdr vars))))])))


;; constructor-clausulas: Lista<clausula> -> clausulas
;;
;; Qué hace: Recibe una lista de cláusulas ya construidas con
;; constructor-clausula y las une con el símbolo 'and para formar
;; una conjunción de cláusulas
;;
;; Casos de prueba:
;; (constructor-clausulas (list (constructor-clausula '(1 -2))(constructor-clausula '(3)))) => ((1 or -2) and (3))
;; (constructor-clausulas (list (constructor-clausula '(1))(constructor-clausula '(-1))(constructor-clausula '(2)))) => ((1) and (-1) and (2))

(define constructor-clausulas
  (lambda (cls)
    (cond
      [(null? (cdr cls)) (list (car cls))]
      [else (cons (car cls)(cons 'and (constructor-clausulas (cdr cls))))])))


;; constructor-FNC: numero x clausulas -> fnc
;;
;; Qué hace: Construye una expresión FNC completa a partir del número
;; de variables y la lista de cláusulas ya construida con
;; constructor-clausulas. Solo construye la FNC si las cláusulas
;; son válidas según el predicado is-clausulas?
;;
;; Casos de prueba:
;; (constructor-FNC 3 (constructor-clausulas (list (constructor-clausula '(1 -2 3))(constructor-clausula '(-1 2))(constructor-clausula '(3))))) => (FNC 3 ((1 or -2 or 3) and (-1 or 2) and (3)))
;; (constructor-FNC 2 (constructor-clausulas(list (constructor-clausula '(1 2))(constructor-clausula '(-1))))) => (FNC 2 ((1 or 2) and (-1)))

(define constructor-FNC
  (lambda (numvars cls)
    (cond
      [(is-clausulas? cls) (list 'FNC numvars cls)])))



;;***************************************************
;; EXTRACTORES
;;***************************************************

;; fnc->numvars: fnc -> numero
;;
;; Qué hace: Extrae el número de variables declaradas
;; en una expresión FNC
;;
;; Casos de prueba:
;; (fnc->numvars '(FNC 3 ((1 or -2) and (3)))) => 3
;; (fnc->numvars '(FNC 4 ((1 or 2) and (-1)))) => 4

(define fnc->numvars
  (lambda (fnc)
    (car(cdr fnc))))


;; fnc->clausulas: fnc -> clausulas
;;
;; Qué hace: Extrae la lista de cláusulas de una expresión FNC,
;; devolviendo la estructura interna con los 'and entre cláusulas
;;
;; Casos de prueba:
;; (fnc->clausulas '(FNC 3 ((1 or -2) and (3)))) => ((1 or -2) and (3))
;; (fnc->clausulas '(FNC 2 ((1 or 2) and (-1) and (-2)))) => ((1 or 2) and (-1) and (-2))

(define fnc->clausulas
  (lambda (fnc)
    (car(cddr fnc))))



(define clausulas->primera-clausula
  (lambda (clausulas)
    (car clausulas)))

(define clausulas->resto-clausulas
  (lambda (cls)
    (cddr cls)))


;; clausula->varbools: clausula -> Lista<numero>
;;
;; Qué hace: Extrae la lista de los números de una cláusula,
;; eliminando los símbolos "or" que actúan como separadores
;;
;; Casos de prueba:
;; (clausula->varbools '(1 or -2 or 3)) => (1 -2 3)
;; (clausula->varbools '(2))             => (2)

(define clausula->varbools
  (lambda (cl)
    (cond
      [(null? cl) empty]
      [(equal? (car cl) 'or) (clausula->varbools (cdr cl))]
      [else (cons (car cl)(clausula->varbools (cdr cl)))])))



;;***************************************************
;; EXTRACTORES
;;***************************************************

;; is-clausula?: any -> boolean
;;
;; Qué hace: Verifica si una expresión dada es una cláusula válida
;; según la gramática. Una cláusula válida es una lista de números
;; separados por el símbolo "or"
;;
;; Casos de prueba:
;; (is-clausula? (constructor-clausula '(1 2 3))) => #t
;; (is-clausula? '(1 or 'a))      => #f

(define is-clausula?
  (lambda (cl)
    (cond
      [(null? cl) #f]
      [(and (null? (cdr cl)) (number? (car cl))) #t]
      [(and (number? (car cl)) (equal? (cadr cl) 'or)) (is-clausula? (cddr cl))]
      [else #f])))


;; is-clausulas?: any -> boolean
;;
;; Qué hace: Verifica si una expresión dada es una lista de cláusulas
;; válida según la gramática. Las cláusulas válidas deben estar
;; separadas por el símbolo "and"
;;
;; Casos de prueba:
;; (is-clausulas? (constructor-clausulas (list (constructor-clausula '(1 2 3)) (constructor-clausula '(-2))))) => #t
;; (is-clausulas? '((1 or -2)))         => #t

(define is-clausulas?
  (lambda (cls)
    (cond
      [(null? cls) #f]
      [(and (is-clausula? (car cls))(null? (cdr cls))) #t]
      [(and (is-clausula? (car cls)) (equal? (cadr cls) 'and)) (is-clausulas? (cddr cls))]
      [else #f])))


;; is-fnc?: any -> boolean
;;
;; Qué hace: Verifica si una expresión dada es una FNC válida,
;; comprobando que comience con el símbolo "FNC" y que su tercer
;; elemento sea una lista de cláusulas válida
;;
;; Casos de prueba:
;; (is-fnc? '(FNC 2 ((1 or -2) and (-1)))) => #t
;; (is-fnc? '(FNC 2 ()))                   => #f

(define is-fnc?
  (lambda(fnc)
    (and (equal? (car fnc)'FNC) (is-clausulas? (caddr fnc)))))


;;***************************************************
;; INSTANCIAS SAT DE PRUEBA - REPRESENTACIÓN EN LISTAS
;;***************************************************
;; Instancia 1:
;; C = (x ∨ y ∨ z) ∧ (¬x ∨ ¬y) ∧ (¬z ∨ w) ∧ (¬w ∨ x)
;; x=1, y=2, z=3, w=4

(define inst1-clausulas(constructor-clausulas (list (constructor-clausula '(1 2 3)) (constructor-clausula '(-1 -2)) (constructor-clausula '(-3 4)) (constructor-clausula '(-4 1)))))
(define instancia1 (constructor-FNC 4 inst1-clausulas)) ;; => (FNC 4 ((1 or 2 or 3) and (-1 or -2) and (-3 or 4) and (-4 or 1)))


;; Instancia 2:
;; C = (¬x ∨ y) ∧ (¬y ∨ z) ∧ (¬z ∨ x) ∧ (x ∨ y ∨ z)
;; x=1, y=2, z=3


(define inst2-clausulas (constructor-clausulas (list (constructor-clausula '(-1 2)) (constructor-clausula '(-2 3)) (constructor-clausula '(-3 1)) (constructor-clausula '(1 2 3)))))
(define instancia2 (constructor-FNC 3 inst2-clausulas)) ;; => (FNC 3 ((-1 or 2) and (-2 or 3) and (-3 or 1) and (1 or 2 or 3)))


;; Instancia 3:
;; C = (x ∨ ¬z) ∧ (¬x ∨ y) ∧ (¬y ∨ z)
;; x=1, y=2, z=3

(define inst3-clausulas(constructor-clausulas(list (constructor-clausula '(1 -3))(constructor-clausula '(-1 2))(constructor-clausula '(-2 3)))))
(define instancia3 (constructor-FNC 3 inst3-clausulas)) ;; => (FNC 3 ((1 or -3) and (-1 or 2) and (-2 or 3)))



;;***************************************************
;; PUNTO 1.2 - REPRESENTACIÓN BASADA EN DATATYPES
;;***************************************************

;; clausula: tipo de dato para representar una disyunción de literales
;; un-var: cláusula con un único literal (número)
;; or-var: literal seguido de otra cláusula 

(define-datatype clausula clausula?
  (un-var (var  number?))
  (or-var (var number?)(resto clausula?)))


;; clausulas: tipo de dato para representar una conjunción de cláusulas
;; una-clausula: FNC con una sola cláusula
;; and-var: cláusula seguida de más cláusulas 

(define-datatype clausulas clausulas?
  (una-clausula (cl clausula?))
  (and-clausula (cl clausula?)(resto clausulas?)))


;; fnc: tipo de dato para representar una expresión FNC completa
;; fcn-exp : número de variables + estructura de cláusulas

(define-datatype fnc fnc?
  (fnc-exp (numvars number?) (clausulas clausulas?)))


;; Instancia 1 con datatypes:
;; C = (x ∨ y ∨ z) ∧ (¬x ∨ ¬y) ∧ (¬z ∨ w) ∧ (¬w ∨ x)
;; x=1, y=2, z=3, w=4

(define dt-instancia1
  (fnc-exp 4
    (and-clausula (or-var 1 (or-var 2 (un-var 3)))
    (and-clausula (or-var -1 (un-var -2))
    (and-clausula (or-var -3 (un-var 4))
    (una-clausula (or-var -4 (un-var 1))))))))


;; Instancia 2 con datatypes:
;; C = (¬x ∨ y) ∧ (¬y ∨ z) ∧ (¬z ∨ x) ∧ (x ∨ y ∨ z)
;; x=1, y=2, z=3

(define dt-instancia2
  (fnc-exp 3
    (and-clausula (or-var -1 (un-var 2))
    (and-clausula (or-var -2 (un-var 3))
    (and-clausula (or-var -3 (un-var 1))
    (una-clausula (or-var 1 (or-var 2 (un-var 3)))))))))


;; Instancia 3 con datatypes:
;; C = (x ∨ ¬y) ∧ (¬x ∨ z) ∧ (y ∨ ¬z) ∧ (¬x ∨ ¬y ∨ z)
;; x=1, y=2, z=3

(define dt-instancia3
  (fnc-exp 3
    (and-clausula (or-var 1 (un-var -2))
    (and-clausula (or-var -1 (un-var 3))
    (and-clausula (or-var 2 (un-var -3))
    (una-clausula (or-var -1 (or-var -2 (un-var 3)))))))))


;; Casos de prueba:
;; (fnc? dt-instancia1)                        => #t
;; (clausula? (or-var 1 (un-var 2)))           => #t
;; (fnc? dt-instancia2)                        => #t
;; (clausula? (or-var -1 (un-var 2)))          => #t
;; (fnc? dt-instancia3)                        => #t
;; (clausula? (or-var 1 (un-var -2)))          => #t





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
  [(null? (cdr cls)) (list(constructor-clausula (car cls)))]
  [else (cons (constructor-clausula (car cls)) (cons 'and (unparse-clausulas (cdr cls))))]
)))

(define UNPARSEBNF (lambda (lst)
  (list 'FNC (fnc->numvars lst) (unparse-clausulas (fnc->clausulas lst)))))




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

(define convert-positive (lambda (x)
  (if (> x 0) x (* x -1))
))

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
