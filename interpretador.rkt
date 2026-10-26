#lang eopl

;; =============================================================================
;; Integrantes
;;   Andres Felipe Narvaez Bolaños - 2227685
;;   Martin Stivensson Alvarez     - 2372233
;;   Andres Estrada Velasco        - 2610126
;; Repositorio: https://github.com/andesvel/taller3FLP
;; =============================================================================

;; Auxiliares
(define scheme-value? (lambda (v) #t))

(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls) #f)
      ((pred (car ls)) 0)
      (else (let ((list-index-r (list-index pred (cdr ls))))
              (if (number? list-index-r)
                (+ list-index-r 1)
                #f))))))

(define list-find-position
  (lambda (sym los)
    (list-index (lambda (sym1) (eqv? sym1 sym)) los)))

(define apply-primitiva-binaria
  (lambda (val1 prim val2)
    (cases primitiva-binaria prim
      (primitiva-sum () (+ val1 val2))
      (primitiva-resta () (- val1 val2))
      (primitiva-multi () (* val1 val2))
      (primitiva-div () (/ val1 val2))
      (primitiva-concat () (string-append val1 val2))
      (primitiva-mayor () (valor-verdad? (> val1 val2)))
      (primitiva-menor () (valor-verdad? (< val1 val2)))
      (primitiva-mayor-igual () (valor-verdad? (>= val1 val2)))
      (primitiva-menor-igual () (valor-verdad? (<= val1 val2)))
      ;; tengo dudas si se puede usar el equal? en vez de =
      (primitiva-diferente () (not (= val1 val2)))
      (primitiva-comparador-igual () (= val1 val2))
      )
    )
)

(define apply-primitiva-unaria
  (lambda (prim exp)
    (cases primitiva-unaria prim
      (primitiva-longitud () (string-length exp))
      (primitiva-add1 () (+ exp 1))
      (primitiva-sub1 () (- exp 1))
      (primitiva-negacion-booleana () (if (eqv? (valor-verdad? exp) 0) 1 0))
      )
    )
)

(define eval-rand
  (lambda (rand env)
    (evaluar-expresion rand env)))

(define eval-rands
  (lambda (exps env)
    (map (lambda (x) (eval-rand x env)) exps)
  )
)

;; -----------------------------------------------------------------------------
;; Sección 1. Especificación léxica
;; -----------------------------------------------------------------------------
(define especificacion-lexica '(
    (espacio (whitespace) skip)
    (comentario ("//" (arbno ( not #\newline ))) skip)
    (texto
      ((or letter "_") (arbno (or letter digit "_" ":"))) string)
    (identificador ("@" letter (arbno (or letter digit))) symbol)
    (numero (digit (arbno digit)) number)
    (numero (digit (arbno digit) "." digit (arbno digit)) number)
    (numero ("-" digit (arbno digit)) number)
    (numero ("-" digit (arbno digit) "." digit (arbno digit)) number)
    )
  )


;; -----------------------------------------------------------------------------
;; Gramática (P1 el núcleo; P2 y P3 agregan sus producciones en su commit)
;; TODO: llenar.
;; Si de aquí se generan los datatypes de expresión, no se declaran otra vez.
;; -----------------------------------------------------------------------------
(define especificacion-gramatical '(
    (programa (expresion) un-programa)
    (expresion (numero) numero-lit)
    (expresion ("\""texto"\"") texto-lit)
    (expresion (identificador) var-exp)
    (expresion
      ("("expresion primitiva-binaria expresion")") primapp-bin-exp)
    (expresion (primitiva-unaria "("expresion")") primapp-un-exp)

    ;; Sección 4 (P2): condicional
    (expresion
      ("Si" expresion "{" expresion "}" "sino" "{" expresion "}")
      condicional-exp)

    ;; Sección 5 (P2): declaración de variables locales
    (expresion
      ("declarar" "("
       (arbno identificador "=" expresion ";")
       ")" "{" expresion "}")
      variableLocal-exp)

    ;; Sección 8 (P2): definición recursiva
    (expresion
      ("recursivo" identificador "("
       (separated-list identificador ",") ")"
       "{" expresion "}" "en" "{" expresion "}")
      recursivo-exp)

    ;; Sección 6 (P3): procedimiento (@x,@y,...) { cuerpo }
    (expresion
      ("procedimiento" "(" (separated-list identificador ",") ")" "{" expresion "}")
      procedimiento-ex)
    ;; Sección 7 (P3): evaluar <exp> (<exp>, ...) finEval
    (expresion
      ("evaluar" expresion "(" (separated-list expresion ",") ")" "finEval")
      app-exp)

    ;Primitivas binarias
    (primitiva-binaria ("+") primitiva-sum)
    (primitiva-binaria ("~") primitiva-resta)
    (primitiva-binaria ("/") primitiva-div)
    (primitiva-binaria ("*") primitiva-multi)
    (primitiva-binaria ("concat") primitiva-concat)
    (primitiva-binaria (">") primitiva-mayor)
    (primitiva-binaria ("<") primitiva-menor)
    (primitiva-binaria (">=") primitiva-mayor-igual)
    (primitiva-binaria ("<=") primitiva-menor-igual)
    (primitiva-binaria ("!=") primitiva-diferente)
    (primitiva-binaria ("==") primitiva-comparador-igual)
                    
    ;Primitivas unarias
    (primitiva-unaria ("longitud") primitiva-longitud)
    (primitiva-unaria ("add1") primitiva-add1)
    (primitiva-unaria ("sub1") primitiva-sub1)
    (primitiva-unaria ("neg") primitiva-negacion-booleana)
    )
  )


;; -----------------------------------------------------------------------------
;; Parser
;; -----------------------------------------------------------------------------

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)
(define parsear
  (sllgen:make-string-parser especificacion-lexica especificacion-gramatical))


;; -----------------------------------------------------------------------------
;; Interpretador
;; -----------------------------------------------------------------------------

(define interpretador
  (sllgen:make-rep-loop "--> "
    (lambda (programa) (evaluar-programa  programa))
    (sllgen:make-stream-parser 
      especificacion-lexica especificacion-gramatical
    )
  )
)

(define evaluar-programa
  (lambda (pgm)
    (cases programa pgm
      (un-programa (body)
      (evaluar-expresion body (ambiente-inicial))
      )
    )
  )
)

;; -----------------------------------------------------------------------------
;; Datatypes que no salen de la gramática
;; Nombres fijados: ambiente con vacio y extendido; procVal con cerradura.
;; Campos: los completa quien corresponda. No van aquí.
;; No descomentar hasta llenar lo que falta: un datatype a medias no carga.
;; -----------------------------------------------------------------------------

(define-datatype ambiente ambiente?
  (vacio)
  (extendido
    (variables (list-of symbol?))
    (valores (list-of scheme-value?))
    (ambiente ambiente?))
  (extendido-recursivo
    (nombre symbol?)
    (ids (list-of symbol?))
    (cuerpo expresion?)
    (ambiente-anterior ambiente?)))

;; procVal (P3): valor que produce un procedimiento. Guarda los parámetros,
;; el cuerpo y el ambiente donde se declaró (alcance léxico): por eso un
;; procedimiento puede usar variables de afuera aunque se invoque después.
(define-datatype procVal procVal?
  (cerradura
   (lista-ID (list-of symbol?))
   (exp expresion?)
   (amb ambiente?)))

;; -----------------------------------------------------------------------------
;; Sección 2. Ambiente
;; -----------------------------------------------------------------------------
(define ambiente-inicial 
  (lambda ()
    (extendido
     '(@a @b @c @d @e)
     '(1 2 3 "hola" "FLP")
     (vacio)
    )
  )
)

;; El enunciado dice qué recibe y qué devuelve si no está.
(define buscar-variable
  (lambda (sym env)
    (cases ambiente env
      (vacio ()
        ("Error, la variable no existe")
      )
      (extendido (syms vals env-anterior)
        (let ((pos (list-find-position sym syms)))
          (if (number? pos)
              (list-ref vals pos)
              (buscar-variable sym env-anterior))))
      (extendido-recursivo (nombre ids cuerpo env-anterior)
        (if (eqv? sym nombre)
            (cerradura ids cuerpo
                       (extendido-recursivo nombre ids cuerpo env-anterior))
            (buscar-variable sym env-anterior))))
  )
)


;; -----------------------------------------------------------------------------
;; Secciones 1 y 3. Evaluación (P1)
;; La sección 2 pide que evaluar-expresion acepte un ambiente.
;; El enunciado la escribe con tilde. Un solo nombre, sin tilde, para no definirla dos veces.
;; -----------------------------------------------------------------------------
(define evaluar-expresion
  (lambda (exp env)
    (cases expresion exp
      (numero-lit (numero) numero)
      (texto-lit (texto) texto)
      (var-exp (sym) (buscar-variable sym env))
      (primapp-bin-exp (exp1 prim-binaria exp2)
                       (apply-primitiva-binaria (evaluar-expresion exp1 env) prim-binaria (evaluar-expresion exp2 env)))
      (primapp-un-exp (prim-unaria exp)
                      (apply-primitiva-unaria prim-unaria (evaluar-expresion exp env)))
      (condicional-exp (test-exp true-exp false-exp)
        (if (= (valor-verdad? (evaluar-expresion test-exp env)) 1)
            (evaluar-expresion true-exp env)
            (evaluar-expresion false-exp env)))
      (variableLocal-exp (ids exps cuerpo)
        (let ((valores (map (lambda (e) (evaluar-expresion e env)) exps)))
          (evaluar-expresion cuerpo (extendido ids valores env))))
      (recursivo-exp (nombre ids cuerpo expresion-en)
        (evaluar-expresion
         expresion-en
         (extendido-recursivo nombre ids cuerpo env)))
           ;; Sección 6 (P3): crear la cerradura con el ambiente actual
      (procedimiento-ex (ids cuerpo) (cerradura ids cuerpo env))
      ;; Sección 7 (P3): evaluar el operador y los argumentos, y aplicar
      (app-exp (rator rands)
        (let ((proc (evaluar-expresion rator env))
              (args (eval-rands rands env)))
          (if (procVal? proc)
              (aplicar-procedimiento proc args)
              (eopl:error 'evaluar-expresion
                          "Error, ~s no es un procedimiento" proc))))
      )
   )
  )

(define valor-verdad?
  (lambda (x)
    (if (or (eqv? x 0) (eqv? x #f)) 0 1)
  )
)


;; -----------------------------------------------------------------------------
;; Sección 4. Condicional (P2)
;; Declaren aquí sus funciones. No hay nombres inventados.
;; -----------------------------------------------------------------------------


;; -----------------------------------------------------------------------------
;; Sección 5. Declaración local (P2)
;; -----------------------------------------------------------------------------


;; -----------------------------------------------------------------------------
;; Sección 6. Procedimientos (P3)
;; -----------------------------------------------------------------------------

;; El datatype procVal (cerradura) está arriba, junto al de ambiente, y el caso
;; procedimiento-ex está dentro de evaluar-expresion: solo crea la cerradura.

;; -----------------------------------------------------------------------------
;; Sección 7. Aplicación (P3)
;; -----------------------------------------------------------------------------


;; aplicar-procedimiento: recibe una cerradura y la lista de argumentos ya
;; evaluados. Verifica que la cantidad de argumentos coincida con la de
;; parámetros, extiende el ambiente GUARDADO en la cerradura (no el ambiente
;; desde donde se llama) y evalúa el cuerpo en ese ambiente nuevo.
(define aplicar-procedimiento
  (lambda (proc args)
    (cases procVal proc
      (cerradura (ids cuerpo amb-declaracion)
        (if (= (length ids) (length args))
            (evaluar-expresion cuerpo (extendido ids args amb-declaracion))
            (eopl:error 'aplicar-procedimiento
                        "Error, se esperaban ~s argumentos y llegaron ~s"
                        (length ids) (length args)))))))


;; -----------------------------------------------------------------------------
;; Sección 8. Recursión (P2)
;; La gramática la propone esta persona. No va un borrador aquí.
;; -----------------------------------------------------------------------------


;; -----------------------------------------------------------------------------
;; Sección 9. Programas en el lenguaje
;; Comentados, numerados, al final. Cada dueño pega el suyo.
;; Sin código.
;; -----------------------------------------------------------------------------

;; Arranque del interpretador.
(interpretador)

;; a)

;; b) Suma de los primeros n naturales. Para n = 5, resultado esperado: 15.
#|
recursivo @sumaNaturales(@n) {
  Si (@n == 0) {
    0
  } sino {
    (@n + evaluar @sumaNaturales((@n~1)) finEval)
  }
} en {
  evaluar @sumaNaturales(5) finEval
}
|#

;; c)

;; d) Suma los números pares del rango [a,b]. Para (2,7), resultado esperado: 12.
#|
recursivo @esPar(@n) {
  Si (@n == 0) {
    1
  } sino {
    Si (@n == 1) {
      0
    } sino {
      evaluar @esPar((@n~2)) finEval
    }
  }
} en {
  recursivo @sumaParesRango(@a,@b) {
    Si (@a > @b) {
      0
    } sino {
      Si evaluar @esPar(@a) finEval {
        (@a + evaluar @sumaParesRango((@a+1),@b) finEval)
      } sino {
        evaluar @sumaParesRango((@a+1),@b) finEval
      }
    }
  } en {
    evaluar @sumaParesRango(2,7) finEval
  }
}
|#

;; e) Decorador sin parámetros (P3).
;; @saludar recibe un procedimiento (@funcion) y devuelve OTRO procedimiento
;; que, al invocarse, llama a @funcion y le antepone "Hola:". @funcion no se
;; pierde: queda guardada en el ambiente de la cerradura que se devuelve.
#|
declarar (
  @integrantes = procedimiento () { "Andres_Martin_y_Andres" };
  @saludar = procedimiento (@funcion) {
               procedimiento () { ("Hola:" concat evaluar @funcion() finEval) }
             };
) {
  declarar (
    @decorate = evaluar @saludar (@integrantes) finEval;
  ) {
    evaluar @decorate () finEval
  }
}
// => "Hola:Andres_Martin_y_Andres"
|#

;; f) Decorador cuyo procedimiento devuelto recibe un mensaje y lo pone al
;; final del saludo (P3).
#|
declarar (
  @integrantes = procedimiento () { "Andres_Martin_y_Andres" };
  @saludar = procedimiento (@funcion) {
               procedimiento (@mensaje) {
                 (("Hola:" concat evaluar @funcion() finEval) concat @mensaje)
               }
             };
) {
  declarar (
    @decorate = evaluar @saludar (@integrantes) finEval;
  ) {
    evaluar @decorate ("_ProfesoresFLP") finEval
  }
}
// => "Hola:Andres_Martin_y_Andres_ProfesoresFLP"
|#

