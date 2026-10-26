#lang eopl

;; =============================================================================
;; Integrantes
;;   Andres Felipe Narvaez Bolaños - 2227685
;;   Martin Stivensson Alvarez     - 2372233
;;   Andres Estrada Velasco        - 2610126
;; Repositorio: https://github.com/andesvel/taller3FLP
;; =============================================================================

;; =============================================================================
;; Declaración de uso con IA
#| En este taller declaramos que se usó IA para:
- Reparto del taller entre los tres integrantes y plan de trabajo por secciones.
- Cierre de ambigüedades del enunciado: nombres de constructores, léxico de
  textos e identificadores, formato de números.
- Scaffolding inicial del archivo: nombres de funciones y datatypes con cuerpos
  pendientes, README, git init y creación del repositorio privado en GitHub.
- Revisión del avance por secciones: señalamiento de errores puntuales
  (paréntesis, orden de parámetros, exhaustividad de cases, lexemas
  inexistentes), sin entregar la corrección escrita.
- Explicación de conceptos con analogías y ejemplos ajenos al taller
  (especificación léxica vs gramatical, arquitecturas de evaluación).
- Pruebas de humo: ejecución del código ya escrito por nosotros para verificar
  la carga del archivo y los casos de prueba del enunciado.
- Redacción de los comentarios de cada procedimiento (aclaración 4) a partir
  de lo ya implementado.
- Ninguna parte de la lógica del intérprete ni de los programas a-f fue
  escrita por la IA: léxico, gramática, ambientes, evaluación y programas son
  autoría de los integrantes.

  Se declara que todos los integrantes comprenden y pueden explicar
  completamente cada solución implementada.
|#
;; =============================================================================

;; Auxiliares

;; Acepta cualquier valor de Racket: el ambiente guarda números,
;; textos y cerraduras indistintamente
(define scheme-value? (lambda (v) #t))

;; Posición (desde 0) del primer elemento que cumple el predicado; #f si ninguno
(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls) #f)
      ((pred (car ls)) 0)
      (else (let ((list-index-r (list-index pred (cdr ls))))
              (if (number? list-index-r)
                (+ list-index-r 1)
                #f))))))

;; Devuelve la posición de un símbolo en una lista de símbolos, o #f si no está.
(define list-find-position
  (lambda (sym los)
    (list-index (lambda (sym1) (eqv? sym1 sym)) los)))

;; Recibe los dos valores ya evaluados y la primitiva; devuelve el resultado.
;; Las comparaciones devuelven 1 (verdadero) o 0 (falso) según la convención de la sección 3.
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
      (primitiva-diferente () (valor-verdad? (not (equal? val1 val2))))
      (primitiva-comparador-igual () (valor-verdad? (equal? val1 val2)))
      )
    )
)

;; Recibe el valor ya evaluado y la primitiva; devuelve el resultado.
;; longitud cuenta caracteres; add1/sub1 suman/restan 1;
;; neg devuelve 1 si el valor es falso (0) y 0 si es verdadero.
(define apply-primitiva-unaria
  (lambda (prim val)
    (cases primitiva-unaria prim
      (primitiva-longitud () (string-length val))
      (primitiva-add1 () (+ val 1))
      (primitiva-sub1 () (- val 1))
      (primitiva-negacion-booleana () (if (eqv? (valor-verdad? val) 0) 1 0))
      )
    )
)

;; Evaluar una expresión rand en un ambiente env.
(define eval-rand
  (lambda (rand env)
    (evaluar-expresion rand env)))

;; Evaluar una lista de expresiones rands en un ambiente env.
(define eval-rands
  (lambda (exps env)
    (map (lambda (x) (eval-rand x env)) exps)
  )
)

;; -----------------------------------------------------------------------------
;; Sección 1. Especificación léxica
;; -----------------------------------------------------------------------------

;; Especificación léxica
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
;; Gramática
;; -----------------------------------------------------------------------------

;; Especificación gramatical
(define especificacion-gramatical '(
    (programa (expresion) un-programa) ;; programa ::= expresion
    (expresion (numero) numero-lit) ;; expresion ::= numero
    (expresion ("\""texto"\"") texto-lit) ;; expresion ::= "texto"
    (expresion (identificador) var-exp) ;; expresion ::= identificador
    (expresion 
      ("("expresion primitiva-binaria expresion")") primapp-bin-exp) ;; expresion ::= (expresion primitiva-binaria expresion)
    (expresion (primitiva-unaria "("expresion")") primapp-un-exp) ;; expresion ::= primitiva-unaria (expresion)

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

;; Generar los datatypes y el parser a partir de la especificación léxica y gramatical.
(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)
(define parsear
  (sllgen:make-string-parser especificacion-lexica especificacion-gramatical))


;; -----------------------------------------------------------------------------
;; Interpretador
;; -----------------------------------------------------------------------------

;; Interpretador: bucle de lectura-evaluación-impresión.
(define interpretador
  (sllgen:make-rep-loop "--> "
    (lambda (programa) (evaluar-programa  programa))
    (sllgen:make-stream-parser 
      especificacion-lexica especificacion-gramatical
    )
  )
)

;; Recibe un programa y devuelve el valor de su expresión.
;; evaluar-programa: <programa> -> <scheme-value>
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
;; -----------------------------------------------------------------------------

;; Cadena de niveles: vacio la termina;
;; extendido agrega un nivel con listas paralelas de variables/valores;
;; extendido-recursivo agrega un procedimiento recursivo sin evaluar su cuerpo
(define-datatype ambiente ambiente?
  (vacio) ;; El ambiente vacío no tiene variables ni valores.
  
  ;; El ambiente extendido tiene una lista de variables, una lista de valores y un ambiente anterior.
  (extendido
    (variables (list-of symbol?))
    (valores (list-of scheme-value?))
    (ambiente ambiente?))
  
  ;; El ambiente extendido recursivo tiene un nombre de procedimiento, una lista de parámetros, un cuerpo y un ambiente anterior.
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

;; El ambiente inicial con las variables @a, @b, @c, @d y @e con los valores 1, 2, 3, "hola" y "FLP".
;; ambiente-inicial: -> <ambiente>
(define ambiente-inicial 
  (lambda ()
    (extendido
     '(@a @b @c @d @e)
     '(1 2 3 "hola" "FLP")
     (vacio)
    )
  )
)

;; Retorna el valor si encuentra la variable;
;; si llega a vacio, retorna la cadena Error, la variable no existe.
;; En extendido busca con list-find-position y si no está sigue con el ambiente anterior;
;; en extendido-recursivo construye la cerradura del procedimiento.
;; buscar-variable: <symbol> <ambiente> -> <scheme-value>
(define buscar-variable
  (lambda (sym env)
    (cases ambiente env
      (vacio ()
        (eopl:error 'buscar-variable "Error, la variable ~s no existe" sym)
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

;; Evaluar una expresión en un ambiente. Devuelve el valor de la expresión.
;; evaluar-expresion: <expresion> <ambiente> -> <scheme-value>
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

;; Recibe un valor del lenguaje y devuelve 1 si es verdadero (cualquier valor distinto de 0), 0 si es falso.
;; La usan las comparaciones para imprimir y el Si para decidir la rama.
(define valor-verdad?
  (lambda (x)
    (if (or (eqv? x 0) (eqv? x #f)) 0 1)
  )
)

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

;; Arranque del interpretador.
(interpretador)

;; a) Procedimiento que recibe un numero y devuelve la suma de sus dígitos. Para 147, resultado esperado: 12.
#|
recursivo @modulo(@a,@b) {
  Si (@a < @b) {
    @a
  } sino {
    evaluar @modulo((@a~@b),@b) finEval
  }
} en {
recursivo @sumaDigitos(@n) {
  Si (@n == 0) {
    0
  } sino {
    declarar (@d = evaluar @modulo(@n, 10) finEval;) {
      (@d + evaluar @sumaDigitos(((@n~@d)/10)) finEval)
    }
  }
} en {
  evaluar @sumaDigitos(147) finEval
}
}

|#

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

;; c) Procedimiento recursivo @multiplicar(a,b) que calcula el producto entero de dos enteros no negativos
;;    con sumas sucesivas. No se utiliza el operador de multiplicación. Para @multiplicar(4, 3), resultado esperado: 12.
#|
recursivo @multiplicar(@a,@b) {
  Si (@b == 0) {
    0
  } sino {
    (@a + evaluar @multiplicar(@a,(@b~1)) finEval)
  }
} en {
  evaluar @multiplicar(4,3) finEval
}
|#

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

