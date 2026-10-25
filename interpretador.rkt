#lang eopl

;; =============================================================================
;; Integrantes
;;   Andres Felipe Narvaez Bolaños - 2227685
;;   Martin Stivensson Alvarez     - 2372233
;;   Andres Estrada Velasco        - 2610126
;; Repositorio: https://github.com/andesvel/taller3FLP
;; =============================================================================
;;
;; Scaffolding inicial.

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
(define especificacion-gramatical 'pendiente)


;; -----------------------------------------------------------------------------
;; Parser
;; TODO: construirlo cuando las dos especificaciones ya no estén pendientes.
;; No está armado: con las listas vacías el generador revienta al cargar.
;; -----------------------------------------------------------------------------
(define parsear 'pendiente)

;; (sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)
;; (define parsear
;;   (sllgen:make-string-parser especificacion-lexica especificacion-gramatical))


;; -----------------------------------------------------------------------------
;; Datatypes que no salen de la gramática
;; Nombres fijados: ambiente con vacio y extendido; procVal con cerradura.
;; Campos: los completa quien corresponda. No van aquí.
;; No descomentar hasta llenar lo que falta: un datatype a medias no carga.
;; -----------------------------------------------------------------------------
#|
(define-datatype ambiente ambiente?
  (vacio)
  (extendido
   ;; TODO: campos
   ))

(define-datatype procVal procVal?
  (cerradura
   ;; TODO: los tres campos que ya trae el enunciado
   ))
|#


;; -----------------------------------------------------------------------------
;; Sección 2. Ambiente (P1)
;; -----------------------------------------------------------------------------
(define ambiente-inicial 'pendiente)

;; El enunciado dice qué recibe y qué devuelve si no está.
(define buscar-variable 'pendiente)


;; -----------------------------------------------------------------------------
;; Secciones 1 y 3. Evaluación (P1)
;; La sección 2 pide que evaluar-expresion acepte un ambiente.
;; El enunciado la escribe con tilde. Un solo nombre, sin tilde, para no definirla dos veces.
;; -----------------------------------------------------------------------------
(define evaluar-expresion 'pendiente)

(define valor-verdad? 'pendiente)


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


;; -----------------------------------------------------------------------------
;; Sección 7. Aplicación (P3)
;; -----------------------------------------------------------------------------


;; -----------------------------------------------------------------------------
;; Sección 8. Recursión (P2)
;; La gramática la propone esta persona. No va un borrador aquí.
;; -----------------------------------------------------------------------------


;; -----------------------------------------------------------------------------
;; Sección 9. Programas en el lenguaje
;; Comentados, numerados, al final. Cada dueño pega el suyo.
;; Sin código.
;; -----------------------------------------------------------------------------

;; a)

;; b)

;; c)

;; d)

;; e)

;; f)
