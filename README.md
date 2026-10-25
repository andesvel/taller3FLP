# Taller 3 — Interpretador

Archivo que se entrega: `interpretador.rkt`. Los cuerpos no están escritos. Cada quien llena lo suyo y lo commitea con su usuario.

## Integrantes

| Nombre | Código | Parte |
| --- | --- | --- |
| Andres Estrada Velasco | 2610126 | P1. Secciones 1, 2 y 3. Programas a y c |
| [NOMBRE] | [CÓDIGO] | P2. Secciones 4, 5 y 8. Programas b y d. Dueño por asignar |
| Martin Alvarez | 2372233 | P3. Secciones 6 y 7. Programas e y f. Dueño por asignar |

Repositorio: [https://github.com/andesvel/taller3FLP](https://github.com/andesvel/taller3FLP)

Falta agregar al profe `robinsonduque` al repo.

## Cómo está armado el archivo

- Los nombres que el enunciado ya fija están declarados y valen `'pendiente`. Se reemplaza esa definición. No se deja otra al lado.
- No hay parámetros. La firma la saca cada quien del enunciado. Una firma puesta de antemano puede quedar mal y todos programan contra ella.
- No hay datatypes activos. Un `(define ambiente? ...)` chocaría con el datatype el día que lo escriban.
- No hay producciones ni especificación léxica. Eso es trabajo, no andamiaje.
- Si el datatype de las expresiones lo genera el parser a partir de la gramática, no lo declaren otra vez a mano.

## Decisiones cerradas

1. El constructor de la suma se llama `primitiva-sum`. La salida que hay que probar imprime ese nombre, no `primitiva-suma`.
2. El símbolo del identificador guarda la `@`.
3. El decimal se escribe con punto.
4. El guión bajo cuenta como una letra, para poder cumplir los literales que el enunciado pide leer.

Otras que no se reabren porque ya están escritas en el enunciado:

- La resta es `~`.
- Identificadores empiezan por `@`.
- Cero es falso. Cualquier otro número es verdadero. El `Si` usa `valor-verdad?`. No se inventa otro booleano.
- Variable inexistente: el texto exacto `Error, la variable no existe`.
- `cuero` se lee como `cuerpo` en la expresión del procedimiento. Se toma como que el profe tuvo un typo.
- En la cerradura, el campo del cuerpo se queda como lo puso el enunciado: `exp`. No se renombra.
- Nombres que ya salen en una impresión pedida: `cerradura`, `var-exp`, `primapp-bin-exp`, `extendido`, `vacio`, `primitiva-sum`.

## Nombres que se copian tal cual

Expresiones: `un-programa`, `numero-lit`, `texto-lit`, `var-exp`, `primapp-bin-exp`, `primapp-un-exp`, `condicional-exp`, `variableLocal-exp`, `procedimiento-ex`, `app-exp`.

Primitivas: `primitiva-sum`, `primitiva-resta`, `primitiva-div`, `primitiva-multi`, `primitiva-concat`, `primitiva-mayor`, `primitiva-menor`, `primitiva-mayor-igual`, `primitiva-menor-igual`, `primitiva-diferente`, `primitiva-comparador-igual`, `primitiva-longitud`, `primitiva-add1`, `primitiva-sub1`, `primitiva-negacion-booleana`.

Palabras del lenguaje, con esas mayúsculas: `Si`, `sino`, `declarar`, `procedimiento`, `evaluar`, `finEval`, `concat`, `longitud`, `add1`, `sub1`, `neg`.

## Contratos entre partes

- P3 escribe la gramática de `evaluar`. Tiene que aceptar los ejemplos del enunciado, incluido el de cero argumentos, con y sin espacios. El árbol se llama `app-exp`.
- P2 propone la recursión antes de que P1 escriba los programas a y c. Tiene que poder llamarse con el mismo `evaluar ... finEval`. Si obliga a cambiar la aplicación, eso se dice en la propuesta.
- Errores no especificados no traban al grupo. Si hace falta uno, empieza por `Error, `.

## Todavía no cerrado

- Espacios, tabulaciones y saltos de línea: se propone tratarlos como que no cambian el significado, porque los ejemplos del enunciado no coinciden entre sí.
- El dos puntos de resultados como `Hola:...` no queda cubierto por "el guión bajo es una letra". No se afloja el léxico por eso, salvo que quien haga e/f muestre un literal del enunciado que lo necesite.

## Entrega

- Comentario de qué hace cada procedimiento, escrito por quien lo programó.
- Programas a–f comentados y numerados al final de `interpretador.rkt`.
- Cada uno commitea lo suyo. Un solo commit con todo el taller no sirve.
