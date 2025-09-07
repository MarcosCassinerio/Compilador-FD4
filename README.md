# Compiladores

Código para la materia Compiladores 2025 de [LCC](https://dcc.fceia.unr.edu.ar), [FCEIA](https://www.fceia.unr.edu.ar), [UNR](https://www.unr.edu.ar).

## Compilar el compilador
Para compilar el compilador pueden ejecutar `make build`; o directamente, `cabal build`. Son equivalentes.

## Ejecutar el compilador

Para correr el compilador, deberán ejecutar:
```code
cabal run -- compiladores2025 tests/ok/00-basicos/101-print.fd4
```

Por defecto, el compilador ejecutará en modo "evaluador", es decir, computando el valor esperado del programa y mostrando
los efectos laterales (es decir, los *prints*) por pantalla.

Durante el cuatrimestre, iremos agregando nuevas opciones de compilación que identificaremos con una "bandera". Por ejemplo,
pueden correr el compilador en modo "chequeo de tipos" de la siguiente forma:

```code
cabal run -- compiladores2025 -t tests/ok/00-basicos/101-print.fd4
```
Esta bandera le indica al compilador que **solamente** corra el *typechecker* del compilador, y luego
imprime el programa que se pasó como argumento utilizando el módulo de *pretty-printing*.

## Tests

Para poner a prueba el compilador utilizaremos una técnica denomidada _Test de Caja Negra_. Es
decir, trataremos al compilador como una función de la cual desconocemos su implementación y
simplemente compararemos el resultado que obtenemos al compilar un programa FD4 con el resultado
esperado. Si el resultado es el que esperamos, el compilador ha superado esa prueba, y sino lo ha
fallado.

### ¿Cómo correr los tests?
Para correr los tests, primero debemos asegurarnos de tener compilada la última versión de nuestro
compilador. Pueden hacerlo llamando a `cabal build`. Luego, bastará con llamar a `make test`.

```code
make test

OK	EVAL	tests/ok/00-basicos/000-basico.fd4
OK	EVAL	tests/ok/00-basicos/001-print.fd4
OK	EVAL	tests/ok/00-basicos/100-orden-print.fd4
OK	EVAL	tests/ok/00-basicos/101-print.fd4
OK	EVAL	tests/ok/00-basicos/200-seq.fd4
OK	EVAL	tests/ok/00-basicos/300-fun.fd4
---------------------------------
             Todo OK             
---------------------------------
```

Notar que si la versión del compilador no cambió, al volver al correr los tests los mismos no se
ejecutarán:

```code
make test

---------------------------------
             Todo OK             
---------------------------------

```
### ¿Cómo elegir qué tests correr?
Para cambiar los tests que queremos que se corran deberemos realizar un pequeño cambio en el archivo
`testing.mk`. Verán en las primeras líneas del mismo declarados distintos directorios que contienen
tests (algunos comentados):

- `00-basicos`: Estos tests iniciales funcionan principalmente a modo de ejemplo. Son aquellos que podrán
ejecutar con el compilador en el estado que lo reciben, previo a las modificaciones del lenguaje que les
iremos solicitando.
- `10-sugar`: Esta es la carpeta "principal", o con la mayor cantidad de tests. Los tests aquí presentes
deberían ejecutarse luego de la etapa en donde le agregamos azúcar sintáctico a los términos de FD4. Una
vez que nuestro compilador esté preparado para correr estos tests, no será necesario seguir corriendo los
básicos.
- `20-tysym`: Contiene algunos tests complementarios que deberían ser aceptados luego de agregar sinónimos
de tipos en el compilador.

Durante el desarrollo, podrán comentar y descomentar las primeras línas del archivo `testing.mk` para elegir
qué conjunto de tests correr. Es de esperar que al principio corran solamente los que se encuentran en `00-basicos`,
y que luego de las primeras prácticas comenten esa carpeta y solo sigan corriendo los que se encuentran en `10-sugar`
y `20-tysym`.


## Entorno interactivo con GHCi

Durante la etapa de desarrollo, pueden usar el mismo entorno interactivo de GHCi para ejecutar el módulo que
están desarrollando de manera aislada. Puede resultar útil para *debuggear*.
```code
cabal exec ghci -- -isrc src/Parse.hs
```

La bandera `-isrc` es necesaria para indicarle a GHCi que los archivos que importa el módulo que
estamos cargando deben ser buscados dentro de la carpeta `src/`.

Alternativamente, pueden inicializar GHCi:

```code
cabal exec ghci
```

Y luego cargar el archivo deseado desde allí:

```code
ghci> :cd src/
ghci> :load Parse.hs
[1 of 3] Compiling Common           ( Common.hs, interpreted )
[2 of 3] Compiling Lang             ( Lang.hs, interpreted )
[3 of 3] Compiling Parse            ( Parse.hs, interpreted )
Ok, three modules loaded.
```

Notar que de esta forma también es necesario corregir el PATH de los archivos para no tener
problemas con las dependencias.
