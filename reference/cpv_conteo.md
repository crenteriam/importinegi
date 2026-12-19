# Conteo de Población y Vivienda

Descarga las bases de datos de los Conteos de Población y Vivienda del
INEGI (1995 y 2005) y las devuelve como data.frame.

## Uso

``` r
cpv_conteo(year, base = "iter", estado = NULL, tabla = NULL, nivel = NULL)
```

## Argumentos

- year:

  Año del conteo en formato numérico. Es obligatorio. Los años
  disponibles son 1995 y 2005.

- base:

  Base de datos que se descarga: `"iter"` (por omisión), `"muestra"` o
  `"viviendas"` (solo 2005).

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Distrito Federal"`), la abreviatura (`"jal"`, `"df"`) o la clave del
  INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y varias
  entidades a la vez. `"nacional"` devuelve la base de todo el país. Por
  omisión, `"nacional"` en `"iter"` y `"viviendas"`, y
  `"Aguascalientes"` en `"muestra"`.

- tabla:

  Tabla o tablas de `base = "muestra"` que se devuelven. Por omisión,
  `"personas"`, con un aviso. Las opciones son: en 1995, `"personas"` y
  `"migrantes"`; en 2005, `"personas"`, `"viviendas"` y `"hogares"`.

- nivel:

  Solo para las bases `"iter"` y `"viviendas"`: `"nacional"`,
  `"entidad"`, `"municipio"` y `"localidad"`. Acepta varios niveles, o
  `"todos"` para conservar todas las filas. Por omisión, el nivel de
  mayor detalle.

## Valor

Un data.frame o, con varias tablas, una lista con un data.frame por
tabla. El atributo `"fuente"` contiene la dirección de los archivos
descargados. Cada tabla lleva además el atributo `"data_types"`, con el
tipo de cada campo de su archivo DBF.

## Detalles

Los Conteos de Población y Vivienda se levantaron a la mitad del periodo
entre dos censos. Una sola función da acceso a todas sus bases de datos.
El argumento `base` elige cuál:

- `"iter"`:

  Principales resultados por localidad (ITER). Conteos de 1995 y 2005.
  Tiene archivo nacional.

- `"muestra"`:

  Microdatos de una muestra de viviendas y de sus ocupantes. Conteos de
  1995 y 2005. Se publica por entidad. Las muestras de 1995 y de 2005 se
  obtuvieron de forma distinta (ver la sección "Cómo se levantó").

- `"viviendas"`:

  Viviendas habitadas y deshabitadas por localidad. Conteo de 2005.
  Tiene archivo nacional.

Los Censos de Población y Vivienda se descargan con
[`cpv_censo`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
y las Encuestas Intercensales, con
[`cpv_intercensal`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md).

La función toma la dirección de cada archivo del registro de archivos
del INEGI que se distribuye con el paquete, descarga los archivos en una
carpeta temporal y los lee en formato DBF. Requiere conexión a internet.

La muestra de 2005 de todo el país pesa cerca de 120 MB y tiene unos 10
millones de registros de personas: la descarga puede tardar varios
minutos y combinarla requiere varios GB de memoria.

## Entidades federativas

Con varias entidades, la función descarga el archivo de cada una y los
combina en una sola tabla. Con `"nacional"`, descarga el archivo
nacional en `"iter"` y `"viviendas"`; en `"muestra"`, que el INEGI
publica solo por entidad, descarga las 32 entidades y las combina. Si no
se indica `estado` en la muestra, descarga la de Aguascalientes y avisa
cuánto pesaría la de todo el país.

## Niveles de agregación

Las bases `"iter"` y `"viviendas"` mezclan filas de detalle con filas de
totales. El INEGI identifica los totales con claves en ceros: entidad
`"00"` para el total nacional, municipio `"000"` para el total de la
entidad y localidad `"0000"` para el total del municipio. El argumento
`nivel` elige qué filas se conservan; por omisión, solo las localidades.

En el ITER de 1995, las localidades de una y de dos viviendas no
aparecen una por una: solo están sumadas en las filas con clave de
localidad `"9998"` y `"9999"` de cada municipio, que se repiten en las
de la entidad. Por eso, la suma de las localidades de 1995 es un poco
menor que el total de la entidad. Con los agregados de los municipios,
la suma coincide con el total en 29 entidades; en Chihuahua, Oaxaca y
Querétaro difiere en menos de 0.3 por ciento. En el ITER de 2005, como
en los censos, esas localidades sí aparecen una por una y las filas
`"9998"` y `"9999"` repiten su población. En los dos conteos, esas filas
solo se incluyen con `nivel = "todos"`.

En el ITER de 1995, Chiapas tiene 3,065,100 habitantes, 519,686 menos
que en los resultados definitivos del Conteo (3,584,786); por eso el
total nacional del archivo es 90,638,604 y no 91,158,290.

## Cómo unir las tablas

En la muestra de 2005, `ENT`, `MUN`, `CONS_MUN` y `CONS_VIV` identifican
a cada vivienda en las tres tablas; las de hogares y de personas traen
además `CONS_HOG`. En la de 1995, las personas y los migrantes se unen
por hogar con `ENT`, `MUN`, `UPM`, `VIV` y `HOGAR`.

## Ponderadores

La muestra de 1995 trae los factores de expansión de las personas
(`FAC_POB`) y de las viviendas (`FAC_VIV`). La de 2005 no trae factor de
expansión: como se tomó 1 de cada 10 viviendas, cada vivienda de la
muestra representa a 10 viviendas y cada persona, a 10 personas.

## Contenido de las tablas

Las columnas conservan los nombres que les da el INEGI, en mayúsculas.
Las claves geográficas (entidad, municipio y localidad) son texto y
conservan los ceros a la izquierda (`"09"`, `"001"`). Las columnas que
solo contienen números se convierten a número, salvo las que tienen
valores con ceros a la izquierda, que se conservan como texto porque
suelen ser códigos. En la muestra, en cambio, esas columnas también se
convierten a número (la edad `"008"` pasa a ser `8`), salvo las
variables del diseño muestral de 1995 (`ESTRATO` y `UPM`). Una columna
de códigos puede ser número con una entidad y texto con otra: conviene
pedir en una sola llamada las entidades que se van a combinar.

En el ITER, las coordenadas (`LONGITUD` y `LATITUD`) se conservan como
texto y la altitud (`ALTITUD`) siempre se devuelve como número. En el de
1995, la altitud de una localidad de Baja California no es un número
(`"54O"`): se devuelve como `NA`, con una advertencia.

En las bases `"iter"` y `"viviendas"`, los datos que el INEGI reserva
por confidencialidad (`"*"`) o marca como no disponibles (`"N/D"`) se
convierten en `NA`. La función también convierte en `NA` el texto
`"NULL"`.

## Cómo se levantó

El Conteo de 1995 tuvo dos operativos: una enumeración de toda la
población, con un cuestionario básico, y una encuesta por muestreo, con
un cuestionario ampliado que se aplicó en una muestra de viviendas para
obtener información más detallada. Se levantó del 23 de octubre al 18 de
noviembre de 1995. La base `"muestra"` de 1995 contiene los microdatos
de esa encuesta.

El Conteo de 2005 se levantó del 4 al 29 de octubre de 2005, con dos
semanas adicionales para recuperar las viviendas pendientes. Su muestra
no proviene de una encuesta aparte: es un extracto del archivo completo
del Conteo, del que el INEGI tomó de forma sistemática el 10 por ciento
de las viviendas particulares de cada entidad, con todos sus ocupantes
(las viviendas colectivas quedaron fuera). Por eso tiene las mismas
preguntas que el resto del Conteo de 2005. Se obtuvo de la misma forma
que la muestra del Censo de 1990, y no como la muestra de 1995 ni las
muestras censales de 2000 en adelante, que provienen de un cuestionario
ampliado.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, qué bases existen para cada conteo y
cuánto pesan.
[`cpv_censo`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
y
[`cpv_intercensal`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
para los Censos de Población y Vivienda y las Encuestas Intercensales.
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para consultar su documentación en la Red Nacional de Metadatos.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("censo-poblacion-vivienda")`](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md)
explica la función y cómo se levantaron los conteos.

## Ejemplos

``` r

# Bases de datos disponibles, con sus años y su tamaño
bases_importinegi("cpv_conteo")
#>     proyecto year modulo      base
#> 1 cpv_conteo 1995   <NA>      iter
#> 2 cpv_conteo 1995   <NA>   muestra
#> 3 cpv_conteo 2005   <NA>      iter
#> 4 cpv_conteo 2005   <NA>   muestra
#> 5 cpv_conteo 2005   <NA> viviendas
#>                                            descripcion
#> 1          Principales resultados por localidad (ITER)
#> 2 Muestra (encuesta del Conteo, cuestionario ampliado)
#> 3          Principales resultados por localidad (ITER)
#> 4         Muestra (extracto del 10 % de las viviendas)
#> 5     Viviendas habitadas y deshabitadas por localidad
#>                         tablas              cobertura formato tamano_mb
#> 1                         <NA> nacional y por entidad     dbf      11.8
#> 2          personas, migrantes            por entidad     dbf       8.1
#> 3                         <NA> nacional y por entidad     dbf      25.7
#> 4 personas, viviendas, hogares            por entidad     dbf     120.7
#> 5                         <NA> nacional y por entidad     dbf       7.0

if (FALSE) { # \dontrun{
# ITER del Conteo 2005, todo el país
iter = cpv_conteo(2005)

# Personas de la muestra del Conteo 1995 en Aguascalientes (entidad por omisión)
personas = cpv_conteo(1995, base = "muestra")

# Hogares de la muestra del Conteo 2005 en Yucatán
hogares = cpv_conteo(2005, base = "muestra", estado = "Yucatán", tabla = "hogares")

# Personas y hogares de la muestra del Conteo 2005 en Yucatán, en una lista
muestra = cpv_conteo(2005, base = "muestra", estado = "Yucatán",
tabla = c("personas", "hogares"))

# Muestra del Conteo 2005 de todo el país: descarga y combina las 32 entidades
nacional = cpv_conteo(2005, base = "muestra", estado = "nacional")

# Dirección de los archivos que se descargaron
attr(iter, "fuente")
} # }
```
