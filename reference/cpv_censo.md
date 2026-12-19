# Censo de Población y Vivienda

Descarga las bases de datos de los Censos de Población y Vivienda de
1990, 2000, 2010 y 2020 y las devuelve como data.frame.

## Uso

``` r
cpv_censo(year, base = "iter", estado = NULL, tabla = NULL, nivel = NULL)
```

## Argumentos

- year:

  Año del censo en formato numérico. Es obligatorio. Los años
  disponibles son 1990, 2000, 2010 y 2020.

- base:

  Base de datos que se descarga: `"iter"` (por omisión), `"ageb"`,
  `"muestra"`, `"localidades"` o `"entorno"`. No todas las bases existen
  para todos los censos (ver Detalles).

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Ciudad de México"`), la abreviatura (`"jal"`, `"cdmx"`) o la clave
  del INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y
  varias entidades a la vez. `"nacional"` devuelve la base de todo el
  país. Por omisión, `"nacional"` en las bases con archivo nacional y
  `"Aguascalientes"` en la muestra, en el entorno urbano y en las bases
  que se publican solo por entidad.

- tabla:

  Tabla o tablas que se devuelven, en las bases que tienen varias. Por
  omisión, la primera, con un aviso. Las opciones son: en `"muestra"`,
  salvo la de 1990, `"personas"`, `"viviendas"` y `"migrantes"`; en
  `"entorno"` de 2020, `"manzanas"` y `"vialidades"`.

- nivel:

  Solo para las bases `"iter"` y `"ageb"`: niveles de agregación que se
  conservan. En `"iter"`: `"nacional"`, `"entidad"`, `"municipio"` y
  `"localidad"`; en `"ageb"`: `"entidad"`, `"municipio"`, `"localidad"`,
  `"ageb"` y `"manzana"`. Acepta varios niveles, o `"todos"` para
  conservar todas las filas. Por omisión, el nivel de mayor detalle.

## Valor

Un data.frame o, con varias tablas, una lista con un data.frame por
tabla. El atributo `"fuente"` contiene la dirección de los archivos
descargados. Hasta 2010, cada tabla lleva además el atributo
`"data_types"`, con el tipo de cada campo de su archivo DBF.

## Detalles

El Censo de Población y Vivienda se levanta cada diez años y enumera a
toda la población del país y sus viviendas. Una sola función da acceso a
todas las bases de datos de cada censo. El argumento `base` elige cuál:

- `"iter"`:

  Principales resultados por localidad (ITER). Censos de 1990, 2000,
  2010 y 2020. Tiene archivo nacional.

- `"ageb"`:

  Principales resultados por AGEB y manzana urbana. Censos de 2010
  y 2020. Se publica por entidad.

- `"muestra"`:

  Microdatos de la muestra censal. Censos de 1990, 2000, 2010 y 2020.
  Desde 2000, la muestra está formada por las viviendas que respondieron
  el cuestionario ampliado. En 1990 no hubo cuestionario ampliado: la
  muestra es un extracto del 10 por ciento de las viviendas
  particulares, tomado del archivo completo del censo. Se publica por
  entidad (el archivo nacional de 2020 no se usa: R no puede
  descomprimirlo).

- `"localidades"`:

  Resultados sobre las características de las localidades pequeñas (con
  menos de 5 mil habitantes en 2010 y de 2,500 en 2020). Censos de 2010
  y 2020. Tiene archivo nacional.

- `"entorno"`:

  Resultados sobre infraestructura y características del entorno urbano,
  por manzana. Censos de 2010 y 2020. Se publica por entidad; en 2020
  también hay archivo nacional y una segunda tabla, por vialidad (ver el
  argumento `tabla`).

Los Conteos de Población y Vivienda (1995 y 2005) se descargan con
[`cpv_conteo`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
y las Encuestas Intercensales (2015 y 2025), con
[`cpv_intercensal`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md).

La función toma la dirección de cada archivo del registro de archivos
del INEGI que se distribuye con el paquete, descarga los archivos en una
carpeta temporal y los lee. Hasta 2010 lee los archivos en formato DBF;
en 2020, en formato CSV. Requiere conexión a internet.

Algunas descargas son grandes. Antes de descargar varios archivos, la
función indica cuánto pesan en total. Por ejemplo, la muestra del Censo
2010 de las 32 entidades pesa cerca de 350 MB. El tamaño de cada base se
puede consultar antes con
[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md).

## Entidades federativas

Con varias entidades, la función descarga el archivo de cada una y los
combina en una sola tabla. Con `"nacional"`, descarga el archivo
nacional o, si el INEGI publica la base solo por entidad, las 32
entidades. Si no se indica `estado` en la muestra, en el entorno urbano
o en una base que se publica solo por entidad, descarga Aguascalientes y
avisa cuánto pesaría la descarga de todo el país.

## Niveles de agregación

Las bases `"iter"` y `"ageb"` mezclan filas de detalle con filas de
totales. El INEGI identifica los totales con claves en ceros: municipio
`"000"` para el total de la entidad, localidad `"0000"` para el total
del municipio, AGEB `"0000"` para el total de la localidad urbana y
manzana `"000"` para el total del AGEB. El argumento `nivel` elige qué
filas se conservan; por omisión, solo las de mayor detalle (localidades
en `"iter"`, manzanas en `"ageb"`).

En el ITER, las filas con clave de localidad `"9998"` y `"9999"` son
agregados de las localidades de una y de dos viviendas. No son
localidades, así que solo se incluyen con `nivel = "todos"`.

## Cómo unir las tablas

En la muestra de 2010 y de 2020, la columna `ID_VIV` identifica a cada
vivienda en las tres tablas: con ella se unen las personas y los
migrantes con su vivienda. En la de 2000 no hay un identificador único:
la vivienda y el hogar se identifican con `ENT`, `MUN`, `LOC`, `NUMVIV`
y `NUMHOG`. La muestra de 1990 se publica en una sola tabla, con una
fila por persona y las características de su vivienda.

## Ponderadores

En la muestra de 2000, 2010 y 2020, cada registro trae su factor de
expansión (`FACTOR`), que indica cuántas personas o viviendas
representa; las estimaciones deben usarlo. Las variables del diseño
muestral (`ESTRATO` y `UPM`) sirven para calcular su precisión. La
muestra de 1990 no trae factor de expansión: como se tomó 1 de cada 10
viviendas, cada vivienda de la muestra representa a 10 viviendas y cada
persona, a 10 personas.

## Contenido de las tablas

Las columnas conservan los nombres que les da el INEGI, en mayúsculas.
Las claves geográficas (entidad, municipio, localidad, AGEB y manzana)
son texto y conservan los ceros a la izquierda (`"09"`, `"001"`). Las
columnas que solo contienen números se convierten a número, salvo las
que tienen valores con ceros a la izquierda (`"0020"`), que se conservan
como texto porque suelen ser códigos. En la muestra, esas columnas
también se convierten a número (la edad `"008"` pasa a ser `8`), salvo
los identificadores (de vivienda o persona) y las variables del diseño
muestral. Una columna de códigos puede ser número con una entidad y
texto con otra: conviene pedir en una sola llamada las entidades que se
van a combinar.

Las coordenadas (`LONGITUD` y `LATITUD`) se conservan como texto, porque
el INEGI las escribe en grados, minutos y segundos: sin separadores
hasta 2010 y con símbolos en 2020. La altitud (`ALTITUD`) siempre se
devuelve como número: `"0020"` pasa a ser `20` y `"00-2"`, `-2`. El ITER
de 1990 no trae altitud ni coordenadas.

En las bases `"iter"`, `"ageb"` y `"localidades"`, los datos que el
INEGI reserva por confidencialidad (`"*"`), marca como no disponibles
(`"N/D"`) o no puede calcular (`"N/A"`, en 2020) se convierten en `NA`.
En `"localidades"` se convierte además `"NA"` (no aplica); `"NE"` (no
especificado) y `"NDAI"` (no disponible por ausencia de informante) se
conservan como texto. La función también convierte en `NA` el texto
`"NULL"`.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, qué bases existen para cada censo y
cuánto pesan.
[`cpv_conteo`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
y
[`cpv_intercensal`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
para los Conteos y las Encuestas Intercensales.
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para consultar la documentación de cada censo en la Red Nacional de
Metadatos (por ejemplo,
`catalogo_inegi(buscar = "censo de poblacion")`).
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("censo-poblacion-vivienda")`](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md)
explica la función con más ejemplos.

## Ejemplos

``` r

# Bases de datos disponibles, con sus años y su tamaño
bases_importinegi("cpv_censo")
#>     proyecto year modulo        base
#> 1  cpv_censo 1990   <NA>        iter
#> 2  cpv_censo 1990   <NA>     muestra
#> 3  cpv_censo 2000   <NA>        iter
#> 4  cpv_censo 2000   <NA>     muestra
#> 5  cpv_censo 2010   <NA>        iter
#> 6  cpv_censo 2010   <NA>        ageb
#> 7  cpv_censo 2010   <NA>     muestra
#> 8  cpv_censo 2010   <NA> localidades
#> 9  cpv_censo 2010   <NA>     entorno
#> 10 cpv_censo 2020   <NA>        iter
#> 11 cpv_censo 2020   <NA>        ageb
#> 12 cpv_censo 2020   <NA>     muestra
#> 13 cpv_censo 2020   <NA> localidades
#> 14 cpv_censo 2020   <NA>     entorno
#>                                         descripcion
#> 1       Principales resultados por localidad (ITER)
#> 2      Muestra (extracto del 10 % de las viviendas)
#> 3       Principales resultados por localidad (ITER)
#> 4                   Muestra (cuestionario ampliado)
#> 5       Principales resultados por localidad (ITER)
#> 6  Principales resultados por AGEB y manzana urbana
#> 7                   Muestra (cuestionario ampliado)
#> 8                Características de las localidades
#> 9                Características del entorno urbano
#> 10      Principales resultados por localidad (ITER)
#> 11 Principales resultados por AGEB y manzana urbana
#> 12                  Muestra (cuestionario ampliado)
#> 13               Características de las localidades
#> 14               Características del entorno urbano
#>                            tablas              cobertura formato tamano_mb
#> 1                            <NA> nacional y por entidad     dbf       8.7
#> 2                            <NA>            por entidad     dbf     107.4
#> 3                            <NA> nacional y por entidad     dbf      26.4
#> 4  personas, viviendas, migrantes            por entidad     dbf     217.1
#> 5                            <NA> nacional y por entidad     dbf      37.6
#> 6                            <NA>            por entidad     dbf     264.3
#> 7  personas, viviendas, migrantes            por entidad     dbf     345.3
#> 8                            <NA> nacional y por entidad     dbf      37.6
#> 9                            <NA>            por entidad     dbf      14.3
#> 10                           <NA> nacional y por entidad     csv      29.5
#> 11                           <NA>            por entidad     csv     225.8
#> 12 personas, viviendas, migrantes            por entidad     csv     466.4
#> 13                           <NA> nacional y por entidad     csv       5.0
#> 14           manzanas, vialidades nacional y por entidad     csv     129.0

if (FALSE) { # \dontrun{
# Principales resultados por localidad (ITER) del Censo 2010, todo el país
iter = cpv_censo(2010)

# ITER de Colima: solo los totales de la entidad y de sus municipios
colima = cpv_censo(2010, estado = "Colima", nivel = c("entidad", "municipio"))

# Resultados por manzana urbana de Jalisco
manzanas = cpv_censo(2010, base = "ageb", estado = "Jalisco")

# Personas y viviendas de la muestra del Censo 2010 en dos entidades
muestra = cpv_censo(2010, base = "muestra", estado = c("Colima", "Nayarit"),
tabla = c("personas", "viviendas"))

# Resultados sobre las localidades pequeñas del Censo 2020, todo el país
localidades = cpv_censo(2020, base = "localidades")

# Estima la población de Colima con la muestra del Censo 2020
personas = cpv_censo(2020, base = "muestra", estado = "Colima")
sum(personas$FACTOR)

# Dirección de los archivos que se descargaron
attr(iter, "fuente")
} # }
```
