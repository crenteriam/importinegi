# Encuesta Intercensal

Descarga los microdatos de la muestra y los resultados de las Encuestas
Intercensales del INEGI (2015 y 2025) y los devuelve como data.frame.

## Uso

``` r
cpv_intercensal(
  year,
  base = "muestra",
  estado = NULL,
  tabla = NULL,
  nivel = NULL
)
```

## Argumentos

- year:

  Año de la encuesta en formato numérico. Es obligatorio. Los años
  disponibles son 2015 y 2025.

- base:

  Base de datos que se descarga: `"muestra"` (por omisión) o
  `"resultados"` (solo 2025).

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Ciudad de México"`), la abreviatura (`"jal"`, `"cdmx"`) o la clave
  del INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y
  varias entidades a la vez. `"nacional"` devuelve la base de todo el
  país. Por omisión, `"Aguascalientes"` en la muestra y `"nacional"` en
  `"resultados"`.

- tabla:

  Tabla o tablas de la muestra que se devuelven: `"personas"` (por
  omisión, con un aviso), `"viviendas"` y, en 2025, `"migrantes"`.

- nivel:

  Solo para `base = "resultados"`: `"nacional"`, `"entidad"`,
  `"municipio"` y `"localidad"`. Acepta varios niveles, o `"todos"` para
  conservar todas las filas. Por omisión, el nivel de mayor detalle
  (`"localidad"`).

## Valor

Un data.frame o, con varias tablas, una lista con un data.frame por
tabla. El atributo `"fuente"` contiene la dirección de los archivos
descargados.

## Detalles

La Encuesta Intercensal se levanta a la mitad del periodo entre dos
censos. A diferencia de los censos y de los conteos, no entrevista a
toda la población, sino a los residentes de una muestra de viviendas.
Una sola función da acceso a sus bases de datos. El argumento `base`
elige cuál:

- `"muestra"`:

  Microdatos de la encuesta: personas, viviendas y, en 2025, migrantes
  internacionales. Encuestas de 2015 y 2025. Se publica por entidad; en
  2025 también hay archivo nacional.

- `"resultados"`:

  Principales resultados por localidad de 50,000 y más habitantes:
  estimaciones de 341 indicadores, con su precisión, para el país, las
  entidades, los municipios y las localidades de 50,000 y más
  habitantes. Encuesta de 2025. Solo tiene archivo nacional.

Los Censos de Población y Vivienda se descargan con
[`cpv_censo`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
y los Conteos de Población y Vivienda, con
[`cpv_conteo`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md).

La función toma la dirección de cada archivo del registro de archivos
del INEGI que se distribuye con el paquete, descarga los archivos en una
carpeta temporal y los lee: la muestra en formato CSV y los resultados
en formato XLSX, que requiere el paquete `readxl`. Requiere conexión a
internet.

La muestra de todo el país pesa 814 MB en 2015 y 727 MB en 2025, y tiene
más de 20 millones de registros de personas: leerla completa puede
requerir más memoria de la que tiene la mayoría de las computadoras.

## Entidades federativas

Con varias entidades, la función combina sus archivos en una sola tabla.
El INEGI publica la muestra de 2015 solo por entidad y la de 2025
también en un archivo nacional: con `"nacional"`, la función descarga y
combina las 32 entidades de 2015, o descarga el archivo nacional de
2025. Si no se indica `estado` en la muestra, descarga la de
Aguascalientes y avisa cuánto pesaría la de todo el país. Para trabajar
con todo el país, conviene descargar y procesar una entidad a la vez.

En `"resultados"`, que solo tiene archivo nacional, la función conserva
las filas de las entidades indicadas.

## Niveles de agregación

La base `"resultados"` mezcla filas de localidades con filas de totales.
El INEGI identifica los totales con claves en ceros: entidad `"00"` para
el total nacional, municipio `"000"` para el total de la entidad y
localidad `"0000"` para el total del municipio. El argumento `nivel`
elige qué filas se conservan; por omisión, solo las localidades. Con
`nivel = "municipio"` se obtienen los resultados de todos los municipios
del país.

Cada entidad tiene, además, una fila con el conjunto de sus localidades
de menos de 50,000 habitantes (municipio `"997"` y localidad `"9997"`).
No es una localidad, así que solo se incluye con `nivel = "todos"`.

## Cómo unir las tablas

`ID_VIV` identifica a cada vivienda en las tablas de la muestra: con esa
columna se unen las personas y los migrantes con su vivienda.
`ID_PERSONA` identifica a cada persona.

## Ponderadores

Como la encuesta se levanta en una muestra, sus resultados son
estimaciones. Cada registro de la muestra trae su factor de expansión
(`FACTOR`), que indica cuántas personas o viviendas representa; las
estimaciones deben usarlo. Las variables del diseño muestral (`ESTRATO`
y `UPM`) sirven para calcular la precisión de las estimaciones. En
algunos municipios, sobre todo en los pequeños, el INEGI visitó todas
las viviendas; en 2015, la variable `COBERTURA` indica si el municipio
se censó o se muestreó.

## Contenido de las tablas

Las columnas conservan los nombres que les da el INEGI, en mayúsculas.
Las claves geográficas son texto y conservan los ceros a la izquierda
(`"09"`, `"001"`). En la muestra de 2015 las claves se llaman `ENT` y
`MUN` y vienen con sus nombres; en la de 2025 se llaman `CVE_ENT` y
`CVE_MUN`, sin nombres, y hay además una clave conjunta de 5 dígitos
(`CVEGEO`). `LOC50K` vale `"0000"` en las localidades de menos de 50,000
habitantes. En la muestra, las columnas que solo contienen números se
convierten a número, incluso las que tienen ceros a la izquierda (la
edad `"008"` pasa a ser `8`), salvo los identificadores de la vivienda y
de la persona, la clave de la localidad (`LOC50K`) y las variables del
diseño muestral (`ESTRATO` y `UPM`), que se conservan como texto.

En la base `"resultados"`, el país, cada entidad, cada municipio y cada
localidad ocupan cinco filas, una por cada tipo de estimación, que
indica la columna `ESTIMADOR`: el valor puntual, el error estándar, los
límites inferior y superior del intervalo de confianza al 90 por ciento
y el coeficiente de variación. La etiqueta del valor puntual es
`"Valor"`. La clave integrada `CVEGEO` es texto de 9 dígitos. Las marcas
`"NA"` (no aplica) y `"NULL"` se convierten en `NA`; la de muestra
insuficiente (`"MI"`) se conserva: el indicador que la trae se devuelve
como texto. En `NOM_MUN`, un asterisco al final del nombre indica que en
el municipio se visitaron todas las viviendas y dos asteriscos, que su
muestra fue insuficiente; en estos últimos (siete municipios), 253 de
los 341 indicadores traen `"MI"`.

## Cómo se levantó

La Encuesta Intercensal 2015 se levantó del 2 al 27 de marzo de 2015 y
sus cifras se refieren al 15 de marzo. Se diseñó para una muestra de
alrededor de 6.1 millones de viviendas; se visitaron 7.9 millones, de
las cuales 5.9 millones estaban habitadas. En 814 de los 2,457
municipios se visitaron todas las viviendas.

La Encuesta Intercensal 2025 se levantó del 6 de octubre al 14 de
noviembre de 2025 y sus cifras se refieren al 15 de octubre. Su muestra
efectiva fue de 7.3 millones de viviendas, y se planeó visitar todas las
viviendas de 753 municipios. Además de las personas y las viviendas,
captó a los migrantes internacionales (tabla `"migrantes"`).

Las dos encuestas producen estimaciones para el país, las entidades, los
municipios y las localidades de 50,000 y más habitantes; los microdatos
solo identifican estas localidades (`LOC50K`). Las dos captan solamente
las viviendas particulares habitadas y a sus residentes: la población en
viviendas colectivas, la del Servicio Exterior Mexicano y la que no
tiene vivienda no está en los microdatos.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, qué bases existen para cada encuesta
y cuánto pesan.
[`cpv_censo`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
y
[`cpv_conteo`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
para los Censos y los Conteos de Población y Vivienda.
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para consultar su documentación en la Red Nacional de Metadatos.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("censo-poblacion-vivienda")`](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md)
explica la función y cómo se levantaron las encuestas.

## Ejemplos

``` r

# Bases de datos disponibles, con sus años y su tamaño
bases_importinegi("cpv_intercensal")
#>          proyecto year modulo       base
#> 1 cpv_intercensal 2015   <NA>    muestra
#> 2 cpv_intercensal 2025   <NA>    muestra
#> 3 cpv_intercensal 2025   <NA> resultados
#>                                                       descripcion
#> 1                             Muestra (microdatos de la encuesta)
#> 2                             Muestra (microdatos de la encuesta)
#> 3 Principales resultados por localidad de 50 000 y más habitantes
#>                           tablas              cobertura formato tamano_mb
#> 1            personas, viviendas            por entidad     csv     813.9
#> 2 personas, viviendas, migrantes nacional y por entidad     csv     727.0
#> 3                           <NA>               nacional    xlsx      28.3

if (FALSE) { # \dontrun{
# Personas de la muestra de 2015 en Aguascalientes (entidad por omisión)
personas = cpv_intercensal(2015)

# Personas y viviendas de la muestra de 2025 en Oaxaca, en una lista
oaxaca = cpv_intercensal(2025, estado = "Oaxaca", tabla = c("personas", "viviendas"))

# Migrantes internacionales de la muestra de 2025 en Michoacán
migrantes = cpv_intercensal(2025, estado = "Michoacán", tabla = "migrantes")

# Resultados de todos los municipios del país en 2025
municipios = cpv_intercensal(2025, base = "resultados", nivel = "municipio")

# Resultados de las localidades de 50,000 y más habitantes de Jalisco
jalisco = cpv_intercensal(2025, base = "resultados", estado = "Jalisco")

# Población estimada de Aguascalientes en 2015
sum(personas$FACTOR)

# Dirección de los archivos que se descargaron
attr(personas, "fuente")
} # }
```
