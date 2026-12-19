# Censo de Población y Vivienda, Conteo y Encuesta Intercensal del INEGI en R

Esta viñeta explica, con ejemplos, cómo descargar en R con el paquete
`importinegi` los resultados y los microdatos del Censo de Población y
Vivienda, del Conteo de Población y Vivienda y de la Encuesta
Intercensal del INEGI, con las funciones
[`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md),
[`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
y
[`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md).
La configuración de la sesión y la sintaxis común a todas las funciones
se explican en la guía general del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md).

## Censo de Población y Vivienda

La función
[`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
descarga todas las bases de datos de los Censos de Población y Vivienda
de 1990, 2000, 2010 y 2020. La sintaxis de la función tiene cinco
parámetros, de los cuales solo el primero es indispensable.

El primer parámetro es el año del censo (`year`) en formato numérico.
Los años disponibles son 1990, 2000, 2010 y 2020. Los Conteos de
Población y Vivienda (1995 y 2005) se descargan con la función
[`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
y las Encuestas Intercensales (2015 y 2025), con la función
[`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md);
ambas se explican más adelante.

El segundo parámetro es la base de datos (`base`) en formato
alfanumérico. La selección por omisión es `iter`. No todas las bases de
datos están disponibles para todos los años censales, como se muestra en
la siguiente tabla. Esta información se puede consultar también con
`bases_importinegi(proyecto = "cpv_censo")`.

| `base` | Base de datos | Años disponibles |
|:---|:---|:---|
| `iter` | Principales resultados por localidad (ITER) | 1990, 2000, 2010 y 2020 |
| `ageb` | Principales resultados por AGEB y manzana urbana | 2010 y 2020 |
| `muestra` | Microdatos de la muestra censal (cuestionario ampliado desde 2000; en 1990, extracto del 10 % de las viviendas) | 1990, 2000, 2010 y 2020 |
| `localidades` | Características de las localidades pequeñas | 2010 y 2020 |
| `entorno` | Características del entorno urbano, por manzana | 2010 y 2020 |

El tercer parámetro es la entidad federativa (`estado`) en formato
alfanumérico. La selección por omisión es `nacional`, que descarga los
datos de todo el país, salvo en la muestra, en el entorno urbano y en
las bases que se publican solamente por entidad, donde es
`Aguascalientes` (ver el siguiente párrafo). Las entidades se pueden
escribir con su nombre, su abreviatura o su clave del INEGI, sin
distinguir entre mayúsculas y minúsculas ni entre letras con y sin
acento (p. ej. `San Luis Potosi`, `slp` o `24`). También se pueden
indicar varias entidades a la vez, que la función combina en una sola
base de datos.

El INEGI no publica un archivo nacional de todas las bases de datos. Las
bases `ageb`, `muestra` (hasta 2010) y `entorno` (2010) se publican
solamente por entidad federativa. En esos casos, `estado = "nacional"`
descarga los archivos de las 32 entidades y los combina. El archivo
nacional de la muestra de 2020 está comprimido con un método que R no
puede abrir, así que en ese caso la función también descarga y combina
los archivos de las 32 entidades. Algunas de estas descargas son grandes
(por ejemplo, la muestra del Censo 2010 de las 32 entidades pesa cerca
de 350 MB), por lo que la función indica el tamaño total antes de
descargar varios archivos. Por la misma razón, en la muestra, en el
entorno urbano y en las bases que se publican solamente por entidad, la
entidad por omisión es Aguascalientes, y la función avisa cuánto pesaría
la descarga de todo el país.

El quinto parámetro es el nivel de agregación (`nivel`) y se utiliza
solamente en las bases `iter` y `ageb`. Estas bases contienen, además de
los datos por localidad o por manzana, los resultados agregados
(totales) a nivel entidad, municipio, localidad y AGEB. Por omisión, la
función devuelve solamente los datos del nivel de mayor detalle: las
localidades en la base `iter` y las manzanas en la base `ageb`. Los
niveles disponibles son `nacional`, `entidad`, `municipio` y `localidad`
en la base `iter`, y `entidad`, `municipio`, `localidad`, `ageb` y
`manzana` en la base `ageb`. Se puede indicar uno o varios niveles, o
bien `todos`, que conserva todos los datos del archivo.

El objetivo de este parámetro es ofrecer flexibilidad al usuario en la
descarga de los datos. Al manipular este parámetro, el usuario puede
limitar la descarga de datos a solo uno de los niveles de gobierno o
cualquier combinación de múltiples niveles de gobierno. En el siguiente
bloque de código se presentan cuatro ejemplos de descarga de datos entre
diversos niveles de gobierno.

``` r

# Por omisión: a nivel localidad, pero sin datos a nivel estado ni municipio
censo.jalisco  = cpv_censo(year = 2010, estado = "Jalisco")

# Datos a nivel estado, municipio y localidad
censo.jalisco  = cpv_censo(year = 2010, estado = "Jalisco", nivel = c("entidad", "municipio", "localidad"))

# Datos a nivel estado y municipio, pero sin datos a nivel localidad
censo.jalisco  = cpv_censo(year = 2010, estado = "Jalisco", nivel = c("entidad", "municipio"))

# Datos a nivel nacional
censo.nacional = cpv_censo(year = 2010, estado = "nacional")
```

El siguiente bloque de código presenta ejemplos de descarga de otras
bases de datos y de varias entidades a la vez.

``` r

# Resultados por manzana urbana del Censo 2020 en Jalisco
manzanas.jalisco = cpv_censo(year = 2020, base = "ageb", estado = "Jalisco")

# Características de las localidades del Censo 2020, todo el país
localidades = cpv_censo(year = 2020, base = "localidades")

# ITER del Censo 2020 de Jalisco y Colima, en una sola base de datos
censo.occidente = cpv_censo(year = 2020, estado = c("Jalisco", "Colima"))
```

Finalmente, en la muestra del Censo la unidad de análisis puede ser
personas, viviendas o migrantes. El cuarto parámetro, `tabla`, define la
unidad de análisis. Las unidades de análisis en este parámetro pueden
ser `personas` (por omisión), `viviendas` o `migrantes`. La muestra del
Censo de 1990 se publica en una sola tabla y no requiere este parámetro.
Cuando no se indica la tabla, la función descarga la de personas y lo
avisa con un mensaje. También se pueden pedir varias tablas a la vez; en
ese caso, la función devuelve una lista de R con una base de datos por
tabla, cada una con el nombre de su tabla, y descarga una sola vez el
archivo de cada entidad. En el siguiente bloque de código se ilustra la
descarga del cuestionario de personas para el Censo 2010 en el estado de
Jalisco y la descarga de dos tablas del Censo 2020 en Colima.

``` r

# Descarga cuestionario de personas
muestra.jalisco = cpv_censo(year = 2010, base = "muestra", estado = "Jalisco", tabla = "personas")

# Descarga los cuestionarios de personas y de viviendas, en una lista
tablas.colima = cpv_censo(year = 2020, base = "muestra", estado = "Colima", tabla = c("personas", "viviendas"))
viviendas.colima = tablas.colima$viviendas
```

El parámetro `tabla` se utiliza de la misma manera en otra base de datos
del Censo 2020 que se publica en varias tablas. En la base `entorno`,
las tablas son `manzanas` (por omisión) y `vialidades`.

La función devuelve una base de datos (data.frame), o una lista cuando
se piden varias tablas, con los nombres de variables que utiliza el
INEGI, en mayúsculas. Las claves geográficas (entidad, municipio,
localidad, AGEB y manzana) se almacenan como texto para conservar los
ceros a la izquierda (p. ej. `09`) y los indicadores se almacenan como
números. En las bases `iter`, `ageb` y `localidades`, los datos que el
INEGI reserva por confidencialidad (`*`) o marca como no disponibles
(`N/D`) se codifican como valores perdidos (`NA`). En la base `iter`,
las localidades con clave `9998` y `9999` son resultados agregados de
las localidades de una y de dos viviendas, por lo que solamente se
incluyen con `nivel = "todos"`. La dirección de los archivos descargados
queda almacenada en el objeto, como se muestra en el siguiente bloque de
código.

``` r

# Consultar la dirección de los archivos descargados
attr(censo.jalisco, "fuente")
```

## Conteo de Población y Vivienda

Los Conteos de Población y Vivienda se levantaron a la mitad del periodo
entre dos censos, en 1995 y en 2005. Al igual que un censo, enumeraron a
toda la población.
[`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
descarga sus bases con los mismos parámetros que
[`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md):
`year` es obligatorio y `base` elige entre `"iter"` (por omisión),
`"muestra"` y, en 2005, `"viviendas"`.

Antes de usar las muestras conviene saber que se obtuvieron de forma
distinta en cada conteo:

- **1995.** El Conteo tuvo dos operativos: una enumeración de toda la
  población, con un cuestionario básico, y una encuesta por muestreo,
  con un cuestionario ampliado para obtener información más detallada de
  una muestra de viviendas. Se levantó del 23 de octubre al 18 de
  noviembre de 1995. La base `"muestra"` de 1995 contiene los microdatos
  de esa encuesta.
- **2005.** El Conteo se levantó del 4 al 29 de octubre de 2005, con dos
  semanas adicionales para recuperar las viviendas pendientes. Su
  muestra no proviene de una encuesta aparte: es un extracto del archivo
  completo del Conteo, del que el INEGI tomó de forma sistemática el 10
  % de las viviendas particulares de cada entidad, con todos sus
  ocupantes. Por eso tiene las mismas preguntas que el resto del Conteo
  de 2005. Se obtuvo de la misma forma que la muestra del Censo de 1990,
  y no como la muestra de 1995 ni las muestras censales de 2000 en
  adelante, que provienen de un cuestionario ampliado.

El INEGI publica las muestras por entidad. Si no se indica `estado`,
[`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md)
descarga la muestra de Aguascalientes y avisa cuánto pesaría la de todo
el país; con `estado = "nacional"` descarga las 32 entidades y las
combina. La muestra nacional de 2005 pesa unos 120 MB y tiene cerca de
10 millones de registros de personas, así que conviene pedirla solo
cuando se necesita todo el país. Como en el Censo, se pueden pedir
varias tablas a la vez; en ese caso, la función devuelve una lista de R
con una base de datos por tabla y descarga una sola vez el archivo de
cada entidad.

En el ITER de 1995, las localidades de una y de dos viviendas no
aparecen una por una: solo están sumadas en las filas con clave de
localidad `9998` y `9999` de cada municipio, que se repiten en las de la
entidad. Por eso, la suma de las localidades de 1995 es un poco menor
que el total de la entidad. Con los agregados de los municipios, la suma
coincide con el total en 29 entidades; en Chihuahua, Oaxaca y Querétaro
difiere en menos de 0.3 %. En el ITER de 2005, como en los censos, esas
localidades sí aparecen una por una y las filas `9998` y `9999` repiten
su población. En los dos conteos, esas filas solo se incluyen con
`nivel = "todos"`.

``` r

# ITER del Conteo 2005, todo el país
iter05 = cpv_conteo(2005)

# Personas de la muestra del Conteo 1995 en Aguascalientes (entidad por omisión)
personas95 = cpv_conteo(1995, base = "muestra")

# Hogares de la muestra del Conteo 2005 en Yucatán
hogares05 = cpv_conteo(2005, base = "muestra", estado = "Yucatán", tabla = "hogares")

# Personas y hogares de la muestra del Conteo 2005 en Yucatán, en una lista
tablas05 = cpv_conteo(2005, base = "muestra", estado = "Yucatán", tabla = c("personas", "hogares"))

# Muestra del Conteo 2005 de todo el país: descarga y combina las 32 entidades
personas05 = cpv_conteo(2005, base = "muestra", estado = "nacional")
```

## Encuesta Intercensal

La Encuesta Intercensal se levanta a la mitad del periodo entre dos
censos, como los Conteos, pero no entrevista a toda la población: el
INEGI visita una muestra de viviendas particulares habitadas. Por eso,
sus resultados son estimaciones, y cada registro de la muestra trae un
factor de expansión (`FACTOR`), que indica cuántas personas o viviendas
representa.
[`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
descarga las encuestas de 2015 y 2025 con los mismos parámetros que
[`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
y
[`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md).
El parámetro `base` elige entre `"muestra"` (por omisión), con los
microdatos de la encuesta, y `"resultados"`, con los principales
resultados por localidad de 50,000 y más habitantes de 2025.

- **2015.** La encuesta se levantó del 2 al 27 de marzo de 2015, con
  cifras referidas al 15 de marzo. Se visitaron 7.9 millones de
  viviendas, de las cuales 5.9 millones estaban habitadas, y en 814 de
  los 2,457 municipios se visitaron todas las viviendas. La muestra
  tiene dos tablas: `personas` (por omisión) y `viviendas`.
- **2025.** La encuesta se levantó del 6 de octubre al 14 de noviembre
  de 2025, con cifras referidas al 15 de octubre. La muestra efectiva
  fue de 7.3 millones de viviendas, y se planeó visitar todas las
  viviendas de 753 municipios: los que tenían menos de 1,300 viviendas
  habitadas, los de rezago social muy alto con 10 mil viviendas o menos,
  y aquellos donde al menos 30 % de la población habla una lengua
  indígena y no habla español o se reconoce afrodescendiente. La muestra
  tiene tres tablas: `personas` (por omisión), `viviendas` y
  `migrantes`, con los migrantes internacionales de cada vivienda.

Las dos encuestas producen estimaciones para el país, las entidades, los
municipios y las localidades de 50,000 y más habitantes. Solo captan las
viviendas particulares habitadas y a sus residentes: la población en
viviendas colectivas, la del Servicio Exterior Mexicano y la que no
tiene vivienda no está en los microdatos.

El INEGI publica la muestra de 2015 solamente por entidad y la de 2025
también en un archivo nacional. Si no se indica `estado`,
[`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md)
descarga la muestra de Aguascalientes y avisa cuánto pesaría la de todo
el país. Con `estado = "nacional"`, descarga las 32 entidades de 2015
(814 MB) y las combina, o el archivo nacional de 2025 (727 MB). Cada
muestra nacional tiene más de 20 millones de registros de personas, así
que leerla completa puede requerir más memoria de la que tiene la
mayoría de las computadoras. Como en el Censo, se pueden pedir varias
tablas a la vez; en ese caso, la función devuelve una lista de R con una
base de datos por tabla y descarga una sola vez el archivo de cada
entidad. Para trabajar con todo el país, conviene descargar y procesar
una entidad a la vez, como en el último ejemplo del siguiente bloque de
código.

La base `resultados` contiene las estimaciones de 341 indicadores para
el país, cada entidad, cada municipio y cada localidad de 50,000 y más
habitantes, con su error estándar, su intervalo de confianza al 90 % y
su coeficiente de variación. Cada dominio ocupa cinco filas, una por
tipo de estimación, que se identifica en la columna `ESTIMADOR`. Como en
el ITER, el parámetro `nivel` elige las filas: por omisión, las
localidades; con `nivel = "municipio"`, los 2,478 municipios. Esta base
se publica en formato XLSX y requiere el paquete `readxl`.

``` r

# Personas de la muestra de 2015 en Aguascalientes (entidad por omisión)
personas15 = cpv_intercensal(2015)

# Viviendas de la muestra de 2025 en Oaxaca
viviendas25 = cpv_intercensal(2025, estado = "Oaxaca", tabla = "viviendas")

# Migrantes internacionales de la muestra de 2025 en Michoacán
migrantes25 = cpv_intercensal(2025, estado = "Michoacán", tabla = "migrantes")

# Personas y viviendas de la muestra de 2025 en Oaxaca, en una lista
tablas25 = cpv_intercensal(2025, estado = "Oaxaca", tabla = c("personas", "viviendas"))

# Resultados de todos los municipios del país en 2025
municipios25 = cpv_intercensal(2025, base = "resultados", nivel = "municipio")

# Población estimada de cada entidad en 2015, descargando una entidad a la vez
poblacion15 = sapply(1:32, function(entidad) sum(cpv_intercensal(2015, estado = entidad)$FACTOR))
```
