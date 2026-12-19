# Microdatos de la ENOE y la ETOE en R: Encuesta Nacional de Ocupación y Empleo

Esta viñeta explica, con ejemplos, cómo descargar en R con el paquete
`importinegi` los microdatos de la Encuesta Nacional de Ocupación y
Empleo (ENOE) y de la Encuesta Telefónica de Ocupación y Empleo (ETOE)
del INEGI, con las funciones
[`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md) y
[`etoe()`](https://crenteriam.github.io/importinegi/reference/etoe.md).
La configuración de la sesión y la sintaxis común a todas las funciones
se explican en la guía general del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md).

## Encuesta Nacional de Ocupación y Empleo

La función
[`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md)
descarga las tablas trimestrales de la Encuesta Nacional de Ocupación y
Empleo (ENOE) desde 2005. La sintaxis de la función tiene cinco
parámetros, de los cuales los dos primeros son indispensables. Primero,
se debe especificar el año de levantamiento de los datos en formato
numérico. Posteriormente se debe especificar el trimestre del año en
formato alfanumérico, los cuales pueden ser `trim1`, `trim2`, `trim3`, o
`trim4`; también se acepta el número del trimestre, de 1 a 4. La función
descarga por separado las cinco tablas que componen la ENOE. Sin
embargo, el tercer parámetro, `integrar`, que se describe más adelante
en esta sección, integra las cinco tablas en una sola matriz de datos.
Los parámetros `tabla` y `estado`, que se describen al final, devuelven
solamente algunas de las tablas o los datos de una o varias entidades
federativas.

La función descarga los trimestres del primero de 2005 al tercero de
2026, que se pueden consultar con `bases_importinegi("enoe")`. El
segundo trimestre de 2020 no está disponible, porque en ese trimestre el
INEGI no levantó la ENOE. En su lugar levantó la Encuesta Telefónica de
Ocupación y Empleo (ETOE), que se descarga con la función
[`etoe()`](https://crenteriam.github.io/importinegi/reference/etoe.md) y
se explica en la siguiente sección.

Cuando el parámetro `integrar` está (por omisión) en `FALSE`, la función
descarga una lista de R con cinco tablas separadas: las dos partes del
cuestionario de ocupación y empleo (`coe1` y `coe2`), hogares (`hog`),
sociodemográfico (`sdem`) y vivienda (`viv`). La función `summary`
provee un resumen de las cinco tablas (nombre, tamaño y tipo de objeto)
y permite identificar la posición de cada tabla en la lista. En el
siguiente bloque de código, se descargan las cinco tablas de la ENOE
2005, Trimestre I.

``` r

# Crear un objeto con las cinco tablas de la ENOE, separadas.
lista.enoe05 = enoe(year = 2005, trimestre = "trim1")
```

Esta lista, sin embargo, no es útil para el análisis estadístico; cada
tabla debe extraerse de la lista y almacenarse en un objeto de R
distinto. Esto se logra, primero, identificando la posición de la tabla
en la lista con la función
[`summary()`](https://rdrr.io/r/base/summary.html), como se muestra en
el siguiente bloque de código.

``` r

#  Resumen de las cinco tablas
summary(lista.enoe05)
```

Posteriormente, se debe extraer la tabla, utilizando su posición dentro
de la lista o su nombre. En el siguiente bloque de código, se ilustra la
descarga de la tabla hogares, que se encuentra en la tercera posición de
la lista y se llama `hog`.

``` r

# Identificar y extraer tabla del cuestionario hogares
dt.hog105 = lista.enoe05[[3]]

# Extraer la misma tabla con su nombre
dt.hog105 = lista.enoe05$hog
```

Como se explicó, el parámetro por omisión `integrar = FALSE`, descarga
las tablas por separado. Sin embargo, estas tablas pueden integrarse
directamente en una sola matriz de datos utilizando la opción
`integrar = TRUE`. Esta opción conecta todas las tablas mediante el
identificador único que tienen en común. El siguiente bloque de código
ilustra la descarga e integración de las tablas de la ENOE Trimestre I.

``` r

# Descargar e integrar las tablas de la ENOE 2005, Trimestre I
dt.enoe105 = enoe(year = 2005, trimestre = "trim1", integrar = TRUE)
```

La tabla integrada tiene una fila por residente del hogar. Los
residentes sin cuestionario de ocupación y empleo (principalmente, los
menores de 12 años) tienen `NA` en las columnas de ese cuestionario. Los
hogares sin residentes, que son hogares que no se entrevistaron, se
conservan al final de la tabla, con `NA` en las columnas de los
residentes, y se identifican porque su número de renglón (`N_REN`) es
`NA`. Los hogares con entrevista suspendida (`R_DEF` igual a `15`) sí
tienen residentes y aparecen en las filas de sus residentes. Las
preguntas de vivienda y de hogares llevan el sufijo de su tabla (por
ejemplo, `P1_VIV` y `P4_1_HOG`), porque se llaman igual que otras
preguntas del cuestionario de ocupación y empleo.

La tabla integrada mantiene los ponderadores del residente, del hogar y
de la vivienda, que no siempre coinciden. El ponderador del residente
conserva su nombre (`FAC` hasta el primer trimestre de 2020; `FAC_TRI` y
`FAC_MEN` desde el tercer trimestre de 2020). El ponderador del hogar y
el de la vivienda llevan el sufijo de su tabla (por ejemplo,
`FAC_TRI_HOG` y `FAC_TRI_VIV`). Las estimaciones sobre personas utilizan
el ponderador del residente; las estimaciones sobre hogares o viviendas,
el de su tabla. Como la tabla integrada tiene una fila por residente,
para estimar hogares o viviendas se debe conservar antes una sola fila
por hogar o por vivienda, o bien descargar esas tablas con el parámetro
`tabla`. Los hogares sin residentes tienen `NA` en el ponderador del
residente.

Las tablas de la ENOE son grandes: ya leídas, las cinco de un trimestre
ocupan de 0.7 a 1.2 GB de memoria, y la tabla integrada, de 0.8 a 1.4
GB; al integrarlas, R utiliza cerca de 2.5 GB.

El parámetro `tabla` devuelve solamente las tablas que se indiquen:
`viv`, `hog`, `sdem`, `coe1` o `coe2`. Cuando se indica una sola, la
función devuelve directamente la tabla, en lugar de una lista. El
parámetro `estado` conserva los datos de una o varias entidades
federativas, que se pueden escribir con su nombre, su abreviatura o su
clave del INEGI. El INEGI publica la ENOE en archivos nacionales, por lo
que la función descarga el archivo completo del trimestre aunque se
indique una entidad. Ambos parámetros se pueden combinar con `integrar`.

``` r

# Descargar solamente la tabla sociodemográfica de la ENOE 2024, Trimestre I
dt.sdem124 = enoe(year = 2024, trimestre = "trim1", tabla = "sdem")

# Descargar e integrar las tablas de Jalisco de la ENOE 2024, Trimestre I
dt.enoe124.jal = enoe(year = 2024, trimestre = "trim1", integrar = TRUE, estado = "Jalisco")
```

Las cifras que publica el INEGI se reproducen con el ponderador de la
tabla sociodemográfica y con los residentes que tienen entrevista
completa (`R_DEF` igual a `00`), sin los ausentes definitivos (se
conservan `C_RES` igual a `1` o `3`), de 15 a 98 años de edad (`EDA`).
El siguiente bloque de código estima la población económicamente activa
(`CLASE1` igual a `1`) del primer trimestre de 2024 con la tabla
sociodemográfica que se descargó en el bloque anterior. El resultado,
60,663,120 personas, es la cifra que publicó el INEGI.

``` r

# Residentes con entrevista completa, sin ausentes definitivos, de 15 a 98 años
edad = as.numeric(dt.sdem124$EDA)
validos = dt.sdem124$R_DEF %in% "00" & dt.sdem124$C_RES %in% c("1", "3") & edad %in% 15:98

# Estimar la población económicamente activa
sum(dt.sdem124$FAC_TRI[validos & dt.sdem124$CLASE1 %in% 1])
```

## Encuesta Telefónica de Ocupación y Empleo

La función
[`etoe()`](https://crenteriam.github.io/importinegi/reference/etoe.md)
descarga las tablas mensuales de la Encuesta Telefónica de Ocupación y
Empleo (ETOE). El INEGI levantó esta encuesta en abril, mayo y junio de
2020, cuando suspendió las entrevistas en las viviendas de la ENOE por
la emergencia sanitaria de COVID-19; por esa razón, la ENOE no tiene el
segundo trimestre de 2020. La ETOE utiliza el mismo diseño conceptual y
el mismo cuestionario básico de ocupación y empleo que la ENOE, pero el
INEGI advierte que sus cifras no son estrictamente comparables con las
de la ENOE.

La función se utiliza de la misma manera que
[`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md).
La sintaxis de la función tiene seis parámetros, de los cuales los dos
primeros son indispensables. Primero, se debe especificar el año de
levantamiento de los datos en formato numérico; el único año disponible
es 2020. Posteriormente se debe especificar el mes en formato
alfanumérico, el cual puede ser `abril`, `mayo` o `junio`; también se
acepta el número del mes, de 4 a 6. Los meses disponibles se pueden
consultar con `bases_importinegi("etoe")`.

Los parámetros `integrar`, `tabla` y `estado` funcionan como en
[`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md).
Cuando el parámetro `integrar` está (por omisión) en `FALSE`, la función
descarga una lista de R con las cinco tablas que componen la encuesta:
las dos partes del cuestionario de ocupación y empleo (`coe1` y `coe2`),
hogares (`hog`), sociodemográfico (`sdem`) y vivienda (`viv`). Con
`integrar = TRUE`, la función integra las cinco tablas en una sola, con
una fila por residente del hogar, y conserva al final los hogares sin
residentes, que son hogares que no se entrevistaron.

``` r

# Crear un objeto con las cinco tablas de la ETOE de abril de 2020, separadas.
lista.etoe.abril = etoe(year = 2020, mes = "abril")

# Descargar e integrar las tablas de la ETOE de junio de 2020.
dt.etoe.junio = etoe(year = 2020, mes = "junio", integrar = TRUE)
```

El sexto parámetro, `poblacion`, selecciona la versión de los
ponderadores. El INEGI publica cada mes de la ETOE en dos versiones, que
tienen las mismas filas y difieren en los ponderadores. La versión
`cpv2020`, que es la selección por omisión, contiene los ponderadores
calculados con la estimación de población del INEGI con base en el Censo
de Población y Vivienda 2020; es la versión más reciente. La versión
`conapo` contiene los ponderadores calculados con las proyecciones de
población del CONAPO; es la versión que el INEGI publicó en 2020, por lo
que reproduce las cifras de los boletines de ese año.

``` r

# Descargar la tabla sociodemográfica de mayo de 2020,
# con los ponderadores de las proyecciones de población del CONAPO
dt.sdem.mayo = etoe(year = 2020, mes = "mayo", tabla = "sdem", poblacion = "conapo")
```

Cada tabla tiene tres ponderadores. En la versión `cpv2020` se llaman
`FAC_NP`, `FAC32_NP` y `FAC39_NP`; en la versión `conapo`, `FAC`,
`FAC32` y `FAC39`. El primero se utiliza en las estimaciones nacionales;
los otros dos, en las estimaciones del agregado de 32 y de 39 ciudades.
Como en la ENOE, la tabla integrada mantiene los ponderadores del
residente, del hogar y de la vivienda: los del residente conservan su
nombre y los del hogar y los de la vivienda llevan el sufijo de su tabla
(por ejemplo, `FAC_NP_HOG` y `FAC_NP_VIV`). En la ETOE, los ponderadores
de cada residente son iguales a los de su hogar.

Las tablas de la ETOE no tienen una columna que indique el mes: la
columna `PER` vale `220` (segundo trimestre de 2020) en los tres meses.
Por lo tanto, para unir las tablas de varios meses se debe agregar antes
una columna con el mes, como se muestra en el siguiente bloque de
código. Además, la muestra de la ETOE es un panel: cuatro de cada cinco
viviendas están en la muestra de los tres meses, por lo que, al unir los
meses, las mismas viviendas, hogares y residentes aparecen varias veces.
Las tablas de junio tienen columnas que las de abril y mayo no tienen
(`NUPM` y, en la versión `cpv2020`, `TIPO`), por lo que para unirlas con
las de los otros meses se deben igualar antes sus columnas.

``` r

# Unir la tabla sociodemográfica de abril y mayo de 2020,
# con una columna que indica el mes
dt.sdem.abril = etoe(year = 2020, mes = "abril", tabla = "sdem")
dt.sdem.mayo  = etoe(year = 2020, mes = "mayo", tabla = "sdem")
dt.sdem.abril$MES = "abril"
dt.sdem.mayo$MES  = "mayo"
dt.sdem = rbind(dt.sdem.abril, dt.sdem.mayo)
```

El INEGI presenta la ETOE con alcance nacional. El parámetro `estado`
conserva los datos de una o varias entidades federativas, como en
[`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md),
pero la muestra es pequeña para hacer estimaciones por entidad (en
algunas entidades tiene unas decenas de viviendas por mes), por lo que
la función lo advierte con un mensaje.
