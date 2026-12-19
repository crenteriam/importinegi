# Microdatos de la ENIGH en R: Encuesta Nacional de Ingresos y Gastos de los Hogares

Esta viñeta explica, con ejemplos, cómo descargar en R con el paquete
`importinegi` los microdatos de la Encuesta Nacional de Ingresos y
Gastos de los Hogares (ENIGH) del INEGI, con las funciones
[`enigh_tradicional()`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md),
[`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
y
[`enigh_ns()`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md).
La configuración de la sesión y la sintaxis común a todas las funciones
se explican en la guía general del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md).

El INEGI publica la ENIGH en tres series. La serie tradicional abarca
los levantamientos de 1984 a 2014 y conserva la construcción original de
las variables de ingreso y de gasto. La Nueva construcción presenta los
levantamientos de 2008 a 2014 con otra construcción de esas variables;
son las mismas entrevistas que las de la serie tradicional de esos años.
La Nueva serie comienza en 2016, con un diseño distinto, y el INEGI no
la considera comparable con las ediciones anteriores. En esta versión,
la serie tradicional se descarga con la función
[`enigh_tradicional()`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md);
la Nueva construcción, con la función
[`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md),
y la Nueva serie, con la función
[`enigh_ns()`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md).

## Serie tradicional

La función
[`enigh_tradicional()`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md)
descarga las bases de datos de la serie tradicional de la ENIGH, que
tiene 15 ediciones: 1984, 1989, 1992, 1994, 1996, 1998, 2000, 2002,
2004, 2005, 2006, 2008, 2010, 2012 y 2014. La sintaxis de la función
tiene tres parámetros, de los cuales solo el primero es indispensable.
El primer parámetro es el año del levantamiento (`year`) en formato
numérico. El segundo parámetro es la entidad federativa (`estado`); la
selección por omisión descarga los datos de todo el país. La muestra de
esta serie da resultados nacionales, no de cada entidad. El tercer
parámetro es la tabla (`tabla`) en formato alfanumérico. La selección
por omisión es `concentrado`, que contiene una fila por hogar, con su
factor de expansión y los principales agregados de ingreso y de gasto.
Cuando no se indica la tabla, la función avisa con un mensaje que
descarga el concentrado y enumera las demás tablas de la edición.

Cada edición se publica en varias tablas, que cambian con el tiempo: las
ediciones de 1984 a 1992 tienen seis tablas; las de 1994 a 2006, siete;
la de 2008, trece; la de 2010, quince, y las de 2012 y 2014, doce. La
siguiente tabla muestra las ediciones en las que existe cada una. Esta
información se puede consultar también con
`bases_importinegi(proyecto = "enigh_tradicional")`.

| `tabla` | Contenido | Ediciones |
|:---|:---|:---|
| `concentrado` | Principales variables por hogar | Todas |
| `hogares` | Características de los hogares y, hasta 2010, de las viviendas que habitan | Todas |
| `viviendas` | Características de las viviendas | 2012 y 2014 |
| `poblacion` | Características sociodemográficas de los integrantes del hogar | Todas |
| `trabajos` | Condición de actividad y trabajos de los integrantes del hogar de 12 años o más | 2008 a 2014 |
| `ingresos` | Ingresos y percepciones de capital de cada integrante del hogar | Todas |
| `gastos` | Gastos realizados por el hogar | 1984 a 2010 |
| `gastohogar` y `gastopersona` | Gastos del hogar y gastos de cada uno de sus integrantes | 2012 y 2014 |
| `gastodiario` y `gastoeducacion` | Gasto diario en alimentos, bebidas, tabaco y transporte público, y gastos en educación | 2008 y 2010 |
| `gastorecibo` y `gastocosto` | Gasto del último recibo de los servicios de la vivienda y costo de los artículos comprados en abonos | 2010 |
| `gastotarjetas` | Gastos del hogar cubiertos con tarjeta de crédito | 2008 a 2014 |
| `erogaciones` | Erogaciones de capital del hogar | 1994 a 2014 |
| `nomonetario` | Ingresos no monetarios | 1984 a 2010 |
| `agro` y `noagro` | Negocios agropecuarios y no agropecuarios de los hogares | 2008 a 2014 |

Si se indica una sola tabla, la función devuelve una base de datos
(data.frame). También se pueden indicar varias tablas a la vez; en ese
caso, la función devuelve una lista de R con una base de datos por
tabla, cada una con el nombre de su tabla. En el siguiente bloque de
código se presentan tres ejemplos de descarga.

``` r

# Por omisión: concentrado de hogares de la ENIGH 2006
concentrado06 = enigh_tradicional(year = 2006)

# Tabla de ingresos de la ENIGH 1994
ingresos94 = enigh_tradicional(year = 1994, tabla = "ingresos")

# Tablas de hogares y de población de la ENIGH 2006, en una lista
tablas06 = enigh_tradicional(year = 2006, tabla = c("hogares", "poblacion"))
poblacion06 = tablas06$poblacion
```

El parámetro `estado` conserva los datos de una o varias entidades
federativas, que se pueden escribir con su nombre, su abreviatura o su
clave del INEGI. El INEGI publica cada tabla en un solo archivo
nacional, por lo que la función descarga el archivo completo aunque se
indique una entidad, y lo avisa con un mensaje. De 1984 a 2006, la
función toma la entidad de cada hogar de la variable `UBICA_GEO` del
concentrado, por lo que descarga también esa tabla; desde 2008, la
obtiene de los dos primeros dígitos de `FOLIOVIV`.

``` r

# Tabla de ingresos de Jalisco en la ENIGH 2006
ingresos06.jal = enigh_tradicional(year = 2006, estado = "Jalisco", tabla = "ingresos")
```

Las tablas de una misma edición se unen con el identificador del hogar.
De 1984 a 2006, el identificador es la variable `FOLIO`; desde 2008, son
dos variables: `FOLIOVIV` (la vivienda) y `FOLIOHOG` (el hogar dentro de
la vivienda). Las tablas con una fila por persona incluyen, además, el
número de renglón de la persona: `NUM_REN` hasta 2006 (`NUMREN` en 1992)
y `NUMREN` desde 2008.

La ENIGH es una encuesta por muestreo, por lo que las estimaciones deben
utilizar el factor de expansión, que indica cuántos hogares representa
cada hogar de la muestra. El factor no está en todas las tablas: se
encuentra en la tabla de hogares y en el concentrado, y su nombre cambia
con la edición. Hasta 2006 se llama `FACTOR` en la tabla de hogares y
`HOG` en el concentrado; en 2008 y 2010, `FACTOR` en las dos tablas, y
en 2012 y 2014, `FACTOR_HOG`. Para ponderar las tablas de personas, de
ingresos o de gastos, primero hay que unirles el factor con el
identificador del hogar, como se ilustra en el siguiente bloque de
código.

``` r

# Unir el factor de expansión de cada hogar a las personas de la ENIGH 2006
personas06 = merge(tablas06$poblacion, tablas06$hogares[, c("FOLIO", "FACTOR")], by = "FOLIO")
```

En la edición de 2000, las tablas `ingresos` y `erogaciones` incluyen
una columna `FACTOR` distinta del factor de la tabla de hogares; las
estimaciones deben utilizar el factor de hogares o el del concentrado.

La función devuelve las columnas con los nombres que utiliza el INEGI,
todos en mayúsculas. El INEGI publica los nombres en mayúsculas en unas
tablas y en minúsculas en otras, a veces dentro de la misma edición, por
lo que la función los homologa para que las tablas se puedan unir. Las
columnas conservan el tipo de dato que les da el INEGI: los folios, las
claves y la mayoría de los códigos se almacenan como texto, para
conservar los ceros a la izquierda, y las cantidades se almacenan como
números. Los datos que el INEGI deja en blanco o llena con asteriscos se
codifican como valores perdidos (`NA`).

Los nombres de las variables y sus códigos cambian de una edición a
otra, por lo que las tablas de dos ediciones no se pueden combinar sin
revisarlas. El INEGI describe las tablas y las variables de cada edición
en su descriptor de archivos. La dirección de ese documento queda
almacenada en el objeto, junto con la dirección de los archivos
descargados, como se muestra en el siguiente bloque de código.

``` r

# Consultar la dirección del descriptor de archivos de la edición
attr(concentrado06, "descriptor")

# Consultar la dirección de los archivos descargados
attr(concentrado06, "fuente")
```

## Nueva construcción

La función
[`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
descarga las bases de datos de la Encuesta Nacional de Ingresos y Gastos
de los Hogares (ENIGH) Nueva construcción (2008-2014). La ENIGH cuenta
con diversas bases de datos en tres unidades de análisis (vivienda,
hogar y personas). La ENIGH se compone de varias cadenas de bases de
datos subordinadas. Por ejemplo la base de datos “trabajos” tiene dos
bases de datos subordinadas (“agro” y “no agro”) y la base de datos
“hogares” tiene tres bases de datos subordinadas (“gasto hogar”,
“erogaciones” y “gasto tarjeta”). La función descarga cada una de las
bases de datos que componen la ENIGH. La función tiene tres parámetros,
de los cuales solo el primero es indispensable. El primero es el año del
levantamiento de la ENIGH (`year`), que puede ser 2008, 2010, 2012 o
2014. El segundo parámetro es la entidad federativa (`estado`); la
selección por omisión descarga los datos de todo el país. Como en la
serie tradicional, la muestra da resultados nacionales, no de cada
entidad. El tercer parámetro es `tabla`, que define la base de datos a
descargar. La selección por omisión es `concentrado`, que contiene una
fila por hogar, con su factor de expansión y los principales agregados
de ingreso y de gasto. Cuando no se indica la tabla, la función avisa
con un mensaje que descarga el concentrado y enumera las demás tablas de
la edición.

Cada edición tiene las mismas tablas que la edición del mismo año de la
serie tradicional, con los mismos nombres: trece en 2008, quince en 2010
y doce en 2012 y 2014 (ver la tabla de la sección anterior). Hasta 2010,
las características de la vivienda se encuentran en la tabla `hogares` y
los gastos, en la tabla `gastos`; desde 2012, la vivienda tiene su
propia tabla (`viviendas`) y los gastos se dividen en las tablas
`gastohogar` y `gastopersona`. Esta información se puede consultar
también con `bases_importinegi(proyecto = "enigh_nc")`.

Las variables de ingreso y de gasto de la Nueva construcción siguen las
recomendaciones de la ONU (la 17.ª Conferencia Internacional de
Estadísticos del Trabajo y el Grupo de Canberra). Es la construcción que
utiliza el Módulo de Condiciones Socioeconómicas de la ENIGH, fuente de
la medición de la pobreza del CONEVAL. Cinco tablas cambian respecto de
la serie tradicional: el concentrado, los ingresos, las erogaciones y
los negocios agropecuarios y no agropecuarios (`agro` y `noagro`). Las
demás tablas tienen la misma estructura y el mismo número de filas en
las dos series.

El siguiente bloque de código provee varios ejemplos del uso de esta
función para descargar datos de la ENIGH 2014, Nueva construcción.

``` r

# Por omisión: concentrado de hogares de la ENIGH 2014
concentrado14 = enigh_nc(year = 2014)

# Descargar datos de viviendas
viviendas14 = enigh_nc(year = 2014, tabla = "viviendas")

# Descargar datos de hogares
hogares14 = enigh_nc(year = 2014, tabla = "hogares")

# Descargar datos de agro
agro14 = enigh_nc(year = 2014, tabla = "agro")

# Descargar datos de hogares de Jalisco
hogares14.jal = enigh_nc(year = 2014, estado = "Jalisco", tabla = "hogares")
```

Si se indica una sola tabla, la función devuelve una base de datos
(data.frame); si se indican varias, devuelve una lista de R con una base
de datos por tabla. Las tablas se unen con las mismas variables que en
la serie tradicional de 2008 a 2014: `FOLIOVIV` y `FOLIOHOG` identifican
al hogar, y `NUMREN`, a la persona. La tabla de viviendas solo incluye
`FOLIOVIV`, y las tablas de trabajos y de negocios incluyen, además, el
número del trabajo: `NUMTRAB` en 2008 y 2010, e `ID_TRABAJO` en 2012 y
2014. Los dos primeros dígitos de `FOLIOVIV` son la clave de la entidad
federativa; con ellos, el parámetro `estado` elige las filas de las
entidades que se piden.

El factor de expansión se encuentra en la tabla de hogares y en el
concentrado; se llama `FACTOR` en 2008 y 2010, y `FACTOR_HOG` en 2012 y
2014. En 2012 y 2014, la tabla de viviendas tiene su propio factor,
`FACTOR_VIV`. Las variables del diseño muestral (`EST_DIS` y `UPM`), que
sirven para calcular la precisión de las estimaciones, se encuentran en
la tabla de hogares y en el concentrado en 2008 y 2010, y en la tabla de
viviendas y en el concentrado en 2012 y 2014. El siguiente bloque de
código descarga dos tablas y une el factor de expansión de cada hogar a
las personas.

``` r

# Tablas de hogares y de población de la ENIGH 2014, en una lista
tablas14 = enigh_nc(year = 2014, tabla = c("hogares", "poblacion"))

# Unir el factor de expansión de cada hogar a las personas
factores14 = tablas14$hogares[, c("FOLIOVIV", "FOLIOHOG", "FACTOR_HOG")]
personas14 = merge(tablas14$poblacion, factores14, by = c("FOLIOVIV", "FOLIOHOG"))
```

Las columnas se devuelven como en la serie tradicional: con los nombres
que utiliza el INEGI, todos en mayúsculas, y con el tipo de dato que el
INEGI les da en cada edición. En la edición de 2008, la mayoría de los
códigos se almacenan como números; desde 2010, como texto. Cuatro
nombres llegan recortados a diez caracteres, que es el límite del
formato DBF: `ANIO_PICKU` y `ANIO_CARRE` en la tabla de hogares, y
`COMBUSTIBL` y `MEDIDOR_LU` en la tabla de viviendas, en 2012 y 2014.
Los datos que el INEGI deja en blanco o llena con asteriscos se
codifican como valores perdidos (`NA`).

La tabla `noagro` de 2010 es una excepción. El archivo DBF que el INEGI
publica con el nombre de esa tabla contiene una copia de la tabla
`agro`, por lo que la función lee la tabla del archivo CSV del INEGI,
que sí contiene los negocios no agropecuarios, y asigna a cada columna
el tipo de dato que el INEGI declara para ella.

Como en la serie tradicional, los nombres de las variables cambian de
una edición a otra. Por ejemplo, en el concentrado el INEGI cambió el
nombre de unas 50 variables entre 2010 y 2012 (`INGCOR` pasó a ser
`ING_COR`). La dirección del descriptor de archivos de cada edición
queda almacenada en el atributo `descriptor` del objeto.

## Nueva serie

La función
[`enigh_ns()`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md)
descarga las bases de datos de la Nueva serie de la ENIGH, que tiene
cinco ediciones: 2016, 2018, 2020, 2022 y 2024. La Nueva serie tiene una
muestra mayor que la de las ediciones anteriores (de 70,000 a 91,000
hogares, según la edición) y su cobertura es nacional y por entidad
federativa. La sintaxis de la función tiene tres parámetros, de los
cuales solo el primero es indispensable. El primer parámetro es el año
del levantamiento (`year`) en formato numérico. El segundo parámetro es
la entidad federativa (`estado`); la selección por omisión descarga los
datos de todo el país. El tercer parámetro es la tabla (`tabla`) en
formato alfanumérico. La selección por omisión es `concentrado`, que
contiene una fila por hogar, con su factor de expansión y los
principales agregados de ingreso y de gasto. Cuando no se indica la
tabla, la función avisa con un mensaje que descarga el concentrado y
enumera las demás tablas de la edición.

Las tablas continúan la estructura de la Nueva construcción de 2012 y
2014: las ediciones de 2016 y 2018 tienen las mismas doce tablas, con
casi las mismas variables, y desde 2020 hay cinco tablas más. Los
nombres de las tablas son los mismos que en
[`enigh_tradicional()`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md)
y
[`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md).
Tres de ellos difieren de los que el INEGI da a sus archivos en esta
serie: la tabla `concentrado` corresponde al archivo `concentradohogar`;
`gastohogar`, a `gastoshogar`, y `gastopersona`, a `gastospersona`. La
función solo acepta los nombres del paquete. La siguiente tabla muestra
las ediciones en las que existe cada tabla. Esta información se puede
consultar también con `bases_importinegi(proyecto = "enigh_ns")`.

| `tabla` | Contenido | Ediciones |
|:---|:---|:---|
| `concentrado` | Principales variables por hogar | Todas |
| `viviendas` | Características de las viviendas | Todas |
| `hogares` | Características de los hogares | Todas |
| `poblacion` | Características sociodemográficas de los integrantes del hogar | Todas |
| `trabajos` | Condición de actividad y trabajos de los integrantes del hogar de 12 años o más | Todas |
| `ingresos` | Ingresos y percepciones financieras y de capital de cada integrante del hogar | Todas |
| `ingresos_jcf` | Ingresos del programa Jóvenes Construyendo el Futuro | 2020 a 2024 |
| `gastohogar` y `gastopersona` | Gastos del hogar y gastos de cada uno de sus integrantes | Todas |
| `gastotarjetas` | Gastos del hogar cubiertos con tarjeta de crédito | Todas |
| `erogaciones` | Erogaciones de capital del hogar | Todas |
| `agro` y `noagro` | Negocios agropecuarios y no agropecuarios de los hogares | Todas |
| `agroproductos`, `agroconsumo` y `agrogasto` | Productos de los negocios agrícolas del hogar; destino, cantidad y valor de esos productos, y gastos del negocio | 2020 a 2024 |
| `noagroimportes` | Importe de los productos de los negocios no agrícolas del hogar | 2020 a 2024 |

Si se indica una sola tabla, la función devuelve una base de datos
(data.frame); si se indican varias, devuelve una lista de R con una base
de datos por tabla, cada una con el nombre de su tabla. En el siguiente
bloque de código se presentan tres ejemplos de descarga.

``` r

# Por omisión: concentrado de hogares de la ENIGH 2024
concentrado24 = enigh_ns(year = 2024)

# Tabla de viviendas de la ENIGH 2018
viviendas18 = enigh_ns(year = 2018, tabla = "viviendas")

# Tablas de población y de ingresos de la ENIGH 2022, en una lista
tablas22 = enigh_ns(year = 2022, tabla = c("poblacion", "ingresos"))
ingresos22 = tablas22$ingresos
```

El parámetro `estado` conserva los datos de una o varias entidades
federativas, que se pueden escribir con su nombre, su abreviatura o su
clave del INEGI. El INEGI publica cada tabla en un solo archivo
nacional, por lo que la función descarga el archivo completo aunque se
indique una entidad. La entidad de cada fila se obtiene de los dos
primeros dígitos de `FOLIOVIV`, que son la clave de la entidad en todas
las tablas de la serie.

``` r

# Concentrado de hogares de Jalisco en la ENIGH 2024
concentrado24.jal = enigh_ns(year = 2024, estado = "Jalisco")

# Población de Jalisco y de Colima en la ENIGH 2022
poblacion22.occ = enigh_ns(year = 2022, tabla = "poblacion", estado = c("Jalisco", "Colima"))
```

Las tablas se unen con las mismas variables en las cinco ediciones:
`FOLIOVIV` y `FOLIOHOG` identifican al hogar, y `NUMREN`, a la persona.
La tabla de viviendas solo incluye `FOLIOVIV`, y las tablas de trabajos
y de negocios incluyen, además, el número del trabajo (`ID_TRABAJO`).

El factor de expansión se llama `FACTOR` en toda la serie. De 2016 a
2020 se encuentra en la tabla de viviendas y en el concentrado; desde
2022 se encuentra también en las tablas de hogares, población, trabajos,
ingresos, `gastohogar` y `gastopersona`. Las variables del diseño
muestral (`EST_DIS` y `UPM`), que sirven para calcular la precisión de
las estimaciones, se encuentran en las mismas tablas que el factor. Para
ponderar una tabla que no incluye el factor, primero hay que unirle el
del concentrado con el identificador del hogar, como se ilustra en el
siguiente bloque de código. En las ediciones de 2016 y 2018, el factor
es el que el INEGI actualizó en noviembre de 2021 con la estimación de
población de su Marco de Muestreo de Viviendas.

``` r

# Tablas de concentrado y de población de la ENIGH 2020, en una lista
tablas20 = enigh_ns(year = 2020, tabla = c("concentrado", "poblacion"))

# Unir el factor de expansión de cada hogar a las personas
factores20 = tablas20$concentrado[, c("FOLIOVIV", "FOLIOHOG", "FACTOR")]
personas20 = merge(tablas20$poblacion, factores20, by = c("FOLIOVIV", "FOLIOHOG"))

# Hogares que representa la muestra de cada entidad en la ENIGH 2024
hogares24.ent = tapply(concentrado24$FACTOR, substr(concentrado24$FOLIOVIV, 1, 2), sum)
```

Las columnas se devuelven como en las otras dos series: con los nombres
que utiliza el INEGI, todos en mayúsculas, y con el tipo de dato que el
INEGI les da. El INEGI publica los nombres de esta serie en minúsculas;
para regresarlos a minúsculas se puede utilizar
`names(tabla) = tolower(names(tabla))`. Cuatro nombres llegan recortados
a diez caracteres, que es el límite del formato DBF, en las ediciones de
2016 a 2022: `ANIO_PICKU` y `ANIO_CARRE` en la tabla de hogares, y
`COMBUSTIBL` y `MEDIDOR_LU` en la tabla de viviendas. En 2024, el INEGI
acortó esos nombres (`ANIO_PICK`, `ANIO_CARRE`, `COMBUS` y `MEDID_LUZ`).
Los datos que el INEGI deja en blanco se codifican como valores perdidos
(`NA`). En algunas variables, el INEGI utiliza un código de “no
especificado”: `&` en las columnas de texto y `-1` en las numéricas. La
función conserva esos códigos.

La tabla `gastohogar` es mucho más grande que las demás: tiene de 4.2 a
5.3 millones de filas, su descarga pesa de 39 a 58 MB y, ya leída, la de
2024 ocupa cerca de 1.2 GB de memoria. La función avisa antes de
descargarla.

Los nombres de las variables cambian poco de una edición a otra, pero
las tablas de dos ediciones no se pueden combinar sin revisarlas. Por
ejemplo, en 2024 el INEGI cambió el catálogo de claves de gasto y la
variable `CLAVE` pasó de 4 a 6 caracteres. La dirección del descriptor
de archivos de cada edición queda almacenada en el atributo `descriptor`
del objeto.
