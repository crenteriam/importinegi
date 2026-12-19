# Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH), Nueva serie

Descarga los microdatos de la Encuesta Nacional de Ingresos y Gastos de
los Hogares (ENIGH) en su Nueva serie, de 2016 a 2024, de todo el país o
de las entidades federativas que se indiquen, y los devuelve como
data.frame.

## Uso

``` r
enigh_ns(year, estado = NULL, tabla = "concentrado")
```

## Argumentos

- year:

  Año del levantamiento de la encuesta en formato numérico. Es
  obligatorio. Los años disponibles son 2016, 2018, 2020, 2022 y 2024.

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Ciudad de México"`), la abreviatura (`"jal"`, `"cdmx"`) o la clave
  del INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y
  varias entidades a la vez. La función descarga el archivo nacional y
  conserva las filas de las entidades indicadas. Por omisión, todo el
  país.

- tabla:

  Tabla o tablas que se devuelven, en formato alfanumérico. Por omisión,
  `"concentrado"`; en ese caso la función avisa qué tabla descarga y
  cuáles son las demás tablas de la edición. Las opciones son:
  `"concentrado"`, `"viviendas"`, `"hogares"`, `"poblacion"`,
  `"trabajos"`, `"ingresos"`, `"ingresos_jcf"`, `"gastohogar"`,
  `"gastopersona"`, `"gastotarjetas"`, `"erogaciones"`, `"agro"`,
  `"agroproductos"`, `"agroconsumo"`, `"agrogasto"`, `"noagro"` y
  `"noagroimportes"`. Cinco de ellas existen solo desde 2020 (ver
  Detalles).

## Valor

Si se indica una sola tabla, un data.frame. Si se indican varias, una
lista con un data.frame por tabla, cada uno con el nombre de su tabla.
El atributo `"fuente"` contiene la dirección de los archivos descargados
y el atributo `"descriptor"`, la dirección del descriptor de archivos de
la edición.

## Detalles

La ENIGH provee información estadística sobre los ingresos y los gastos
de los hogares en cuanto a su monto, procedencia y distribución, y sobre
las características sociodemográficas y ocupacionales de sus
integrantes. El INEGI la publica en tres series. La Nueva serie comienza
en 2016. Su diseño es distinto del de las ediciones anteriores: la
muestra es mayor (de 70,000 a 91,000 hogares, según la edición) y su
cobertura es nacional y por entidad federativa. El INEGI no la considera
comparable con las ediciones de 2014 y anteriores.

Las tablas continúan la estructura de la Nueva construcción de 2012 y
2014: las ediciones de 2016 y 2018 tienen las mismas doce tablas, con
casi las mismas columnas, y desde 2020 hay cinco tablas más. El
argumento `tabla` elige cuáles se descargan; las que no indican edición
están en las cinco:

- `"concentrado"`:

  Principales variables por hogar: una fila por hogar, con su factor de
  expansión y los agregados de ingreso y de gasto.

- `"viviendas"`:

  Características de las viviendas.

- `"hogares"`:

  Características de los hogares.

- `"poblacion"`:

  Características sociodemográficas de los integrantes del hogar.

- `"trabajos"`:

  Condición de actividad y trabajos de los integrantes del hogar de 12
  años o más.

- `"ingresos"`:

  Ingresos y percepciones financieras y de capital de cada integrante
  del hogar.

- `"ingresos_jcf"`:

  Ingresos del programa Jóvenes Construyendo el Futuro. Desde 2020.

- `"gastohogar"` y `"gastopersona"`:

  Gastos del hogar y gastos de cada uno de sus integrantes.

- `"gastotarjetas"`:

  Gastos del hogar que se cubrieron con tarjeta de crédito bancaria o
  comercial.

- `"erogaciones"`:

  Erogaciones de capital del hogar.

- `"agro"` y `"noagro"`:

  Negocios agropecuarios y negocios no agropecuarios de los hogares.

- `"agroproductos"`, `"agroconsumo"` y `"agrogasto"`:

  Productos de los negocios agrícolas del hogar; destino, cantidad y
  valor de los productos del negocio, y gastos del negocio. Desde 2020.

- `"noagroimportes"`:

  Importe de los productos de los negocios no agrícolas del hogar. Desde
  2020.

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
lista las tablas de cada edición sin descargar nada:
`bases_importinegi("enigh_ns")`.

La función toma la dirección de cada archivo del registro de archivos
del INEGI que se distribuye con el paquete, descarga los archivos en una
carpeta temporal y lee las tablas en formato DBF. Cada tabla viene en su
propio archivo y todos los archivos son nacionales. La descarga del
concentrado pesa de 11 a 16 MB y la de una edición completa, de 71 a 101
MB. La tabla `"gastohogar"` es mucho más grande que las demás (de 4.2 a
5.3 millones de filas; la de 2024 ocupa cerca de 1.2 GB de memoria): la
función avisa antes de descargarla. Requiere conexión a internet.

## Entidades federativas

El INEGI publica cada tabla en un solo archivo nacional, así que la
función lo descarga completo aunque se indique una entidad. La entidad
de cada fila se toma de los dos primeros dígitos de `FOLIOVIV`, que son
la clave de la entidad en todas las tablas de la serie.

## Cómo unir las tablas

Las tablas de una edición se unen con el identificador del hogar, que
son dos variables: `FOLIOVIV` (la vivienda) y `FOLIOHOG` (el hogar
dentro de la vivienda). La tabla de viviendas solo tiene `FOLIOVIV`. Las
tablas de personas traen además el número de renglón de la persona,
`NUMREN`; las de trabajos y negocios, el número del trabajo,
`ID_TRABAJO`, y las tablas `"agroproductos"` y `"agroconsumo"`, el
número del producto, `NUMPROD`. Estas variables se llaman igual en las
cinco ediciones.

Las tablas de dos ediciones no se pueden apilar sin revisarlas: por
ejemplo, `UBICA_GEO` tiene 9 caracteres en 2016 y 5 desde 2018, y en
2024 `CLAVE` pasó de 4 a 6 caracteres. El INEGI describe las variables
de cada edición en su descriptor de archivos, cuya dirección queda en el
atributo `"descriptor"` del resultado.

## Ponderadores

El factor de expansión indica cuántos hogares representa cada hogar de
la muestra, y las estimaciones deben usarlo. Se llama `FACTOR` en toda
la serie. De 2016 a 2020 está en la tabla de viviendas y en el
concentrado; desde 2022 está también en las tablas de hogares,
población, trabajos, ingresos, gastohogar y gastopersona. Para ponderar
una tabla que no lo trae hay que unirle el factor del concentrado con el
identificador del hogar. Las variables del diseño muestral (`EST_DIS` y
`UPM`), que sirven para calcular la precisión de las estimaciones, están
en las mismas tablas que el factor. En las ediciones de 2016 y 2018, el
factor es el que el INEGI actualizó en noviembre de 2021 con la
estimación de población de su Marco de Muestreo de Viviendas.

## Contenido de las tablas

Los nombres de las columnas son los del INEGI, en mayúsculas, como en
las otras dos series. El INEGI los publica en minúsculas en esta serie;
`names(tabla) = tolower(names(tabla))` los devuelve a minúsculas. De
2016 a 2022, cuatro nombres llegan recortados a 10 caracteres, el límite
del formato DBF: `ANIO_PICKU` y `ANIO_CARRE` en hogares, y `COMBUSTIBL`
y `MEDIDOR_LU` en viviendas.

Las columnas conservan el tipo que les da el INEGI: las que declara como
texto se devuelven como texto, con sus ceros a la izquierda (los folios,
las claves y la mayoría de los códigos), y las que declara como número,
como número.

Los datos que el INEGI deja en blanco se devuelven como `NA`. Los
códigos no se sustituyen por sus descripciones. En algunas variables el
INEGI usa un código de "no especificado": `&` en las columnas de texto y
`-1` en las numéricas. La función los deja como están.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, las tablas de cada edición y cuánto
pesan.
[`enigh_nc`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
para la Nueva construcción de la ENIGH, de 2008 a 2014, y
[`enigh_tradicional`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md)
para la serie tradicional, de 1984 a 2014.
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para la documentación de la encuesta en la Red Nacional de Metadatos.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("enigh")`](https://crenteriam.github.io/importinegi/articles/enigh.md)
explica la función con ejemplos.

## Ejemplos

``` r

# Consulta las tablas de cada edición, sin descargar nada
ediciones = bases_importinegi("enigh_ns")

if (FALSE) { # \dontrun{
# Descarga el concentrado de la ENIGH 2024, la tabla por omisión; un mensaje lo avisa
concentrado = enigh_ns(year = 2024)

# Descarga el concentrado de los hogares de Jalisco
jalisco = enigh_ns(year = 2024, estado = "Jalisco", tabla = "concentrado")

# Descarga dos tablas de la ENIGH 2022 y extrae una
tablas = enigh_ns(year = 2022, tabla = c("poblacion", "ingresos"))
ingresos = tablas$ingresos

# Une el factor de expansión de cada hogar a las personas de la ENIGH 2020,
# cuya tabla de población no lo trae
tablas = enigh_ns(year = 2020, tabla = c("concentrado", "poblacion"))
factores = tablas$concentrado[, c("FOLIOVIV", "FOLIOHOG", "FACTOR")]
personas = merge(tablas$poblacion, factores, by = c("FOLIOVIV", "FOLIOHOG"))

# Consulta la dirección del descriptor de archivos de la edición
attr(concentrado, "descriptor")
} # }
```
