# Encuesta Telefónica de Ocupación y Empleo (ETOE)

Descarga los microdatos de un mes de la Encuesta Telefónica de Ocupación
y Empleo (ETOE), que el INEGI levantó en abril, mayo y junio de 2020, y
devuelve sus tablas por separado o integradas en una sola.

## Uso

``` r
etoe(
  year,
  mes,
  integrar = FALSE,
  estado = NULL,
  tabla = NULL,
  poblacion = "cpv2020"
)
```

## Argumentos

- year:

  Año del levantamiento de la encuesta en formato numérico. Es
  obligatorio. El único año disponible es 2020.

- mes:

  Mes del levantamiento en formato alfanumérico. Es obligatorio. Las
  opciones son: `"abril"`, `"mayo"` y `"junio"`; también se acepta el
  número del mes, de 4 a 6.

- integrar:

  `FALSE`: devuelve por separado, en una lista, las tablas del mes.
  `TRUE`: las integra en una sola tabla, con una fila por residente. Por
  omisión, `FALSE`.

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Ciudad de México"`), la abreviatura (`"jal"`, `"cdmx"`) o la clave
  del INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y
  varias entidades a la vez. La función descarga el archivo nacional,
  conserva las filas de las entidades indicadas y avisa que la encuesta
  tiene alcance nacional. Por omisión, todo el país.

- tabla:

  Tabla o tablas que se devuelven: `"viv"` (vivienda), `"hog"` (hogar),
  `"sdem"` (sociodemográfico), `"coe1"` y `"coe2"` (cuestionario de
  ocupación y empleo, primera y segunda parte). Por omisión, las cinco.

- poblacion:

  Versión de los ponderadores: `"cpv2020"` (estimación de población con
  base en el Censo de Población y Vivienda 2020) o `"conapo"`
  (proyecciones de población del CONAPO). Por omisión, `"cpv2020"` (ver
  la sección Ponderadores).

## Valor

Con `integrar = FALSE`, una lista con las cinco tablas en formato
data.frame, con los nombres `coe1`, `coe2`, `hog`, `sdem` y `viv`. Si en
`tabla` se indica una sola tabla, un data.frame; si se indican varias,
una lista con esas tablas, en el orden indicado. Con `integrar = TRUE`,
un data.frame. El resultado tiene los atributos `"fuente"` y `"llave"`.

## Detalles

La ETOE es un proyecto estadístico de encuestas en hogares especializado
en información sobre el mercado laboral. El INEGI la levantó en abril,
mayo y junio de 2020, cuando suspendió las entrevistas en las viviendas
de la Encuesta Nacional de Ocupación y Empleo (ENOE) por la emergencia
sanitaria de COVID-19. La ETOE provee información mensual sobre la
fuerza laboral, la ocupación, subocupación y desocupación de los
miembros del hogar encuestado, y cubre el segundo trimestre de 2020, que
la ENOE no tiene (ver
[`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md)).

La ETOE usa el mismo diseño conceptual y el mismo cuestionario básico de
ocupación y empleo que la ENOE. En abril y mayo, su muestra es una parte
de las viviendas de la ENOE del primer trimestre de 2020 que tenían
teléfono; en junio se agregaron entrevistas en las viviendas. El INEGI
presenta la ETOE con alcance nacional y advierte que sus cifras no son
estrictamente comparables con las de la ENOE.
`bases_importinegi("etoe")` lista los archivos disponibles sin descargar
nada.

Cada mes se publica en las cinco tablas de la ENOE, que se eligen con el
argumento `tabla`: `"viv"` (vivienda), `"hog"` (hogar), `"sdem"`
(sociodemográfico, una fila por residente), y `"coe1"` y `"coe2"`
(cuestionario básico de ocupación y empleo, una fila por residente de 12
años o más). La ayuda de
[`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md) las
describe.

La función toma la dirección del archivo del registro de archivos del
INEGI que se distribuye con el paquete, descarga el archivo nacional del
mes (de 2 a 3 MB) en una carpeta temporal y lee las tablas en formato
DBF. La muestra es pequeña para hacer estimaciones por entidad: en
algunas entidades tiene unas decenas de viviendas por mes. Requiere
conexión a internet.

## Cómo unir las tablas

Las tablas de un mes se unen como las de la ENOE hasta el primer
trimestre de 2020: con las columnas que identifican a la vivienda
(`CD_A`, `ENT`, `CON` y `V_SEL`), al hogar (las de la vivienda, `N_HOG`
y `H_MUD`) y al residente (las del hogar y `N_REN`). Son las mismas en
los tres meses y en las dos versiones de los ponderadores. El atributo
`"llave"` del resultado indica las columnas que identifican cada fila.

Con `integrar = TRUE`, la función hace esa unión con las reglas de
[`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md),
que su ayuda explica, y devuelve una sola tabla, con una fila por
residente. Los hogares sin residentes, que son hogares que no se
entrevistaron (entre 5 mil y 6.3 mil en cada mes), se agregan al final,
con `NA` en las columnas de los residentes.

## Ponderadores

El INEGI publica cada mes en dos versiones, que tienen las mismas filas
y difieren en los ponderadores. La versión se elige con el argumento
`poblacion`:

- `"cpv2020"`:

  Ponderadores calculados con la estimación de población del INEGI con
  base en el Censo de Población y Vivienda 2020. Se llaman `FAC_NP`,
  `FAC32_NP` y `FAC39_NP`. Es la versión más reciente y la que se
  descarga por omisión.

- `"conapo"`:

  Ponderadores calculados con las proyecciones de población del CONAPO.
  Se llaman `FAC`, `FAC32` y `FAC39`. Es la versión que el INEGI publicó
  en 2020: con ella se reproducen las cifras de los boletines de ese
  año.

El ponderador indica cuántas personas, hogares o viviendas representa
cada fila de la muestra, y las estimaciones deben usarlo. Cada tabla
tiene tres. `FAC_NP` (o `FAC`) sirve para las estimaciones nacionales.
`FAC32_NP` y `FAC39_NP` (o `FAC32` y `FAC39`) sirven para las
estimaciones del agregado de 32 y de 39 ciudades, y valen cero en las
filas que no son de esas ciudades. Las cifras nacionales que publica el
INEGI se reproducen con el ponderador de la tabla `"sdem"` y los
criterios que explica la ayuda de
[`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md).

Como en
[`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md), la
tabla integrada mantiene los ponderadores del residente, del hogar y de
la vivienda: los del residente conservan su nombre y los del hogar y los
de la vivienda llevan el sufijo de su tabla (por ejemplo, `FAC_NP_HOG` y
`FAC_NP_VIV`).

## Contenido de las tablas

Salvo por los ponderadores, las tablas de abril y mayo tienen las mismas
columnas que las de la ENOE del cuarto trimestre de 2019, con los mismos
nombres y tipos. Las de junio tienen además `NUPM` (número consecutivo
de la unidad primaria de muestreo) y, en la versión `"cpv2020"`, `TIPO`,
que distingue las entrevistas en la vivienda (`"1"`) de las telefónicas
(`"2"`). La columna `EST_D` es número en abril y mayo, y texto en junio.
La columna `T_LOC` (tamaño de localidad) está en blanco en los tres
meses.

Como en
[`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md),
los nombres de las columnas son los del INEGI, en mayúsculas, las
columnas conservan el tipo que les da el INEGI y los datos que deja en
blanco se devuelven como `NA`.

Ninguna columna indica el mes: `PER` vale `"220"` (segundo trimestre de
2020) en los tres meses. Para apilar varios meses hay que agregar antes
una columna con el mes (la viñeta
[`vignette("enoe-etoe")`](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md)
tiene un ejemplo); para apilar junio con abril o mayo hay que igualar
además sus columnas, porque las de junio no son las mismas. La muestra
es un panel: cuatro de cada cinco viviendas están en los tres meses, así
que al apilar los meses, las mismas viviendas, hogares y residentes
aparecen varias veces.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, los meses disponibles y cuánto
pesan.
[`enoe`](https://crenteriam.github.io/importinegi/reference/enoe.md)
para la Encuesta Nacional de Ocupación y Empleo, con la que comparte
tablas, llaves y reglas de integración.
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para la documentación de la encuesta en la Red Nacional de Metadatos.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("enoe-etoe")`](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md)
explica la función con ejemplos.

## Ejemplos

``` r

# Consulta los meses disponibles, sin descargar nada
meses = bases_importinegi("etoe")

if (FALSE) { # \dontrun{
# Descarga las cinco tablas de la ETOE de abril de 2020, en una lista
tablas = etoe(year = 2020, mes = "abril")

# Descarga dos tablas de mayo de 2020 y extrae una
tablas = etoe(year = 2020, mes = "mayo", tabla = c("sdem", "coe1"))
coe1 = tablas$coe1

# Descarga las tablas de junio de 2020, integradas en una sola
integrada = etoe(year = 2020, mes = "junio", integrar = TRUE)

# Descarga la tabla sociodemográfica de mayo de 2020,
# con los ponderadores de las proyecciones de población del CONAPO
mayo.conapo = etoe(year = 2020, mes = "mayo", tabla = "sdem", poblacion = "conapo")

# Consulta la dirección del archivo descargado
attr(mayo.conapo, "fuente")
} # }
```
