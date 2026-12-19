# Encuesta Nacional de Ocupación y Empleo (ENOE)

Descarga los microdatos de un trimestre de la Encuesta Nacional de
Ocupación y Empleo (ENOE), de 2005 a 2026, y devuelve sus tablas por
separado o integradas en una sola.

## Uso

``` r
enoe(year, trimestre, integrar = FALSE, estado = NULL, tabla = NULL)
```

## Argumentos

- year:

  Año del levantamiento de la encuesta en formato numérico. Es
  obligatorio. Los años disponibles son de 2005 a 2026.

- trimestre:

  Trimestre del levantamiento en formato alfanumérico. Es obligatorio.
  Las opciones son: `"trim1"`, `"trim2"`, `"trim3"` y `"trim4"`; también
  se acepta el número del trimestre, de 1 a 4.

- integrar:

  `FALSE`: devuelve por separado, en una lista, las tablas del
  trimestre. `TRUE`: las integra en una sola tabla, con una fila por
  residente. Por omisión, `FALSE`.

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Ciudad de México"`), la abreviatura (`"jal"`, `"cdmx"`) o la clave
  del INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y
  varias entidades a la vez. La función descarga el archivo nacional y
  conserva las filas de las entidades indicadas. Por omisión, todo el
  país.

- tabla:

  Tabla o tablas que se devuelven: `"viv"` (vivienda), `"hog"` (hogar),
  `"sdem"` (sociodemográfico), `"coe1"` y `"coe2"` (cuestionario de
  ocupación y empleo, primera y segunda parte). Por omisión, las cinco.

## Valor

Con `integrar = FALSE`, una lista con las cinco tablas en formato
data.frame, con los nombres `coe1`, `coe2`, `hog`, `sdem` y `viv`. Si en
`tabla` se indica una sola tabla, un data.frame; si se indican varias,
una lista con esas tablas, en el orden indicado. Con `integrar = TRUE`,
un data.frame. El resultado tiene los atributos `"fuente"`, `"llave"` y,
cuando el INEGI publicó una nota sobre los archivos del trimestre,
`"nota"`.

## Detalles

La ENOE es un proyecto estadístico de encuestas en hogares especializado
en información sobre el mercado laboral. La ENOE provee información
trimestral sobre la fuerza laboral, la ocupación, subocupación y
desocupación de los miembros del hogar encuestado. Sus resultados tienen
alcance nacional, por entidad federativa, por tamaño de localidad y para
un grupo de ciudades (39 en 2025).

La función descarga la serie vigente de la encuesta (población de 15
años y más), del primer trimestre de 2005 al tercer trimestre de 2026.
El segundo trimestre de 2020 no existe: el INEGI levantó en su lugar la
Encuesta Telefónica de Ocupación y Empleo (ver
[`etoe`](https://crenteriam.github.io/importinegi/reference/etoe.md)).
`bases_importinegi("enoe")` lista los trimestres disponibles sin
descargar nada.

Cada trimestre se publica en cinco tablas, que se eligen con el
argumento `tabla`:

- `"viv"`:

  Vivienda: una fila por vivienda seleccionada.

- `"hog"`:

  Hogar: una fila por hogar, incluidos los hogares que no se
  entrevistaron.

- `"sdem"`:

  Sociodemográfico: una fila por residente del hogar, de cualquier edad.

- `"coe1"` y `"coe2"`:

  Cuestionario de ocupación y empleo, primera y segunda parte: una fila
  por residente de 12 años o más. El cuestionario tiene una versión
  básica y una ampliada, con más preguntas; `bases_importinegi("enoe")`
  indica cuál se aplicó en cada trimestre.

La función toma la dirección del archivo del registro de archivos del
INEGI que se distribuye con el paquete, descarga el archivo nacional del
trimestre (de 18 a 40 MB) en una carpeta temporal y lee las tablas en
formato DBF. Ya leídas, las cinco tablas ocupan de 0.7 a 1.2 GB de
memoria y la tabla integrada, de 0.8 a 1.4 GB; al integrarlas, R usa
unos 2.5 GB. Requiere conexión a internet.

## Cómo unir las tablas

Las tablas de un trimestre se unen con las columnas que identifican a la
vivienda (`CD_A`, `ENT`, `CON` y `V_SEL`), al hogar (las de la vivienda,
`N_HOG` y `H_MUD`) y al residente (las del hogar y `N_REN`). Desde el
tercer trimestre de 2020, la vivienda se identifica además con `TIPO` y
`MES_CAL` (y con `CA` hasta el segundo trimestre de 2021); desde el
tercer trimestre de 2025, la columna `ENT` se llama `CVE_ENT`. El
atributo `"llave"` del resultado indica las columnas que identifican
cada fila en el trimestre descargado.

Con `integrar = TRUE`, la función hace esa unión y devuelve una sola
tabla:

- Tiene una fila por residente. Los residentes sin cuestionario de
  ocupación y empleo (los menores de 12 años, principalmente) quedan con
  `NA` en las columnas del cuestionario.

- No se pierde ninguna fila. Los hogares sin residentes, que son hogares
  que no se entrevistaron, se agregan al final, con `NA` en las columnas
  de los residentes. Se reconocen porque su `N_REN` es `NA`; su `R_DEF`
  indica el resultado de la entrevista.

- Las columnas que se repiten en varias tablas quedan una sola vez, con
  el valor de la tabla de más detalle.

- Las preguntas de vivienda y de hogar llevan el sufijo de su tabla
  (`P1_VIV`, `P2_VIV`, `P3_VIV`, `P4_1_HOG` y `P4_2_HOG`), porque se
  llaman igual que otras preguntas del cuestionario de ocupación y
  empleo.

- Con el argumento `tabla`, se integran solamente las tablas indicadas.
  Por ejemplo, `tabla = c("hog", "viv")` devuelve una fila por hogar.
  Con una sola tabla, `integrar` no tiene efecto.

## Ponderadores

El ponderador indica cuántas personas, hogares o viviendas representa
cada fila de la muestra, y las estimaciones deben usarlo. Hasta el
primer trimestre de 2020 se llama `FAC`. Desde el tercer trimestre de
2020 hay dos: `FAC_TRI`, para las estimaciones trimestrales, y
`FAC_MEN`, para las mensuales. Las cifras que publica el INEGI se
reproducen con el ponderador de la tabla `"sdem"` y los residentes con
entrevista completa (`R_DEF` igual a `"00"`), sin los ausentes
definitivos (se conservan `C_RES` igual a `"1"` o `"3"`) y de 15 a 98
años de edad (`EDA`).

Las tablas de vivienda, de hogar y sociodemográfica tienen cada una su
ponderador, y los tres no siempre coinciden: en cada trimestre, el
ponderador de entre 1.7 y 4 de cada 100 residentes es distinto del de su
hogar. Por eso, la tabla integrada mantiene los tres: el del hogar y el
de la vivienda llevan el sufijo de su tabla (por ejemplo, `FAC_HOG` y
`FAC_TRI_VIV`). Como la tabla integrada tiene una fila por residente,
para estimar hogares o viviendas hay que conservar antes una sola fila
por hogar o por vivienda, o descargar esas tablas con el argumento
`tabla`.

## Contenido de las tablas

Los nombres de las columnas son los del INEGI, en mayúsculas. Las
columnas conservan el tipo que les da el INEGI: son texto, con sus ceros
a la izquierda, las columnas de identificación y las respuestas de los
cuestionarios, incluida la edad (`EDA`); son número los ponderadores y
las variables precodificadas de la tabla `"sdem"`. Los datos que el
INEGI deja en blanco se devuelven como `NA`. Los códigos no se
sustituyen por sus descripciones.

Algunas columnas cambian de nombre, aparecen o desaparecen a lo largo de
la serie (los cambios mayores ocurren en el tercer trimestre de 2020, de
2021 y de 2025), y el cuestionario ampliado tiene más columnas que el
básico, así que las tablas de dos trimestres no se pueden apilar sin
revisarlas.

El INEGI reemplaza los archivos de trimestres ya publicados cuando
actualiza sus estimaciones de población o corrige datos, y lo explica en
una nota que acompaña a los archivos. Cuando el trimestre descargado
trae esa nota, la función la muestra como mensaje y la guarda en el
atributo `"nota"` del resultado.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, los trimestres disponibles y cuánto
pesan.
[`etoe`](https://crenteriam.github.io/importinegi/reference/etoe.md)
para la Encuesta Telefónica de Ocupación y Empleo, que sustituyó a la
ENOE en abril, mayo y junio de 2020.
[`catalogo_inegi`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
para la documentación de la encuesta en la Red Nacional de Metadatos.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("enoe-etoe")`](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md)
explica la función con ejemplos.

## Ejemplos

``` r

# Consulta los trimestres disponibles, sin descargar nada
trimestres = bases_importinegi("enoe")

if (FALSE) { # \dontrun{
# Descarga las cinco tablas del primer trimestre de 2024, en una lista
tablas = enoe(year = 2024, trimestre = "trim1")

# Descarga solamente la tabla sociodemográfica
sdem = enoe(year = 2024, trimestre = "trim1", tabla = "sdem")

# Descarga dos tablas; el resultado es una lista
tablas = enoe(year = 2024, trimestre = "trim1", tabla = c("sdem", "coe1"))

# Descarga las tablas de Jalisco, integradas en una sola
jalisco = enoe(year = 2024, trimestre = "trim1", integrar = TRUE, estado = "Jalisco")

# Estima la población económicamente activa
edad = as.numeric(sdem$EDA)
validos = sdem$R_DEF %in% "00" & sdem$C_RES %in% c("1", "3") & edad %in% 15:98
sum(sdem$FAC_TRI[validos & sdem$CLASE1 %in% 1])

# Consulta la dirección del archivo descargado
attr(sdem, "fuente")
} # }
```
