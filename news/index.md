# Registro de cambios

## importinegi 2.0.0

Versión CRAN: 2026-12-19

Version reescrita. Descarga mas proyectos y mas años del INEGI, funciona
en Windows, macOS y Linux, y su documentacion esta en español. Tiene
cambios incompatibles con la 1.2.1: diez funciones se sustituyeron por
otras, con nombres y argumentos nuevos. La seccion “Migracion desde la
1.2.1” da la llamada equivalente de cada una.

### Migracion desde la 1.2.1

Cada llamada de la 1.2.1 y su equivalente en la 2.0.0:

- `censo_poblacion_iter(2010, "Jalisco")` pasa a ser
  `cpv_censo(2010, estado = "Jalisco")`.
- `censo_poblacion_iter(2010, "Jalisco", totalestado = TRUE, totalmunicipio = TRUE, localidades = FALSE)`
  pasa a ser
  `cpv_censo(2010, estado = "Jalisco", nivel = c("entidad", "municipio"))`.
- `censo_poblacion_ageb(2010, "Jalisco")` pasa a ser
  `cpv_censo(2010, "ageb", estado = "Jalisco")`.
- `censo_poblacion_rural(2010, "Jalisco")` pasa a ser
  `cpv_censo(2010, "localidades", estado = "Jalisco")`.
- `censo_poblacion_urbano(2010, "Jalisco")` pasa a ser
  `cpv_censo(2010, "entorno", estado = "Jalisco")`.
- `censo_poblacion_muestra(2010, "Jalisco", "Personas")` pasa a ser
  `cpv_censo(2010, "muestra", estado = "Jalisco", tabla = "personas")`.
- `censo_poblacion_iter(2005, "Jalisco")` pasa a ser
  `cpv_conteo(2005, estado = "Jalisco")`.
- `censo_poblacion_muestra(2005, "Jalisco", "Hogar")` pasa a ser
  `cpv_conteo(2005, "muestra", estado = "Jalisco", tabla = "hogares")`.
- `censo_municipal(2011, "ayuntamiento", "estructura")` pasa a ser
  `cngmd(2011, "ayuntamiento", "estructura")`.
- `enigh_nuevaconstruccion(2014, "hogares")` pasa a ser
  `enigh_nc(2014, tabla = "hogares")`.
- `sig_marcogeo(2009, "municipios")` pasa a ser
  `sig_mg(2009, "municipios")`.
- `sig_marcogeo(2010, "entidades", version = "5.0.A")` pasa a ser
  `sig_mg(2010, "entidades", version = "5.0.A")`.
- `sig_caminos_extrae(sig_caminos_descarga(2019), mapa = "puente")` pasa
  a ser `sig_rnc(2019, "puente")`.

Al migrar, tambien hay que considerar:

- Los Conteos de Poblacion y Vivienda de 1995 y 2005 se descargan con
  [`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md),
  y no con la funcion de los censos.
- En
  [`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md),
  el argumento `fuente` pasa a ser `modulo`, y el argumento `datos`,
  `tema`. Los valores de `datos` siguen sirviendo como `tema` en las
  ediciones donde el tema existe, salvo `"recursos"` en el modulo
  `"administracion"` de 2017, que coincide con varios temas.
- En
  [`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md),
  el argumento `datos` pasa a ser `tabla`, que se escribe con su nombre
  porque el segundo argumento es ahora `estado`.
- En
  [`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md),
  el argumento `mapa` pasa a ser `capa`, y `version` se escribe con su
  nombre porque el tercer argumento es ahora `estado`. La capa `"ageb"`
  pasa a ser `"ageb_urbana"` o `"ageb_rural"`; `"urbano"`,
  `"localidades_urbanas"`, y `"rural"`, `"localidades_rurales"`. Con los
  nombres anteriores, la funcion se detiene e indica el nombre nuevo.
- [`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
  descarga y lee la capa en un solo paso.
- Las funciones de descarga devuelven los nombres de las columnas en
  mayusculas. En
  [`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md),
  por ejemplo, `folioviv` pasa a ser `FOLIOVIV`.
- [`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md)
  y
  [`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
  conservan su nombre, pero cambian: ver la seccion “Cambios en enoe() y
  catalogo_inegi()”.

### Funciones

Catalogo y documentacion de los proyectos estadisticos:

- [`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md)
  consulta el catalogo de proyectos estadisticos del INEGI y abre la
  documentacion de cada proyecto.
- [`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md),
  nueva, muestra las bases de datos que se pueden descargar con el
  paquete, por proyecto y año: tablas, cobertura (nacional o por
  entidad), formato y tamaño de la descarga. No descarga nada ni
  requiere conexion a internet.

Informacion Demografica y Social:

- [`cpv_censo()`](https://crenteriam.github.io/importinegi/reference/cpv_censo.md)
  descarga los Censos de Poblacion y Vivienda de 1990, 2000, 2010
  y 2020. Segun la edicion: principales resultados por localidad (ITER),
  muestra, resultados por AGEB y manzana urbana, caracteristicas de las
  localidades y caracteristicas del entorno urbano.
- [`cpv_conteo()`](https://crenteriam.github.io/importinegi/reference/cpv_conteo.md),
  nueva, descarga los Conteos de Poblacion y Vivienda de 1995 y 2005:
  ITER, muestra y, en 2005, viviendas habitadas y deshabitadas por
  localidad.
- [`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md),
  nueva, descarga las Encuestas Intercensales de 2015 y 2025: la muestra
  y, en 2025, los principales resultados por localidad de 50,000 y mas
  habitantes.
- [`enigh_tradicional()`](https://crenteriam.github.io/importinegi/reference/enigh_tradicional.md),
  nueva, descarga la serie tradicional de la Encuesta Nacional de
  Ingresos y Gastos de los Hogares (ENIGH): 15 ediciones, de 1984 a
  2014.
- [`enigh_nc()`](https://crenteriam.github.io/importinegi/reference/enigh_nc.md)
  descarga la Nueva construccion de la ENIGH, de 2008 a 2014.
- [`enigh_ns()`](https://crenteriam.github.io/importinegi/reference/enigh_ns.md),
  nueva, descarga la Nueva serie de la ENIGH, de 2016 a 2024.
- [`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md)
  descarga la Encuesta Nacional de Ocupacion y Empleo (ENOE): 86
  trimestres, de 2005 a 2026.
- [`etoe()`](https://crenteriam.github.io/importinegi/reference/etoe.md),
  nueva, descarga la Encuesta Telefonica de Ocupacion y Empleo (ETOE),
  que el INEGI levanto en abril, mayo y junio de 2020, cuando suspendio
  las entrevistas de la ENOE.

Informacion Geografica, Medio Ambiente, Ordenamiento Territorial y
Urbano:

- [`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
  descarga las capas del Marco Geoestadistico de 1995 a 2026: las 27
  ediciones publicadas (la 1.2.1 cubria 8), por edicion, capa y entidad.
- [`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
  descarga las capas de la Red Nacional de Caminos de 2014 a 2026: las
  13 ediciones publicadas, con 13 capas cada una.

Informacion de Gobierno, Seguridad Publica e Imparticion de Justicia:

- [`cngmd()`](https://crenteriam.github.io/importinegi/reference/cngmd.md)
  descarga el Censo Nacional de Gobiernos Municipales y Demarcaciones
  Territoriales de la Ciudad de Mexico (CNGMD) de 2011 a 2025, por
  modulo y tema.
- [`cndhf()`](https://crenteriam.github.io/importinegi/reference/cndhf.md),
  nueva, descarga el Censo Nacional de Derechos Humanos Federal (CNDHF)
  de 2017 a 2025, por modulo y tema.

En las funciones de descarga:

- El argumento `estado`, en las funciones que lo tienen, acepta una o
  varias entidades federativas, con su nombre, su abreviatura o su clave
  del INEGI.
- El argumento `tabla`, en las funciones que lo tienen, acepta varias
  tablas en una llamada; en ese caso, la funcion devuelve una lista con
  un data.frame por tabla.
- Las tablas se devuelven como data.frame, y las capas, como objetos de
  clase `sf`. El atributo `"fuente"` del resultado contiene la direccion
  de los archivos descargados.
- Las direcciones de descarga salen de un registro de los archivos del
  INEGI que se distribuye con el paquete. Es el mismo que consulta
  [`bases_importinegi()`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md).
- Las descargas se reintentan cuando fallan, tienen un tiempo maximo y
  comprueban que el archivo haya llegado completo. Las opciones
  `importinegi.timeout`, `importinegi.intentos`, `importinegi.espera`,
  `importinegi.cache` e `importinegi.cache_dir` las ajustan; se
  describen en
  [`?importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md).
- Los mensajes de error estan en español y dicen que años, tablas o
  entidades estan disponibles.

### Cambios en enoe() y catalogo_inegi()

[`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md):

- `enoe(year, trimestre, integrar, estado, tabla)`: los tres primeros
  argumentos son los de la 1.2.1, en el mismo orden; `estado` y `tabla`
  son nuevos. `trimestre` acepta tambien el numero del trimestre, de 1 a
  4.
- Descarga los trimestres de 2023 en adelante, que la funcion anterior
  no podia descargar.
- **Cambio incompatible:** las tablas de la lista se llaman `coe1`,
  `coe2`, `hog`, `sdem` y `viv` en todos los trimestres. Antes llevaban
  el nombre de su archivo, que cambia con el trimestre (`SDEMT105`,
  `ENOEN_SDEMT320`). El orden de la lista no cambia.
- **Cambio incompatible:** `integrar = TRUE` une las tablas por la llave
  de cada nivel (vivienda, hogar y persona) y devuelve una fila por
  residente. Los hogares sin residentes se conservan, con `NA` en las
  columnas de los residentes.
- **Cambio incompatible:**
  [`enoe()`](https://crenteriam.github.io/importinegi/reference/enoe.md)
  sin argumentos ya no abre la pagina de la encuesta en el navegador.
  Los trimestres disponibles se consultan con
  `bases_importinegi("enoe")`.
- El segundo trimestre de 2020 no existe: el INEGI levanto en su lugar
  la ETOE. La funcion lo explica y remite a
  [`etoe()`](https://crenteriam.github.io/importinegi/reference/etoe.md).

[`catalogo_inegi()`](https://crenteriam.github.io/importinegi/reference/catalogo_inegi.md):

- Devuelve el catalogo completo de la Red Nacional de Metadatos. Antes
  solo devolvia los 500 proyectos mas recientes.
- Nuevos argumentos `buscar`, que busca un texto en el nombre o en la
  clave del proyecto, y `year`, que elige los proyectos cuyo periodo
  incluye ese año.
- El catalogo incluye la columna `url`, con la direccion de la ficha de
  cada proyecto. Las columnas `created` y `changed` son fechas; antes
  eran texto.
- Con `id`, abre la ficha del proyecto en cualquier sistema operativo
  (antes, solo en Windows) y devuelve su direccion. `id` es `NULL` por
  omision; `NA` se sigue aceptando.

### Requisitos y dependencias

- El paquete requiere R 4.1 o posterior.
- Nuevas dependencias: `httr2` y `jsonlite`. Se eliminaron `data.table`,
  `dplyr`, `haven` y `rio`.
- `sf` pasa a ser un paquete opcional: solo lo necesitan
  [`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
  y
  [`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md),
  que avisan si no esta instalado.
- `readxl` es un paquete opcional nuevo: solo lo necesita la base
  `"resultados"` de
  [`cpv_intercensal()`](https://crenteriam.github.io/importinegi/reference/cpv_intercensal.md).

### Documentacion

- La ayuda de cada funcion y las viñetas se reescribieron, en español.
  La guia general,
  [`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md),
  explica las opciones de descarga y la sintaxis de las funciones. Cada
  familia de proyectos tiene su propia viñeta, con ejemplos:
  [`vignette("censo-poblacion-vivienda")`](https://crenteriam.github.io/importinegi/articles/censo-poblacion-vivienda.md),
  [`vignette("enigh")`](https://crenteriam.github.io/importinegi/articles/enigh.md),
  [`vignette("enoe-etoe")`](https://crenteriam.github.io/importinegi/articles/enoe-etoe.md),
  [`vignette("capas-geograficas")`](https://crenteriam.github.io/importinegi/articles/capas-geograficas.md)
  y
  [`vignette("censos-gobierno")`](https://crenteriam.github.io/importinegi/articles/censos-gobierno.md).
- [`?importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
  lista las funciones del paquete y describe sus opciones.
- El titulo y la descripcion del paquete estan en español.

## importinegi 1.2.1

Versión CRAN: 2023-10-12

- Se actualizó la nueva URL del Repositorio Nacional de Metadatos. Se
  reemplazo el paquete rgdal por sf.

## importinegi 1.2.0

Versión CRAN: 2023-01-27

- Se arreglan problemas con las funciones catalogo_inegi() y enoe().
  Cortesía de Villiem (<https://twitter.com/villicanaem>).

## importinegi 1.1.3

Versión CRAN: 2021-01-13

- INEGI terminó de trasladar algunos repositorios de su versión beta a
  su versión estable. Esto afectó los URL de las funciones para el Censo
  y la ENOE. La versión beta `1.1.3` arregla este problema.

## Version 1.0.0

Versión CRAN: 2019-08-05

Primera version publicada. Sin noticias.
