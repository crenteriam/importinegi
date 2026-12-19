# Marco Geoestadístico

Descarga las capas del Marco Geoestadístico del INEGI, de 1995 a 2026, y
devuelve cada una como un objeto de clase `sf`.

## Uso

``` r
sig_mg(year, capa, estado = NULL, version = NULL)
```

## Argumentos

- year:

  Año de edición del Marco Geoestadístico en formato numérico. Es
  obligatorio. Los años disponibles son 1995, 2000, 2005, 2007, 2009,
  2010, 2013, 2014 y de 2016 a 2026.

- capa:

  Capa en formato alfanumérico. Es obligatorio. Las opciones se
  describen en Detalles; de diciembre de 2017 en adelante se acepta
  también el código que el INEGI le da a cada capa (`"MUN"`, `"FM"`).

- estado:

  Entidad federativa. Acepta el nombre (`"Jalisco"`,
  `"Ciudad de México"`), la abreviatura (`"jal"`, `"cdmx"`) o la clave
  del INEGI (`14`, `"09"`), sin distinguir mayúsculas ni acentos, y
  varias entidades a la vez. `"nacional"` devuelve la capa de todo el
  país. Por omisión, `"nacional"`, con las excepciones de la sección
  Entidades federativas.

- version:

  Versión de la edición en formato alfanumérico, solo para los años que
  tienen varias. Las opciones son: en 2010, `"4.3"`, `"5.0"`, `"5.0.A"`
  y `"5.0.A 1:20 000"`; en 2017, `"junio"` y `"diciembre"`; en 2018,
  `"febrero"`, `"junio"` y `"diciembre"`; en 2023,
  `"censo agropecuario 2022"` y `"diciembre"`; en 2026,
  `"encuesta intercensal 2025"` y `"2026"`. Si falta en uno de esos
  años, la función se detiene y lista sus versiones.

## Valor

Un objeto de clase `sf`: un data.frame con una fila por elemento, las
columnas que publica el INEGI y la columna `GEOMETRY`, con la geometría.
El atributo `"fuente"` contiene la dirección de los archivos
descargados.

## Detalles

El Marco Geoestadístico es un proyecto geoestadístico que presenta
información sobre la división política del territorio mexicano en sus
diferentes niveles de gobierno (nacional, estatal y municipal), así como
otras formas de clasificación del territorio nacional.

El INEGI ha publicado 27 ediciones. Cada una se identifica con su año de
edición (`year`) y, en los cinco años que tienen varias, con su versión
(`version`). El año es el que el INEGI asigna a cada producto: el Marco
Geoestadístico de la Encuesta Intercensal 2025 es `year = 2026`. Cada
edición se compone de varias capas (`capa`):

- `"entidades"` y `"municipios"`:

  Áreas geoestadísticas estatales y municipales (polígonos). Todas las
  ediciones.

- `"ageb_urbana"` y `"ageb_rural"`:

  Áreas geoestadísticas básicas (polígonos): urbanas (2000, 2005, 2009,
  2010, 2013 y desde diciembre de 2017) y rurales (2007, 2010, 2014 y de
  2016 en adelante).

- `"localidades_urbanas"`, `"localidades_amanzanadas"` y
  `"localidades_rurales"`:

  Polígonos de las localidades urbanas (de 2007 a 2013) y de las
  amanzanadas (de 2016 en adelante), y puntos de las rurales (de 2007 a
  2013 y de 2017 en adelante).

- `"integracion_territorial"` y `"territorio_insular"`:

  Puntos de localidades (2014 y 2016) e islas (polígonos; 2010 y de 2014
  en adelante).

- `"manzanas"`, `"frentes"` y `"vialidades"`:

  Manzanas (polígonos), frentes de manzana y ejes de vialidad (líneas).
  Desde diciembre de 2017.

- `"servicios_area"`, `"servicios_linea"` y `"servicios_punto"`:

  Servicios e información complementaria: áreas verdes y camellones
  (polígonos); ríos y vías de ferrocarril (líneas); palacios
  municipales, parques y otros sitios (puntos). Desde diciembre de 2017.

- `"caserio_disperso"`, `"poligono_externo"` y
  `"poligono_externo_manzana"`:

  Caserío disperso (puntos; desde diciembre de 2017) y polígonos que lo
  delimitan (desde diciembre de 2018).

Dos ediciones de 2010 publican aparte las zonas en disputa entre
entidades (`"zonas_entidades"`, `"zonas_municipios"` y otras tres). No
todas las capas existen en todas las ediciones:
[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
lista las de cada una, sin descargar nada, con
`bases_importinegi("sig_mg")`.

La función toma la dirección de cada archivo del registro de archivos
del INEGI que se distribuye con el paquete, lo descarga en una carpeta
temporal y lo lee. Requiere conexión a internet y el paquete `sf`, que
no se instala junto con `importinegi`: se instala con
`install.packages("sf")`. De diciembre de 2017 en adelante, descarga
solo el archivo de la capa y de la entidad que se piden. De 1995 a junio
de 2017, cada edición es un solo archivo de todo el país, de 35 a 202
MB, que se descarga completo y se conserva durante la sesión de R. Las
capas de manzanas, frentes de manzana y vialidades de todo el país son
muy grandes. En 2025, las manzanas tienen 2.5 millones de elementos y,
ya leídas, ocupan 2.5 GB de memoria; las vialidades, 7.2 millones y 6
GB, y los frentes de manzana, 13.2 millones y cerca de 12 GB. Al
leerlas, R usa más del doble de esa memoria.

## Entidades federativas

Sin `estado`, la función devuelve la capa de todo el país. Hay dos
excepciones, en las que descarga Aguascalientes y avisa cuánto pesaría
todo el país: las capas `"manzanas"`, `"frentes"` y `"vialidades"`, y
las cuatro ediciones que el INEGI publica por entidad (febrero y junio
de 2018, Censo Agropecuario 2022 y 2026; en las dos últimas,
`"entidades"`, `"municipios"` y las dos capas de localidades sí tienen
archivo de todo el país). En las ediciones de 1995 a junio de 2017, que
solo existen para todo el país, `estado` conserva las filas de las
entidades indicadas. Varias entidades se combinan en un solo objeto, sin
transformar sus coordenadas. Las zonas en disputa no pertenecen a una
entidad y se devuelven completas, y el territorio insular solo existe en
13 entidades.

## Contenido de las tablas

La función devuelve cada capa como la publica el INEGI: conserva los
nombres de las columnas y la geometría. Convierte en `NA` el texto
`"NULL"` y las marcas `"N/A"` y `"No Aplica"`, con mayúsculas o
minúsculas; las celdas vacías también son `NA`. Se conservan como texto
`"N/D"`, `"No Disponible"` y la palabra `"Ninguno"`, que el INEGI
escribe en algunos nombres. De diciembre de 2017 en adelante, cada capa
trae la clave geoestadística en `CVEGEO` y sus partes en `CVE_ENT`,
`CVE_MUN`, `CVE_LOC`, `CVE_AGEB` y `CVE_MZA`, como texto con ceros a la
izquierda; entidades, municipios y localidades traen el nombre en
`NOMGEO`. `CVEGEO` identifica cada elemento en las capas de entidades,
municipios, AGEB, localidades y manzanas; en las demás puede repetirse.
En las ediciones anteriores, y en varias capas de las de febrero y junio
de 2018, los nombres de las columnas son otros: la clave de la entidad
es `CVE_EDO` en 2005; el nombre del municipio, `NOM_MUN` (`NOMBRE_MUN`
en 2005), y en 2000 la clave del municipio viene completa en `CVEMUNI`.

El texto se lee con la codificación que declara cada archivo y, en los
que no declaran ninguna (la mayoría de 1995 a 2013), como Latin-1. En
las capas de polígonos puede haber unas cuantas geometrías que `sf`
considera no válidas (menos de 30 por capa); se corrigen con
[`sf::st_make_valid()`](https://r-spatial.github.io/sf/reference/valid.html).

## Proyección cartográfica

La función devuelve cada capa con la proyección cartográfica que declara
su archivo, sin transformarla, y al terminar la describe en un mensaje.
Casi todas las capas usan la proyección Cónica Conforme de Lambert, en
metros: con datum ITRF92 de 1995 a 2013 (equivale a EPSG:6362) y con
datum ITRF2008 de 2016 en adelante (EPSG:6372).

Hay cuatro excepciones. En 2014, `"entidades"`, `"municipios"`,
`"ageb_rural"` e `"integracion_territorial"` no tienen proyección
cartográfica: sus coordenadas son geográficas (longitud y latitud, en
grados), con datum ITRF92 (EPSG:4483); `"territorio_insular"` conserva
la proyección de Lambert con ITRF92. En 2005, `"entidades"` y
`"municipios"` no traen archivo de proyección: se devuelven sin ella,
con un aviso, y se les asigna con `sf::st_set_crs(x, 6362)`. En 2000,
`"ageb_urbana"` declara el datum ITRF2008. En 2024, `"frentes"` viene en
coordenadas geográficas con datum WGS 84 (EPSG:4326).

El INEGI escribe el nombre de una misma proyección de varias maneras,
por lo que `sf::st_crs(x)$epsg` suele ser `NA` y `sf` puede tratar como
distintas dos capas que tienen la misma. Para sobreponer capas de
ediciones distintas, o para pasarlas a longitud y latitud, se
transforman con
[`sf::st_transform()`](https://r-spatial.github.io/sf/reference/st_transform.html);
por ejemplo, `sf::st_transform(x, 4326)`.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, las ediciones y las capas
disponibles.
[`sig_rnc`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
para la Red Nacional de Caminos.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("capas-geograficas")`](https://crenteriam.github.io/importinegi/articles/capas-geograficas.md)
explica la función con ejemplos.

## Ejemplos

``` r

# Consulta las ediciones del Marco Geoestadístico y las capas de cada una
ediciones = bases_importinegi("sig_mg")

if (FALSE) { # \dontrun{
# Descarga los municipios de la edición 2025
municipios = sig_mg(year = 2025, capa = "municipios")

# Descarga las manzanas de Colima del Marco Geoestadístico del Censo 2020
manzanas = sig_mg(2020, "manzanas", estado = "Colima")

# En los años con varias ediciones, indica la versión
mun18 = sig_mg(2018, "municipios", version = "diciembre")

# Consulta la proyección cartográfica y pasa la capa a longitud y latitud
sf::st_crs(municipios)
municipios.geo = sf::st_transform(municipios, 4326)

# Dibuja la capa
plot(sf::st_geometry(municipios))

# Consulta la dirección del archivo descargado
attr(municipios, "fuente")
} # }
```
