# Mapas de México en R: Marco Geoestadístico y Red Nacional de Caminos del INEGI

Esta viñeta explica, con ejemplos, cómo descargar en R con el paquete
`importinegi` las capas geográficas del INEGI para hacer mapas de
México: las del Marco Geoestadístico, con la función
[`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md),
y las de la Red Nacional de Caminos, con la función
[`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md).
La configuración de la sesión y la sintaxis común a todas las funciones
se explican en la guía general del paquete,
[`vignette("importinegi")`](https://crenteriam.github.io/importinegi/articles/importinegi.md).

## Marco Geoestadístico

La función
[`sig_mg()`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
descarga las capas del Marco Geoestadístico del INEGI, también conocido
como Marco Geoestadístico Nacional (MGN), desde 1995 hasta 2026. Esta
función utiliza el paquete `sf`, que se instala aparte, para descargar y
gestionar archivos de información georreferenciada. El INEGI ha
publicado 27 ediciones del MGN en ese periodo; las ediciones y las capas
de cada una se pueden consultar con `bases_importinegi("sig_mg")`.

La sintaxis de la función tiene cuatro parámetros, de los cuales dos son
indispensables. Primero, se debe especificar el año de edición de la
capa en formato numérico; los años disponibles se encuentran en la
documentación de la función. El segundo parámetro indispensable es la
capa. Todas las ediciones tienen las capas `entidades` y `municipios`;
las demás capas (por ejemplo, `ageb_urbana`, `ageb_rural`,
`localidades_rurales`, `manzanas` o `vialidades`) varían entre ediciones
y se describen en la documentación de la función. El tercer parámetro,
`estado`, limita la capa a una o varias entidades federativas. Si no se
especifica, la función descarga la capa de todo el país, salvo en las
capas de manzanas, frentes de manzana y vialidades y en las ediciones
que el INEGI publica solamente por entidad, en las que descarga la capa
de Aguascalientes y lo avisa con un mensaje. Las capas de manzanas,
frentes de manzana y vialidades de todo el país son muy grandes: ya
leídas ocupan de 2.5 a 12 GB de memoria, y leerlas requiere más del
doble. El cuarto parámetro, `version`, solo es necesario en los años que
cuentan con múltiples ediciones. Por ejemplo, el año 2010 cuenta con las
versiones `4.3`, `5.0`, `5.0.A` y `5.0.A 1:20 000`, y el año 2026, con
las versiones `encuesta intercensal 2025` y `2026`.

La capa descargada debe ser almacenada en un objeto de R. El resultado
es siempre un solo objeto espacial de la clase `sf`, a partir del cual
se puede realizar análisis espacial y estadístico; cuando se especifican
varias entidades, sus capas se combinan en ese mismo objeto. La función
conserva los nombres de las columnas y la proyección cartográfica con
los que el INEGI publica cada capa, que cambian entre ediciones; la
proyección cartográfica de cada edición se describe en la documentación
de la función. La columna con la geometría se llama `GEOMETRY` en todas
las capas. Al terminar la descarga, la función describe en un mensaje la
proyección cartográfica de la capa. En el siguiente bloque de código se
ejemplifica la descarga de la capa de estados del MGN de 1995, se
utiliza una función para su visualización y se descarga la capa de
manzanas de Colima del MGN de 2020.

``` r

# Descargar el MGN de 1995
mapa.estados95 = sig_mg(year = 1995, capa = "entidades")

# Visualizar mapa básico
plot(sf::st_geometry(mapa.estados95))

# Descargar las manzanas de Colima del MGN de 2020
mapa.manzanas = sig_mg(year = 2020, capa = "manzanas", estado = "Colima")
```

De diciembre de 2017 en adelante, el parámetro `capa` acepta también el
código que el INEGI le da a cada capa: `ENT` (entidades), `MUN`
(municipios), `AR` (AGEB rurales), `A` (AGEB urbanas), `L` (localidades
amanzanadas), `LPR` (localidades rurales), `TI` (territorio insular),
`M` (manzanas), `FM` (frentes de manzana), `E` (vialidades), `SIA`,
`SIL` y `SIP` (servicios de área, de línea y de punto), `CD` (caserío
disperso), `PE` (polígono externo) y `PEM` (polígono externo de
manzana). Las versiones `4.3` y `5.0.A 1:20 000` de 2010 publican aparte
las zonas en disputa entre entidades, que se piden con
`zonas_entidades`, `zonas_municipios`, `zonas_ageb_rural` (solo en la
versión `4.3`), `zonas_localidades_urbanas` y
`zonas_localidades_rurales`.

Casi todas las capas usan la proyección cartográfica Cónica Conforme de
Lambert con los mismos parámetros: meridiano central a 102 grados oeste,
latitud de origen a 12 grados norte, paralelos estándar a 17.5 y 29.5
grados norte, falso este de 2,500,000 metros, falso norte de 0 y
elipsoide GRS80. Las coordenadas están en metros. El datum es ITRF92 de
1995 a 2013 e ITRF2008 de 2016 en adelante; las excepciones se describen
en la documentación de la función.

De diciembre de 2017 en adelante, el INEGI publica un archivo por
edición, capa y entidad, y otro con todo el país; la función descarga
solo el que se pide. De 1995 a junio de 2017, cada edición es un solo
archivo con todo el país y todas sus capas, de 35 a 202 MB, que la
función descarga completo. Las ediciones de febrero y junio de 2018, la
del Censo Agropecuario 2022 y la de 2026 pesan de 2.4 a 2.9 GB y se
publican por entidad: la función descarga solo la parte de la entidad
indicada, de 27 a 203 MB, y con `estado = "nacional"` descarga y combina
las partes de las 32 entidades, salvo en las cuatro capas de las
ediciones del Censo Agropecuario 2022 y de 2026 que el INEGI publica
también para todo el país (`entidades`, `municipios`,
`localidades_amanzanadas` y `localidades_rurales`). Los archivos de las
ediciones de 1995 a junio de 2017 y las partes por entidad de esas
cuatro ediciones se conservan en una carpeta temporal durante la sesión
de R: pedir otra capa de la misma edición, o de la misma entidad, no
repite la descarga.

## Red Nacional de Caminos

La función
[`sig_rnc()`](https://crenteriam.github.io/importinegi/reference/sig_rnc.md)
descarga las capas de la Red Nacional de Caminos (RNC) desde 2014 hasta
2026. La RNC es la red de carreteras, calles y caminos del país,
estructurada para calcular rutas, que el INEGI publica cada año. Esta
función utiliza el paquete `sf`, que se instala aparte. Las ediciones de
la RNC y las capas de cada una se consultan con
`bases_importinegi("sig_rnc")`.

La sintaxis de la función tiene dos parámetros, ambos indispensables.
Primero, se debe especificar el año de la edición en formato numérico.
El segundo parámetro es la capa. Cada edición tiene trece capas: diez
con geometría (`red_vial`, `union`, `transbordador`,
`maniobra_prohibida`, `estructura`, `puente`, `plaza_cobro`,
`poste_de_referencia`, `localidad` y `sitio_de_interes`) y tres tablas
sin geometría (`tarifas`, `tred_localidad` y `tred_sitio_de_interes`).
La tabla `tred_localidad` existe desde 2015. Desde 2025, el INEGI llama
`union_p` a la capa de uniones; en la función se llama `union` en todas
las ediciones.

El resultado es un objeto espacial de la clase `sf` cuando la capa tiene
geometría, y una base de datos (data.frame) cuando es una tabla. De 2014
a 2024, las tres tablas llevan además el atributo `data_types`, con el
tipo de cada campo de su archivo DBF: lo agrega la función de R que lee
esos archivos, no está en la documentación del INEGI y desde 2025 no
existe. La función conserva los nombres de las columnas con los que el
INEGI publica cada capa; la columna con la geometría se llama
`GEOMETRY`. Convierte en `NA` los valores que el INEGI marca como no
aplicables (`N/A`) y conserva como texto los que marca como no
disponibles (`N/D`). La función descarga solamente los archivos de la
capa que se pide: por ejemplo, la capa de puentes de 2024 pesa menos de
1 MB, mientras que el conjunto completo de la RNC de ese año pesa 687
MB. La red vial es la capa más grande (591 MB y 3.4 millones de
segmentos en 2024), por lo que la función avisa antes de descargarla. Ya
leída, la red vial de 2024 ocupa 3.2 GB de memoria, y leerla requiere
cerca de 8 GB; la de 2026, con 5.6 millones de segmentos, ocupa 5 GB y
requiere cerca de 13 GB. Desde 2025, el INEGI publica todas las capas en
un solo archivo (GeoPackage), que la función descarga completo (910 MB
en 2025 y 1.1 GB en 2026) una sola vez por sesión.

A diferencia de las capas del Marco Geoestadístico, la RNC no tiene
proyección cartográfica: sus coordenadas son geográficas (longitud y
latitud, en grados), con datum ITRF2008. Al terminar la descarga, la
función lo indica en un mensaje. Para sobreponer una capa de la RNC a
las del Marco Geoestadístico, primero hay que transformar sus
coordenadas con
[`sf::st_transform()`](https://r-spatial.github.io/sf/reference/st_transform.html).
En el siguiente bloque de código, se ilustra la descarga de la capa
`puente`, que contiene información de la ubicación geográfica de puentes
carreteros, y su transformación para dibujarla sobre los municipios.

``` r

# Obtener la capa de puentes de la RNC de 2024
mapa.puentes = sig_rnc(year = 2024, capa = "puente")

# Obtener la tabla de tarifas de las plazas de cobro de 2024
tarifas = sig_rnc(year = 2024, capa = "tarifas")

# Dibujar los puentes sobre los municipios del MGN de 2024
mapa.municipios = sig_mg(year = 2024, capa = "municipios")
mapa.puentes = sf::st_transform(mapa.puentes, sf::st_crs(mapa.municipios))
plot(sf::st_geometry(mapa.municipios))
plot(sf::st_geometry(mapa.puentes), add = TRUE, col = "red", pch = 20)
```
