# Red Nacional de Caminos (RNC)

Descarga las capas de la Red Nacional de Caminos (RNC) del INEGI, de
2014 a 2026, y devuelve cada una como un objeto de clase `sf` o, si no
tiene geometría, como un data.frame.

## Uso

``` r
sig_rnc(year, capa)
```

## Argumentos

- year:

  Año de la edición en formato numérico. Es obligatorio. Los años
  disponibles son de 2014 a 2026.

- capa:

  Capa en formato alfanumérico. Es obligatorio. Las opciones se
  describen en Detalles.

## Valor

Un objeto de clase `sf` en las diez capas con geometría: un data.frame
con una fila por elemento, las columnas que publica el INEGI y una
columna con la geometría. Un data.frame en las tres tablas sin
geometría. El atributo `"fuente"` contiene la dirección del archivo
descargado.

## Detalles

La Red Nacional de Caminos (RNC) provee información georreferenciada
sobre las vías de comunicación inter-urbana e intra-urbana.
Adicionalmente, contiene información sobre la infraestructura pública
urbana (p. ej. túneles, puentes, plazas de cobro, marcas de kilometraje,
etc.), y la infraestructura de otros medios de transporte (p. ej.
transbordadores, aeropuertos, puertos y estaciones de ferrocarril).

El INEGI publica la RNC cada año desde 2014, para todo el país, con la
Secretaría de Infraestructura, Comunicaciones y Transportes (SICT) y el
Instituto Mexicano del Transporte (IMT). La red está modelada para
calcular rutas: cada segmento de la red vial empieza y termina en una
unión. Cada edición se compone de 13 capas (`capa`; 12 en 2014): diez
con geometría y tres tablas sin ella.

- `"red_vial"`:

  Carreteras, calles, caminos, brechas y veredas (líneas).

- `"union"`:

  Puntos que delimitan los segmentos de la red vial y los conectan con
  los transbordadores. Desde 2025, el INEGI la publica con el nombre
  `union_p`; en esta función se llama `"union"` en todas las ediciones.

- `"transbordador"`:

  Cruces por agua: transbordadores, pangas y chalanas (líneas).

- `"maniobra_prohibida"`:

  Pasos de un segmento de la red vial a otro, a través de una unión, que
  no están permitidos (líneas).

- `"estructura"`:

  Puentes y túneles de la red vial (puntos).

- `"puente"`:

  Puentes del inventario de la SICT (puntos).

- `"plaza_cobro"`:

  Plazas de cobro (puntos).

- `"poste_de_referencia"`:

  Marcas de kilometraje de las carreteras (puntos).

- `"localidad"`:

  Localidades urbanas y rurales que son origen o destino de las rutas
  (puntos).

- `"sitio_de_interes"`:

  Servicios y atractivos, clasificados por clase y subclase (puntos).

- `"tarifas"`:

  Tarifas de peaje entre plazas de cobro, por tipo de vehículo. Tabla
  sin geometría.

- `"tred_localidad"` y `"tred_sitio_de_interes"`:

  Relación de los segmentos de la red vial con las localidades (de 2015
  en adelante) y con los sitios de interés. Tablas sin geometría.

`capa` se escribe sin distinguir mayúsculas, acentos ni espacios.
[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
lista las ediciones y sus capas sin descargar nada:
`bases_importinegi("sig_rnc")`.

La función toma la dirección de cada edición del registro de archivos
del INEGI que se distribuye con el paquete, descarga en una carpeta
temporal solo los archivos de la capa que se pide y la lee. Requiere
conexión a internet y el paquete `sf`, que no se instala junto con
`importinegi`: se instala con `install.packages("sf")`. De 2014 a 2024,
cada edición es un solo archivo, de 152 a 687 MB, con un shapefile por
capa. La red vial es la capa más grande: de 132 a 591 MB. La de 2024
tiene 3.4 millones de segmentos y, ya leída, ocupa 3.2 GB de memoria (4
GB la de 2025 y 5 GB la de 2026, que tiene 5.6 millones); al leerla, R
usa de 8 a 13 GB. Las demás capas pesan menos de 54 MB. En 2025 y 2026,
todas las capas están en un archivo GeoPackage, de 910 MB y 1.1 GB (2.2
y 2.7 GB sin comprimir), que se descarga completo y se conserva durante
la sesión de R. La función avisa antes de las descargas de más de 50 MB.

## Cómo unir las tablas

Las capas se relacionan con sus identificadores. Cada segmento de
`"red_vial"` (`ID_RED`) empieza y termina en una unión: `UNION_INI` y
`UNION_FIN` son valores de `ID_UNION` en `"union"`. `"tred_localidad"`
relaciona los segmentos (`ID_RED`) con las localidades (`ID_LOC`), y
`"tred_sitio_de_interes"`, con los sitios de interés (`ID_PI`). En
`"tarifas"`, `ID_PLAZA` e `ID_PLAZA_E` son valores de `ID_PLAZA` en
`"plaza_cobro"`. En `"maniobra_prohibida"`, `ID_UNION` es la unión y las
columnas `ID_RED1` a `ID_RED6`, los segmentos de la maniobra; estas son
texto, aunque `ID_RED` es numérica en `"red_vial"`.

La clave de la localidad, de 9 dígitos (entidad, municipio y localidad),
es la del Marco Geoestadístico
([`sig_mg`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)).
Se llama `CVE_GEO` de 2014 a 2024 y `CVEGEO` desde 2025.

## Contenido de las tablas

La función devuelve cada capa como la publica el INEGI: conserva los
nombres de las columnas y la geometría. Convierte en `NA` el texto
`"NULL"` y la marca `"N/A"` (no aplicable), escrita así o con palabras
(`"No Aplica"`), que el INEGI usa en varias columnas; por ejemplo, en la
administración y la jurisdicción de las calles (`ADMINISTRA` y `JURISDI`
de `"red_vial"`). La marca `"N/D"` (no disponible), que aparece en esas
columnas y en los nombres de varias capas, se conserva como texto.

Los nombres de las columnas casi no cambian entre ediciones. En 2014,
`"red_vial"` tiene además la columna `DESC_SUP`, y `"puente"` y
`"poste_de_referencia"` traen también la coordenada Z. La columna con la
geometría se llama `GEOMETRY` en todas las ediciones. La columna
`LONGITUD` de `"red_vial"` y de `"transbordador"` está en metros. De
2014 a 2024, las tres tablas sin geometría llevan el atributo
`"data_types"`, con el tipo de cada campo de su archivo DBF: lo agrega
la función de R que lee esos archivos, no está en la documentación del
INEGI y desde 2025 no existe.

## Proyección cartográfica

La RNC no tiene proyección cartográfica: en todas las ediciones, sus
coordenadas son geográficas (longitud y latitud, en grados), con datum
ITRF2008 (equivale a EPSG:6365). La función no las transforma, y al
terminar las describe en un mensaje.

De 2014 a 2019, el INEGI declara esas coordenadas con un nombre propio:
en esas ediciones, `sf::st_crs(x)$epsg` es `NA` y `sf` las trata como
distintas de las de 2020 en adelante, que reconoce como EPSG:6365. Para
combinar capas de ediciones distintas, o para sobreponerlas a las de
[`sig_mg`](https://crenteriam.github.io/importinegi/reference/sig_mg.md),
que usan la proyección Cónica Conforme de Lambert, se transforman con
[`sf::st_transform()`](https://r-spatial.github.io/sf/reference/st_transform.html);
por ejemplo, `sf::st_transform(puentes, sf::st_crs(municipios))`.

## Ver también

[`bases_importinegi`](https://crenteriam.github.io/importinegi/reference/bases_importinegi.md)
para consultar, sin descargar nada, las ediciones y las capas
disponibles.
[`sig_mg`](https://crenteriam.github.io/importinegi/reference/sig_mg.md)
para las capas del Marco Geoestadístico.
[`importinegi`](https://crenteriam.github.io/importinegi/reference/importinegi-package.md)
para las opciones de descarga. La viñeta
[`vignette("capas-geograficas")`](https://crenteriam.github.io/importinegi/articles/capas-geograficas.md)
explica la función con ejemplos.

## Ejemplos

``` r

# Consulta las ediciones de la RNC y las capas de cada una
ediciones = bases_importinegi("sig_rnc")

if (FALSE) { # \dontrun{
# Descarga los puentes de la edición 2024
puentes = sig_rnc(year = 2024, capa = "puente")

# Descarga las tarifas de las plazas de cobro de 2024: una tabla sin geometría
tarifas = sig_rnc(2024, "tarifas")

# Descarga la red vial de 2019, la capa más grande de esa edición (417 MB)
red = sig_rnc(2019, "red_vial")

# Sobrepone los puentes a los municipios del Marco Geoestadístico
municipios = sig_mg(2024, "municipios")
puentes.ccl = sf::st_transform(puentes, sf::st_crs(municipios))
plot(sf::st_geometry(municipios))
plot(sf::st_geometry(puentes.ccl), add = TRUE, pch = 20)

# Consulta la dirección del archivo descargado
attr(puentes, "fuente")
} # }
```
