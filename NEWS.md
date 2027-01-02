# importinegi 2.1.0

Version en desarrollo.

Bases de datos disponibles:

* Las ediciones de cada proyecto y la direccion de sus archivos ya no dependen de la version instalada del paquete. Estan en un registro que se publica en el repositorio del paquete en GitHub y que se actualiza por separado: cuando el INEGI publica una edicion nueva o cambia la direccion de un archivo, se puede descargar sin instalar otra version. Otra version solo es necesaria para un proyecto nuevo o para una edicion cuyos archivos cambian de forma.
* `bases_importinegi()` muestra lo que contiene el registro, que es lo que se puede descargar. Su atributo `"registro"` es la fecha del registro que se uso.
* El paquete consulta el registro en linea una vez al dia como maximo. Si no lo puede consultar, lo avisa y usa la ultima copia consultada, un archivo de unos 270 KB que se guarda en la carpeta que R asigna al paquete, o la copia que trae el paquete. Con `options(importinegi.registro = "paquete")` usa solo la copia que trae el paquete.
* El error de un año que no esta disponible dice la fecha del registro consultado. Si una edicion necesita una version posterior del paquete, el error dice cual.
* En `sig_mg()`, cuando el INEGI publica otra edicion en un año que tenia una sola, la llamada sin `version` sigue descargando la primera y avisa que existe la otra.
* `vignette("importinegi")` explica el registro en una seccion nueva. La ayuda y las viñetas dicen desde que año hay datos de cada proyecto y remiten a `bases_importinegi()` para los años disponibles.

Acentos y simbolos:

* Todas las funciones de descarga leen el texto de la misma manera. La codificacion se decide con el contenido de cada tabla, y no con la que declara el archivo, y los acentos dañados se corrigen siempre que el daño se pueda deshacer. Cambian sobre todo `cpv_conteo()` (las viviendas de 2005 de Chiapas y Veracruz y el ITER de 1995), `cngmd()` (catalogos, diccionarios y celdas sueltas de 2011 a 2025), `sig_mg()` (las localidades de 2007 y los servicios de 2017 a 2021) y `sig_rnc()` (las localidades de 2014).
* Cambio incompatible: donde el INEGI puso un signo en lugar de la ñ o de la ü, la funcion pone la letra. Ocurre en `cpv_censo()` (el ITER de 1990 y de 2000 y las vialidades del entorno urbano de 2020), en `cpv_conteo()` (el ITER de 1995), en `sig_mg()` (cinco nombres de la capa `"servicios_punto"` de 2017 a 2021) y en `sig_rnc()` (las localidades de 2015 a 2019 y los puentes). En las localidades de 2018 y 2019 de `sig_rnc()` completa ademas la primera letra de los nombres que la perdieron: `Santa 8?rsula` pasa a ser `Santa Úrsula`. Un filtro como `NOM_LOC == "CA#ADA, LA"` pasa a ser `NOM_LOC == "CAÑADA, LA"`.
* Los espacios duros, que no se distinguen a la vista de un espacio normal, se convierten en espacios normales, y los textos se devuelven sin espacios, tabuladores ni saltos de linea al principio ni al final. En la 2.0.0, `NOM_MUN == "Olinalá"` no encontraba ninguna fila en el ITER de 2005.
* Si la sesion de R no puede escribir acentos, un mensaje lo avisa una vez y dice como corregirlo.
* `vignette("importinegi")` lo explica en un apartado nuevo, "Acentos y simbolos".

Informacion Demografica y Social:

* `enadid()`, nueva, descarga los microdatos de la Encuesta Nacional de la Dinamica Demografica (ENADID) de 1992, 1997, 2009, 2014, 2018 y 2023: `enadid(year, estado, tabla)`. Sin `tabla` devuelve todas las tablas de la edicion, en una lista.
* `enadid()` une en una sola tabla, `"mujeres"`, los dos archivos en que el INEGI la publica, y lo avisa.
* En 1992 y 1997, la tabla `"residentes"` de `enadid()` incluye a los jefes del hogar que viven en otro lugar, que el INEGI no cuenta en la poblacion. Un mensaje dice cuantos son y como quitarlos.
* `bases_importinegi("enadid")` lista las ediciones y sus tablas.
* `vignette("enadid")`, nueva, explica la funcion con ejemplos.
* `enasem()`, nueva, descarga los microdatos de la Encuesta Nacional sobre Salud y Envejecimiento en Mexico (ENASEM) de 2018, 2021 y 2024: `enasem(year, tabla)`. Sin `tabla` devuelve todas las tablas de la edicion, en una lista. No tiene `estado`, porque el INEGI no publica la entidad.
* `enasem()` une en una sola tabla, `"fallecidas"`, los dos archivos en que el INEGI la publica en 2018 y 2021, y lo avisa.
* En 2021, `enasem()` repone los ceros a la izquierda que perdieron las llaves de las tablas `"variables_creadas"` y `"maestro"`, para que se unan con las demas.
* En 2024, casi todas las filas de la tabla `"hijos_fallecidos"` de `enasem()` son de hogares sin ninguno. Un mensaje dice cuantas son de una hija o un hijo que murio y como quedarse con ellas.
* `bases_importinegi("enasem")` lista las ediciones y sus tablas.
* `vignette("enasem")`, nueva, explica la funcion con ejemplos.
* `enif()`, nueva, descarga los microdatos de la Encuesta Nacional de Inclusion Financiera (ENIF) de 2012, 2015, 2018, 2021 y 2024: `enif(year, estado, tabla)`. Sin `tabla` devuelve todas las tablas de la edicion, en una lista.
* `enif()` une en una sola tabla, `"modulo"`, los archivos en que el INEGI divide el cuestionario hasta 2018, y lo avisa.
* En `enif()`, `estado` elige las filas de una entidad desde 2024, la primera edicion en que el INEGI la publica. En las anteriores devuelve todo el pais y lo avisa.
* `bases_importinegi("enif")` lista las ediciones y sus tablas.
* `vignette("enif")`, nueva, explica la funcion con ejemplos.
* `enut()`, nueva, descarga los microdatos de la Encuesta Nacional sobre Uso del Tiempo (ENUT) de 2002, 2009, 2014, 2019 y 2024, y la base de poblacion indigena de 2014 y 2019: `enut(year, base, estado, tabla)`. Sin `tabla` devuelve todas las tablas de la edicion, en una lista.
* `enut()` une en una sola tabla, `"modulo"`, los archivos en que el INEGI divide el cuestionario de 2009 y el de 2014, y lo avisa.
* `bases_importinegi("enut")` lista las ediciones, sus bases y sus tablas.
* `vignette("enut")`, nueva, explica la funcion con ejemplos.
* `cpv_censo()`, `cpv_conteo()` y `cpv_intercensal()` avisan cuando no se indica `nivel` en una base que mezcla totales con detalle: el mensaje dice cuantas filas de totales se quitaron y como conservarlas (`nivel = "todos"`). Lo que devuelven no cambia.

Informacion Economica:

* `ca()`, nueva, descarga los resultados del Censo Agropecuario (CA) de 2022 y del Censo Agricola, Ganadero y Forestal de 2007: `ca(year, estado, tabla, nivel)`. Son tablas por entidad y municipio, que se piden con la clave del INEGI: 118 de 2022 y 135 de 2007.
* En `ca()`, `tabla = "indice"` lista las tablas de un censo y `tabla = "diccionario"` describe las columnas de 2022, sin descargar nada; `nivel` elige las filas (pais, entidad, municipio, cultivo y otros desgloses).
* `ca()` avisa con un mensaje cuando una tabla no sale como la publica el INEGI: agrega la clave de la entidad y la del municipio donde faltan; toma del tabulado en Excel las cifras de 13 tablas de 2022 y de tres cuadros de 2007, porque los datos abiertos traen las que el INEGI ya corrigio o estan mal, y pone nombre a 24 columnas que no lo tienen.
* `bases_importinegi("ca")` lista los dos censos.
* `vignette("censo-agropecuario")`, nueva, explica la funcion con ejemplos.
* `ce()`, nueva, descarga los resultados de los Censos Economicos (CE) de 2004, 2009, 2014, 2019 y 2024: `ce(year, estado, tabla, nivel, scian)`. Sin `estado` devuelve los totales del pais; con una o varias entidades, sus resultados y los de sus municipios.
* En `ce()`, `nivel` elige el desglose por area, actividad economica y estrato de personal ocupado; `scian`, la edicion de los datos (la de 2024, con el SCIAN 2023, o la de 2019, con el SCIAN 2018), y `tabla`, los datos, los catalogos o el diccionario.
* `bases_importinegi("ce")` lista los censos y sus ediciones.
* `vignette("censos-economicos")`, nueva, explica la funcion con ejemplos.
* `denue_tablas()` y `denue_mapas()`, nuevas, descargan el Directorio Estadistico Nacional de Unidades Economicas (DENUE) de 2010 a 2026: la primera, como `data.frame`; la segunda, como una capa de puntos de clase `sf`. Tienen los mismos argumentos: `denue_tablas(year, mes, estado, actividad, scian)`. Sin `estado` descargan Aguascalientes.
* En las dos, `mes` elige la edicion en los años que tienen dos; `actividad` conserva los establecimientos de una o varias claves de actividad, y `scian` comprueba el clasificador de la edicion. Los nombres de las columnas son los mismos en todas las ediciones.
* En las dos, cuando el INEGI publica otra edicion en un año que tenia una sola, la llamada sin `mes` sigue descargando la primera y avisa que existe la otra.
* `denue_mapas()` no usa siete archivos SHP que el INEGI publico incompletos o dañados entre 2012 y 2021: arma sus puntos con la latitud y la longitud de la tabla, y lo avisa.
* Las dos reponen las letras con acento y las ñ que faltan en los archivos del INEGI (`JUÃ?REZ` se devuelve como `JUÁREZ`), sobre todo en trece SHP de marzo de 2017 y de 2018 y en las ediciones de noviembre de 2023 y de 2024. La letra se deduce de las que la rodean o de la misma palabra, completa en otro renglon.
* `bases_importinegi("denue")` lista las ediciones, con su mes y su clasificador.
* `vignette("denue")`, nueva, explica las dos funciones con ejemplos.
* `ena()`, nueva, descarga los resultados de la Encuesta Nacional Agropecuaria (ENA) de 2012, 2014, 2017, 2019 y 2025: `ena(year, estado, tabla)`. Son 265 tablas, que se piden con la clave del INEGI; 66 traen a las entidades.
* En `ena()`, `tabla = "indice"` lista las tablas de una edicion, sin descargar nada, y `tabla = "diccionario"` describe las columnas de 2012 y 2014.
* `ena()` agrega a las cifras de 2017, 2019 y 2025 sus limites de confianza y su coeficiente de variacion, que el INEGI solo publica en Excel, y dice cuantas tienen precision baja. En 301 cifras de 2017, los que publica el INEGI no les corresponden, y quedan en `NA`.
* `ena()` corrige con los tabulados en Excel los datos abiertos de 16 tablas, agrega la clave de la entidad donde falta y lee de Excel cuatro tablas de 2025 que el INEGI no publica en datos abiertos. Un mensaje dice cada cambio.
* `bases_importinegi("ena")` lista las ediciones.
* `vignette("encuesta-agropecuaria")`, nueva, explica la funcion con ejemplos.
* `enaproce()`, nueva, descarga los resultados de la Encuesta Nacional sobre Productividad y Competitividad de las Micro, Pequeñas y Medianas Empresas (ENAPROCE) de 2015 y 2018: `enaproce(year, base, estado, tabla)`. `base` elige de que empresas son las cifras: las microempresas, las micro, pequeñas y medianas por tamaño o por sector, las grandes, o las pequeñas y medianas por entidad.
* En `enaproce()`, cada fila es una cifra, con sus limites de confianza y su coeficiente de variacion, y un mensaje dice cuantas tienen precision baja. `tabla = "indice"` lista las tablas de una base, sin descargar nada.
* En 100 cifras de 2015, la precision que publica el INEGI esta mal. `enaproce()` pasa los limites de 10 a la unidad correcta y deja en `NA` los indicadores de las otras 90; en 30 de ellas, de Chihuahua, pone ademas la cifra correcta. Un mensaje dice cada cambio.
* `bases_importinegi("enaproce")` lista las ediciones y sus bases.
* `vignette("enaproce")`, nueva, explica la funcion con ejemplos.
* `endutih()`, nueva, descarga los microdatos de la Encuesta Nacional sobre Disponibilidad y Uso de Tecnologias de la Informacion en los Hogares (ENDUTIH) de 2015 a 2025: `endutih(year, estado, tabla)`. Sin `tabla` devuelve las cuatro tablas de la edicion (`"viviendas"`, `"hogares"`, `"residentes"` y `"usuarios"`), en una lista.
* `endutih()` une en una sola tabla, `"usuarios"`, los dos archivos en que el INEGI la publica desde 2020, y lo avisa.
* `bases_importinegi("endutih")` lista las ediciones y sus tablas.
* `vignette("endutih")`, nueva, explica la funcion con ejemplos.

Informacion Geografica, Medio Ambiente, Ordenamiento Territorial y Urbano:

* `sig_cem()`, nueva, descarga la altitud del terreno del Continuo de Elevaciones Mexicano (CEM), en sus versiones 3.0 (2013) y 4.0 (2025).
    * `sig_cem(year, estado, resolucion)`: `year` es obligatorio y es el año de la version, 2013 o 2025. Un año intermedio es un error que dice que version estaba vigente y como pedirla. Sin `estado` descarga Aguascalientes, con un aviso. `resolucion`, en metros, puede ser 15, 30, 60, 90 o 120 en la version 3.0 y solo 15 en la 4.0.
    * Es la primera funcion del paquete que devuelve un raster: un objeto de clase `SpatRaster` del paquete `terra`, que se instala aparte. No cambia ninguna altitud, tampoco al unir varias entidades.
    * Un mensaje avisa de la franja que la version 4.0 incluye alrededor de cada entidad y otro, de las islas que faltan en la 3.0.
    * `bases_importinegi("sig_cem")` lista las versiones y sus resoluciones. `vignette("capas-geograficas")` explica la funcion con ejemplos.
* `sig_dcah()`, nueva, descarga los poligonos de la Delimitacion de Colonias y otros Asentamientos Humanos (DCAH), en sus cuatro ediciones, de 2023 a 2026.
    * `sig_dcah(year, estado)`: `year` es obligatorio. Sin `estado` devuelve todo el pais; con una o varias entidades, solo sus asentamientos.
    * Descarga solo los archivos de la capa y la devuelve como un objeto de clase `sf`, con los nombres de las columnas en mayusculas. Conserva el codigo postal `"00000"`, que el INEGI escribe en los asentamientos de los que no tiene el dato.
    * La delimitacion no cubre todos los municipios del pais: al terminar, un mensaje dice cuantos trae la capa. Otro mensaje avisa si la capa trae claves `CVEGEO` que no coinciden con las demas columnas (nueve asentamientos en la edicion de 2026), que se devuelven sin corregir.
    * `bases_importinegi("sig_dcah")` lista las ediciones. `vignette("capas-geograficas")` explica la funcion con ejemplos.
* `sig_geol()`, nueva, descarga las capas de Geologia y Fisiografia (GEOL): la fisiografia, las fallas, las minas, las rocas de todo el pais, el Inventario Nacional de Fenomenos Geologicos, la erosion costera, la petrografia y la carta geologica a escala 1:250 000.
    * `sig_geol(capa, carta)`: `capa` es obligatorio y elige una de 26 capas. No tiene `year`, porque cada capa tiene una sola edicion; un mensaje dice cual es.
    * `carta` es obligatorio en `"rocas"`, `"estructuras"` y `"sitios_geologicos"`, que el INEGI publica en 142 cartas. Acepta la clave de una (`"E14-2"`), las de varias o `"nacional"`. La funcion asigna a cada carta la proyeccion cartografica que indican los metadatos del INEGI, porque su archivo no la declara, y, para unir varias, transforma sus coordenadas y agrega la columna `CARTA`. Lo avisa con un mensaje.
    * Descarga solo los archivos de la capa que se pide y la devuelve como un objeto de clase `sf`, con los nombres de las columnas en mayusculas. Convierte en `NA` las marcas `"No aplicable"`, `"No aplica"` y `"N/A"`.
    * En dos de cada tres sismos, el INEGI no escribio la magnitud en su columna, sino en la geometria: la funcion la pasa a `MAGNITUD`. En las muestras sedimentarias y en los fosiles repone las letras con acento que el archivo perdio. Un mensaje dice cuantos datos cambio.
    * Otros mensajes avisan que el inventario no tiene el mismo detalle en todas las entidades, que la tasa de las playas no siempre es una medicion y que en las minas hay filas repetidas.
    * `bases_importinegi("sig_geol")` lista las capas y su edicion. `vignette("capas-geograficas")` explica la funcion con ejemplos y dice que entidades cubre cada carta.
* `sig_suelos()`, nueva, descarga las capas de Suelos (SUE) a escala 1:250 000: los poligonos de suelo, los perfiles y la erosion, de la serie I (1980 a 1998) a la serie III (2013 a 2020).
    * `sig_suelos(year, capa)`: los dos argumentos son obligatorios. `year` es el primer año del periodo de la serie (1980, 2002, 2008 o 2013), que no es el de su edicion; con otro año del periodo, el error dice con cual se pide. `capa` puede ser `"suelos"`, `"perfiles"`, `"erosion"` o `"sitios_erosion"`.
    * Descarga solo los archivos de la capa que se pide y la devuelve como un objeto de clase `sf`, con los nombres de las columnas en mayusculas. Convierte en `NA` las marcas `"No aplicable"`, `"No aplica"` y `"N/A"`.
    * Conserva los ceros y los 999 que el INEGI escribe donde no hay una medicion, y las columnas de la erosion que vienen vacias. Un mensaje dice cuantos son.
    * Los archivos de los perfiles de 1980 y de los suelos de 2002 no declaran su proyeccion cartografica: la funcion asigna la que indican los metadatos del INEGI y lo avisa.
    * `bases_importinegi("sig_suelos")` lista las series y las capas de cada una. `vignette("capas-geograficas")` explica la funcion con ejemplos.
* `sig_topo()`, nueva, descarga las capas de Topografia Base (TOPO): el relieve, el agua, las vias, las localidades, los servicios y los nombres geograficos, entre otras. Son 95 por edicion a escala 1:50 000, desde 2023, y 66 a escala 1:250 000, de 2023.
    * `sig_topo(year, capa, estado, escala)`: `year` y `capa` son obligatorios. Las capas se llaman como en el INEGI (`"presa_l"`, `"escuela_p"`), y la terminacion se puede omitir si solo hay una con ese nombre. Con otra palabra (`"hospitales"`), el error sugiere las capas que la describen. `escala` es `50000`, por omision, o `250000`.
    * Sin `estado` descarga la capa de todo el pais. A escala 1:50 000, las corrientes de agua de todo el pais (2.7 GB) se piden con `estado = "nacional"`, y las curvas de nivel, que pesan mas de 8 GB, por entidad. `estado` solo elige una entidad en la edicion que tiene archivos por entidad: el INEGI los sustituye por los de otra, y la funcion comprueba de cual son.
    * De un archivo de 13 GB, descarga solo la capa que se pide, y la devuelve como un objeto de clase `sf`, con los nombres de las columnas en mayusculas. Convierte en `NA` las marcas `"No aplicable"`, `"No aplica"` y `"N/A"`.
    * Un mensaje avisa que la poblacion de las localidades se repite en cada poligono, por lo que no se debe sumar.
    * `bases_importinegi("sig_topo")` lista las ediciones y las capas de cada una. `vignette("capas-geograficas")` explica la funcion con ejemplos y describe cada capa.
* `sig_usyv()`, nueva, descarga las capas de la Informacion de la Carta de Uso del Suelo y Vegetacion a escala 1:250 000 (USYV): las ocho series publicadas, de la serie I (1985) a la serie VIII (2023), con 62 capas.
    * `sig_usyv(year, capa)`: los dos argumentos son obligatorios. `year` es el año base de la serie, que no es el de su publicacion. Los nombres de `capa` son iguales en todas las series.
    * Descarga solo los archivos de la capa que se pide y la devuelve como un objeto de clase `sf`, con los nombres de las columnas en mayusculas. Convierte en `NA` las marcas `"No aplicable"`, `"No aplica"` y `"N/A"`.
    * De la serie VI descarga la capa union del Conjunto Nacional de 2017. La que el INEGI publico aparte en 2016 no esta en el paquete; la ayuda y la viñeta dicen donde obtenerla.
    * `bases_importinegi("sig_usyv")` lista las series y las capas de cada una. `vignette("capas-geograficas")` explica la funcion con ejemplos.
* En `sig_mg()`, los acentos y la ñ de la edicion de 2016 y de algunas capas de 2018 se leen bien en todos los sistemas operativos. Los archivos declaran su codificacion como `ISO 88591`, un nombre que no todos los sistemas reconocen: en la 2.0.0, ese texto podia llegar dañado en Windows y macOS.

Informacion de Gobierno, Seguridad Publica e Imparticion de Justicia:

* `cndhe()`, nueva, descarga el Censo Nacional de Derechos Humanos Estatal (CNDHE) de 2017 a 2025, por modulo y tema: `cndhe(year, modulo, tema, estado, tabla)`. Tiene los mismos modulos que `cndhf()` (`"estructura"` y `"proteccion"`), y `estado` elige los organismos de una o varias entidades.
* En `cndhe()`, la clave de la entidad del organismo que informa se devuelve siempre como texto de 2 digitos, y las coordenadas, como texto. La funcion corrige las letras con acento dañadas de 2018 y 2019 y la clave del municipio de la tabla `m2s9p3` de 2023, y lee de los microdatos tres tablas de 2017 que faltan en los datos abiertos (`desccons`, `infoesta` y `presfunc`).
* `cndhe()` (en 2020 y 2021) y `cndhf()` (en 2021) unen en una sola tabla las listas de municipios que el INEGI publica en varias, y lo avisan. La fila "Resto de los municipios" se sustituye por los municipios que suma.
* Cambio incompatible: por esa union, `cndhf()` devuelve en 2021 las listas completas de municipios en `"m2s1p7"`, `"m2s9p1"` y `"m2s9p3"` (cerca de 2,470 filas; en la 2.0.0, 28 o menos), y las tablas en que el INEGI las divide ya no se piden por su nombre. `cndhf(2021, "proteccion", "hechos violatorios", tabla = "m2s9p1a")` pasa a ser `cndhf(2021, "proteccion", "hechos violatorios", tabla = "m2s9p1")`, y las tablas `"m2s9p2a"` a `"m2s9p2d"` pasan a ser una sola, `"m2s9p2"`.
* `bases_importinegi("cndhe")` lista los temas del censo, por edicion y modulo.
* `cnge()`, nueva, descarga el Censo Nacional de Gobiernos Estatales (CNGE) de 2021 a 2025, por modulo y tema: `cnge(year, modulo, tema, estado, tabla)`. Los modulos son `"administracion"`, `"proteccion_civil"`, `"periciales"`, `"defensoria"`, `"justicia"`, `"medio_ambiente"`, `"catastro"`, `"registro_publico"` y `"territorio"`, y `estado` elige las instituciones de una o varias entidades. La clave de la entidad se devuelve siempre como texto de 2 digitos, y las coordenadas, como texto.
* `bases_importinegi("cnge")` lista los temas del censo, por edicion y modulo.
* `cngf()`, nueva, descarga el Censo Nacional de Gobierno Federal (CNGF) de 2017 a 2025, por modulo y tema: `cngf(year, modulo, tema, tabla)`. Los modulos son `"administracion"`; `"empresas"`, con Petroleos Mexicanos y la Comision Federal de Electricidad, desde 2020, y los dos registros que el INEGI agrega al censo desde 2023, `"programas_sociales"` y `"contrataciones"`, que se piden sin `tema`.
* `cngf()` avisa cuando una tabla trae la suma de las empresas de Petroleos Mexicanos o de la Comision Federal de Electricidad ademas de cada una de ellas, porque quien suma la columna completa las cuenta dos veces. El mensaje dice que clave quitar. La tabla se devuelve completa.
* En los dos registros de `cngf()`, las cantidades que el INEGI escribe con signo de pesos o con comas (`$36,570.00`) se devuelven como numero. La poblacion por municipio de 2024 conserva el `0` que el INEGI escribe en 102 de los 123 programas, los que no tienen ese dato, y un mensaje lo avisa.
* En las listas de bienes inmuebles de 2020, 2021 y 2023, `cngf()` pone la ñ que perdio el nombre de 184 colonias: `PE?ASCO` se devuelve como `PEÑASCO`.
* `bases_importinegi("cngf")` lista los temas del censo, por edicion y modulo.
* `cnije()`, nueva, descarga el Censo Nacional de Imparticion de Justicia Estatal (CNIJE) de 2011 a 2025, por modulo y tema: `cnije(year, modulo, tema, estado, tabla)`. Los modulos son `"estructura"`, `"penal"`, `"adolescentes"`, `"civil"`, `"alternativa"`, `"periciales"` y `"defensoria"`, y `estado` elige las filas de una o varias entidades. La clave de la entidad se devuelve siempre como texto de 2 digitos, y las coordenadas, como texto.
* `cnije()` une en una sola tabla las diez listas de delitos por municipio que el INEGI publica en dos, de 2017 a 2021, y lo avisa. La fila "Resto de los municipios" se sustituye por los municipios que suma.
* Donde los datos abiertos del CNIJE tienen un error que no esta en los microdatos de la misma edicion, `cnije()` lo corrige. Avisa cuando cambia una tabla: `ejfn_esp` de 2011 y `comi_cj` de 2012, con nombres de columna que no son los de sus datos, y `rec_horg` de 2012, que perdio las claves de sus categorias. Tambien lee de los microdatos `rec_porg` de 2012, que falta, el presupuesto de justicia alternativa de 2014 y cuatro catalogos.
* Cuatro tablas del CNIJE tienen el error en los dos formatos. `cnije()` las devuelve como las publica el INEGI, con un mensaje que dice que hacer: `caup_pen` y `re_hu_dp`, de 2016, repiten algunas filas, y `preorjur` y `presuorg`, de 2017, tienen el contenido cambiado.
* `bases_importinegi("cnije")` lista los temas del censo, por edicion y modulo.
* `cngspspe()`, nueva, descarga el Censo Nacional de Gobierno, Seguridad Publica y Sistema Penitenciario Estatales (CNGSPSPE) de 2011 a 2020, el antecesor del CNGE, por modulo y tema: `cngspspe(year, modulo, tema, estado, tabla)`. Los modulos son `"administracion"`, `"seguridad"`, `"penitenciario"`, `"justicia"`, `"medio_ambiente"`, `"catastro"` y `"territorio"`, y `estado` elige las filas de una o varias entidades. La clave de la entidad se devuelve siempre como texto de 2 digitos, y las coordenadas, como texto.
* `cngspspe()` une en una sola tabla las doce listas de municipios que el INEGI publica en dos, de 2017 a 2020, y lo avisa. La fila "Resto de los municipios" se sustituye por los municipios que suma.
* Donde los datos abiertos del CNGSPSPE tienen un error que no esta en los microdatos de la misma edicion, `cngspspe()` lo corrige. Avisa cuando cambia una tabla: 60 del modulo `"territorio"` de 2018 y `spinfrae` de 2014, que repiten cada fila, y `ejer_fnc` de 2012, que tiene dos nombres de columna intercambiados. Tambien lee de los microdatos cinco tablas que faltan o vienen vacias (`datoinst`, `tramifre`, `actexclu` y `aregesdo`, de 2018, y `tratasex`, de 2019) y 15 catalogos.
* `bases_importinegi("cngspspe")` lista los temas del censo, por edicion y modulo.
* Desde la edicion 2017, `cngmd()`, `cnge()`, `cngspspe()` y `cnije()` avisan cuando una tabla por delito o por falta civica trae algunas claves con su total y con su desglose, porque quien suma la columna completa los cuenta dos veces. El mensaje dice que claves sumar: casi siempre, solo las que terminan en `00` o en `999`. Lo que devuelven no cambia. La ayuda de las cuatro funciones y una seccion nueva de `vignette("censos-gobierno")` lo explican.
* `cnije()` tambien lo avisa en 28 tablas de 2019 a 2021, con claves de dos o tres cifras, y en las listas de delitos por municipio de 2022 a 2024, donde cada delito es una columna.
* Cambio incompatible: `cngmd()` devuelve una sola vez cada fila de la tabla `esta_geo` de 2015, que el INEGI publica repetida, y lo avisa. Tiene 17,620 filas; en la 2.0.0, 35,240.
* `cngmd()` encuentra los catalogos del tema de `esta_geo` (`"act_estadis_geograficas"`, 2015), que en la 2.0.0 no se podian pedir.
* `vignette("censos-gobierno")` explica en otra seccion nueva las preguntas de opcion multiple: desde 2021, hay tablas que traen una fila por cada opcion posible, y la columna `SIAPLICA` dice cuales aplican.
* Cambio incompatible: en los censos de gobierno, los telefonos (`TELEFO1` y su extension, `EXTENCI1`) se devuelven siempre como texto. En la 2.0.0, `cndhf()` los devolvia como numero en las tablas en que todos eran numeros.
* `cntaippdpf()`, nueva, descarga el Censo Nacional de Transparencia, Acceso a la Informacion Publica y Proteccion de Datos Personales Federal (CNTAIPPDPF) de 2016 a 2023, por modulo y tema. Se usa como `cndhf()`, sin `estado`: `cntaippdpf(year, modulo, tema, tabla)`. Los modulos son `"estructura"`, `"garantia"`, `"sujetos"` y, solo en 2023, `"registro"`: el registro de datos estadisticos de los sujetos obligados, que se pide sin `tema`.
* En `cntaippdpf()`, las coordenadas (`LATITUD1` y `LONGITU1`) y, en el modulo `"registro"`, los identificadores (`ID_SUJETO_OBLIGADO`, `RAMO`, `UNIDAD_RESPONSABLE`, `FOLIO_SOLICITUD` y `FOLIO_SOLICITUD_IMPUGNADA`) se devuelven siempre como texto.
* `bases_importinegi("cntaippdpf")` lista los temas del censo, por edicion y modulo.
* `cntaippdpe()`, nueva, descarga el Censo Nacional de Transparencia, Acceso a la Informacion Publica y Proteccion de Datos Personales Estatal (CNTAIPPDPE) de 2016 a 2023, por modulo y tema: `cntaippdpe(year, modulo, tema, estado, tabla)`. Tiene los modulos de `cntaippdpf()`, menos `"registro"`, y `estado` elige los organismos de una o varias entidades. La clave de la entidad del organismo se devuelve siempre como texto de 2 digitos, y las coordenadas, como texto.
* `bases_importinegi("cntaippdpe")` lista los temas del censo, por edicion y modulo.
* En los censos de gobierno, `tabla = "indice"` dice tambien que contienen las tablas de las ediciones anteriores a 2020 (a 2021, en `cngmd()`), con el texto del diccionario de datos del INEGI. En la 2.0.0, la columna `CONTENIDO` de esas ediciones era `NA`; ahora solo lo es en las tablas que el diccionario no describe.
* `cngmd()` (en 2013 y 2015), `cntaippdpe()` y `cntaippdpf()` (en 2016) avisan cuando una tabla reune varias preguntas del cuestionario, porque las mismas cantidades se repiten en cada una. La columna `ESTRUCTU` dice a cual pertenece cada fila. Lo que devuelven no cambia. La ayuda de cada censo dice tambien en que ediciones hay tablas que incluyen una fila con el total de las categorias.
* En `cngmd()` y `cndhf()`, los catalogos (`tabla = "catalogos"`) conservan la descripcion `"No aplica"`, que casi siempre es la del codigo `0`. En la 2.0.0 se devolvia como `NA`.

# importinegi 2.0.0

Version reescrita. Descarga mas proyectos y mas años del INEGI, funciona en Windows, macOS y Linux, y su documentacion esta en español. Tiene cambios incompatibles con la 1.2.1: diez funciones se sustituyeron por otras, con nombres y argumentos nuevos. La seccion "Migracion desde la 1.2.1" da la llamada equivalente de cada una.

## Migracion desde la 1.2.1

Cada llamada de la 1.2.1 y su equivalente en la 2.0.0:

* `censo_poblacion_iter(2010, "Jalisco")` pasa a ser `cpv_censo(2010, estado = "Jalisco")`.
* `censo_poblacion_iter(2010, "Jalisco", totalestado = TRUE, totalmunicipio = TRUE, localidades = FALSE)` pasa a ser `cpv_censo(2010, estado = "Jalisco", nivel = c("entidad", "municipio"))`.
* `censo_poblacion_ageb(2010, "Jalisco")` pasa a ser `cpv_censo(2010, "ageb", estado = "Jalisco")`.
* `censo_poblacion_rural(2010, "Jalisco")` pasa a ser `cpv_censo(2010, "localidades", estado = "Jalisco")`.
* `censo_poblacion_urbano(2010, "Jalisco")` pasa a ser `cpv_censo(2010, "entorno", estado = "Jalisco")`.
* `censo_poblacion_muestra(2010, "Jalisco", "Personas")` pasa a ser `cpv_censo(2010, "muestra", estado = "Jalisco", tabla = "personas")`.
* `censo_poblacion_iter(2005, "Jalisco")` pasa a ser `cpv_conteo(2005, estado = "Jalisco")`.
* `censo_poblacion_muestra(2005, "Jalisco", "Hogar")` pasa a ser `cpv_conteo(2005, "muestra", estado = "Jalisco", tabla = "hogares")`.
* `censo_municipal(2011, "ayuntamiento", "estructura")` pasa a ser `cngmd(2011, "ayuntamiento", "estructura")`.
* `enigh_nuevaconstruccion(2014, "hogares")` pasa a ser `enigh_nc(2014, tabla = "hogares")`.
* `sig_marcogeo(2009, "municipios")` pasa a ser `sig_mg(2009, "municipios")`.
* `sig_marcogeo(2010, "entidades", version = "5.0.A")` pasa a ser `sig_mg(2010, "entidades", version = "5.0.A")`.
* `sig_caminos_extrae(sig_caminos_descarga(2019), mapa = "puente")` pasa a ser `sig_rnc(2019, "puente")`.

Al migrar, tambien hay que considerar:

* Los Conteos de Poblacion y Vivienda de 1995 y 2005 se descargan con `cpv_conteo()`, y no con la funcion de los censos.
* En `cngmd()`, el argumento `fuente` pasa a ser `modulo`, y el argumento `datos`, `tema`. Los valores de `datos` siguen sirviendo como `tema` en las ediciones donde el tema existe, salvo `"recursos"` en el modulo `"administracion"` de 2017, que coincide con varios temas.
* En `enigh_nc()`, el argumento `datos` pasa a ser `tabla`, que se escribe con su nombre porque el segundo argumento es ahora `estado`.
* En `sig_mg()`, el argumento `mapa` pasa a ser `capa`, y `version` se escribe con su nombre porque el tercer argumento es ahora `estado`. La capa `"ageb"` pasa a ser `"ageb_urbana"` o `"ageb_rural"`; `"urbano"`, `"localidades_urbanas"`, y `"rural"`, `"localidades_rurales"`. Con los nombres anteriores, la funcion se detiene e indica el nombre nuevo.
* `sig_rnc()` descarga y lee la capa en un solo paso.
* Las funciones de descarga devuelven los nombres de las columnas en mayusculas. En `enigh_nc()`, por ejemplo, `folioviv` pasa a ser `FOLIOVIV`.
* `enoe()` y `catalogo_inegi()` conservan su nombre, pero cambian: ver la seccion "Cambios en enoe() y catalogo_inegi()".

## Funciones

Catalogo y documentacion de los proyectos estadisticos:

* `catalogo_inegi()` consulta el catalogo de proyectos estadisticos del INEGI y abre la documentacion de cada proyecto.
* `bases_importinegi()`, nueva, muestra las bases de datos que se pueden descargar con el paquete, por proyecto y año: tablas, cobertura (nacional o por entidad), formato y tamaño de la descarga. No descarga nada ni requiere conexion a internet.

Informacion Demografica y Social:

* `cpv_censo()` descarga los Censos de Poblacion y Vivienda de 1990, 2000, 2010 y 2020. Segun la edicion: principales resultados por localidad (ITER), muestra, resultados por AGEB y manzana urbana, caracteristicas de las localidades y caracteristicas del entorno urbano.
* `cpv_conteo()`, nueva, descarga los Conteos de Poblacion y Vivienda de 1995 y 2005: ITER, muestra y, en 2005, viviendas habitadas y deshabitadas por localidad.
* `cpv_intercensal()`, nueva, descarga las Encuestas Intercensales de 2015 y 2025: la muestra y, en 2025, los principales resultados por localidad de 50,000 y mas habitantes.
* `enigh_tradicional()`, nueva, descarga la serie tradicional de la Encuesta Nacional de Ingresos y Gastos de los Hogares (ENIGH): 15 ediciones, de 1984 a 2014.
* `enigh_nc()` descarga la Nueva construccion de la ENIGH, de 2008 a 2014.
* `enigh_ns()`, nueva, descarga la Nueva serie de la ENIGH, de 2016 a 2024.
* `enoe()` descarga la Encuesta Nacional de Ocupacion y Empleo (ENOE): 86 trimestres, de 2005 a 2026.
* `etoe()`, nueva, descarga la Encuesta Telefonica de Ocupacion y Empleo (ETOE), que el INEGI levanto en abril, mayo y junio de 2020, cuando suspendio las entrevistas de la ENOE.

Informacion Geografica, Medio Ambiente, Ordenamiento Territorial y Urbano:

* `sig_mg()` descarga las capas del Marco Geoestadistico de 1995 a 2026: las 27 ediciones publicadas (la 1.2.1 cubria 8), por edicion, capa y entidad.
* `sig_rnc()` descarga las capas de la Red Nacional de Caminos de 2014 a 2026: las 13 ediciones publicadas, con 13 capas cada una.

Informacion de Gobierno, Seguridad Publica e Imparticion de Justicia:

* `cngmd()` descarga el Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de Mexico (CNGMD) de 2011 a 2025, por modulo y tema.
* `cndhf()`, nueva, descarga el Censo Nacional de Derechos Humanos Federal (CNDHF) de 2017 a 2025, por modulo y tema.

En las funciones de descarga:

* El argumento `estado`, en las funciones que lo tienen, acepta una o varias entidades federativas, con su nombre, su abreviatura o su clave del INEGI.
* El argumento `tabla`, en las funciones que lo tienen, acepta varias tablas en una llamada; en ese caso, la funcion devuelve una lista con un data.frame por tabla.
* Las tablas se devuelven como data.frame, y las capas, como objetos de clase `sf`. El atributo `"fuente"` del resultado contiene la direccion de los archivos descargados.
* Las direcciones de descarga salen de un registro de los archivos del INEGI que se distribuye con el paquete. Es el mismo que consulta `bases_importinegi()`.
* Las descargas se reintentan cuando fallan, tienen un tiempo maximo y comprueban que el archivo haya llegado completo. Las opciones `importinegi.timeout`, `importinegi.intentos`, `importinegi.espera`, `importinegi.cache` e `importinegi.cache_dir` las ajustan; se describen en `?importinegi`.
* Los mensajes de error estan en español y dicen que años, tablas o entidades estan disponibles.

## Cambios en enoe() y catalogo_inegi()

`enoe()`:

* `enoe(year, trimestre, integrar, estado, tabla)`: los tres primeros argumentos son los de la 1.2.1, en el mismo orden; `estado` y `tabla` son nuevos. `trimestre` acepta tambien el numero del trimestre, de 1 a 4.
* Descarga los trimestres de 2023 en adelante, que la funcion anterior no podia descargar.
* **Cambio incompatible:** las tablas de la lista se llaman `coe1`, `coe2`, `hog`, `sdem` y `viv` en todos los trimestres. Antes llevaban el nombre de su archivo, que cambia con el trimestre (`SDEMT105`, `ENOEN_SDEMT320`). El orden de la lista no cambia.
* **Cambio incompatible:** `integrar = TRUE` une las tablas por la llave de cada nivel (vivienda, hogar y persona) y devuelve una fila por residente. Los hogares sin residentes se conservan, con `NA` en las columnas de los residentes.
* **Cambio incompatible:** `enoe()` sin argumentos ya no abre la pagina de la encuesta en el navegador. Los trimestres disponibles se consultan con `bases_importinegi("enoe")`.
* El segundo trimestre de 2020 no existe: el INEGI levanto en su lugar la ETOE. La funcion lo explica y remite a `etoe()`.

`catalogo_inegi()`:

* Devuelve el catalogo completo de la Red Nacional de Metadatos. Antes solo devolvia los 500 proyectos mas recientes.
* Nuevos argumentos `buscar`, que busca un texto en el nombre o en la clave del proyecto, y `year`, que elige los proyectos cuyo periodo incluye ese año.
* El catalogo incluye la columna `url`, con la direccion de la ficha de cada proyecto. Las columnas `created` y `changed` son fechas; antes eran texto.
* Con `id`, abre la ficha del proyecto en cualquier sistema operativo (antes, solo en Windows) y devuelve su direccion. `id` es `NULL` por omision; `NA` se sigue aceptando.

## Requisitos y dependencias

* El paquete requiere R 4.1 o posterior.
* Nuevas dependencias: `httr2` y `jsonlite`. Se eliminaron `data.table`, `dplyr`, `haven` y `rio`.
* `sf` pasa a ser un paquete opcional: solo lo necesitan `sig_mg()` y `sig_rnc()`, que avisan si no esta instalado.
* `readxl` es un paquete opcional nuevo: solo lo necesita la base `"resultados"` de `cpv_intercensal()`.

## Documentacion

* La ayuda de cada funcion y las viñetas se reescribieron, en español. La guia general, `vignette("importinegi")`, explica las opciones de descarga y la sintaxis de las funciones. Cada familia de proyectos tiene su propia viñeta, con ejemplos: `vignette("censo-poblacion-vivienda")`, `vignette("enigh")`, `vignette("enoe-etoe")`, `vignette("capas-geograficas")` y `vignette("censos-gobierno")`.
* `?importinegi` lista las funciones del paquete y describe sus opciones.
* El titulo y la descripcion del paquete estan en español.

# importinegi 1.2.1

* Se actualizó la nueva URL del Repositorio Nacional de Metadatos. Se reemplazo el paquete rgdal por sf.

# importinegi 1.2.0

* Se arreglan problemas con las funciones catalogo_inegi() y enoe(). Cortesía de Villiem (https://twitter.com/villicanaem).

# importinegi 1.1.3

* INEGI terminó de trasladar algunos repositorios de su versión beta a su versión estable. Esto afectó los URL de las funciones para el Censo y la ENOE. La versión beta `1.1.3` arregla este problema.

# Version 1.0.0

Primera version publicada. Sin noticias.
