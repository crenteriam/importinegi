#' Directorio Estadístico Nacional de Unidades Económicas (DENUE), tabla
#'
#' Descarga los establecimientos del Directorio Estadístico Nacional de Unidades Económicas (DENUE) del INEGI, desde 2010, por entidad federativa y actividad económica, y los devuelve como data.frame.
#'
#' El DENUE es un directorio, no una encuesta ni un censo: cada fila es un establecimiento, con su nombre, su actividad económica, su estrato de personal ocupado, su domicilio, sus datos de contacto y sus coordenadas. No trae ingresos, gastos ni el número exacto de personas ocupadas. Comprende casi todas las actividades; de las agropecuarias, solo la pesca, la acuicultura y los servicios relacionados. La manufactura, el comercio y los servicios se registran en las localidades de 2,500 habitantes o más, en las cabeceras municipales y en algunas localidades rurales; las demás actividades, en todo el país.
#'
#' El INEGI publica el directorio completo una o dos veces al año, desde julio de 2010; no hay edición de 2014. \code{bases_importinegi("denue_tablas")} lista las ediciones, con su mes, su clasificador de actividades y su tamaño. En 2013, el INEGI publicó dos ediciones, en julio y en octubre, con el mismo total de establecimientos. La función descarga la de octubre. La de julio no está incluida: trae menos columnas y su archivo de la Ciudad de México está incompleto.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga los archivos en una carpeta temporal y los lee en formato CSV. El INEGI publica cada edición por entidad y, desde 2015, también por actividad para todo el país: cuando se indica \code{actividad}, la función descarga lo que pese menos. El Estado de México, desde marzo de 2018, y las actividades 72 y 81, desde noviembre de 2019, vienen en dos archivos, que la función une. En la edición de noviembre de 2026, todo el país pesa 584 MB y tiene 6.1 millones de establecimientos, que ocupan 3.5 GB de memoria; R llega a usar unos 7.5 GB al leerlos. Requiere conexión a internet.
#'
#' @section Entidades federativas:
#' Por omisión, la función descarga Aguascalientes, también cuando se indica \code{actividad}, y avisa cuánto pesa todo el país. Con \code{"nacional"} combina las 32 entidades en una sola tabla. En 2011, el archivo de Zacatecas que publica el INEGI es el de 2010: la función devuelve esos datos y lo avisa.
#'
#' @section Clasificador de actividades:
#' Las claves de actividad cambian con el clasificador, el Sistema de Clasificación Industrial de América del Norte (SCIAN). Las ediciones de 2010 a 2013 usan el SCIAN 2007; las de 2015 a marzo de 2018, el de 2013; las de noviembre de 2018 a mayo de 2024, el de 2018, y las de noviembre de 2024 a noviembre de 2026, el de 2023. \code{bases_importinegi("denue_tablas")} indica el de cada edición. De una versión a otra, algunas claves desaparecen y otras cambian de contenido: la 469110 reúne las ventas por internet en el SCIAN 2018, y en el de 2023 esas ventas están en la clase de cada producto.
#'
#' La función no convierte claves entre versiones; las equivalencias están en las tablas comparativas que publica el INEGI. Al indicar \code{scian} junto con \code{actividad}, la función comprueba que las claves sean las de la edición.
#'
#' @section Cómo unir las tablas:
#' Desde 2015, \code{ID} identifica al establecimiento y se conserva de una edición a otra: sirve para unir dos ediciones y para unir esta tabla con la capa de \code{\link{denue_mapas}}. La \code{CLEE}, que existe desde mayo de 2021, puede cambiar entre ediciones. En 2012 y 2013, el identificador es \code{D_LLAVE}, con otra numeración; en 2010 y 2011 no hay. Ninguna columna indica la edición: para juntar varias hay que agregarla antes. Las ediciones de noviembre de 2019 y noviembre de 2024 incorporan los Censos Económicos: su diferencia con la anterior refleja esa actualización, más que las aperturas y los cierres de esos meses.
#'
#' @section Contenido de las tablas:
#' Las columnas llevan los nombres que usa hoy el INEGI en todas las ediciones, aunque sus archivos de 2010 a 2015 traigan otros. Las que no existen desde 2015 llevan el nombre corto de esos años, como \code{D_LLAVE}, \code{TELEFONO2} o \code{ESTATUS}. En noviembre de 2026, \code{AGEB} y \code{MANZANA} pasan a llamarse \code{CVE_AGEB} y \code{CVE_MZA}, y se agrega \code{CVEGEO}, que las une con las claves de la entidad, el municipio y la localidad.
#'
#' \code{ID}, \code{D_LLAVE}, \code{LATITUD} y \code{LONGITUD} son números; las demás columnas son texto, y las claves geográficas conservan los ceros a la izquierda. Las coordenadas están en grados. Las celdas vacías, el texto \code{"NULL"} y las marcas \code{"N/A"}, \code{"No aplica"} y \code{"No aplicable"} se convierten en \code{NA}; \code{"NINGUNO"} y \code{"SN"} (sin número) se conservan. La razón social está vacía cuando el propietario es una persona física. \code{FECHA_ALTA} es el mes en que el establecimiento entró al directorio, no el de su apertura, y se escribe distinto según la edición.
#'
#' El estrato de personal ocupado (\code{PER_OCU}) tiene siete valores, de \code{"0 a 5 personas"} a \code{"251 y más personas"}; en 2010 y 2011 van en mayúsculas. En 2012, \code{NOMBRE_ACT} no trae el nombre de la clase, sino los del sector, el subsector, la rama y la subrama; en Jalisco, solo el del sector. En Guerrero, ese año, los nombres de la actividad y de los lugares y el estrato están vacíos: solo están sus claves (la del estrato es \code{EST_PEROCU}). También en 2012, el INEGI publicó con los títulos cambiados la extensión y el segundo teléfono en 30 entidades, y la latitud y la longitud en Jalisco: la función los corrige. Además, repone las letras con acento y las ñ que faltan (ver \code{\link{denue_mapas}}).
#'
#' @param year Año de la edición en formato numérico. Es obligatorio. Los años disponibles, desde 2010, se consultan con \code{bases_importinegi("denue_tablas")}: la lista se actualiza sin instalar otra versión del paquete.
#' @param mes Mes de la edición, con su nombre (\code{"noviembre"}) o su número (\code{11}). Es obligatorio de 2016 a 2022, en 2024 y en 2026, que tienen dos ediciones; en 2018 y 2024 se puede omitir si se indica \code{scian}. En un año que tenía una sola edición y recibe otra, sin \code{mes} se descarga la primera, con un aviso.
#' @param estado Entidad federativa. Acepta el nombre (\code{"Jalisco"}, \code{"Ciudad de México"}), la abreviatura (\code{"jal"}, \code{"cdmx"}) o la clave del INEGI (\code{14}, \code{"09"}), sin distinguir mayúsculas ni acentos, y varias entidades a la vez. \code{"nacional"} devuelve todo el país. Por omisión, \code{"Aguascalientes"}.
#' @param actividad Clave o claves de actividad económica del SCIAN, de 2 a 6 dígitos. Conserva los establecimientos cuya clave empieza con la que se pide: \code{"46"} es todo el comercio al por menor, y \code{"461110"}, solo las tiendas de abarrotes. Las manufacturas y los transportes se piden como los escribe el INEGI, \code{"31-33"} y \code{"48-49"}, o con una de sus claves. Por omisión, todas las actividades.
#' @param scian Año del clasificador de actividades, como \code{2018} o \code{2023}. Cada edición usa uno solo y, si se indica otro, la función se detiene. En 2018 y 2024, cuyas dos ediciones usan clasificadores distintos, también elige la edición. Por omisión, el de la edición.
#'
#' @examples
#'
#' # Consulta las ediciones disponibles, sin descargar nada
#' ediciones = bases_importinegi("denue_tablas")
#'
#' \dontrun{
#' # Descarga los establecimientos de Aguascalientes, la entidad por omisión
#' aguascalientes = denue_tablas(year = 2026, mes = "noviembre")
#'
#' # Descarga las tiendas de abarrotes de todo el país
#' abarrotes = denue_tablas(2026, "noviembre", estado = "nacional",
#'                         actividad = "461110")
#'
#' # Descarga los servicios educativos y los hospitales de dos entidades
#' servicios = denue_tablas(2026, "noviembre", estado = c("Colima", "Nayarit"),
#'                         actividad = c("61", "622"), scian = 2023)
#'
#' # Descarga la edición de 2024 que usa el SCIAN 2018, la de mayo
#' colima24 = denue_tablas(2024, estado = "Colima", scian = 2018)
#'
#' # Cuenta los establecimientos de cada municipio por estrato de personal
#' table(aguascalientes$MUNICIPIO, aguascalientes$PER_OCU)
#'
#' # Identifica los establecimientos de Colima que siguen en el directorio
#' colima26 = denue_tablas(2026, "noviembre", estado = "Colima")
#' siguen = merge(colima24, colima26, by = "ID")
#'
#' # Consulta la dirección de los archivos descargados
#' attr(servicios, "fuente")
#' }
#' @return Un data.frame con una fila por establecimiento. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{denue_mapas}} para descargar los mismos establecimientos como una capa de puntos. \code{\link{ce}} para los resultados de los Censos Económicos. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("denue")} explica las dos funciones con ejemplos.
#' @export
denue_tablas <- function(year, mes = NULL, estado = NULL, actividad = NULL, scian = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  denue_obtener(year, mes, estado, actividad, scian, formato = "csv")
}
