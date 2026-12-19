# Genera data-raw/portabilidad_zips.R: los zip sinteticos de las pruebas de
# portabilidad (data-raw/portabilidad.R), en base64, como una lista de R.
#
#   python3 data-raw/portabilidad_zips.py data-raw/portabilidad_zips.R
#
# Cada variante contiene lo mismo (dos CSV, un DBF y una capa de un punto) con
# una rareza distinta en los nombres de sus archivos o en su estructura: las
# que se han visto en los zip del INEGI o las que cambian de un sistema
# operativo a otro.
import base64, io, struct, sys, zipfile

# Capa de un punto (06mun.shp y sus archivos), escrita con sf.
CAPA = {
    "shp": "AAAnCgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQOgDAAABAAAAmpmZmZn5WcBmZmZmZuYyQJqZmZmZ+VnAZmZmZmbmMkAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAEAAAAKAQAAAJqZmZmZ+VnAZmZmZmbmMkA=",
    "shx": "AAAnCgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAANugDAAABAAAAmpmZmZn5WcBmZmZmZuYyQJqZmZmZ+VnAZmZmZmbmMkAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAADIAAAAK",
    "dbf": "A34LHQEAAABhAKEAAAAAAAAAAAAAAAAAAAAAAAAAAABDVkVHRU8AAAAAAEMAAAAAUAAAAAAAAAAAAAAAAAAAAE5PTUdFTwAAAAAAQwAAAABQAAAAAAAAAAAAAAAAAAAADSAwNjAwMSAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIEFybWVyw61hICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgGg==",
    "cpg": "VVRGLTg=",
    "prj": "R0VPR0NTWyJHQ1NfV0dTXzE5ODQiLERBVFVNWyJEX1dHU18xOTg0IixTUEhFUk9JRFsiV0dTXzE5ODQiLDYzNzgxMzcuMCwyOTguMjU3MjIzNTYzXV0sUFJJTUVNWyJHcmVlbndpY2giLDAuMF0sVU5JVFsiRGVncmVlIiwwLjAxNzQ1MzI5MjUxOTk0MzNdXQ==",
}

def dbf_minimo():
    campo = b"FOLIO" + b"\x00" * 6 + b"C" + b"\x00" * 4 + bytes([5, 0]) + b"\x00" * 14
    cabecera = bytes([3, 124, 1, 1]) + struct.pack("<IHH", 2, 32 + 32 + 1, 1 + 5) + b"\x00" * 20
    return cabecera + campo + b"\x0d" + b" 00011" + b" 00012" + b"\x1a"

BASE = [
    ("conjunto_de_datos/tabla_cngmd2021.csv", b"clave,valor\n001,10\n002,20\n"),
    ("conjunto_de_datos/sdemt124.dbf", dbf_minimo()),
    ("catalogos/cat.csv", b"clave,nombre\n001,uno\n"),
] + [("capa/06mun." + e, base64.b64decode(CAPA[e])) for e in ("shp", "shx", "dbf", "prj", "cpg")]

class Info(zipfile.ZipInfo):
    """Entrada cuyo nombre se escribe con los bytes y la bandera que se indiquen."""
    crudo = b""
    con_bandera = False
    def _encodeFilenameFlags(self):
        return self.crudo, (self.flag_bits | 0x800) if self.con_bandera else (self.flag_bits & ~0x800)

def escribir(entradas, bandera_utf8=None, codificacion="utf-8", metodo=zipfile.ZIP_DEFLATED):
    """entradas: lista de (nombre str o bytes, datos[, metodo]). Devuelve los bytes del zip."""
    salida = io.BytesIO()
    with zipfile.ZipFile(salida, "w", metodo) as z:
        for entrada in entradas:
            nombre, datos = entrada[0], entrada[1]
            m = entrada[2] if len(entrada) > 2 else metodo
            info = Info("x", date_time=(2024, 1, 1, 0, 0, 0))
            info.compress_type = m
            info.create_system = 0
            if isinstance(nombre, bytes):
                crudo = nombre
            else:
                crudo = nombre.encode(codificacion)
            info.filename = crudo.decode("latin-1")
            info.crudo = crudo
            info.con_bandera = bool(bandera_utf8)
            z.writestr(info, datos)
    return salida.getvalue()

def con_prefijo(prefijo):
    return [(prefijo + n, d) for n, d in BASE]

zips = {}
zips["normal"] = escribir(BASE)
zips["barra"] = escribir([(n.replace("/", "\\"), d) for n, d in BASE])
acento = "Poblaci\u00f3n y a\u00f1o/"
zips["latin1"] = escribir(con_prefijo(acento), codificacion="cp1252")
zips["cp437"] = escribir(con_prefijo(acento), codificacion="cp437")
zips["utf8_bandera"] = escribir(con_prefijo(acento), bandera_utf8=True)
zips["utf8_sin_bandera"] = escribir(con_prefijo(acento), bandera_utf8=False)
zips["puntos"] = escribir(BASE + [("../fuera_importinegi.csv", b"fuera\n"), ("conjunto_de_datos/../../fuera2_importinegi.csv", b"fuera\n")])
largo = "/".join(["carpeta_con_un_nombre_largo_%02d_abcdefghijklmnopqrstuvwxyz" % i for i in range(6)]) + "/"
zips["largo"] = escribir(con_prefijo(largo))
zips["anidado"] = escribir([("06_colima.zip", zips["normal"]), ("con espacios y acent\u00f3s/interno.zip", zips["normal"], zipfile.ZIP_STORED)], bandera_utf8=True)
zips["colision"] = escribir(BASE + [("conjunto_de_datos/Tabla_cngmd2021.csv", b"clave,valor\nMAYUS,1\n")])
zips["reservado"] = escribir(BASE + [("conjunto_de_datos/aux.csv", b"a\n1\n"), ("conjunto_de_datos/con.csv", b"a\n1\n"), ("conjunto_de_datos/fin. ", b"a\n1\n")])

# Metodo 9 (Deflate64): se cambia el campo del metodo en el encabezado y en el
# indice del primer CSV. Los datos siguen en Deflate, pero R no lo intenta.
b = bytearray(zips["normal"])
i = b.find(b"PK\x03\x04"); b[i + 8:i + 10] = struct.pack("<H", 9)
j = b.find(b"PK\x01\x02"); b[j + 10:j + 12] = struct.pack("<H", 9)
zips["metodo9"] = bytes(b)

# zip64: los mismos archivos con las estructuras de un zip de mas de 4 GB.
viejo = (zipfile.ZIP64_LIMIT, zipfile.ZIP_FILECOUNT_LIMIT)
zipfile.ZIP64_LIMIT, zipfile.ZIP_FILECOUNT_LIMIT = 0, 0
try:
    zips["zip64"] = escribir(BASE)
finally:
    zipfile.ZIP64_LIMIT, zipfile.ZIP_FILECOUNT_LIMIT = viejo

with open(sys.argv[1], "w") as f:
    f.write("# Generado por data-raw/portabilidad_zips.py: no editar a mano.\nzips_sinteticos <- list(\n")
    partes = []
    for nombre, datos in zips.items():
        texto = base64.b64encode(datos).decode()
        trozos = [texto[i:i + 100] for i in range(0, len(texto), 100)]
        partes.append("  %s = paste0(\n    \"%s\"\n  )" % (nombre, "\",\n    \"".join(trozos)))
    f.write(",\n".join(partes) + "\n)\n")
for nombre, datos in zips.items():
    print("%-18s %6d bytes" % (nombre, len(datos)))
