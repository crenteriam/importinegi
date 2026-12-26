#!/usr/bin/env bash
# Comprueba que el sitio del paquete entrega el mismo registro que esta en el
# repositorio. Lo corre .github/workflows/publicar-registro.yaml despues de
# publicarlo; a mano, desde la carpeta raiz del paquete:
#
#   bash data-raw/comprobar_registro.sh [direccion] [intentos] [segundos entre intentos]
#
# Termina con error si, despues de todos los intentos, el sitio no lo entrega.
set -u
direccion="${1:-https://crenteriam.github.io/importinegi/registro/v1/registro.json}"
intentos="${2:-30}"
espera="${3:-20}"
propio="registro/v1/registro.json"
recibido="$(mktemp)"
trap 'rm -f "$recibido"' EXIT

fecha() {
  sed -n 's/^"fecha": "\(.*\)",$/\1/p' "$1" | head -n 1
}

for intento in $(seq 1 "$intentos"); do
  # El parametro evita la copia que el servidor conserva 10 minutos
  if curl --fail --silent --location --max-time 60 --output "$recibido" "${direccion}?intento=$(date +%s)" &&
    cmp --silent "$recibido" "$propio"; then
    echo "El sitio entrega el registro del $(fecha "$propio")."
    exit 0
  fi
  if [ "$intento" -lt "$intentos" ]; then
    sleep "$espera"
  fi
done

echo "El sitio todavia no entrega el registro del $(fecha "$propio")."
entregado="$(fecha "$recibido")"
echo "Entrega: ${entregado:-ninguno}"
exit 1
