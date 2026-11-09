#!/bin/bash
# Compra blue y venta blue + $10 en coti/cambio; horario de Cordoba.
set -u
export PATH=/usr/local/bin:/usr/bin:/bin
export TZ=America/Argentina/Cordoba
export SDBF=/srv/sistema

task_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
log_dir="$task_dir/logs/dolarapi"
mkdir -p -- "$log_dir" || exit 1
log_file="$log_dir/$(date +%F).log"
exec >>"$log_file" 2>&1

# Tambien comprueba el horario si se ejecuta manualmente o cambia el cron.
day_num=$(date +%u)
clock_num=$(date +%H%M)
clock_num=$((10#$clock_num))
if (( day_num <= 5 )); then
    end_clock=1800
elif (( day_num == 6 )); then
    end_clock=1300
else
    exit 0
fi
if (( clock_num < 800 || clock_num > end_clock || clock_num % 10 != 0 )); then
    exit 0
fi

exec 9>"$log_dir/actualizacion.lock"
if ! flock -n 9; then
    printf '[%s] OMITIDO: ya existe una actualizacion en curso.\n' "$(date --iso-8601=seconds)"
    exit 0
fi
printf '[%s] INICIO compra blue / venta blue + $10 en coti y cambio\n' "$(date --iso-8601=seconds)"
"$task_dir/dolarapi" --actualizar-creditos
result=$?
printf '[%s] FIN codigo=%s\n' "$(date --iso-8601=seconds)" "$result"
exit "$result"
