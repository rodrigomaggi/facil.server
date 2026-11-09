#!/usr/bin/env python3
"""Instala el bloque de cron preservando las tareas existentes y una copia previa."""
from datetime import datetime
from pathlib import Path
import subprocess

root = Path(__file__).resolve().parent
begin = "# BEGIN DOLARAPI CREDITOS"
end = "# END DOLARAPI CREDITOS"
result = subprocess.run(["crontab", "-l"], text=True, capture_output=True)
if result.returncode:
    if "no crontab for" not in result.stderr.lower():
        raise SystemExit("No se pudo leer el crontab: " + result.stderr.strip())
    current = ""
else:
    current = result.stdout

if current.count(begin) != current.count(end) or current.count(begin) > 1:
    raise SystemExit("Bloque de dolarapi ambiguo o incompleto; no se modifica el cron.")
if begin in current:
    start = current.index(begin)
    stop = current.index(end, start) + len(end)
    remaining = current[:start] + current[stop:].lstrip("\n")
else:
    remaining = current
block = (root / "dolarapi_cron.conf").read_text()
proposed = remaining.rstrip("\n") + "\n\n" + block
if proposed == current:
    print("El cron ya contiene esta configuracion.")
    raise SystemExit(0)
backup_dir = root / "logs" / "dolarapi"
backup_dir.mkdir(parents=True, exist_ok=True)
stamp = datetime.now().strftime("%Y%m%d-%H%M%S-%f")
backup = backup_dir / ("crontab-antes-" + stamp + ".txt")
backup.write_text(current)
latest = subprocess.run(["crontab", "-l"], text=True, capture_output=True)
if latest.returncode != result.returncode or latest.stdout != result.stdout:
    raise SystemExit("El crontab cambio durante la preparacion; reintente.")
subprocess.run(["crontab", "-"], input=proposed, text=True, check=True)
verify = subprocess.run(["crontab", "-l"], text=True, capture_output=True, check=True)
if verify.stdout != proposed:
    raise SystemExit("La verificacion del crontab no coincide; revise " + str(backup))
print("Cron instalado y verificado. Copia previa:", backup)
