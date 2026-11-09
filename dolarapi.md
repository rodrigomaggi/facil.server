# Consulta del dolar desde Harbour

Programa independiente que consulta DolarApi por HTTPS. Devuelve compra y
venta en pesos argentinos por USD, junto con `fechaActualizacion` tal como
la informa el proveedor. Las consultas normales no modifican bases DBF;
`--actualizar-creditos` sincroniza compra y venta en `coti.dbf` y `cambio.dbf`.

## Compilar y ejecutar

Requiere Harbour (`hbmk2`), el ejecutable `curl` en PATH y certificados CA
del sistema. No requiere el modulo Harbour `hbcurl` ni una clave de API.

```bash
bash dolarapi.hbl
./dolarapi                   # Todas las cotizaciones
./dolarapi oficial           # Oficial: compra y venta
./dolarapi blue
./dolarapi mep               # Alias de bolsa
./dolarapi ccl               # Alias de contadoconliqui
./dolarapi oficial --json    # Objeto JSON para otro proceso
./dolarapi --json            # Array JSON con todas
./dolarapi --help
```

Otras opciones: `mayorista`, `cripto`, `tarjeta`. La salida normal usa
formato argentino (por ejemplo `1.520,00`); el JSON conserva los numeros
del proveedor. `Z` en la fecha indica UTC. Una compra nula se muestra `N/D`.

## Errores y disponibilidad

Codigos de salida: `0` correcto, `1` error de consulta o respuesta,
`2` argumentos incorrectos. Los errores salen por stderr. El tiempo maximo
es de 10 segundos para conectar y 25 segundos para la consulta completa.
curl verifica TLS; el programa no usa datos almacenados como reemplazo.
Revise siempre la fecha de actualizacion: descargar hoy no implica que
la cotizacion haya sido actualizada hoy.

## Regla de compra y venta

```bash
./dolarapi --credito                # Vista previa sin guardar
./dolarapi --actualizar-creditos    # Sincronizar coti.dbf y cambio.dbf
```

| Base y campos | Valor |
| --- | --- |
| `coti.CD` | Blue comprador, sin margen |
| `coti.VD` | Blue vendedor + $10 |
| `cambio.AC_DXP`, `EC_DXP` | Blue comprador, sin margen |
| `cambio.AV_DXP`, `EV_DXP`, `AV_DXP_CER`, `EV_DXP_CER` | Blue vendedor + $10 |

El margen es de diez pesos por USD, no diez por ciento. Por ejemplo,
blue compra $1.545 y venta $1.565 producen compra $1.545 y venta $1.575.
Ambas bases se buscan en `SDBF` o, si no esta definido, en `/srv/sistema`.
Se exige que existan y tengan un unico registro activo cada una.

Se bloquean ambas bases con DBFNTX y se validan todos los campos antes
de escribir. Si falta un precio, compra supera a venta, falla un bloqueo
o algun campo bajaria mas del 10% respecto de su propio valor vigente,
se rechaza la actualizacion completa. Una baja exacta del 10% se admite.
El control es respecto de la actualizacion anterior, no del inicio del dia.

Se crea una copia `*.dbf.antes-blue-*.bak` de cada base con cambios, antes
de escribir la primera. Ante un error detectado durante la escritura se
intenta restaurar los campos anteriores y se informa cualquier fallo.
Las dos DBF no constituyen una transaccion resistente a cortes del proceso;
las copias permiten recuperar los valores ante una interrupcion abrupta.
Si no hay cambios, no reescribe ni genera otra copia.

No modifica factores de bonos/otras monedas, `cotifec.dbf` ni las
cotizaciones historicas de creditos y recibos. El cierre existente sigue
guardando el vendedor en `cotifec`. Cada ejecucion vuelve a consultar la API.

## Actualizacion programada

`dolarapi_cron.conf` define, en hora de America/Argentina/Cordoba:

- Lunes a viernes: cada 10 minutos entre 08:00 y 18:00 inclusive.
- Sabados: cada 10 minutos entre 08:00 y 13:00 inclusive.
- Domingos: sin ejecuciones.

`python3 instalar_dolarapi_cron.py` instala o reemplaza solo el bloque
identificado de dolarapi en el crontab del usuario. Conserva las demas
tareas y guarda una copia previa en `logs/dolarapi/crontab-antes-*.txt`.

`dolarapi_cron.sh` fija `SDBF=/srv/sistema`, comprueba tambien el horario
y usa `flock` para evitar dos ejecuciones simultaneas. Registra consulta,
resultado y errores en `logs/dolarapi/AAAA-MM-DD.log`. Si se rechaza una
baja mayor al 10%, el mensaje contiene anterior, propuesta y minimo.

El cron utiliza el horario del servidor, que debe ser
America/Argentina/Cordoba. Si cambia, hay que revisar la programacion.

## Otras bases relacionadas

- `cambio.dbf`: parametros de conversion en forma de pago. Se sincronizan
  las compras y ventas de dolar/peso segun la tabla anterior. La opcion
  manual `CambMon()` tambien escribe parametros (`varios.prg:3325-3350`);
  la proxima ejecucion automatica vuelve a aplicar la regla configurada.
- `cotifec.dbf`: historico diario contable; `tcred.prg:143-154` guarda el
  vendedor al cierre/traspaso y utiliza la cotizacion del dia anterior.
- `mae_cred.COTIZA` y `rec_fac.COTIZA`: cotizaciones de operaciones ya
  registradas, no configuracion global para actualizar cada diez minutos.
- `cambio2.dbf` y `cot_dola.dbf`: archivos antiguos; no se usan como fuente
  del circuito de creditos revisado. No deben sincronizarse por su nombre.

## Fuente

- API: <https://dolarapi.com/v1/dolares>
- Documentacion: <https://dolarapi.com/docs/argentina/operations/get-dolares>

DolarApi es un agregador de fuentes publicas como Ambito y DolarHoy.
No es un servicio oficial del BCRA. La etiqueta `oficial` identifica el
tipo de cotizacion, no el caracter institucional del proveedor.
