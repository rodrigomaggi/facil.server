@echo off
Ab cls
@Echo              ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
@Echo              ³           Procesos de Respaldo                ³
@Echo              ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´
@Echo              ³  Este proceso resguardar  todos sus archivos  ³
@Echo              ³ en cinta, para ello insertar la cinta que     ³
@Echo              ³ corresponda en la unidad de tape backup.      ³
@Echo              ³  Se trata de un respaldo total incremental por³
@Echo              ³ lo que se debe verificar que no se llene el   ³
@Echo              ³ cartucho.                                     ³
@Echo              ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ
clearkey
ab pregunta "                         Desea continuar (S/N)?" NS Def=N brillo ROJO
if errorlevel 2 goto Respa
Goto salir
:respa
echo.
echo.
clearkey
ab pregunta " COLOQUE LA CINTA ADECUADA EN LA UNIDAD DE CINTA, CONTINUA? (S/N)?" NS Def=S brillo Rojo
if errorlevel 2 goto respa3
goto salir
:respa3
ab cls
ab filacol 2 5 "(ARCHIVOS COMPRIMIDOS)" verde
ab filacol 4 5 "Procesando backup en cinta" brillo amarillo
ab filacol 6 1 " " blanco
tape backup f:\sistema\prbases.zip /a  /b="badproc.log" /-j /-m /-r /t="Fama S.R.L. DBF's (append,full,zipped)"
if errorlevel 1 goto salir
del f:\sistema\prbases.zip
echo.
@Echo                       ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
@Echo                       ³  Procesos de Respaldos     ³
@Echo                       ³  finalizado con ‚xito!!!   ³
@Echo                       ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ
echo.
Goto fin

:SALIR
echo.
@Echo                       ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
@Echo                       ³   Procesos de Respaldos    ³
@Echo                       ³       no concluido!!!      ³
@Echo                       ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ
echo.
:FIN
echo.
echo ATENCION: RETIRE CINTA DE RESPALDO DE FAMA S.R.L. DE LA UNIDAD
clearkey
pause
