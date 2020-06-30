@echo off
be cls
Pkzip c:\respaldo\dbf.zip  -= -PR -u *.dbf
if errorlevel 1 goto Salir
Pkzip c:\respaldo\ntx.zip  -= -PR -u *.ntx
if errorlevel 1 goto Salir
Pkzip c:\respaldo\exe.zip  -= -PR -u fama.exe
ctrldsk1
if ERRORLEVEL 3 GOTO NOZIP
if ERRORLEVEL 2 GOTO CREA_2
if ERRORLEVEL 1 GOTO CREA_1
if ERRORLEVEL 0 GOTO NO_CREA
:CREA_2
D:
CD\
MD RESPALDO
:CREA_1
D:
CD\RESPALDO
MD %FEC1%
:NO_CREA
D:
CD\RESPALDO\%FEC1%
echo.
@Echo                       ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
@Echo                       ³  respaldando en ZIP Drive  ³
@Echo                       ³  ........................  ³
@Echo                       ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ
echo.
COPY C:\RESPALDO\DBF.ZIP PRBASES.ZIP
CD\
F:
ctrlres1
if ERRORLEVEL 1 GOTO SALIR
if ERRORLEVEL 0 GOTO FINZIP
:NOZIP
echo.
@Echo                       ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
@Echo                       ³    NO SE RESPALDO EN ZIP   ³
@Echo                       ³  ........................  ³
@Echo                       ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ
echo.
:FINZIP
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
clearkey
pause
be cls
