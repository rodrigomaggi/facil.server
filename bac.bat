:inicio
mac acbat
if errorlevel 10 goto pac
goto fin
:pac
call acbat
if errorlevel 215 goto fin
if errorlevel 200 goto inicio
:fin
