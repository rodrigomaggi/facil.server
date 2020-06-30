/*
programa para verificar DISCONN.OBJ
*/
? "abro archivo y conexion"
dbusearea(.t.,,"archi.dbf",,.t.)
dbedit()
inkey(0)
? "cierro archivo"
close data
? "chequeo en server si se cerro la conexion. presiono una tecla para cont."
inkey(0)
return
