
carred(.f.)

nuse("cartas\clicar.dbf",{},.t.,.t.)
dbgotop()
while !eof()
   xdni:= codigo
   //veo el seven de 30 dias
   if verseven(xdni)
      clicar->(nrlock())
      clicar->(dbdelete())
   endif
   skip
enddo
dbunlockall()
dbcommitall()
return

Function verseven(xDni)
local mdni,xsexo,rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)

cantseven:= iSeven(val(mdni),xsexo,date()-30,.t.,5)
if cantseven[1]<0
   //si hay error entonces considero lo peor,
   //que esta en el seven
   rta:= .t.
else
   if cantseven[1]+cantseven[2]>0
      rta:= .t.
   endif
endif
Return rta


Function rdni(x,xsexo)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{||xsexo:=sexo, DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
if !xsexo$"MF"
   xsexo:= nil
endif
return strzero(rdni,8)
