
Function GetPrn(p)
local rta:= ""
p:= upper(padr(p,8))
if puertos->(dbSeek(p,.f.))
   if getenv("SUC")=="4"
      rta:= alltrim(puertos->queue4)
   else     
      rta:= alltrim(puertos->queue) 
   endif
endif
return alltrim(rta)
