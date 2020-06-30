**********

Function BorraAux()
Local aDir:= Directory("?????0*.*")
aEval(aDir,{|aFile| if(et(aFile[3],aFile[4])>10800 ,FErase(lower(aFile[1])), nil) })
//borrar si pasaron 10800 segundos o 3 horas
//aEval(aDir,{|aFile| error(lower(aFile[1]),str(aFile[5])) })
Return

Function et(f,h) //elapsed time in seconds
local rta:= 0
local difdias:= (date()-f)*86400 //en segundos
if date()==f
   //diferencia de horas
   rta:= difhs(time(),h)
else
   if date()>f
      //sumar
      //horas desde h hasta el fin del dia
      //mas horas desde inicio del dia hasta time()
      //mas los dias intermedios (date()-f)-1
      rta:= difhs("24:00:00",h) + difhs(time(),"00:00:00") + (((date()-f)-1)*86400)
   else
      //idem anterior pero a la inversa      
      //sumar
      //horas desde time() hasta la media noche
      //horas desde la manana hasta h
      //mas dias intermedios
      rta:= -(difhs("24:00:00",time()) + difhs(h,"00:00:00") + (((f-date())-1)*86400))
   endif
endif
return rta

Function difhs(h1,h2)
local rta
local hmen
local hmay
local xsigno:= 1
local s1
local s2
if h1 == h2
   rta:= 0
else
   if h1 > h2
      hmen:= h2
      hmay:= h1
      xsigno:= 1
   else
      hmen:= h1
      hmay:= h2
      xsigno:= -1
   endif
   s1:= (val(substr(hmen,1,2))*3600) + (val(substr(hmen,4,2))*60) + val(substr(hmen,7,2))
   s2:= (val(substr(hmay,1,2))*3600) + (val(substr(hmay,4,2))*60) + val(substr(hmay,7,2))
   
   rta:= (s2 - s1) * xsigno     
   
endif
return rta
