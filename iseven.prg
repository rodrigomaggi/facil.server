//#include "scope.ch"
#include "print.ch"
#include "inkey.ch"
#include "getmemo.ch"

Function hseven(xdni,xsexo,ptope)
local rta:= {0,0,0,0}
return rta

Function iseven(xdni,xsexo,pTope,sinerror,timeout,forzado,nostop,fechist,prio,mrta,frta)
local rta:= {0,0,0,0}
return rta 

Function leerxmlcr(f)
local arta:= {}
local buff:= ""
local xpos
local var
local fin:= .f.
local xreporte
buff:= memoread(f)
xpos:= at("[0]",buff)
if xpos>0
   buff:= substr(buff,xpos+7)
   aAdd(aRta,val(left(buff,2)))
   xpos:= at("[1]",buff)
   if xpos>0
      buff:= substr(buff,xpos+7)
      aAdd(aRta,val(left(buff,2)))
   else
      aRta:= {}
   endif
endif
return arta

Function isevenfc(xdni,xsexo,pTope,sinerror,timeout,forzado,nostop,fechist,prio,mrta,frta)
//nota solo usamos en este modulo xdni,xsexo,fechist... 
//y hasta prio estan todos por compatibilidad
local rta:= {0,0,0,0}
return rta

Function leerxml(f)
local arta:= {}
local buff:= ""
local xpos
local var
local fin:= .f.
local xreporte
buff:= memoread(f)
xpos:= at("<soap:Body>",buff)
if xpos>0
   buff:= substr(buff,xpos+11)
   xpos:= at("xmlns",buff)   
   if xpos>0
      xreporte:= "</"+substr(buff,2,xpos-3)+">"
      xpos:= at("><",buff)   
      if xpos>0
         buff:= substr(buff,xpos+1)
         while !fin
            xpos:= at(">",buff)   
            if xpos>0
               var:= left(buff,xpos)
               buff:= substr(buff,xpos+1)	 
               xpos:= at("</"+substr(var,2),buff)   
               if xpos>0
   	          valor:= left(buff,xpos-1)
	          aAdd(arta,{var,valor})
                  buff:= substr(buff,xpos+1+len(var))	 
	          if left(buff,len(xreporte))==xreporte
	             fin:= .t.
	          endif
	       else
	          fin:= .t.
	       endif
	    else
	       fin:= .t.
            endif
         enddo
      endif
   endif
endif
return arta

Function reSeven()
local xBuscar:= ""
local rta:= {0,0,0,0}
return rta
