//#include "scope.ch"
#include "print.ch"
#include "inkey.ch"
#include "getmemo.ch"

Function hseven(xdni,xsexo,ptope)
local rta:= {0,0,0,0}
local i
local xcontrol
local auxtime:= seconds()
local afile
local condatos:= .f.
ifnil(@ptope,date())
if xsexo==nil
   condatos:= .f.
   xsexo:= "M"
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if afile[1,3]<ptope
         __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" M")
      endif
   else
      __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" M")
   endif
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      aXML:= leerxmlcr("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if !empty(aXML)
         rta[1]:= aXML[1]
	 rta[3]:= aXML[2]
	 xcontrol++
      else
         ferase("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")      
      endif
   endif
   if xcontrol==1
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      iseven->cant:= rta[1]
      iseven->Cant1813:= rta[3]
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
      condatos:= .t.
   endif

   xsexo:= "F"
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if afile[1,3]<ptope
         __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" F")
      endif
   else
      __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" F")
   endif
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      aXML:= leerxmlcr("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if !empty(aXML)
         rta[2]:= aXML[1]
	 rta[4]:= aXML[2]
	 xcontrol++
      else
         ferase("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")      
      endif
   endif
   if xcontrol==1
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      iseven->cant:= rta[2]
      iseven->Cant1813:= rta[4]
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
      condatos:= .t.
   endif
   if !condatos
      rta[1]:= -1
      rta[2]:= 0
      rta[3]:= 0
      rta[4]:= 0
   endif
   xsexo:= nil
else
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if afile[1,3]<ptope
         __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" "+xsexo)
      endif
   else
      __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" "+xsexo)
   endif
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      aXML:= leerxmlcr("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if !empty(aXML)
         if xsexo=="M"
            rta[1]:= aXML[1]
   	    rta[3]:= aXML[2]
	 else
            rta[2]:= aXML[1]
   	    rta[4]:= aXML[2]
	 endif
	 xcontrol++
      else
         ferase("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")      
      endif
   endif
   if xcontrol==1
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      if xsexo=="M"
         iseven->cant:= rta[1]
         iseven->Cant1813:= rta[3]
      else
         iseven->cant:= rta[2]
         iseven->Cant1813:= rta[4]
      endif
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
   else
      rta[1]:= -1
      rta[2]:= 0
      rta[3]:= 0
      rta[4]:= 0
   endif
endif
return rta

Function iseven(xdni,xsexo,pTope,sinerror,timeout,forzado,nostop,fechist,prio,mrta,frta)
//nota solo usamos en este modulo xdni,xsexo
//y hasta prio estan todos por compatibilidad
local rta:= {0,0,0,0}
local i
local xcontrol
local auxtime:= seconds()
local afile
local condatos:= .f.
local internet:= .t. //falso no  hay internet
if !internet
   rta[1]:= -1
   rta[2]:= 0
   rta[3]:= 0
   rta[4]:= 0
   return rta
endif
fechist:= mydate()
mrta:= nil
frta:= nil
if xsexo==nil
   condatos:= .f.
   xsexo:= "M"
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if afile[1,3]<date()
         __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" M")
      else
         if afile[1,3]==date() .and. tton(time())>tton(afile[1,4])+4 //+0.15 
	    //30/11/17 ahora son 4 hs antes 15 minutos
            //si hay un archivo y es de hoy si ya pasaron 15 minutos volver a chequear
            __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" M")	    
         endif      
      endif
   else
      __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" M")
   endif
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      aXML:= leerxmlcr("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if !empty(aXML)
         rta[1]:= aXML[1]
	 rta[3]:= aXML[2]
	 xcontrol++
      else
         ferase("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")      
      endif
   endif
   if xcontrol==1
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      iseven->cant:= rta[1]
      iseven->Cant1813:= rta[3]
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
      condatos:= .t.
   endif

   xsexo:= "F"
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if afile[1,3]<date()
         __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" F")
      else
         if afile[1,3]==date() .and. tton(time())>tton(afile[1,4])+4 //+0.15
	    //si hay un archivo y es de hoy si ya pasaron 4 horas volver a chequear
            __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" F")	    
	 endif      
      endif
   else
      __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" F")
   endif
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      aXML:= leerxmlcr("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if !empty(aXML)
         rta[2]:= aXML[1]
	 rta[4]:= aXML[2]
	 xcontrol++
      else
         ferase("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")      
      endif
   endif
   if xcontrol==1
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      iseven->cant:= rta[2]
      iseven->Cant1813:= rta[4]
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
      condatos:= .t.
   endif
   if !condatos
      rta[1]:= -1
      rta[2]:= 0
      rta[3]:= 0
      rta[4]:= 0
   endif
   xsexo:= nil
else
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if afile[1,3]<date()
         __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" "+xsexo)
      else
         if afile[1,3]==date() .and. tton(time())>tton(afile[1,4])+4 //+0.15
	    //si hay un archivo y es de hoy si ya pasaron 4 horas volver a chequear
            __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" "+xsexo)
	 endif      
      endif
   else
      __run("/srv/sistema/sevencr.sh "+strzero(xdni,8)+" "+xsexo)
   endif
   if file("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      aXML:= leerxmlcr("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")
      if !empty(aXML)
         if xsexo=="M"
            rta[1]:= aXML[1]
   	    rta[3]:= aXML[2]
	 else
            rta[2]:= aXML[1]
   	    rta[4]:= aXML[2]
	 endif
	 xcontrol++
      else
         ferase("/srv/sistema/svn/"+xsexo+strzero(xdni,8)+".xml")      
      endif
   endif
   if xcontrol==1
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      if xsexo=="M"
         iseven->cant:= rta[1]
         iseven->Cant1813:= rta[3]
      else
         iseven->cant:= rta[2]
         iseven->Cant1813:= rta[4]
      endif
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
   else
      rta[1]:= -1
      rta[2]:= 0
      rta[3]:= 0
      rta[4]:= 0
   endif
endif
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
local i
local xcontrol
local auxtime:= seconds()
local afile
local condatos:= .f.
fechist:= mydate()
mrta:= nil
frta:= nil
if xsexo==nil
   condatos:= .f.
   xsexo:= "M"
   if file("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      if afile[1,3]<date()
         __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" M")
      else
         if afile[1,3]==date() .and. tton(time())>tton(afile[1,4])+4 //+0.15
	    //si hay un archivo y es de hoy si ya pasaron 4 horas (antes 15 minutos volver a chequear
            __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" M")
	 endif      
      endif
   else
      __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" M")
   endif
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      aXML:= leerxml("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      mrta:= aclone(aXML)
      for i:= 1 to len(aXML)
         if aXML[i,1]=="<MorosidadVigente>"
            rta[1]:= val(aXML[i,2])
	    xcontrol++
         endif
         if aXML[i,1]=="<MorosidadVigenteDelAdherente>"
            rta[3]:= val(aXML[i,2])
	    xcontrol++
         endif
      endfor
   endif
   if xcontrol==2
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      iseven->cant:= rta[1]
      iseven->Cant1813:= rta[3]
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
      condatos:= .t.
   endif

   xsexo:= "F"
   if file("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      if afile[1,3]<date()
         __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" F")
      else
         if afile[1,3]==date() .and. tton(time())>tton(afile[1,4])+4 //+0.15
	    //si hay un archivo y es de hoy si ya pasaron 4 horas antes 15 minutos volver a chequear
            __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" F")
	 endif      
      endif
   else
      __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" F")
   endif
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      aXML:= leerxml("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      frta:= aclone(aXML)
      for i:= 1 to len(aXML)
         if aXML[i,1]=="<MorosidadVigente>"
            rta[2]:= val(aXML[i,2])
	    xcontrol++
         endif
         if aXML[i,1]=="<MorosidadVigenteDelAdherente>"
            rta[4]:= val(aXML[i,2])
	    xcontrol++
         endif
      endfor
   endif
   if xcontrol==2
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      iseven->cant:= rta[2]
      iseven->Cant1813:= rta[4]
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
      condatos:= .t.
   endif
   if !condatos
      rta[1]:= -1
      rta[2]:= 0
      rta[3]:= 0
      rta[4]:= 0
   endif
   xsexo:= nil
else
   xcontrol:= 0
   if file("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      afile:= Directory("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      if afile[1,3]<date()
         __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" "+xsexo)
      else
         if afile[1,3]==date() .and. tton(time())>tton(afile[1,4])+4 //+0.15
	    //si hay un archivo y es de hoy si ya pasaron 4 horas antes 15 minutos volver a chequear
            __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" "+xsexo)
	 endif      
      endif
   else
      __run("/srv/sistema/seven.sh "+alltrim(str(xdni,8))+" "+xsexo)
   endif
   if file("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      aXML:= leerxml("/srv/sistema/svn/"+xsexo+alltrim(str(xdni,8))+".xml")
      if xsexo=="M"
         mrta:= aclone(aXML)
      else
         frta:= aclone(aXML)
      endif
      for i:= 1 to len(aXML)
         if aXML[i,1]=="<MorosidadVigente>"
	    if xsexo=="M"
	       rta[1]:= val(aXML[i,2])
               xcontrol++
	    else
	       rta[2]:= val(aXML[i,2])
               xcontrol++
	    endif
         endif
         if aXML[i,1]=="<MorosidadVigenteDelAdherente>"
	    if xsexo=="M"
	       rta[3]:= val(aXML[i,2])
               xcontrol++
	    else
	       rta[4]:= val(aXML[i,2])
               xcontrol++
	    endif
         endif
      endfor
   endif
   if xcontrol==2
      iseven->(ndbappend())
      iseven->dni:= strzero(xdni,8)
      iseven->sexo:= xsexo
      if xsexo=="M"
         iseven->cant:= rta[1]
         iseven->Cant1813:= rta[3]
      else
         iseven->cant:= rta[2]
         iseven->Cant1813:= rta[4]
      endif
      iseven->fecha:= myDate()
      iseven->hora:= time()
      iseven->time:= seconds()-(auxtime)
   else
      rta[1]:= -1
      rta[2]:= 0
      rta[3]:= 0
      rta[4]:= 0
   endif
endif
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

Function viSeven(xdni,xsexo,pTope,sinerror,timeout,forzado,nostop,fechist,prio)
local xBuscar:= ""
local rta:= {0,0,0,0}
local dirtmp:= "/datos/iseven/temp/"
local dirprio:= "/datos/iseven/prio/"
local dirIn:= "/datos/iseven/in/"
local dirOut:= "/datos/iseven/out/"
local nombArch:= ""
local fh
local fl
local ft
local xpos
local merror:= ""
local nerror:= 0
local xerror:= .f.
local xcantm:= 0
local xcantf:= 0
local pcantm:= 0
local pcantf:= 0
local topesec:= 10
local auxtime:= 0
local xt:= 0
local xtope:= myDate()-4 //consultar seven con diferencia de cuatro dias
local xtecla
local xB
local auxbuscar
fechist:= ctod("")
ifnil(@prio,.t.)
if prio
   dirtmp:= dirprio
endif
ifnil(@forzado,.f.)
ifnil(@nostop,.f.)
if file("moroso")
   //buscar en archivo de morosos del seven
   xcantm:= 0
   xcantf:= 0
   pcantm:= 0
   pcantf:= 0
   fechist:= mydate()
   if moroso->(dbseek(strzero(xdni,8),.f.))
      while moroso->(!eof() .and. doc==strzero(xdni))
         if moroso->sexo=="M"
            xcantm ++
            if moroso->adh == "1813"
               pcantm ++
            endif
         else
            xcantf ++
            if moroso->adh == "1813"
               pcantf ++
            endif
         endif
         moroso->(dbskip())
      enddo
   endif
   if xSexo==Nil
      //buscar cantidad de femenino y masculino
      rta[1] := xcantm
      rta[2] := xcantf
      rta[3] := pcantm
      rta[4] := pcantf
   else
      //buscar sexo que corresponda
      if xSexo=="M"
         rta[1] := xcantm
         rta[3] := pcantm
      else
         rta[2] := xcantf
         rta[4] := pcantf
      endif
   endif
   return rta
endif
hayinternet:= !file("nointer")
if day(myDate())<=7 //si estoy en los primeros dias del mes la fecha tope es
   xtope:= fstday(myDate()) //el primero de mes
endif
if ptope<>nil
   xtope:= ptope
endif
//xtope:= myDate() //agregado 22/01/2003
if timeout<>nil
   topesec:= timeout
endif
if sinerror==nil
   sinerror:= .f.
endif
if !hayinternet
   forzado:= .f.
   xtope:= ctod("")
endif
if !sinerror
   mendesde("consultando seven")
endif
if xSexo==nil
   if forzado
      xBuscar:= "MF"
   else
      iSeven->(dbSetOrder(1))
      if iSeven->(dbSeek(strzero(xdni,8)+"M",.f.,.t.))
         if iSeven->fecha<xtope
            xBuscar+= "M"
         else
            rta[1]+= iSeven->Cant
            rta[3]+= iSeven->Cant1813
            fechist:= iseven->fecha
         endif
      else
         xBuscar+= "M"
      endif
      iSeven->(dbSetOrder(1))
      if iSeven->(dbSeek(strzero(xdni,8)+"F",.f.,.t.))
         if iSeven->fecha<xtope
            xBuscar+= "F"
         else
            rta[2]+= iSeven->Cant
            rta[4]+= iSeven->Cant1813
            fechist:= max(iseven->fecha,fechist)
         endif
      else
         xBuscar+= "F"
      endif
   endif
else
   if forzado
      xBuscar+= xSexo
   else
      iSeven->(dbSetOrder(1))
      if iSeven->(dbSeek(strzero(xdni,8)+xSexo,.f.,.t.))
         if iSeven->fecha<xtope
            xBuscar+= xSexo
         else
            rta[if(xsexo=="M",1,2)]+= iSeven->Cant
            rta[if(xsexo=="M",3,4)]+= iSeven->Cant1813
            fechist:= iseven->fecha
         endif
      else
         xBuscar+= xSexo
      endif
   endif
endif
if hayinternet .and. !empty(xBuscar)
   if empty(fechist)
      fechist:= myDate()
   endif
   xcantm:= 0
   xcantf:= 0
   pcantm:= 0
   pcantf:= 0
   auxBuscar:= xBuscar
   xBuscar:= ""
   For xB := 1 to len(auxBuscar)
      xBuscar:= substr(auxbuscar,xB,1)
      while .t.
         //nombArch:= alltrim(lnetname())
         //nombArch:= nombArch+right(strtran(time(),":",""),8-len(nombarch))+".TXT"
	 //ver si hay prioritarios
	 if !prio
	    //ver si no hay archivos en la carpeta de prioritarios
	    //si hay esperar 30 segundos
            pauxtime:= seconds()+30
	    while .t.
               if seconds()>pauxtime
	          exit
	       endif
  	       aaa:= directory(dirprio)
	       if len(aaa)==0
	          exit
	       else
	          //ver si los archivos son de hace mas de 5 min borrarlos 
		  for q:= 1 to len(aaa)
                     if aaa[q,3]<>myDate()
		        //borrar
			ferase(dirprio+aaa[q,1])
		     else
                        if aaa[q,3]==myDate()
                           if tton(time())>tton(aaa[q,4])+0.05
  		              //borrar
			      ferase(dirprio+aaa[q,1])
			   endif
			endif
		     endif
		  endfor	
	       endif
	    enddo	    
	 else
	    //crear un archivo en el prio para bloquear al proceso no prioritario
            bfh:= fCreate(dirprio+"bloquear")
            if bfh>0
	       fclose(bfh)
               __run("chmod 777 "+dirprio+"bloquear")
            endif	    
	 endif
	 //fin de ver si hay archivos prioritaros
         nseven->(dbGoTop())
         nseven->(nrlock())
	 if prio
	    ferase(dirprio+"bloquear")
	 endif
         nombArch:= strzero(nseven->infonum,8)+".txt"
         nseven->infonum:= nseven->infonum+1
         if !sinerror
            Say(padc("VERIFICANDO ARCHIVO "+NOMBARCH,78),1,1)
         endif
         auxtime:= seconds()+topesec
         while file(dirTMP+nombArch)
            if seconds()>auxtime
               xerror:= .t.
               nerror:= 1
               mError:= "archivo de entrada "+nombarch+" ya existe!!!"
               exit
            endif
            if !sinerror
               Say(padc("ARCHIVO "+NOMBARCH+"YA EXISTE - ESPERANDO QUE SE BORRE",78),1,1)
            endif
         enddo
         if xerror
            exit
         endif
         if !sinerror
            Say(padc("CREANDO ARCHIVO "+NOMBARCH,78),1,1)
         endif
         while .t.
            fh:= fCreate(dirTMP+nombArch)
            if fh>0
               __run("chmod 777 "+dirTMP+nombArch)
               exit
            endif
            if seconds()>auxtime
               nerror:= 2  //timeout por archivo de entrada
               mError:= "error "+str(ferror(),2)+" al crear archivo "+nombarch
               xerror:= .t.
               exit
            endif
            if !sinerror
               Say(padc("NO SE PUEDE CREAR ARCHIVO "+NOMBARCH+" ERROR Nº "+STR(ferror(),2),78),1,1)
            endif
         enddo
         if xerror
            exit
         endif
         if "M"$xBuscar
            fWrite(fh,strzero(xdni,8)+"M"+chr(13)+chr(10))
         endif
         if "F"$xBuscar
            fWrite(fh,strzero(xdni,8)+"F"+chr(13)+chr(10))
         endif
         fClose(fh)
         //copiar archivo temporal a directorio de entrada
	 if !prio
	    //ver si no hay archivos en la carpeta de prioritarios
	    //si hay esperar 30 segundos
            pauxtime:= seconds()+30
	    while .t.
               if seconds()>pauxtime
	          exit
	       endif
  	       aaa:= directory(dirprio)
	       if len(aaa)==0
	          exit
	       else
	          //ver si los archivos son de hace mas de 5 min borrarlos 
		  for q:= 1 to len(aaa)
                     if aaa[q,3]<>myDate()
		        //borrar
			ferase(dirprio+aaa[q,1])
		     else
                        if aaa[q,3]==myDate()
                           if tton(time())>tton(aaa[q,4])+0.05
  		              //borrar
			      ferase(dirprio+aaa[q,1])
			   endif
			endif
		     endif
		  endfor	
	       endif
	    enddo	    
	 endif
         copy file (dirtmp+nombarch) to (dirin+nombarch)
         ferase(dirtmp+nombarch)
         if !sinerror
            Say(padc("ESPERANDO PROCESO ARCHIVO "+NOMBARCH,78),1,1)
         endif
         while file(dirin+nombArch)
            if seconds()>auxtime
               xerror:= .t.
               nerror:= 3  //timeout por archivo de entrada
               mError:= "archivo de entrada "+nombarch+" aun existe"
               fErase(dirin+nombArch)
               exit
            endif
            if !sinerror
               Say(padc("ESPERANDO PROCESO ARCHIVO "+NOMBARCH,78),1,1)
            endif
         enddo
         if xerror
            exit
         endif
         if !sinerror
            Say(padc("ESPERANDO ARCHIVO DE SALIDA "+NOMBARCH,78),1,1)
         endif
         while !file(dirOut+nombArch)
            if seconds()>auxtime
               xerror:= .t.
               nerror:= 4  //timeout por archivo de salida
               mError:= "archivo de salida "+nombarch+" no existe!!!"
               exit
            endif
            if !sinerror
               Say(padc("ESPERANDO ARCHIVO DE SALIDA "+NOMBARCH,78),1,1)
            endif
         enddo
         if xerror
            exit
         endif
         if !sinerror
            Say(padc("ABRIENDO ARCHIVO DE SALIDA "+NOMBARCH,78),1,1)
         endif
         xt:= seconds()+0.20
         while seconds()<xt
            if !sinerror
               Say(padc("ABRIENDO ARCHIVO DE SALIDA "+NOMBARCH+alltrim(str(seconds())),78),1,1)
            endif
         enddo
         fh:= 0
         while fh==0
            fh:= FOpen(dirOut+nombArch,16) //MODO EXCLUSIVO
            if seconds()>auxtime
               xerror:= .t.
               nerror:= 5  //timeout por archivo de salida
               mError:= "error "+str(ferror(),2)+" al abrir archivo de salida "+nombarch
               exit
            endif
            if !sinerror
               Say(padc("ABRIENDO ARCHIVO DE SALIDA "+NOMBARCH+" ERROR Nº "+STR(ferror(),2),78),1,1)
            endif
         enddo
         if xerror
            exit
         endif
         if !sinerror
            Say(padc("LEYENDO ARCHIVO DE SALIDA "+NOMBARCH,78),1,1)
         endif
         fl:= FSeek(fh,0,2)
         FSeek(fh,0,0)
         ft:= Space(fl)
         if FRead(fh,@ft,fl)==fl .and. fl>=13
            fClose(fh)
            //fErase(dirOut+nombArch)
            if !sinerror
               Say(padc(ft,78),1,1)
            endif
            xpos:= 1
            While xpos <= fl
               if !sinerror
                  Say(padc(str(xpos,3)+" "+substr(ft,xpos),78),1,1)
               endif
               if strzero(xdni,8) <> substr(ft,xpos,8)
                  xerror:= .t.
                  nerror:= 6  //error en archivo de respuestas
                  mError:= "error de lectura de datos en archivo "+nombarch
                  exit
               endif
               xpos+= 8
               if !substr(ft,xpos,1)$"MF" .or. substr(ft,xpos,1)<>xBuscar
                  xerror:= .t.
                  nerror:= 7  //error en archivo de respuestas
                  mError:= "error de lectura de datos (sexo) en archivo "+nombarch
                  exit
               else
                  if substr(ft,xpos+1,5)=="ERROR"
                     xerror:= .t.
                     nerror:= 8  //error en archivo de respuestas
                     mError:= substr(ft,xpos+1)
                     exit
                  endif
                  if empty(substr(ft,xpos+1,4))
                     xerror:= .t.
                     nerror:= 9  //error en archivo de respuestas
                     mError:= "error en cantidades"
                     exit
                  endif
                  if substr(ft,xpos,1)=="M"
                     xpos+= 1
                     xcantm+= val(substr(ft,xpos,2))
                     xpos+= 2
                     pcantm+= val(substr(ft,xpos,2))
                  else
                     xpos+= 1
                     xcantf+= val(substr(ft,xpos,2))
                     xpos+= 2
                     pcantf+= val(substr(ft,xpos,2))
                  endif
               endif
               xpos+= 2
               xpos+= 2
               //ojo ver aca si vienen con retorno de carro
               //entonces sumar a xpos dos lugares mas
            enddo
            if !xerror
               rta[1]+= xcantm
               rta[2]+= xcantf
               rta[3]+= pcantm
               rta[4]+= pcantf
               //grabar en base de datos
               if "M"$xBuscar
                  iseven->(ndbappend())
                  iseven->dni:= strzero(xdni,8)
                  iseven->sexo:= "M"
                  iseven->cant:= xcantm
                  iseven->Cant1813:= pcantm
                  iseven->fecha:= myDate()
                  iseven->hora:= time()
                  iseven->time:= seconds()-(auxtime-topesec)
               endif
               if "F"$xBuscar
                  iseven->(ndbappend())
                  iseven->dni:= strzero(xdni,8)
                  iseven->sexo:= "F"
                  iseven->cant:= xcantf
                  iseven->Cant1813:= pcantf
                  iseven->fecha:= myDate()
                  iseven->hora:= time()
                  iseven->time:= seconds()-(auxtime-topesec)
               endif
            endif
         else
            xerror:= .t.
            nerror:=10  //error en archivo de respuestas
            mError:= "error de lectura de datos en archivo "+nombarch+" "+str(fl)
            fClose(fh)
            //fErase(dirOut+nombArch)
         endif
         exit
      enddo
      nseven->(dbunlock())
      iseven->(dbunlock())
      dbCommitall()
      if xerror
         if !sinerror
            if !nostop
               Error("Error Nº "+Str(nError,2),mError)
            endif
         endif
         memowrit("/datos/iseven/error/"+nombarch,"Error Nº "+Str(nError,2)+" - "+mError)
         rta[1]:= -nError
         rta[2]:= 0
         rta[3]:= 0
         rta[4]:= 0
         exit
      endif
   EndFor
endif
if !sinerror
   menhasta()
endif
Return rta

Function reSeven()
local xBuscar:= ""
local rta:= {0,0,0,0}
local dirOut:= "/datos/iseven/out/"
local nombArch:= ""
local fh
local fl
local ft
local xpos
local merror:= ""
local nerror:= 0
local xerror:= .f.
local xcantm:= 0
local xcantf:= 0
local pcantm:= 0
local pcantf:= 0
local topesec:= 10
local auxtime:= 0
local xtope:= myDate()-4 //consultar seven con diferencia de cuatro dias
local xtecla
local xB
local auxbuscar

plaser:= memoread("laser.txt")
if empty(__laser)
   pLaser:= "\\SERVER\LASER\"+upper(alltrim(lnetname()))+".PRN" //"LPT7"
else
   pLaser+= upper(alltrim(lnetname()))+".PRN" //"LPT7"
endif
prnDef(pLaser)

xdir:= directory(dirout+"*.*")
xdir:= asort(xdir,,,{|x,y| x[1]<y[1] })
for numseven:= 1 to len(xdir)
   nombArch:= xdir[numseven,1]
   if file(dirOut+nombArch)
      fh:= 0
      fh:= FOpen(dirOut+nombArch,16) //MODO EXCLUSIVO
      fl:= FSeek(fh,0,2)
      FSeek(fh,0,0)
      ft:= Space(fl)
      xerror:= .f.
      merror:= ""
      nerror:= 0
      xcantm:= 0
      xcantf:= 0
      pcantm:= 0
      pcantf:= 0
      if FRead(fh,@ft,fl)==fl .and. fl>=13
         fClose(fh)
         xpos:= 1
         xdni:= 0
         xsexo:= " "
         While xpos <= fl
            xdni:= val(substr(ft,xpos,8))
            xpos+= 8
            xsexo:= substr(ft,xpos,1)
            if substr(ft,xpos+1,5)=="ERROR"
               xerror:= .t.
               nerror:= 8  //error en archivo de respuestas
               mError:= substr(ft,xpos+1)
               exit
            endif
            if empty(substr(ft,xpos+1,4))
               xerror:= .t.
               nerror:= 9  //error en archivo de respuestas
               mError:= "error en cantidades"
               exit
            endif
            if substr(ft,xpos,1)=="M"
               xpos+= 1
               xcantm+= val(substr(ft,xpos,2))
               xpos+= 2
               pcantm+= val(substr(ft,xpos,2))
            else
               xpos+= 1
               xcantf+= val(substr(ft,xpos,2))
               xpos+= 2
               pcantf+= val(substr(ft,xpos,2))
            endif
            xpos+= 2
            xpos+= 2
            //ojo ver aca si vienen con retorno de carro
            //entonces sumar a xpos dos lugares mas
         enddo
         if !xerror
            rta[1]+= xcantm
            rta[2]+= xcantf
            rta[3]+= pcantm
            rta[4]+= pcantf
            //grabar en base de datos
            iSeven->(dbSetOrder(1))
            if iSeven->(dbSeek(strzero(xdni,8)+xsexo,.f.,.t.))
               if iseven->(dtos(fecha)+left(hora,5)) <= dtos(xdir[numseven,3])+left(xdir[numseven,4],5)
                  if xsexo=="M"
                     if iseven->cant<>xcantm .or. iseven->Cant1813<>pcantm
                        ? "error",xdni,xsexo
                        iseven->(ndbappend())
                        iseven->dni:= strzero(xdni,8)
                        iseven->sexo:= "M"
                        iseven->cant:= xcantm
                        iseven->Cant1813:= pcantm
                        iseven->fecha:= myDate()
                        iseven->hora:= time()
                        iseven->time:= -1
                        iseven->(dbunlock())
                        iseven->(dbcommit())
                     endif
                  else
                     if iseven->cant<>xcantf .or. iseven->Cant1813<>pcantf
                        ? "error",xdni,xsexo
                        iseven->(ndbappend())
                        iseven->dni:= strzero(xdni,8)
                        iseven->sexo:= "F"
                        iseven->cant:= xcantf
                        iseven->Cant1813:= pcantf
                        iseven->fecha:= myDate()
                        iseven->hora:= time()
                        iseven->time:= -1
                        iseven->(dbunlock())
                        iseven->(dbcommit())
                     endif
                  endif
               endif
            endif
         endif
      else
         fClose(fh)
         //fErase(dirOut+nombArch)
      endif
   endif
endfor
Return rta
