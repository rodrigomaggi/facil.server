#include "print.ch"

procedure main()

local xdni:= 0

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)
plaser:= GetPRN("LASER")
pChorroTinta:= pLaser
prndef(plaser)
cls
xxcont:= 0
@ 3,3 Say "Contenido:" get xxcont picture "999" valid vercont(xxcont)
read
if lastkey()==27
   return
endif
xxxsob:= confirm("Tipo de Sobre?",{"Pre-impreso","Comun","Circular","Etiqueta"})
if xxxsob==0
   return
endif

While .t.
   xDT:= "D"
   cls
   @ 5,5 Say "DNI:" Get xdni Picture "99999999" valid ayucli(@xdni)
   @ 6,5 Say "DOMICILIO/TRABAJO/AMBOS:" get xDT Picture "!" valid xDT$"DTA"
   read
   if lastkey()==27
      exit
   endif
   if mae_cli->(dbSeek(xdni,.f.))
      do case
      case xDT=="D"
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            if tarjetas->endomi
               xdomi:= mae_cli->domicilio
               xbarrio:= mae_cli->barrio
               xcpost:= mae_cli->codpost
               xlocal:= mae_cli->localidad
            else
               xdomi:= tarjetas->domicilio
               xbarrio:= tarjetas->barrio
               xcpost:= tarjetas->codpost
               xlocal:= tarjetas->localidad
            endif
         else
            xdomi:= mae_cli->domicilio
            xbarrio:= mae_cli->barrio
            xcpost:= mae_cli->codpost
            xlocal:= mae_cli->localidad
         endif
      case xDT=="T"
         //al trabajo
         if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
            xempre:= empresas->nombre
            xdomi:= empresas->Domicilio
            xbarrio:= empresas->barrio
            xcpost:= empresas->codpost
            xlocal:= empresas->localidad
         else
            xempre:= mae_cli->trab
            xdomi:= mae_cli->dirt
            xbarrio:= 0
            xcpost:= mae_cli->codt
            xlocal:= space(20)
         endif
      otherwise
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            if tarjetas->endomi
               xdomi:= mae_cli->domicilio
               xbarrio:= mae_cli->barrio
               xcpost:= mae_cli->codpost
               xlocal:= mae_cli->localidad
            else
               xdomi:= tarjetas->domicilio
               xbarrio:= tarjetas->barrio
               xcpost:= tarjetas->codpost
               xlocal:= tarjetas->localidad
            endif
         else
            xdomi:= mae_cli->domicilio
            xbarrio:= mae_cli->barrio
            xcpost:= mae_cli->codpost
            xlocal:= mae_cli->localidad
         endif
         //al trabajo
         if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
            xempre:= empresas->nombre
            xdomie:= empresas->Domicilio
            xbarrioe:= empresas->barrio
            xcposte:= empresas->codpost
            xlocale:= empresas->localidad
         else
            xempre:= mae_cli->trab
            xdomie:= mae_cli->dirt
            xbarrioe:= 0
            xcposte:= mae_cli->codt
            xlocale:= space(20)
         endif
         xenombarrio:= barrios->(cmpReturn(xbarrioe,{|| descrip },1,.f.))
      endcase
      xnombarrio:= barrios->(cmpReturn(xbarrio,{|| descrip },1,.f.))
   else
      error("error en dni",str(xdni))
      loop
   endif
   xnomandar:= .f.
   do case
   case xDT=="D"
      if mae_cli->nomandardo
         Error("no mandar sobres al domicilio")
         xnomandar:= .t.
      endif
   case xDT=="T"
      if mae_cli->nomandartr
         Error("no mandar sobres al domicilio")
         xnomandar:= .t.
      endif
   otherwise
      if mae_cli->nomandardo
         Error("no mandar sobres al domicilio")
         xnomandar:= .t.
      endif
      if mae_cli->nomandartr
         Error("no mandar sobres al domicilio")
         xnomandar:= .t.
      endif
   endcase
   if xnomandar
      if confirm("Mando igualmente",{"No","Si"})<>2
         loop
      endif
   endif
   do case
   case xxxsob==1
      startprint(pChorroTinta,1)
      SetOrientation(1)
      select mae_cli
      marg:= space(50)
      ?
      ?
      ? marg+nNegrita("Se¤ores:")
      ? marg+nNegrita(nombre)
      ?
      if xDT=="T"
         ? marg+nNegrita(xEMPRE)
      endif
      ? marg+xdomi
      if !empty(xnombarrio)
         ? marg+"Barrio",xnombarrio
      endif
      ? marg+"("+alltrim(str(xcpost))+")",xlocal
      if xDT=="A"
         ?
         ? marg+nNegrita(xEMPRE)
         ? marg+xdomie
         if !empty(xenombarrio)
            ? marg+"Barrio",xenombarrio
         endif
         ? marg+"("+alltrim(str(xcposte))+")",xlocale
      endif
      SetOrientation(0)
      endprint()
   case xxxsob==2
      startprint(pChorroTinta,1)
      SetOrientation(1)
      select mae_cli
      marg:= space(66)
      ?
      ?
      ? marg+nNegrita("Se¤ores:")
      ? marg+nNegrita(nombre)
      ?
      if xDT=="T"
         ? marg+nNegrita(xEMPRE)
      endif
      ? marg+xdomi
      if !empty(xnombarrio)
         ? marg+"Barrio",xnombarrio
      endif
      ? marg+"("+alltrim(str(xcpost))+")",xlocal
      if xDT=="A"
         ?
         ? marg+nNegrita(xEMPRE)
         ? marg+xdomie
         if !empty(xenombarrio)
            ? marg+"Barrio",xenombarrio
         endif
         ? marg+"("+alltrim(str(xcposte))+")",xlocale
      endif
      SetOrientation(0)
      endprint()
   case xxxsob==3
      startprint(pChorroTinta,1)
      select mae_cli
      marg:= space(10)
      ?
      ?
      ?
      ?
      ?
      ? marg+nNegrita("Sr/a: "+nombre)
      ?
      ?
      if xDT=="T"
         ? marg+nNegrita(xEMPRE)
      endif
      ?
      ? marg+nNegrita(domicilio)
      ?
      ?
      if !empty(xnombarrio)
         ? marg+"          "+nNegrita(xnombarrio)
      endif
      ?
      ? marg+nNegrita("          ("+alltrim(str(xcpost))+") "+xlocal)
      if xDT=="A"
         ?
         ? marg+nNegrita(xEMPRE)
         ? marg+xdomie
         if !empty(xenombarrio)
            ? marg+"Barrio",xenombarrio
         endif
         ? marg+"("+alltrim(str(xcposte))+")",xlocale
      endif
      eject
      endprint()
   case xxxsob==4
      select mae_cli
      addEti(nombre,if(xDT=="T",xEmpre,""),xdomi,xnombarrio,"("+alltrim(str(xcpost))+")",xlocal)
      if xDT=="A"
         addEti(nombre,xEmpre,xdomie,xenombarrio,"("+alltrim(str(xcposte))+")",xlocale)
      endif
   endcase
   sobres->(ndbAppend())
   sobres->dni:= xdni
   sobres->fecha:= date()
   sobres->hora:= time()
   sobres->tiposobre:= xxxsob
   sobres->codsob:= xxcont
enddo
return

Function AddEti(cnombre,cEmpre,cdomi,cnombarrio,ccpost,clocal)
etiq->(ndbappend())
etiq->fecha:= date()
etiq->hora:= time()
etiq->nombre:= cnombre
etiq->empresa:= cEmpre
etiq->domicilio:= cdomi
etiq->barrio:= cnombarrio
etiq->codpost:= ccpost
etiq->localidad:= clocal
dbunlock()
dbcommit()
Return

Function AyuCli(x)
local rta
if Empty(x)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      x:= MAE_CLI->CODIGO
      _UltDni:= x
      return .t.
   else
      return .f.
   endif
endif
rta:= mae_cli->(cmpReturn(x,,1,.f.))
_ultdni:= x
return rta

function vercont(x)
local rta:=  TIPOSOB->(cmpReturn(x,,1,.f.))
if !rta
   ayuda2("COD DESCRIPCION","str(CODSOB)+'³'+DESCRIP","STR(CODSOB)","TIPOSOB",{{"Nombre:",2},{"C¢digo:",1}})
endif
return rta
