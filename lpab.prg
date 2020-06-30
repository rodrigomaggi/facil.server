#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure Main()

NOPROPIO  := "NF"

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif


carred(.f.)
_tem:= param->tem //2.5 
_rr:= 10
_cc:= 1
_p:= nil


plaser:= GetPRN("LASER")
prndef(plaser)

cortado:= .f.
select param
if flpa<lpa
   //el ultimo listado no se termino correctamente
   //imprimir el listado y empezar otra ves de cero
   cortado:= .t.
   ? "Ultimo listado no termino correctamente"
   ? "Reimprimiendo el listado"

   select tarj_pa
   set order to 0
   dbgobottom()
   if fecha == param->lpa
      nlpa:= nrolst
      while !bof() .and. nrolst==nlpa
         dbskip(-1)
      enddo
      dbskip()

      startprn(.f.,1)
      setcomp(.t.)
      h:= 1
      ? "LISTADO DE POSIBLES ALTAS N§",Str(nlpa,6),"LISTADO CORTADO DEL DIA",param->lpa
      ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
      ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
      while !Eof()
         if prow() > 60
            eject
            ? "LISTADO DE POSIBLES ALTAS N§",Str(nlpa,6),"LISTADO CORTADO DEL DIA",param->lpa
            ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
            ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
         endif
         ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarj_pa->dni,{|| nombre},1,.f.)),tarj_PA->observ
         skip
      enddo
      setcomp(.f.)
      eject
      endprn(1,.f.)
      if param->lpa<date()
         param->(nrlock())
         param->flpa:= param->lpa
         param->(dbunlock())
         param->(dbCommit())
      endif
   endif
endif
select param
if lpa<date() .or. cortado
   mendesde("Procesando Posibles Altas Boletin","Ultimo proceso: "+dtoc(param->lpa))
   nrlock()
   param->lpa:= date()
   dbunlock()
   dbCommit()
else
   ? "Procesando ya realizado"
   ? "Ultimo proceso de P.Altas: "+dtoc(param->lpa)
   return
endif

//// bajas ver si se corto el proceso
cortado:= .f.
select param
if flpb<lpb
   //el ultimo listado no se termino correctamente
   //imprimir el listado y empezar otra ves de cero
   cortado:= .t.
   //? "Ultimo listado no termino correctamente"
   //? "Reimprimiendo el listado"

   select tarj_pb
   set order to 0
   dbgobottom()
   if fecha == param->lpb
      nlpb:= nrolst
      while !bof() .and. nrolst==nlpb
         dbskip(-1)
      enddo
      dbskip()

      startprn(.f.,1)
      setcomp(.t.)
      h:= 1
      ? "LISTADO DE POSIBLES BAJAS N§",Str(nlpb,6),"LISTADO CORTADO DEL DIA",param->lpb
      ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
      ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
      while !Eof()
         if prow() > 60
            eject
            ? "LISTADO DE POSIBLES BAJAS N§",Str(nlpb,6),"LISTADO CORTADO DEL DIA",param->lpb
            ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
            ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
         endif
         ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarj_pb->dni,{|| nombre},1,.f.)),tarj_Pb->observ
         skip
      enddo
      setcomp(.f.)
      eject
      endprn(1,.f.)
      if param->lpb<date()
         param->(nrlock())
         param->flpb:= param->lpb
         param->(dbunlock())
         param->(dbCommit())
      endif
   endif
endif
select param
if lpb<date() .or. cortado
   //mendesde("Procesando Posibles Bajas Boletin","Ultimo proceso: "+dtoc(param->lpb))
   nrlock()
   param->lpb:= date()
   dbunlock()
   dbCommit()
else
   ? "Procesando ya realizado"
   ? "Ultimo proceso de P.Bajas: "+dtoc(param->lpb)
   return
endif


cierres->(dbsetorder(2))
cierres->(dbseek(fstday(date()),.t.))
xdiacierre:= day(cierres->feccierre)
cierres->(dbsetorder(1))

xper:= GetCAct()
jxxfec2:= cierres->feccierre
jxxfec:= Atod({1,cierres->mes,cierres->ano})
cierres->(dbSkip(-1))
jxfec2:= cierres->feccierre
jxfec:= Atod({1,cierres->mes,cierres->ano})
jxxfec1:= cierres->feccierre+1
cierres->(dbSkip(-1))
jxfec1:= cierres->feccierre+1

xper:= GetCAct()
if day(date())<=10
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})

   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1

   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
if day(date())>10 .and. day(date())<=xdiacierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec2:= cierres->feccierre
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})

   cierres->(dbSkip(-1))
   xxfec1:= cierres->feccierre+1
   xfec1:= cierres->feccierre+1
endif
if day(date())>xdiacierre
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano}) //resumen no vencido

   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1

   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
aListar:= {}
bListar:= {}
nlpa:= actRecurso(57)
nlpb:= actRecurso(58)
sele tarjetas
set order to 2
go top
while !Eof()
   xcod:= ""
   xcb:= 0
   xalta:= .f.
   xobs:= ""
   if (dni<>0 .and. titular<>0) 
      npab:= posibleab(titular,dni,garante,ntarj,@xcod,@xalta,venc,@xobs)
      do case
      case npab==1
         //posible alta
         if anolistado(nlpa,dni,titular,ntarj,garante,alltrim(xcod),xalta)
	    aAdd(aListar,{tarjetas->(recno()),xcod})
            tarj_PA->(ndbAppend())
            tarj_PA->NroLst:= nlpa
            tarj_PA->Fecha:= Date()
            tarj_PA->dni:= dni
            tarj_PA->titular:= titular
            tarj_PA->ntarj:= ntarj
            tarj_PA->garante:= garante
            tarj_PA->observ := alltrim(xcod)
            tarj_PA->repet := 0
            tarj_PA->LstPB := 0
            tarj_PA->(dbunlock())
            tarj_PA->(dbcommit())
            if xalta
               boleAutom(xcb,titular)
            endif
         endif
      case npab==2
         //posible baja
         if bnolistado(nlpb,dni,titular,ntarj,garante,alltrim(xobs))
	    aAdd(bListar,{tarjetas->(recno()),xobs})
            tarj_PB->(ndbAppend())
            tarj_PB->NroLst:= nlpb
            tarj_PB->Fecha:= Date()
            tarj_PB->dni:= dni
            tarj_PB->titular:= titular
            tarj_PB->ntarj:= ntarj
            tarj_PB->garante:= garante
            tarj_PB->observ := alltrim(xobs)
            tarj_PB->repet := 0
            tarj_PB->LstPA := 0
            tarj_PB->(dbunlock())
            tarj_PB->(dbcommit())
	 endif 	 
      endcase
   endif
   say(str(tarjetas->titular),maxrow(),1)
   select tarjetas
   skip
enddo

startprn(.f.,1)

sele tarjetas
setcomp(.t.)
h:= 1
for t:= 1 to len(aListar)
   if h == 1 .or. prow()>60
      if h>1
         eject()
      endif	
      ? "LISTADO DE POSIBLES ALTAS N§",Str(nlpa,6)
      ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
      ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
   endif    
   tarjetas->(dbgoto(aListar[t,1]))
   xcod:= aListar[t,2]
   ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),xcod,venc
endfor
eject
h:= 1
for t:= 1 to len(bListar)
   if h == 1 .or. prow()>60
      if h>1
         eject()
      endif	
      ? "LISTADO DE POSIBLES BAJAS N§",Str(nlpb,6)
      ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
      ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
   endif    
   tarjetas->(dbgoto(bListar[t,1]))
   xobs:= bListar[t,2]
   ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),xobs
endfor
setcomp(.f.)
eject

endprn(1,.f.)
param->(nrlock())
param->flpa:= param->lpa
param->flpb:= param->lpb
param->(dbunlock())
param->(dbCommit())
Return

Function anolistado(_nlpa,_dni,_titular,_ntarj,_garante,_xobs,xalta)
local rta:= .t.
_xobs:= left(_xobs+space(30),30)
tarj_PA->(dbsetOrder(1))
if tarj_PA->(dbSeek(str(_titular,8)+str(_dni,8)+str(_garante,8)+_ntarj+_xobs,.f.))
   while tarj_PA->(!eof() .and. titular==_titular .and. dni==_dni .and. garante==_garante .and. ntarj==_ntarj .and. observ==_xobs)
      if tarj_PA->fecha < date()-7
         if tarj_PA->LstPB == 0
            tarj_PA->(nrlock())
            tarj_PA->LstPB := -2
            tarj_PA->(dbunlock())
            tarj_PA->(dbcommit())
         endif
      else
         if tarj_PA->LstPB == 0
            rta:= .f.
            tarj_PA->(nrlock())
            tarj_PA->repet := tarj_PA->repet + 1
            tarj_PA->(dbunlock())
            tarj_PA->(dbcommit())
         endif
      endif
      tarj_PA->(dbSkip())
   enddo
endif
if xalta
   //si es alta automatica lo considero no listado 13/11/13
   rta:= .t.
endif
if rta
   //anular listado de bajas
   if tarj_PB->(dbSeek(str(_titular,8)+str(_dni,8)+str(_garante,8)+_ntarj,.f.))
      while tarj_PB->(!eof() .and. titular==_titular .and. dni==_dni .and. garante==_garante .and. ntarj==_ntarj)
         if tarj_PB->LstPA == 0
            tarj_PB->(nrlock())
            tarj_PB->LstPA := _nlpa
            tarj_PB->(dbunlock())
            tarj_PB->(dbcommit())
         endif
         tarj_PB->(dbSkip())
      enddo
   endif
endif
Return rta

Function bnolistado(_nlpb,_dni,_titular,_ntarj,_garante,_xobs)
local rta:= .t.
_xobs:= left(_xobs+space(30),30)
tarj_PB->(dbsetOrder(1))
if tarj_PB->(dbSeek(str(_titular,8)+str(_dni,8)+str(_garante,8)+_ntarj+_xobs,.f.))
   while tarj_PB->(!eof() .and. titular==_titular .and. dni==_dni .and. garante==_garante .and. ntarj==_ntarj .and. observ==_xobs)
      if tarj_PB->Fecha < date()-7
         if tarj_PB->LstPA == 0
            tarj_PB->(nrlock())
            tarj_PB->LstPA := -2
            tarj_PB->(dbunlock())
            tarj_PB->(dbcommit())
         endif
      else
         if tarj_PB->LstPA == 0
            rta:= .f.
            tarj_PB->(nrlock())
            tarj_PB->repet := tarj_PB->repet + 1
            tarj_PB->(dbunlock())
            tarj_PB->(dbcommit())
         endif
      endif
      tarj_PB->(dbSkip())
   enddo
endif
if rta
   //anular listado de altas
   if tarj_PA->(dbSeek(str(_titular,8)+str(_dni,8)+str(_garante,8)+_ntarj,.f.))
      while tarj_PA->(!eof() .and. titular==_titular .and. dni==_dni .and. garante==_garante .and. ntarj==_ntarj)
         if tarj_PA->LstPB == 0
            tarj_PA->(nrlock())
            tarj_PA->LstPB := _nlpb
            tarj_PA->(dbunlock())
            tarj_PA->(dbcommit())
         endif
         tarj_PA->(dbSkip())
      enddo
   endif
endif
Return rta


function posibleab(xtitular,xdni,xgarante,xntarj,xcod,xalta,xvenc,xobs)
local rta:= .f.,i,lgar:= {},lcom:= 0,lcre:= 0
local esjub
local xxok:= .t.
local enbole
local nrta:= 0 //0 - no hago nada, 1 - alta, 2 - baja
local lvenc:= .f.
local error
xobs:= ""
xalta:= .f.
xcb:= 0
xcod:= ""
if boletin->(cmpreturn(xntarj,,1,.f.))
   //esta en boletin
   enbole:= .t.
   if !(boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13))) // .and. imprime$" S"))
      //esta por un codigo que no se da de baja nunca
      //ejemplo por extravio
      //no hago nada 
      xxok:= .f.
   else
      xobs+= str(boletin->codigo)+" "+mot_bole->(cmpreturn(boletin->codigo,{|| alltrim(descrip) },1,.f.))+" - "
	/*
      if xvenc<fstday(date()-190)
         xobs+= "VENC-"
	 lvenc:= .t.
      endif
	*/
      
   endif    
else
   enbole:= .f.
   //no esta en boletin
    /*
   if !(incmonth(xvenc,3)>fstday(date()))
      //y la tarjeta se vencio hace mas de 3 meses
      //entonces no analizo las posibles altas (no hago nada)
      xxok:= .f.
   endif
    */
endif
if xxok
   porc:= 0
   if .f. //verJub(xtitular) //cambiado el 14/07/2010
      esjub:= .t.
      if !jverpagos(xtitular,@porc)
         xcod+= "P-"
         if porc==0
            //alta al boletin
            xcod+= " !!!"
            xalta:= .t.
	    xcb:= 1 //por atrazo
         endif
         rta:= .t.
         xobs+= "ATRASO - "
      endif
   else
      esjub:= .f.
      if !verpagos(xtitular,@porc)
         xcod+= "P-"
         if porc==0
            //alta al boletin
            xcod+= " !!!"
            xalta:= .t.
	    xcb:= 1
         endif
         rta:= .t.
         xobs+= "ATRASO - "
      endif
   endif
   xvco:= getVencCont(xtitular)
   if !empty(xvco) .and. date()>xvco-30
      xcod+= "T-"
      rta:= .t.
      xobs+= "CONT-"
   endif
   lgar:= listagar(xdni,@lcom,@lcre)
   for i:= 1 to len(lgar)
      if verlegal(lgar[i],xtitular)
         if lgar[i]<>xtitular
            xcod+= "L("+str(lgar[i],8)+")-"
         else
            xcod+= "L-"
         endif
         xobs+= "LEGALES - "
         rta:= .t.
      endif
      if !esjub
         porc:= 0
         if !verpagos(lgar[i],@porc)
            if lgar[i]<>xtitular
               xcod+= "P("+str(lgar[i],8)+")-"
            else
               xcod+= "P-"
            endif
            xobs+= "ATRASO - "
            rta:= .t.
         endif
      endif
      credmal:= ""
      if vercred(lgar[i],@credmal)
         if lgar[i]<>xtitular
            xcod+= "C("+str(lgar[i],8)+")-"+credmal
         else
            xcod+= "C-"+credmal
            xcod+= " !!!"
            xalta:= .t.
            xcb:= 13
         endif
         xobs+= "CREDITO - "
         rta:= .t.
      endif
   endfor
   aDisponible:= CredDispo(xtitular)
   if aDisponible[1]<0 .or. aDisponible[2]<0
      xcod+= "E-"
      rta:= .t.
      xobs+= "EXCESO - "
   endif
   if !rta
      obssev:= ""
      if verseven(xtitular,@obssev,@error,enbole)
         xcod+= obssev
         rta:= .t.
         if error
            xobs+= "ERROR SEVEN - "
         else
            xobs+= "SEVEN - "
         endif
      endif
   endif
   if rta
      //deberia estar en boletin
      if !enbole
         //y no esta
	 //posible alta o bien alta automatica
	 nrta:= 1
      else
         //y esta...
	 /*
	 if lvenc
	    //tiene mas de 190 dias de vencimiento
	    //posible baja
	    nrta:= 2
	 else
  	    //no hago nada        
         endif	    
	 */
      endif
   else
      //no deberia estar en boletin
      if enbole 
         //y esta por un codigo que no deberia estar
         //posible baja
	 nrta:= 2
      else
         //y no esta...
	 //no hago nada        
      endif
   endif
endif
Return nrta

Function verlegal(xdni,xtitular)
local rta := caj_tarj->(dbSeek(xdni,.f.))
if rta
   if caj_Tarj->abogado==4 .or. caj_tarj->abogado==0
      rta:= .f.
   endif
endif
return rta


Function listagar(xdni,lcom,lcre)
local lgar:= {xdni}
local tr:= tarjetas->(recno())
local or:= tarjetas->(indexord())
local xtitu,pos
lcom:= 0
lcre:= 0
tarjetas->(dbSetOrder(1))
tarjetas->(dbSeek(xdni,.f.))
if tarjetas->titular==tarjetas->dni
   //soy un titular
   //y mis garantes son la lista de adicionales
   lcom:= tarjetas->limcom
   lcre:= tarjetas->limcre
   xtitu:= xdni
   tarjetas->(dbSetOrder(2))
   tarjetas->(dbSeek(xtitu,.f.))
   while tarjetas->(!Eof() .and. titular==xtitu)
      if tarjetas->dni <> 0
         pos:= aScan(lgar,tarjetas->dni)
         if pos==0
            aAdd(lgar,tarjetas->dni)
         endif
      endif
      if tarjetas->garante <> 0
         pos:= aScan(lgar,tarjetas->garante)
         if pos==0
            aAdd(lgar,tarjetas->garante)
         endif
      endif
      tarjetas->(dbSkip())
   endDo
else
   //soy un garante o adicional de ..
   if tarjetas->titular <> 0
      pos:= aScan(lgar,tarjetas->titular)
      if pos==0
         aAdd(lgar,tarjetas->titular)
      endif
   endif
   if tarjetas->garante <> 0
      pos:= aScan(lgar,tarjetas->garante)
      if pos==0
         aAdd(lgar,tarjetas->garante)
      endif
   endif
   tarjetas->(cmpreturn(tarjetas->titular,,1,.f.))
   lcom:= tarjetas->limcom
   lcre:= tarjetas->limcre
endif
tarjetas->(dbSetOrder(or))
tarjetas->(dbGoto(tr))
Return lgar

Function verseven(xDni,obssev,error,enbole)
local mdni,xsexo,rta:= .f.,xx:= 0
local xtope
error:= .f.
mDni:= rdni(xDni,@xsexo)
cantseven:= iSeven(val(mdni),xsexo,,.f.,,,.t.)
if cantseven[1]<0
   obssev:= "ERR.SEV-"
   error:= .t.
   rta:= .t.
else
   if enbole
      xtope:= 1
   else
      xtope:= 0
   endif
   if (cantseven[1]+cantseven[2])-(cantseven[3]+cantseven[4])>xtope //cambiado el 28/11/2007 por matilde antes 0
      obssev:= "SEV-"
      rta:= .t.
   endif
endif
Return rta

Function verPagos(xdni,porc)
local rta
porc:= 0
rta:= verPag(xdni,xxfec,xxfec1,xxfec2,@porc)
if !rta
   rta:= verPag(xdni,xfec,xfec1,xfec2,@porc)
endif
Return rta

Function jverPagos(xdni,porc)
local rta
porc:= 0
rta:= verPag(xdni,jxxfec,jxxfec1,jxxfec2,@porc)
if !rta
   rta:= verPag(xdni,jxfec,jxfec1,jxfec2,@porc)
endif
Return rta


//verifica si la persona abono la mitad del saldo
Function verPag(xdni,xfec,xfec1,xfec2,porc)
local rta:= .t.,totpago:= 0
porc:= 100
liquida->(dbSetOrder(2))
if liquida->(dbSeek(str(xdni,8)+str(year(xfec),4)+str(month(xfec),2),.f.))
   if liquida->SALD_ACT+liquida->DSALD_ACT > 10
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(xdni,8)+dtos(xfec1),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni .and. fecmov<=xfec2)
         if cta_Tarj->codint==2 .or. cta_Tarj->codint==10 .or. cta_Tarj->codint==13 .or. cta_tarj->codint==12
            totpago+= cta_Tarj->(haber-debe)
         endif
         cta_tarj->(dbSkip())
      EndDo
      if totpago==0
         porc:= 0
      else
         if totpago>=liquida->(SALD_ACT+DSALD_ACT)
            porc:= 100
         else
            porc:= round((100*totpago)/liquida->(SALD_ACT+DSALD_ACT),2)
         endif
      endif
      if round(liquida->((SALD_ACT+DSALD_ACT)*((pagomin-5)/100)) - totpago,2) > 0
         rta:= .f.
      endif
   endif
endif
Return Rta

Function verExceso(xdni,lcom,lcre)
local rta:= .f.,xsaldo:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbSeek(str(xdni,8),.f.))
while cta_tarj->(!eof() .and. titular==xdni)
   xsaldo+= cta_tarj->(debe-haber)
   cta_tarj->(dbSkip())
EndDo
if auto_cup->(cmpReturn(xdni,,2,.f.,,btarj))
   auto_cup->(ordSetFocus(2))
   while auto_cup->(!eof() .and. codigo==xdni)
      if !auto_cup->anulado .and. empty(auto_cup->nrocupon) .and. auto_cup->fecha>=date()-30 ;
         .and. auto_cup->(Eval(btarj))
         xsaldo+= auto_cup->total
      endif
      auto_cup->(dbSkip())
   endDo
endif
if xsaldo > max(lcre,lcom)
   rta:= .t.
endif
Return Rta

Function verJub(xDni)
local ultcred:= 0
local credjub:= .f.
//ver creditos
if day(date())<=21
   if mae_Cred->(cmpReturn(xDni,,1,.f.))
      mae_cred->(ordSetFocus(1))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if mae_cred->propio$"S "
            if mae_cred->(recno()) > ultcred
               ultcred:= mae_cred->(recno())
               credjub:= .f.
               if mae_cred->codop=="V  "
                  if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                     if mae_cred->cuotAdeu>0
                        //no esta cancelado
                        if mae_cred->cuotAdeu < mae_cred->cuotas
                           //ya pago alguna cuota.
                           if GetMora() == 0
                              //y esta en mora 0
                              credjub:= .t.
                           endif
                        endif
                     else
                        //esta cancelado y no paso a legales
                        credjub:= .t.
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
   endif
endif
Return credjub

Function verCred(xDni,credmal)
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local creditolegcan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
local fcanc:= ctod('')
local fuc:= ctod('')
local fra:= ctod('')
local actacanc:= ctod("")
local ultcred:= ctod("")
local ultcredcan:= ctod("")
credmal:= ""
//buscar como ultima operacion si hubo una reactivacion
if haj_tarj->(dbseek(xdni,.f.))
   fra:= haj_tarj->fecpase
endif
cupones->(dbSetOrder(1))
if cupones->(dbSeek(str(xdni,8),.f.,.t.))
   fuc:= cupones->fecalt
endif
if empty(fuc)
   //si no hay cupon tomar la fecha de alta de la tarjeta.
   //agregado el 26/12/2011
   fuc:= tarjetas->fecalta
endif
//ver creditos
lcred:= ""
crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
// me fijo por garante
crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
if crta1 .or. crta2
   //existen credito personales
   if crta1
      mae_Cred->(cmpReturn(xDni,,1,.f.))
      mae_cred->(ordSetFocus(1))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if mae_cred->propio$"S "
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  if fcanc < caj_cred->cancela
                     fcanc := caj_cred->cancela
                     credant:= mae_cred->(recno())
                  endif
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop1<caj_cred->cancela
                        fultop1:= caj_cred->cancela
                     endif
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        actacanc:= mae_cred->fecalta
                     endif
                  else
                     credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  rta:= .t.
                  exit
               endif
            else
               //voy guardando la fecha del ultimo credito
               //otorgado que no esta en legales
               if fultop2<mae_cred->fecalta
                  fultop2:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        if cardolar->deuda>0
                           //acta firmada
                           xdeuda := cardolar->deuda
                           xcuotas:= cardolar->cuotas
                           xvto   := cardolar->vto
                           xsaldo := cardolar->deuda
                           xtotpago:= 0
                           cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                              xtotpago+= cobdolar->total
                              cobdolar->(dbSkip())
                           enddo
                           auxpago:= xtotpago
                           xpvto:= ctod('')
                           xsaldovenc:= 0
                           For i:= 1 to xcuotas
                              xsalcta:= round(xdeuda/xcuotas,2)
                              if auxpago>xsalcta
                                 auxpago-=xsalcta
                                 xsalcta:= 0
                              else
                                 xsalcta-= auxpago
                                 auxpago:= 0
                              endif
                              xsalcta:= round(xsalcta,2)
                              if xsalcta>0 .and. xvto<=myDate()-30
                                 if empty(xpvto)
                                    xpvto:= xvto
                                 endif
                                 xsaldovenc+= xsalcta
                              endif
                              xvto:= incmonth(xvto,1)
                           EndFor
                           if !empty(xpvto)
                              //acta vencida
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                           rta:= .t.
                           exit
                        endif
                     endif
                     //ver si el credito fue una renovacion (credito cancelado el mismo dia en que se renueva el credito)
                     if mae_cred->fecalta == fcanc
                        //el credito nuevo debe tener mas de la mitad de las cuotas abonadas
                        if mae_cred->cuotAdeu > mae_cred->cuotas/2
                           //y el credito anterior tiene que haber estado en mora 4
                           credact:= mae_cred->(recno())
                           auxcta:= 0
                           mae_cred->(dbgoto(credant))
                           cta_cte->(dbsetorder(1))
                           if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                              while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                                 if cta_cte->fecalt==fcanc
                                    auxcta:= cta_cte->cuota
                                    exit
                                 endif
                                 cta_cte->(dbSkip())
                              enddo
                              if auxcta > 0
                                 xvtocta:= incmonth(fstday(Mae_Cred->FecVto),auxcta)-1
                                    //fecha de 4 meses vencida
                                 if incmonth(xvtocta,3) < fcanc
                                    //entonces cancelo en mas de mora 4
                                    rta:= .t.
                                    exit
                                 endif
                              endif
                           endif
                           mae_cred->(dbgoto(credact))
                        endif
                     endif
                     //fin de ver si fue una renovacion
                  endif
               else
                  //ver acta
                  if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     if cardolar->deuda>0
                        //acta firmada
                        xdeuda := cardolar->deuda
                        xcuotas:= cardolar->cuotas
                        xvto   := cardolar->vto
                        xsaldo := cardolar->deuda
                        xtotpago:= 0
                        cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                           xtotpago+= cobdolar->total
                           cobdolar->(dbSkip())
                        enddo
                        auxpago:= xtotpago
                        xpvto:= ctod('')
                        xsaldovenc:= 0
                        For i:= 1 to xcuotas
                           xsalcta:= round(xdeuda/xcuotas,2)
                           if auxpago>xsalcta
                              auxpago-=xsalcta
                              xsalcta:= 0
                           else
                              xsalcta-= auxpago
                              auxpago:= 0
                           endif
                           xsalcta:= round(xsalcta,2)
                           if xsalcta>0 .and. xvto<=myDate()-30
                              if empty(xpvto)
                                 xpvto:= xvto
                              endif
                              xsaldovenc+= xsalcta
                           endif
                           xvto:= incmonth(xvto,1)
                        EndFor
                        if !empty(xpvto)
                           //acta vencida
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        rta:= .t.
                        exit
                     endif
                  else
                     if ultcred > ultcredcan
                        ultcredcan:= ultcred
                     endif
                     //credito cancelado
                     cta_cte->(dbsetorder(1))
                     if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)+str(cuotas)),.f.,.t.))
                        if fcanc < cta_cte->fecalt
                           fcanc := cta_cte->fecalt
                           credant:= mae_cred->(recno())
                        endif
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
      if rta
         return .t.
      endif
   endif
   if crta2
      mae_Cred->(cmpReturn(xDni,,2,.f.))
      mae_cred->(ordSetFocus(2))
      While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
         if mae_cred->propio$"S "
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  //credito cancelado
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop3<caj_cred->cancela
                        fultop3:= caj_cred->cancela
                     endif
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        actacanc:= mae_cred->fecalta
                     endif
                  else
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  rta:= .t.
                  exit
               endif
            else
               //ultimo credito que no esta en legales
               if fultop4<mae_cred->fecalta
                  fultop4:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        if cardolar->deuda>0
                           //acta firmada
                           xdeuda := cardolar->deuda
                           xcuotas:= cardolar->cuotas
                           xvto   := cardolar->vto
                           xsaldo := cardolar->deuda
                           xtotpago:= 0
                           cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                              xtotpago+= cobdolar->total
                              cobdolar->(dbSkip())
                           enddo
                           auxpago:= xtotpago
                           xpvto:= ctod('')
                           xsaldovenc:= 0
                           For i:= 1 to xcuotas
                              xsalcta:= round(xdeuda/xcuotas,2)
                              if auxpago>xsalcta
                                 auxpago-=xsalcta
                                 xsalcta:= 0
                              else
                                 xsalcta-= auxpago
                                 auxpago:= 0
                              endif
                              xsalcta:= round(xsalcta,2)
                              if xsalcta>0 .and. xvto<=myDate()-30
                                 if empty(xpvto)
                                    xpvto:= xvto
                                 endif
                                 xsaldovenc+= xsalcta
                              endif
                              xvto:= incmonth(xvto,1)
                           EndFor
                           if !empty(xpvto)
                              //acta vencida
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                           rta:= .t.
                           exit
                        endif
                     endif
                  endif
               else
                  //ver acta
                  if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     if cardolar->deuda>0
                        //acta firmada
                        xdeuda := cardolar->deuda
                        xcuotas:= cardolar->cuotas
                        xvto   := cardolar->vto
                        xsaldo := cardolar->deuda
                        xtotpago:= 0
                        cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                           xtotpago+= cobdolar->total
                           cobdolar->(dbSkip())
                        enddo
                        auxpago:= xtotpago
                        xpvto:= ctod('')
                        xsaldovenc:= 0
                        For i:= 1 to xcuotas
                           xsalcta:= round(xdeuda/xcuotas,2)
                           if auxpago>xsalcta
                              auxpago-=xsalcta
                              xsalcta:= 0
                           else
                              xsalcta-= auxpago
                              auxpago:= 0
                           endif
                           xsalcta:= round(xsalcta,2)
                           if xsalcta>0 .and. xvto<=myDate()-30
                              if empty(xpvto)
                                 xpvto:= xvto
                              endif
                              xsaldovenc+= xsalcta
                           endif
                           xvto:= incmonth(xvto,1)
                        EndFor
                        if !empty(xpvto)
                           //acta vencida
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        rta:= .t.
                        exit
                     endif
                  else
                     if ultcred > ultcredcan
                        ultcredcan:= ultcred
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
   endif
endif
if !rta
   if creditolegcan //tiene credito en abogado 4 cancelado
      if !creditoactivo //(no tiene credito activo (sin mora))
         if !empty(max(max(fultop2,fultop4),max(fuc,fra)))
            if max(fultop1,fultop3) >= max(max(fultop2,fultop4),max(fuc,fra))
               //si la cancelacion fue posterior o igual a la fecha del
               //ultimo credito otorgado
               rta:= .t. //no dar baja
               //ojo si el ultimo credito fue con acta de cancelacion
               if !empty(actacanc) .and. ultcred==actacanc
                  rta:= .f. // dar baja
               endif
               if ultcred == ultcredcan
                  rta:= .f. //dar de baja
               endif
            else
               //dar baja
               rta:= .f.
            endif
         else
            rta:= .t.  //no dar baja
         endif
      else
         //dar baja
         rta:= .f.
      endif
   else
      //dar baja
      rta:= .f.
   endif
endif
Return rta

Function vieverCred(xDni)
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local creditolegcan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
local fcanc:= ctod('')
local credant:= 0
local credact:= 0
local fuc:= ctod('')
local fra:= ctod('')
local actacanc:= ctod("")
local ultcred:= ctod("")
local ultcredcan:= ctod("")
//buscar como ultima operacion si hubo una reactivacion
if haj_tarj->(dbseek(xdni,.f.))
   fra:= haj_tarj->fecpase
endif
cupones->(dbSetOrder(1))
if cupones->(dbSeek(str(xdni,8),.f.,.t.))
   fuc:= cupones->fecalt
endif
//ver creditos
lcred:= ""
crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
// me fijo por garante
crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
if crta1 .or. crta2
   //existen credito personales
   if crta1
      mae_Cred->(cmpReturn(xDni,,1,.f.))
      mae_cred->(ordSetFocus(1))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if mae_cred->propio$"S "
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !str(caj_cred->abogado,1)$"40"
               if !empty(caj_cred->cancela)
                  //credito cancelado
                  if fcanc < caj_cred->cancela
                     fcanc := caj_cred->cancela
                     credant:= mae_cred->(recno())
                  endif
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop1<caj_cred->cancela
                        fultop1:= caj_cred->cancela
                     endif
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        actacanc:= mae_cred->fecalta
                     endif
                  else
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  rta:= .t.
                  exit
               endif
            else
               //voy guardando la fecha del ultimo credito
               //otorgado que no esta en legales
               if fultop2<mae_cred->fecalta
                  fultop2:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        if cardolar->deuda>0
                           //acta firmada
                           xdeuda := cardolar->deuda
                           xcuotas:= cardolar->cuotas
                           xvto   := cardolar->vto
                           xsaldo := cardolar->deuda
                           xtotpago:= 0
                           cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                              xtotpago+= cobdolar->total
                              cobdolar->(dbSkip())
                           enddo
                           auxpago:= xtotpago
                           xpvto:= ctod('')
                           xsaldovenc:= 0
                           For i:= 1 to xcuotas
                              xsalcta:= round(xdeuda/xcuotas,2)
                              if auxpago>xsalcta
                                 auxpago-=xsalcta
                                 xsalcta:= 0
                              else
                                 xsalcta-= auxpago
                                 auxpago:= 0
                              endif
                              xsalcta:= round(xsalcta,2)
                              if xsalcta>0 .and. xvto<=date()-30
                                 if empty(xpvto)
                                    xpvto:= xvto
                                 endif
                                 xsaldovenc+= xsalcta
                              endif
                              xvto:= incmonth(xvto,1)
                           EndFor
                           if !empty(xpvto)
                              //acta vencida
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                           rta:= .t.
                           exit
                        endif
                     endif
                     //ver si el credito fue una renovacion (credito cancelado el mismo dia en que se renueva el credito)
                     if mae_cred->fecalta == fcanc
                        //el credito nuevo debe tener mas de la mitad de las cuotas abonadas
                        if mae_cred->cuotAdeu > mae_cred->cuotas/2
                           //y el credito anterior tiene que haber estado en mora 4
                           credact:= mae_cred->(recno())
                           auxcta:= 0
                           mae_cred->(dbgoto(credant))
                           cta_cte->(dbsetorder(1))
                           if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                              while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                                 if cta_cte->fecalt==fcanc
                                    auxcta:= cta_cte->cuota
                                    exit
                                 endif
                                 cta_cte->(dbSkip())
                              enddo
                              if auxcta > 0
                                 xvtocta:= incmonth(fstday(Mae_Cred->FecVto),auxcta)-1
                                    //fecha de 4 meses vencida
                                 if incmonth(xvtocta,3) < fcanc
                                    //entonces cancelo en mas de mora 4
                                    rta:= .t.
                                    exit
                                 endif
                              endif
                           endif
                           mae_cred->(dbgoto(credact))
                        endif
                     endif
                     //fin de ver si fue una renovacion
                  endif
               else
                  //ver acta
                  if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     if cardolar->deuda>0
                        //acta firmada
                        xdeuda := cardolar->deuda
                        xcuotas:= cardolar->cuotas
                        xvto   := cardolar->vto
                        xsaldo := cardolar->deuda
                        xtotpago:= 0
                        cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                           xtotpago+= cobdolar->total
                           cobdolar->(dbSkip())
                        enddo
                        auxpago:= xtotpago
                        xpvto:= ctod('')
                        xsaldovenc:= 0
                        For i:= 1 to xcuotas
                           xsalcta:= round(xdeuda/xcuotas,2)
                           if auxpago>xsalcta
                              auxpago-=xsalcta
                              xsalcta:= 0
                           else
                              xsalcta-= auxpago
                              auxpago:= 0
                           endif
                           xsalcta:= round(xsalcta,2)
                           if xsalcta>0 .and. xvto<=date()-30
                              if empty(xpvto)
                                 xpvto:= xvto
                              endif
                              xsaldovenc+= xsalcta
                           endif
                           xvto:= incmonth(xvto,1)
                        EndFor
                        if !empty(xpvto)
                           //acta vencida
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        rta:= .t.
                        exit
                     endif
                  else
                     if ultcred > ultcredcan
                        ultcredcan:= ultcred
                     endif
                     //credito cancelado
                     cta_cte->(dbsetorder(1))
                     if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)+str(cuotas)),.f.,.t.))
                        if fcanc < cta_cte->fecalt
                           fcanc := cta_cte->fecalt
                           credant:= mae_cred->(recno())
                        endif
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
      if rta
         return .t.
      endif
   endif
   if crta2
      mae_Cred->(cmpReturn(xDni,,2,.f.))
      mae_cred->(ordSetFocus(2))
      While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
         if mae_cred->propio$"S "
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !str(caj_cred->abogado,1)$"40"
               if !empty(caj_cred->cancela)
                  //credito cancelado
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop3<caj_cred->cancela
                        fultop3:= caj_cred->cancela
                     endif
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        actacanc:= mae_cred->fecalta
                     endif
                  else
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  rta:= .t.
                  exit
               endif
            else
               //ultimo credito que no esta en legales
               if fultop4<mae_cred->fecalta
                  fultop4:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        if cardolar->deuda>0
                           //acta firmada
                           xdeuda := cardolar->deuda
                           xcuotas:= cardolar->cuotas
                           xvto   := cardolar->vto
                           xsaldo := cardolar->deuda
                           xtotpago:= 0
                           cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                              xtotpago+= cobdolar->total
                              cobdolar->(dbSkip())
                           enddo
                           auxpago:= xtotpago
                           xpvto:= ctod('')
                           xsaldovenc:= 0
                           For i:= 1 to xcuotas
                              xsalcta:= round(xdeuda/xcuotas,2)
                              if auxpago>xsalcta
                                 auxpago-=xsalcta
                                 xsalcta:= 0
                              else
                                 xsalcta-= auxpago
                                 auxpago:= 0
                              endif
                              xsalcta:= round(xsalcta,2)
                              if xsalcta>0 .and. xvto<=date()-30
                                 if empty(xpvto)
                                    xpvto:= xvto
                                 endif
                                 xsaldovenc+= xsalcta
                              endif
                              xvto:= incmonth(xvto,1)
                           EndFor
                           if !empty(xpvto)
                              //acta vencida
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                           rta:= .t.
                           exit
                        endif
                     endif
                  endif
               else
                  //ver acta
                  if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     if cardolar->deuda>0
                        //acta firmada
                        xdeuda := cardolar->deuda
                        xcuotas:= cardolar->cuotas
                        xvto   := cardolar->vto
                        xsaldo := cardolar->deuda
                        xtotpago:= 0
                        cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                           xtotpago+= cobdolar->total
                           cobdolar->(dbSkip())
                        enddo
                        auxpago:= xtotpago
                        xpvto:= ctod('')
                        xsaldovenc:= 0
                        For i:= 1 to xcuotas
                           xsalcta:= round(xdeuda/xcuotas,2)
                           if auxpago>xsalcta
                              auxpago-=xsalcta
                              xsalcta:= 0
                           else
                              xsalcta-= auxpago
                              auxpago:= 0
                           endif
                           xsalcta:= round(xsalcta,2)
                           if xsalcta>0 .and. xvto<=date()-30
                              if empty(xpvto)
                                 xpvto:= xvto
                              endif
                              xsaldovenc+= xsalcta
                           endif
                           xvto:= incmonth(xvto,1)
                        EndFor
                        if !empty(xpvto)
                           //acta vencida
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        rta:= .t.
                        exit
                     endif
                  else
                     if ultcred > ultcredcan
                        ultcredcan:= ultcred
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
   endif
endif
if !rta
   if creditolegcan //tiene credito en abogado 4 o 5 cancelado
      if !creditoactivo //(no tiene credito activo (sin mora))
         if !empty(max(max(fultop2,fultop4),max(fuc,fra)))
            if max(fultop1,fultop3) >= max(max(fultop2,fultop4),max(fuc,fra))
               //si la cancelacion fue posterior o igual a la fecha del
               //ultimo credito otorgado
               rta:= .t. //no dar baja
               //ojo si el ultimo credito fue con acta de cancelacion
               if !empty(actacanc) .and. ultcred==actacanc
                  rta:= .f. // dar baja
               endif
               if ultcred == ultcredcan
                  rta:= .f. //dar de baja
               endif
            else
               //dar baja
               rta:= .f.
            endif
         else
            rta:= .t.  //no dar baja
         endif
      else
         //dar baja
         rta:= .f.
      endif
   else
      //dar baja
      rta:= .f.
   endif
endif
Return rta


************************************
Function GetCAct()
Local rta:= {}
Cierres->(dBSetOrder(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   Cierres->(dBSkip())
Else
   Cierres->(DBGoTop())
endif
rta:= {cierres->ano,cierres->mes}
Return rta

************************************
Function GetCAnt()
Local rta:= {}
Cierres->(dBSetOrder(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   rta:= {cierres->ano,cierres->mes}
Else
   Cierres->(DBGoTop())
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

Function getVencCont(sdni)
local rta:= ctod('')
local v:= 0
perscont->(dbSetOrder(3)) //str(dni)+str(empresa)
if perscont->(dbSeek(str(sdni,8),.f.))
   while perscont->(!eof() .and. dni==sdni)
      xempre:= perscont->empresa
      while perscont->(!eof() .and. dni==sdni .and. empresa==xempre)
         v:= perscont->venc
         perscont->(dbskip())
      enddo
      if !empty(v)
         if rta>v
	    rta:= v // tomo el primer vencimiento de contratos
	 endif
      endif
   enddo
endif
Return rta


Function viegetVencCont(sdni)
local rta:= ctod('')
local anu:= 0
perscont->(dbSetOrder(1))
if perscont->(dbSeek(str(sdni,8),.f.))
   while perscont->(!eof() .and. dni==sdni .and. empty(venc))
      if perscont->(recno())>anu
         anu:= perscont->(recno())
      endif
      perscont->(dbskip())
   enddo
   while perscont->(!eof() .and. dni==sdni)
      if perscont->(recno())>anu
         rta:= perscont->venc
      endif
      perscont->(dbskip())
   enddo
endif
Return rta
