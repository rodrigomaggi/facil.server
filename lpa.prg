#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure Main(__p)

NOPROPIO  := "NF"

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

_rr:= 10
_cc:= 1
_p:= __p

carred(.f.)
_tem:= param->tem //2.5 



plaser:= GetPRN("LASER")
prndef(plaser)

/*
cierres->(dbsetorder(2))
if cierres->(dbseek(date(),.f.))
   return
endif
cierres->(dbsetorder(1))
*/
cortado:= .f.
select param
if _p==nil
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
if ctrlproc->(dbseek("LPA            ",.f.))
    ctrlproc->(nrlock())
    ctrlproc->fecha:= date()
    ctrlproc->hora:= time()
    ctrlproc->iniciado:= "S"
    ctrlproc->terminado:= " "
    ctrlproc->(dbunlock())
    ctrlproc->(dbcommit())
endif

endif

cierres->(dbsetorder(2))
cierres->(dbseek(fstday(date()),.t.))
xdiacierre:= day(cierres->feccierre)
cierres->(dbskip(-1))
xdiavto:= day(cierres->fecvenc)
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
if day(date())<=xdiavto
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})

   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1

   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
if day(date())>xdiavto .and. day(date())<=xdiacierre
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})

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
if _p<>nil
   _dni:= val(_p)
   while .t.
      _rr:= 10
      _cc:= 1
      cls
      @ 1,1 Say "DNI:" Get _dni Picture "99999999" valid tarjetas->(cmpreturn(_dni,,1,.f.))
      read
      if lastkey()==27
         exit
      endif
      @ 2,1 Say "************"
      sele tarjetas
      set order to 2
      xcod:= ""
      xcb:= 0
      xalta:= .f.
      if (dni<>0 .and. titular<>0 .and. incmonth(venc,3)>fstday(date()) ) .and. posiblealta(titular,dni,garante,ntarj,@xcod,@xalta)
	    @ 2,1 Say "DNI:"+STR(dni)+" "+mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.))
	    @ 3,1 Say "TITULAR:"+STR(titular)
	    @ 4,1 Say "TARJETA:"+ntarj
	    @ 5,1 Say "GARANTE:"+STR(garante)
	    @ 6,1 Say "COD:"+xcod
	    @ 7,1 Say "VTO:"+dtoc(venc)
      endif
      inkey(30)
   enddo    
   return
endif
startprn(.f.,1)
nlpa:= actRecurso(57)

if !file('log/lt'+substr(dtos(date()),3)+'.dbf')
   copy file ('logtarj.dbf') to ('log/lt'+substr(dtos(date()),3)+'.dbf')
endif
nuse('log/lt'+substr(dtos(date()),3),{},.t.,.t.,,"logtarj")

sele tarjetas
set order to 2
go top
setcomp(.t.)
h:= 1
? "LISTADO DE POSIBLES ALTAS N§",Str(nlpa,6)
? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
while !Eof()
   xcod:= ""
   xcb:= 0
   xalta:= .f.
   logtarj->(ndbappend())
   logtarj->AB:= "A"
   logtarj->nrolst := nlpa
   logtarj->fecha  := date()
   logtarj->hora   := time()
   logtarj->dni    := tarjetas->dni
   logtarj->titular:= tarjetas->titular
   logtarj->ntarj  := tarjetas->ntarj
   logtarj->garante:= tarjetas->garante
   logtarj->completo:= .f.
   logtarj->vencim:= tarjetas->venc
   if (dni<>0 .and. titular<>0 .and. incmonth(venc,3)>fstday(date()) ) .and. posiblealta(titular,dni,garante,ntarj,@xcod,@xalta)
      if nolistado(nlpa,dni,titular,ntarj,garante,alltrim(xcod),xalta)
         if prow() > 60
            eject
            ? "LISTADO DE POSIBLES ALTAS N§",Str(nlpa,6)
            ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
            ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
         endif
         ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),xcod,venc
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
      else
         logtarj->OBS:= "*"+logtarj->OBS
      endif
   endif
   logtarj->fin:= .t.
   say(str(tarjetas->titular),maxrow(),1)
   select tarjetas
   skip
enddo
setcomp(.f.)
eject
endprn(1,.f.)
param->(nrlock())
param->flpa:= param->lpa
param->(dbunlock())
param->(dbCommit())
if ctrlproc->(dbseek("LPA            ",.f.))
    ctrlproc->(nrlock())
    ctrlproc->terminado:= "S"
    ctrlproc->(dbunlock())
    ctrlproc->(dbcommit())
endif

Return

Function nolistado(_nlpa,_dni,_titular,_ntarj,_garante,_xobs,xalta)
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
   //si es alta automatica lo considero no listado
   //13/11/2013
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

function posiblealta(xtitular,xdni,xgarante,xntarj,xcod,xalta)
local rta:= .f.,i,lgar:= {},lcom:= 0,lcre:= 0
local esjub
xalta:= .f.
xcb:= 0
xcod:= ""
if !boletin->(cmpreturn(xntarj,,1,.f.))
   tb(_p,"NO ESTA EN BOLETIN")
   //la tarjeta no esta en boletin
   porc:= 0
   if verJub(xtitular)
      esjub:= .t.
      tb(_p,"JUBILADO")
      logtarj->obs:= "JUB-"
      if !verpagos(xtitular,@porc) //antes jverpagos 14/07/2010
         tb(_p,"FALTA PAGO")
         xcod+= "P-"
         if porc==0
            tb(_p,"ALTA POR FALTA PAGO")
            //alta al boletin
            xcod+= " !!!"
            xalta:= .t.
	    xcb:= 1 //por atrazo
         endif
         logtarj->PAGOS:= "S"
         rta:= .t.
      endif
   else
      tb(_p,"NO ES JUBILADO")
      esjub:= .f.
      if !verpagos(xtitular,@porc)
         tb(_p,"FALTA PAGO")
         xcod+= "P-"
         if porc==0
            //alta al boletin
            tb(_p,"ALTA POR FALTA PAGO")
            xcod+= " !!!"
            xalta:= .t.
	    xcb:= 1
         endif
         logtarj->PAGOS:= "S"
         rta:= .t.
      else
         tb(_p,"PAGO OK")
      endif
   endif
   xvco:= getVencCont(xtitular)
   if !empty(xvco) .and. date()>xvco-30
      tb(_p,"VENCIMIENTO DE CONTRATO")
      xcod+= "T-"
      rta:= .t.
   else
      tb(_p,"CONTRATO OK O SIN CONTRATO")   
   endif
   lgar:= listagar(xdni,@lcom,@lcre)
   for i:= 1 to len(lgar)
      if verlegal(lgar[i],xtitular)
         tb(_p,"EN LEGALES "+str(lgar[i]))
         if lgar[i]<>xtitular
            xcod+= "L("+str(lgar[i],8)+")-"
         else
            xcod+= "L-"
         endif
         logtarj->LEGALES:= "S"
         rta:= .t.
      else
         tb(_p,"NO ESTA EN LEGALES "+str(lgar[i]))
      endif
      if .t. //!esjub antes 14/07/2010
         porc:= 0
         if lgar[i]<>xtitular
            if !verpagos(lgar[i],@porc)
               tb(_p,"FALTA PAGO "+str(lgar[i]))
               xcod+= "P("+str(lgar[i],8)+")-"
               logtarj->PAGOS:= "S"
               rta:= .t.
            else
               tb(_p,"PAGOS OK "+str(lgar[i]))
            endif
         else
            tb(_p,"PAGOS OK "+str(lgar[i]))
         endif
      endif
      credmal:= ""
      if vercred(lgar[i],@credmal)
         tb(_p,"CREDITO "+str(lgar[i])+credmal)
         if lgar[i]<>xtitular
            xcod+= "C("+str(lgar[i],8)+")-"+credmal
         else
            xcod+= "C-"+credmal
            xcod+= " !!!"
            xalta:= .t.
            xcb:= 13
         endif
         logtarj->CREDITO:= "S"
         rta:= .t.
      else
         tb(_p,"CREDITOS OK "+str(lgar[i]))
      endif
      /*
      if verseven(lgar[i])
         if lgar[i]<>xtitular
            xcod+= "S("+str(lgar[i],8)+")-"
         else
            xcod+= "S-"
         endif
         rta:= .t.
      endif
      */
   endfor
   aDisponible:= CredDispo(xtitular,.t.)
   if aDisponible[1]<0 .or. aDisponible[2]<0
      tb(_p,"LIMITES "+str(aDisponible[1],10,2)+" "+str(aDisponible[2],10,2))
      xcod+= "E-"+alltrim(str(aDisponible[1],10,2))+" "+alltrim(str(aDisponible[2],10,2))
      logtarj->EXCESO:= "S"
      rta:= .t.
   else
      tb(_p,"LIMITES OK "+str(aDisponible[1],10,2)+" "+str(aDisponible[2],10,2))
   endif
   
   if !rta
      //antes estaba despues del seven. ahora esta antes de lseven 11/02/2014
      if _verbcra(xtitular)   
         xcod+= "BCRA"
         logtarj->BCRA:= "S"
         rta:= .t.
         tb(_p,"BCRA")
       endif
   endif

   if !rta
      obssev:= ""
      if verseven(xtitular,@obssev)
         xcod+= obssev
         logtarj->SEVEN:= "S"
         rta:= .t.
         tb(_p,"SEVEN "+obssev)
      else
         tb(_p,"SEVEN OK")
      endif
   endif
   
   logtarj->OBS:= alltrim(logtarj->OBS)+xcod
else
   tb(_p,"ESTA EN BOLETIN")
   xobs:= str(boletin->codigo)+" "+mot_bole->(cmpreturn(boletin->codigo,{|| alltrim(descrip) },1,.f.))+" - "
   logtarj->obs:= xobs
endif
Return rta


Function verlegal(xdni,xtitular)
local rta := caj_tarj->(dbSeek(xdni,.f.))
/* cambiado por matilde el 15/mayo 2014
if rta
   if str(caj_tarj->abogado,1)$"045" .and. !empty(caj_tarj->cancela)
      //esta cancelado en legales. en extrajudicial
      //buscar si tiene creditos posteriores a la cancelacion de extrajudicial
      mae_cred->(ordSetFocus(1))
      mae_Cred->(cmpReturn(xDni,,1,.f.))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if mae_cred->fecalta>=caj_tarj->cancela
	    rta:= .f.
	    exit
	 endif
         mae_cred->(dbskip())
      enddo      
      if rta
         mae_cred->(ordSetFocus(2))
         mae_Cred->(cmpReturn(xDni,,1,.f.))
         While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
            if mae_cred->fecalta>=caj_tarj->cancela
	       rta:= .f.
	       exit
   	    endif
            mae_cred->(dbskip())
         enddo      
         mae_cred->(ordSetFocus(1))
      endif
   endif
endif
*/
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

Function verseven(xDni,obssev)
local mdni,xsexo,rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)
cantseven:= iSeven(val(mdni),xsexo,,.f.,,,.t.)
if cantseven[1]<0
   obssev:= "ERR.SEV-"
   rta:= .t.
else
   if (cantseven[1]+cantseven[2])-(cantseven[3]+cantseven[4])>0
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
local _cuotaspagas:= 0
local _credmal:= ""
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
		     _cuotaspagas:= mae_cred->(cuotas-cuotadeu)
		     /*
		     if _cuotaspagas<2
                        _credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
		     endif		     
		     */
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
                                 if cta_cte->fecalt==fcanc .and. alltrim(cta_cte->userid)<>"SEG"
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
		     _cuotaspagas:= mae_cred->(cuotas-cuotadeu)
		     /*
		     if _cuotaspagas<2
                        _credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
		     endif		     
		     */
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
	 if _cuotaspagas>=2
            //dar baja
            rta:= .f.
	 else
	    //no dar baja
	    credmal+= _credmal
	    rta:= .t.
	 endif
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
                                 if cta_cte->fecalt==fcanc .and. alltrim(cta_cte->userid)<>"SEG"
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
