#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"

NOPROPIO  := "NF"
carred(.f.)
pLaser:= "\\SERVER\LASER\"+upper(alltrim(netname()))+".PRN" //"LPT7"
prnDef(pLaser)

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
if day(date())>10 .and. day(date())<=21
   cierres->(dbSkip(-1))
   xxfec2:= cierres->feccierre
   cierres->(dbSkip(1))
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xxfec1:= cierres->feccierre+1
   xfec1:= cierres->feccierre+1
endif
if day(date())>21
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
startprn(,1)
select boletin
set filter to (codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=10) .or. codigo==13
sele tarjetas
set order to 2
go top
setcomp(.t.)
h:= 1
while !Eof()
   xobs:= ""
   if (dni<>0 .and. titular<>0) .and. (posiblecambio(titular,dni,garante,ntarj,venc,@xobs) )
      if h==1 .or. prow() > 60
         if h>1
            eject
         endif
         ? "POSIBLES CAMBIOS"
         ? "FECHA:",DATE(),TIME(),"   HOJA N§",Str(h++,4)
         ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
      endif
      ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),xobs
   endif
   say(str(tarjetas->titular),maxrow(),1)
   select tarjetas
   skip
enddo
setcomp(.f.)
eject
endprn()
Return

function posiblecambio(xtitular,xdni,xgarante,xntarj,xvenc,xobs)
local rta:= .f.,i,lgar:= {},lcom:= 0,lcre:= 0
local xcodant
local nocambio:= .t.
if boletin->(cmpreturn(xntarj,,1,.f.))
   //la tarjeta esta en boletin
   xcodant:= boletin->codigo
   xobs:= ""
   if boletin->((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=10) .or. codigo==13)
      //verificar seven (2 o mas lugares / o en fama)
      lgar:= listagar(xdni,@lcre,@lcom)
      do case
      case xcodant==1
         //estoy por atraso
         if !verpagos(xtitular)
            //sigo con atraso
            return .f.
         endif
      case xcodant==2
         //estoy con exceso
         if verexceso(xtitular,lcom,lcre)
            //sigo con exceso
            return .f.
         endif
      case xcodant==3
         //estoy por seven
         if verseven(xTitular)
            //sigo en seven
            return .f.
         endif
      case xcodant==7
         //estoy por cobrador
      case xcodant==8
         //estoy por extrajudicial
         for i:= 1 to len(lgar)
            if verlegal(lgar[i],xtitular)
               if empty(caj_tarj->fec3)
                  if str(caj_tarj->abogado,1)$"045" .or. caj_Tarj->abogado==30
                     //sigo en extra jud
                     return .f.
                  endif
               endif
            endif
         endfor
      case xcodant==9
         //estoy por abogado
         for i:= 1 to len(lgar)
            if verlegal(lgar[i],xtitular)
               if empty(caj_tarj->fec3)
                  if !(str(caj_tarj->abogado,1)$"045" .or. caj_Tarj->abogado==30)
                     //sigo en abogado
                     return .f.
                  endif
               endif
            endif
         endfor
      case xcodant==10
         //estoy por incobrable
         for i:= 1 to len(lgar)
            if verlegal(lgar[i],xtitular)
               if !empty(caj_tarj->fec3)
                  //sigo en inclobrable
                  return .f.
               endif
            endif
         endfor
      case xcodant==13
         //estoy por credito
         for i:= 1 to len(lgar)
            if vercred(lgar[i])
               //sigo por credito
               return .f.
            endif
         endfor
      endcase
      //si hay cambio
      if !verpagos(xtitular)
         xobs+= "-ATRASO"
      endif
      if verexceso(xtitular,lcom,lcre)
         xobs+= "-EXCESO"
      endif
      if verseven(xTitular)
         xobs+= "-SEVEN"
      endif
      //estoy por extrajudicial
      for i:= 1 to len(lgar)
         if verlegal(lgar[i],xtitular)
            if !empty(caj_tarj->fec3)
               xobs+= "-INCOB."
            else
               if str(caj_tarj->abogado,1)$"045" .or. caj_Tarj->abogado==30
                  xobs+= "-EX.JUD"
               else
                  xobs+= "-ABOGADO"
               endif
            endif
         endif
         if vercred(lgar[i])
            xobs+= "-CRED"
         endif
      endfor
      return !empty(xobs)
   endif
endif
Return rta

Function verlegal(xdni,xtitular)
local rta := caj_tarj->(dbSeek(xdni,.f.))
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

Function verseven(xDni)
local mDni:= rdni(xDni),rta:= .f.,xx:= 0
if moroso->(cmpReturn(mDni))
   while moroso->(!eof() .and. doc==mdni)
      xx++
      moroso->(dbSkip())
   enddo
   if xx>1
      rta:= .t.
   endif
endif
Return rta

Function verPagos(xdni)
local rta
rta:= verPag(xdni,xxfec,xxfec1,xxfec2)
if !rta
   rta:= verPag(xdni,xfec,xfec1,xfec2)
endif
Return rta

//verifica si la persona abono la mitad del saldo
Function verPag(xdni,xfec,xfec1,xfec2)
local rta:= .t.,totpago:= 0
liquida->(dbSetOrder(2))
if liquida->(dbSeek(str(xdni,8)+str(year(xfec),4)+str(month(xfec),2),.f.))
   if liquida->(SALD_ACT+DSALD_ACT) > 0
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(xdni,8)+dtos(xfec1),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni .and. fecmov<=xfec2)
         if cta_Tarj->codint==2 .or. cta_Tarj->codint==10 .or. cta_tarj->codint==13
            totpago+= cta_Tarj->(haber-debe)
         endif
         cta_tarj->(dbSkip())
      EndDo
      if round(liquida->((SALD_ACT+DSALD_ACT)*((pagomin-5)/100)) - totpago,2) > 0
      //if round(liquida->((SALD_ACT+DSALD_ACT)/2) - totpago,2) > 0
         rta:= .f.
      endif
   endif
endif
Return Rta

Function verCred(xDni)
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local creditolegcan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  if caj_cred->abogado==4 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop1<caj_cred->cancela
                        fultop1:= caj_cred->cancela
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
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                  endif
               else
                  if fultop2<mae_cred->fecalta
                     fultop2:= mae_cred->fecalta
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  //credito cancelado
                  if caj_cred->abogado==4 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     creditoactivo:= .t.
                     if fultop3<caj_cred->cancela
                        fultop3:= caj_cred->cancela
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
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                  endif
               else
                  if fultop4<mae_cred->fecalta
                     fultop4:= mae_cred->fecalta
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
   endif
endif
if !rta
   if creditolegcan
      if !creditoactivo //(sin credito activo (sin mora))
         if !empty(max(fultop2,fultop4))
            if max(fultop1,fultop3) > max(fultop2,fultop4)
               rta:= .t.
            endif
         else
            rta:= .t.
         endif
      endif
   endif
endif
Return rta

Function verExceso(xdni,lcom,lcre)
local rta:= .f.,totcomp:= 0,mescomp:= 0
cup_item->(dbSetOrder(3))
if cup_item->(dbSeek(str(xdni,8)+str(year(xxfec),4)+str(month(xxfec),2),.f.))
   cupones->(dbSetOrder(2))
   while cup_item->(!Eof() .and. titular==xdni)
      cupones->(dbSeek(cup_item->nrocupon,.f.))
      if atod({1,cup_item->mes,cup_item->ano}) > xxfec
         totcomp+= cupones->impcuota
      endif
      cup_item->(dbSkip())
   enddo
endif
if liquida->(dbSeek(str(xdni,8)+str(year(xxfec),4)+str(month(xxfec),2),.f.))
   mescomp := liquida->(SALD_ACT+DSALD_ACT)
endif
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbSeek(str(xdni,8)+dtos(xxfec1),.t.))
While cta_tarj->(!Eof() .and. titular==xdni .and. fecmov<=xxfec2)
   if cta_Tarj->codint<>1
      mescomp+= cta_Tarj->(debe-haber)
   endif
   cta_tarj->(dbSkip())
EndDo
if totcomp+mescomp > max(lcre,lcom) .or. mescomp > min(lcre,lcom)
   rta:= .t.
endif
Return Rta

************************************
Function GetCAct()
Local rta:= {}
Cierres->(dBSetOrderTo(1))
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
Cierres->(dBSetOrderTo(1))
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

Function rdni(x)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{|| DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
return strzero(rdni,8)
