#include "print.ch"

Procedure Main()

cls

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)

plaser:= GetPRN("LASER")
prndef(plaser)

nRecu(5,5,14,70,"INVENTARIOS")
l1:= " "
l2:= " "
l3:= " "
l4:= " "
xmoneda:= "A"
fechatope:= date()
@ 8,6 Say "Fecha:" Get fechatope
@11,6 Say "Tarjetas Act:" Get l3 Picture "!" valid l3$"SN"
@12,6 Say "         Leg:" Get l4 Picture "!" valid l4$"SN"
@13,6 Say "Moneda (PDA):" Get xmoneda Picture "!" valid xmoneda$"PDA"
Read
if lastkey()==27 .or. l3+l4=="NN"
   return
endif
vdetalla:= confirm("Detallado",{"No","Si"})==2
if lastkey()==27
   return
endif
vimpresora:= confirm("Por Impresora",{"No","Si"})==2
if lastkey()==27
   return
endif
Select Secretar
dbgotop()
dbSkip(5)
Select Cierres
Set Order To 2
dBSeek(fechatope,.t.)
dbSkip(1)
xxTope:= cierres->(str(ano)+str(mes))
StartPrn(!vimpresora,1)
if l3=="S"
   tInven()
endif
if l4=="S"
   tJInven()
endif
EndPrn()
Return


Procedure TInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
local stope:= round((495520.30*1.03)*1.03,2)
Select Cierres
Set Order To 2
dBSeek(fechatope,.t.)
dbSkip(1)
xxTope:= cierres->(str(ano)+str(mes))
Select tarjetas
dbSetOrder(0)
Go top
While !Eof()
   if dni==titular
      if Caj_Tarj->(dbSeek(tarjetas->titular,.f.)) .AND. Caj_tarj->fecha<=fechatope
         rta:= 0
      else
         rta:= TarjSaldo(titular)
      endif
      Select tarjetas
      if round(rta,2)>0.01
         if stope>0
            xdife:= round(stope-saldacum,2)
            if abs(rta-xdife)<10
               rta:= xdife
            endif
         endif
         if stope==0 .or. round(saldacum+rta,2)<=round(stope,2)
            if vdetalla
               mae_cli->(dbSeek(tarjetas->titular,.f.))
               ? "    ",NTARJ,mae_cli->codigo,mae_cli->nombre,getempjub(MAE_CLI->EMPRECOD),1,str(rta,10,2)
            endif
            saldacum+= rta
            SAY("TARJETAS ACTIVAS:"+str(saldacum,12,2),22, 5)
            if stope>0
               if round(saldacum,2)>=round(stope,2)
                  exit
               endif
            endif
         endif
      endif
   endif
   dbSkip()
   work()
EndDo
Return

Function tTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                       HOJA N§",Str(h,4)
   ?
   ? "                   INVENTARIO DE TARJETAS ACTIVAS AL",fechatope
   ?
   setCourier(.t.,22)
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "       TARJETA           TITULAR                                       SALDO      TARJETA           TITULAR                                       SALDO"
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   setCourier(.t.,12)
   h++
endif
Return


Function TarjSaldo(titu)
local mSald:= 0
local barg
local dfound
select cupones
set order to 2
select cup_item
set order to 2
select cta_tarj
set order to 1
barg=str(titu,8)
dfound=dbSeek(barg,.f.)
if !dfound
    return 0
endif
xtope:= xxtope //str(year(fechatope+1),4)+str(month(fechatope+1),2)
mcupdolar:= 0
mcuppesos:= 0
mpagos:= 0
mSald:=0
while !EOF() .and. titular==titu .and. fecmov<=fechatope+10
   if fecalt<=fechatope
      if codint==1
         if cupones->(dbSeek(cta_tarj->cupon,.f.))
            if empty(cupones->plan)
               //plan de comercio
               if cupones->moneda=="D"
                  mcupdolar+=debe-haber
               else
                  mcuppesos+=debe-haber
               endif
               msald+=debe-haber
            else
               //plan con interes operaciones 3000, etc
               if cupones->moneda=="D"
                  mcupdolar+=debe-haber
               else
                  mcuppesos+=debe-haber
               endif
               msald+=debe-haber
               //if cup_item->(dbSeek(str(cta_tarj->cupon)+xtope,.f.))
               if cup_item->(dbSeek(str(cta_tarj->cupon),.f.))
                  ctas:= cupones->cuotas-cup_item->cuota
                  CapCuo:=cupones->(impcuota/(1+comision))
                  xInteres:=(cupones->ImpCuota-CapCuo)/(1.21)
                  xIvaInt:=xInteres*.21
                  if cupones->moneda=="D"
                     mcupdolar-=((xInteres+xIvaInt)*ctas)
                  else
                     mcuppesos-=((xInteres+xIvaInt)*ctas)
                  endif
                  msald-=((xInteres+xIvaInt)*ctas)
               endif
            endif
         endif
      else
         if codint==2 .or. codint==10
            msald+=debe-haber
            mpagos+=haber-debe
         endif
      endif
   endif
   dbskip()
enddo
if msald<0
   msald:= 0
endif
mpsald:= 0
mdsald:= 0
if mSald>0
   if mpagos > mcuppesos
      mpagos -= mcuppesos
      mPSald := 0
   else
      mPSald := mcuppesos - mpagos
      mpagos := 0
   endif
   if mpagos > mcupdolar
      mpagos -= mcupdolar
      mDSald := 0
   else
      mDSald := mcupdolar - mpagos
      mpagos := 0
   endif
endif
if xmoneda=="D"
   msald:= mdsald
endif
if xmoneda=="P"
   msald:= mpsald
endif
return mSald

Procedure tjInven()
local rta:= 0
local saldacum:= 0
local saldacumej:= 0
local h:= 1
local par:= .f.
local stope:= round((405312.11*1.03)*1.03,2)
select gastostr
set order to 2
select infabog
index on tarjeta to xxx for !empty(nrosecreta)
Select caj_tarj
index on fecha to ppp for fecha<=fechatope .and. (Empty(Caj_Tarj->Cancela) .or. Caj_Tarj->Cancela>fechatope) .and. (Empty(Caj_Tarj->Fec3) .or. Caj_Tarj->Fec3>fechatope) //.AND. (!Empty(Caj_Tarj->Fec2) .and. Caj_Tarj->Fec2<=fechatope)
//Go bottom
Go Top
While !eof() //!Bof()
   select tarjetas
   set order to 1
   tarjetas->(dbSeek(caj_tarj->titular))
   rta:= tjTarjSaldo(titular)
   Select tarjetas
   if round(rta,2)>0.01
      if stope>0
         xdife:= round(stope-saldacum,2)
         if abs(rta-xdife)<10
            rta:= xdife
         endif
      endif
      if stope==0 .or. round(saldacum+rta,2)<=round(stope,2)
         if vdetalla
            mae_cli->(dbSeek(tarjetas->titular,.f.))
	    nsit:= 2
	    /*
	    if !empty(caj_tarj->fec2)
	       if caj_tarj->fec2<=fechatope
	          nsit:= 2
	       endif
	    endif
	    */
            ? "    ",NTARJ,mae_cli->codigo,mae_cli->nombre,getempjub(MAE_CLI->EMPRECOD),NSIT,str(rta,10,2)
         endif
         saldacum+= rta
         SAY("TARJETAS LEGALES:"+str(saldacum,12,2)+"  TARJETAS EXT.JUD.:"+str(saldacumej,12,2),23, 5)
         if stope>0
            if round(saldacum,2)>=round(stope,2)
               exit
            endif
         endif
      endif
   endif
   select caj_tarj
   dbSkip() //-1)
   work()
EndDo
Return

Function getempjub(x)
local rta:= "EMPLEADO"
if x>0
   if empresas->(cmpreturn(x,,1,.f.))
      if empresas->rubro==3
         rta:= "JUBILADO"
      endif
   endif
endif
Return rta

Function tjTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                       HOJA N§",Str(h,4)
   ?
   ? "                INVENTARIO DE TARJETAS EN LEGALES AL",fechatope
   ?
   SetComp(.t.)
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "       TARJETA           TITULAR                                       SALDO  FECHA  JUZGADO"
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   SetComp(.f.)
   h++
endif
Return


Function tjTarjSaldo(titu)
local mSald:= 0
local mLSald:= 0
local barg
local dfound
if caj_tarj->abogado==4 .or. caj_tarj->abogado==5 .or. caj_tarj->abogado==0
   return TarjSaldo(titu)
endif
select aj_tarj
set order to 1
barg=str(titu,8)
dfound=dbSeek(barg,.f.)
if !dfound
    return 0
endif
mSald:=0
mlSald:= 0
while !EOF() .and. titular==titu
   if fecmov<=fechatope
      if str(codint,2)$"^ 2^ 1"
         mlsald+=debe-haber
      endif
      msald+=debe-haber
   endif
   dbskip()
enddo
/*
gastostr->(dbSeek(str(titu,8)+dtos(caj_tarj->fec2),.t.))
while gastostr->(!eof() .and. titular==titu .and. fecha<=fechatope)
   mlsald+= gastostr->monto
   gastostr->(dbSkip())
enddo
*/
if msald<>0
   msald:= max(mlSald,0)
endif
return mSald

Procedure GetJuzgado(xbuscar)
   local rta:= nil
   if !empty(caj_cred->fec3) .and. caj_cred->fec3 <= fechatope
      rta:= "INCOBRABLE"
   else
      rta:= secretar->SECRETARIA
      infabog->(dbSetOrder(1))
      if infabog->(dbSeek(xbuscar,.f.))
         SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
         rta:= secretar->SECRETARIA
      endif
   endif
Return rta

Procedure tGetJuzgado(xbuscar)
   local rta:= nil
   if !empty(caj_tarj->fec3) .and. caj_tarj->fec3 <= fechatope
      rta:= "INCOBRABLE"
   else
      rta:= secretar->SECRETARIA
      infabog->(dbSetOrder(1))
      if infabog->(dbSeek(xbuscar,.f.))
         SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
         rta:= secretar->SECRETARIA
      endif
   endif
Return rta

