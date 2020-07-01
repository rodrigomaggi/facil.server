#include "print.ch"

carred(.f.)
nRecu(5,5,12,70,"INVENTARIOS JUDICIALES")
fechatope:= date()
xCred:= " "
xTarj:= " "
xGast:= " "
@ 8,6 Say "Fecha:" Get fechatope
@ 9,6 Say "Creditos:" Get xCred Picture "!" Valid xCred$"SN"
@10,6 Say "Tarjetas:" Get xTarj Picture "!" Valid xTarj$"SN"
@11,6 Say "Incluye Gastos Jud:" Get xGast Picture "!" Valid xGast$"SN"
Read
if lastkey()==27 .or. xCred+xTarj=="NN"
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
StartPrn(!vimpresora,1)
if xCred=="S"
   JudInven()
endif
if xTarj=="S"
   tJInven()
endif
EndPrn()
Return

Procedure IncInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
avto:= {}
select secretar
dbGoTo(15)
select infabog
index on codop+str(nrocredito) to xxx for !empty(nrosecreta)
Select gastoscr
set order to 2
Select mae_cred
set order to 3
Select Caj_Cred
Go top
While !Eof()
   intvenc:= 0
   if propio$"S " ;
      .and. (!(Caj_Cred->abogado==0 .or. Caj_Cred->abogado==4 .or. Caj_Cred->abogado==5) ;
      .and. (!Empty(Caj_Cred->Fec2) .and. Caj_cred->fec2<=fechatope) ;
      .and. (Empty(Caj_Cred->Cancela) .or. Caj_cred->Cancela>=fechatope))
      mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
      Select mae_cred
      rta:= CredSaldo(codop,nrocred,Caj_Cred->Fec2)
      Select mae_cred
      if round(rta,2)>0.01
         JUDtitinvent(@h)
         if vdetalla
            mae_cli->(dbSeek(mae_cred->codsolic,.f.))
            xsecret:= GetJuzgado(mae_cred->(codop+str(nrocred)))
            setcomp(.t.)
            ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2),caj_cred->fec2,xsecret
            setcomp(.f.)
         endif
         saldacum+= rta
         SAY("CREDITOS LEGALES:"+str(saldacum,12,2),21, 5)
      endif
      select caj_cred
   endif
   dbSkip()
   work()
EndDo
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
if vdetalla
   eject
endif
Return


Procedure JUDInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
avto:= {}
select secretar
dbGoTo(15)
select infabog
index on codop+str(nrocredito) to xxx for !empty(nrosecreta)
Select gastoscr
set order to 2
Select mae_cred
set order to 3
Select Caj_Cred
Go top
While !Eof()
   intvenc:= 0
   if propio$"S " ;
      .and. (!(Caj_Cred->abogado==0 .or. Caj_Cred->abogado==4 .or. Caj_Cred->abogado==5) ;
      .and. (!Empty(Caj_Cred->Fec2) .and. Caj_cred->fec2<=fechatope) ;
      .and. (Empty(Caj_Cred->Fec3) .or. Caj_cred->fec3>=fechatope) ;
      .and. (Empty(Caj_Cred->Cancela) .or. Caj_cred->Cancela>=fechatope))
      mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
      Select mae_cred
      rta:= CredSaldo(codop,nrocred,Caj_Cred->Fec2)
      Select mae_cred
      if round(rta,2)>0.01
         JUDtitinvent(@h)
         if vdetalla
            mae_cli->(dbSeek(mae_cred->codsolic,.f.))
            xsecret:= GetJuzgado(mae_cred->(codop+str(nrocred)))
            setcomp(.t.)
            ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2),caj_cred->fec2,xsecret
            setcomp(.f.)
         endif
         saldacum+= rta
         SAY("CREDITOS LEGALES:"+str(saldacum,12,2),21, 5)
      endif
      select caj_cred
   endif
   dbSkip()
   work()
EndDo
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
if vdetalla
   eject
endif
Return

Procedure GetJuzgado(xbuscar)
   local rta
   rta:= secretar->SECRETARIA
   infabog->(dbSetOrder(1))
   if infabog->(dbSeek(xbuscar,.f.))
      SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
      rta:= secretar->SECRETARIA
   endif
Return rta

Procedure tGetJuzgado(xbuscar)
   local rta
   rta:= secretar->SECRETARIA
   infabog->(dbSetOrder(1))
   if infabog->(dbSeek(xbuscar,.f.))
      SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
      rta:= secretar->SECRETARIA
   endif
Return rta

Function JUDTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                        HOJA N�",Str(h,4)
   ?
   ? "          INVENTARIO DE CREDITOS EN DEPARTAMENTO LEGALES AL",fechatope
   ?
   setComp(.t.)
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�"
   ? "       CREDITO      TITULAR                                       SALDO  FECHA  JUZGADO"
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   setComp(.f.)
   h++
endif
Return


Function CredSaldo(cod,cred,fecjuicio)
local mSald:= 0
local mLSald:= 0
local barg
local dfound
local xpos
intvenc:= 0
select cta_cte
set order to 1
barg=cod+str(cred,10)
dfound=dbSeek(barg,.f.)
if !dfound
    return 0
endif
tpagos:= 0
ultcta:= 0 //cantidad de cuotas pagas antes de juicio
mSald:=0
mLSald:= 0
gastjud:= 0
while !EOF() .and. codop+str(nrocred)==barg
   if fecalt<=fechatope
      if fecalt<fecjuicio
         ultcta:= cuota
      else
         if codint==2                            //2 - pagos
            tpagos+= haber-debe
         endif
      endif
   endif
   dbskip()
enddo
if ultcta>0
   salultcta:= mae_cred->impcuota
   dbSeek(barg+str(ultcta,2),.f.)
   while !EOF() .and. codop+str(nrocred)==barg .and. cuota==ultcta
      if fecalt<=fechatope
         if fecalt<fecjuicio
            salultcta+= debe-haber
         endif
      endif
      dbskip()
   enddo
   if salultcta>0.01
      //cuota no cancelada
      ultcta--
   endif
endif
if xGast=="S"
   gastoscr->(dbSeek(barg+dtos(fecjuicio),.t.))
   while gastoscr->(!eof() .and. codop+str(nrocred)==barg .and. fecha<=fechatope)
      gastjud+= gastoscr->monto
      gastoscr->(dbSkip())
   enddo
endif
capcta:= mae_cred->(capital/cuotas)
montodem:= mae_cred->(capcta*(cuotas-ultcta))
intjud:= 0 //intjud(fecjuicio,fechatope,montodem+gastjud)
mlSald:= montodem+gastjud+intjud-tpagos
if mlSald<0
   mlSald:= 0
endif
return mlSald

Function intjud(fecjuicio,fechatope,xmonto)
local rta:= 0
local xcantmes:= 0
if xmonto>1
   xcantmes:= lmesespunit(fstday(fecjuicio),fstday(fechatope))
   rta:= xmonto*(xcantmes/100)
endif
Return rta

Function LMesesPunit(x,f)
local xMeses:= 0
While x<f
   xMeses++
   x:= IncMonth(x,1)
endDo
Return xMeses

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
mSald:=0
while !EOF() .and. titular==titu .and. fecmov<=fechatope+10
   if fecalt<=fechatope
      if codint==1
         if cupones->(dbSeek(cta_tarj->cupon,.f.))
            if empty(cupones->plan)
               //plan de comercio
               msald+=debe-haber
            else
               //plan con interes operaciones 3000, etc
               msald+=debe-haber
               if cup_item->(dbSeek(str(cta_tarj->cupon)+xtope,.f.))
                  ctas:= cupones->cuotas-cup_item->cuota
                  CapCuo:=cupones->(impcuota/(1+comision))
                  xInteres:=(cupones->ImpCuota-CapCuo)/(1.21)
                  xIvaInt:=xInteres*.21
                  msald-=((xInteres+xIvaInt)*ctas)
               endif
            endif
         endif
      else
         if codint==2 .or. codint==10
            msald+=debe-haber
         endif
      endif
   endif
   dbskip()
enddo
if msald<0
   msald:= 0
endif
return mSald

Procedure tjInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
select gastostr
set order to 2
select secretar
dbGoTo(15)
select infabog
index on tarjeta to xxx for !empty(nrosecreta)
Select caj_tarj
index on fecha to ppp for propio$"S " .and. fecha<=fechatope .and. !(abogado==0 .or. abogado==4 .or. abogado==5) .and. (!empty(fec2) .and. fec2<=fechatope) .and.  (Empty(Caj_Tarj->Cancela) .or. Caj_Tarj->Cancela>=fechatope)
Go bottom
While !Bof()
   select tarjetas
   set order to 1
   tarjetas->(dbSeek(caj_tarj->titular))
   rta:= tjTarjSaldo(titular)
   Select tarjetas
   if round(rta,2)>0.01
      SetComp(.f.)
      tjtitinvent(@h)
      SetComp(.t.)
      if vdetalla
         mae_cli->(dbSeek(tarjetas->titular,.f.))
         xsecret:= TGetJuzgado(tarjetas->ntarj)
         ? "    ",NTARJ,mae_cli->nombre,str(rta,10,2),caj_tarj->fec2,xsecret
      endif
      par:= !par
      saldacum+= rta
      SAY("TARJETAS LEGALES:"+str(saldacum,12,2),23, 5)
   endif
   select caj_tarj
   dbSkip(-1)
   work()
EndDo
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
if vdetalla
   eject
endif
Return

Function tjTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                        HOJA N�",Str(h,4)
   ?
   ? "                INVENTARIO DE TARJETAS EN LEGALES AL",fechatope
   ?
   SetComp(.t.)
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   ? "       TARJETA           TITULAR                                       SALDO  FECHA  JUZGADO"
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   SetComp(.f.)
   h++
endif
Return


Function tjTarjSaldo(titu)
local mSald:= 0
local mLSald:= 0
local barg
local dfound
select aj_tarj
set order to 1
barg=str(titu,8)
dfound=dbSeek(barg,.f.)
if !dfound
    return 0
endif
mlSald:= 0
tpagos:= 0
deuini:= 0
while !EOF() .and. titular==titu
   if fecmov<=fechatope
      if codint==2 .and. fecmov>=caj_tarj->fec2
         tpagos+=haber-debe
      else
         if codint==1
            deuini:= debe-haber
         endif
      endif
   endif
   dbskip()
enddo
if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
   deuini:= caj_tarj->deudajudi
else
   if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))
      deuini:= cuentas->saldo
   endif
endif
gastjud:= 0
if xGast=="S"
   gastostr->(dbSeek(str(titu,8)+dtos(caj_tarj->fec2),.t.))
   while gastostr->(!eof() .and. titular==titu .and. fecha<=fechatope)
      gastjud+= gastostr->monto
      gastostr->(dbSkip())
   enddo
endif
intjud:= 0 //intjud(caj_tarj->fec2,fechatope,deuini+gastjud)
msald:= deuini+gastjud+intjud-tpagos
return mSald
