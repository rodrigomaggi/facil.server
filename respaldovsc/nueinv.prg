#include "print.ch"

carred(.f.)
fechatope:= date()
@ 5,5 Say "Fecha:" Get fechatope
Read
if lastkey()==27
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
Inven()
JudInven()
tInven()
tJInven()
EndPrn()
Return


Procedure Inven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
avto:= {}
Select mae_cred
Go top
While !Eof()
   intvenc:= 0
   if Caj_Cred->(dbSeek(mae_Cred->(CODOP+STR(NROCRED)),.f.)) .AND. Caj_cred->fecha<fechatope
      rta:= 0
   else
      rta:= CredSaldo(codop,nrocred,@intvenc)
   endif
   Select mae_cred
   if round(rta,2)>0.01
      if !par
         setCourier(.t.,12)
         titinvent(@h)
         setCourier(.t.,22)
      endif
      if vdetalla
         mae_cli->(dbSeek(mae_cred->codsolic,.f.))
         if par
            ?? " ³ ",codop,nrocred,mae_cli->nombre,str(rta,10,2) //,str(intvenc,10,2)
         else
            ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2) //,str(intvenc,10,2)
         endif
      endif
      par:= !par
      saldacum+= rta
      SAY("CREDITOS ACTIVOS:"+str(saldacum,12,2),20, 5)
   endif
   dbSkip()
   work()
EndDo
setCourier(.t.,12)
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
/*
xtotint:= 0
For iii:= 1 to len(aVto)
   ? aVto[iii,1],aVto[iii,2],aVto[iii,3]
   xtotint+= aVto[iii,3]
endFor
? "   INTERES VENCIDO:",str(xtotint,12,2)
*/
if vdetalla
   eject
endif
Return

Function TitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FAMA S.R.L.                                       HOJA N§",Str(h,4)
   ?
   ? "                   INVENTARIO DE CREDITOS ACTIVOS AL",fechatope
   ?
   setCourier(.t.,22)
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "       CREDITO      TITULAR                                       SALDO      CREDITO      TITULAR                                       SALDO"
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   setCourier(.t.,12)
   h++
endif
Return


Procedure JUDInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
avto:= {}
Select mae_cred
Go top
While !Eof()
   intvenc:= 0
   if Caj_Cred->(dbSeek(mae_Cred->(CODOP+STR(NROCRED)),.f.)) .AND. Caj_cred->fecha<fechatope
      rta:= CredSaldo(codop,nrocred,@intvenc)
   else
      rta:= 0
   endif
   Select mae_cred
   if round(rta,2)>0.01
      if !par
         setCourier(.t.,12)
         JUDtitinvent(@h)
         setCourier(.t.,22)
      endif
      if vdetalla
         mae_cli->(dbSeek(mae_cred->codsolic,.f.))
         if par
            ?? " ³ ",codop,nrocred,mae_cli->nombre,str(rta,10,2)  //,str(intvenc,10,2)
         else
            ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2)  //,str(intvenc,10,2)
         endif
      endif
      par:= !par
      saldacum+= rta
      SAY("CREDITOS LEGALES:"+str(saldacum,12,2),21, 5)
   endif
   dbSkip()
   work()
EndDo
setCourier(.t.,12)
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
/*
xtotint:= 0
For iii:= 1 to len(aVto)
   ? aVto[iii,1],aVto[iii,2],aVto[iii,3]
   xtotint+= aVto[iii,3]
endFor
? "   INTERES VENCIDO:",str(xtotint,12,2)
*/
if vdetalla
   eject
endif
Return

Function JUDTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FAMA S.R.L.                                       HOJA N§",Str(h,4)
   ?
   ? "          INVENTARIO DE CREDITOS EN DEPARTAMENTO LEGALES AL",fechatope
   ?
   setCourier(.t.,22)
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "       CREDITO      TITULAR                                       SALDO      CREDITO      TITULAR                                       SALDO"
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   setCourier(.t.,12)
   h++
endif
Return


Function CredSaldo(cod,cred,intvenc)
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
maxcuota:= 0
totsal:= 0
totanti:= 0
while !EOF() .and. codop+str(nrocred)==barg
   if fecalt<=fechatope
      if cuota > maxcuota
         maxcuota := cuota
         totanti:= 0
         totsal:= mae_cred->impcuota
      endif
      if codint=2                            //2 - pagos
         totanti+=debe-haber
      endif
      if cuota > 0
         totsal+= debe-haber
      endif
   endif
   dbskip()
enddo
totanti := -totanti
if totsal <= 0.01
   // la ultima cuota esta saldada
   //entonces maxcuota pagada esta ok
   totanti:= 0
else
   //sino maxcuota pagada hay que restarle 1 y totanti es el total de anticipos de la misma
   maxcuota --
endif
mlsald:= ((mae_Cred->cuotas - maxcuota) * mae_Cred->impcuota) - totanti
//hay que restar el interes de las cuotas futuras
xtotintcta:= mae_cred->(((impcuota*cuotas)-capital)/cuotas)
pvto:= mae_cred->fecvto
For iii:= 1 to mae_Cred->cuotas
   if iii >= maxcuota+1
      if pvto > fechatope
         //es una cuota a vencer
         mlsald -= xtotintcta
      endif
   endif
   pvto:= incmonth(pvto,1)
endfor

/*
//calculo del interes vencido y no cobrado a la fecha fechatope

//IMPUPAG1.NTX  >>>>  CODOP+STR(NROCRED)+STR(CUOTA)+DTOS(FECHA)
impupago->(dbSetOrder(1))
pvto:= mae_cred->fecvto
For icta:= 1 to mae_cred->cuotas
   if pvto<=fechatope
      //vencido
      xtotint:= mae_cred->(((impcuota*cuotas)-capital)/cuotas)
      impupago->(dbSeek(barg+STR(icta,2),.f.))
      while impupago->(!Eof() .and. CODOP+STR(NROCRED)+STR(CUOTA) == barg+str(icta,2))
         if impupago->fecha<=fechatope
            xtotint-= impupago->interes
         endif
         impupago->(dbSkip())
      enddo
      if round(xtotint,2)>=0.01
         //interes no cobrado y vencido
         //acumular en el total de interes
         intvenc+= xtotint
         //y acumular en el array por vto
         xxpos:= ascan(avto,{|x| x[1]==year(pvto) .and. x[2]==month(pvto)})
         if xxpos==0
            aAdd(avto,{year(pvto),month(pvto),xtotint})
         else
            avto[xxpos,3]+= xtotint
         endif
      endif
   else
      exit
   endif
   pvto:= incmonth(pvto,1)
endfor
*/
return mlSald

Procedure TInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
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
      if Caj_Tarj->(dbSeek(tarjetas->titular,.f.)) .AND. Caj_tarj->fecha<fechatope
         rta:= 0
      else
         rta:= TarjSaldo(titular)
      endif
      Select tarjetas
      if round(rta,2)>0.01
         if !par
            setCourier(.t.,12)
            ttitinvent(@h)
            setCourier(.t.,22)
         endif
         if vdetalla
            mae_cli->(dbSeek(tarjetas->titular,.f.))
            if par
               ?? " ³ ",NTARJ,mae_cli->nombre,str(rta,10,2)
            else
               ? "    ",NTARJ,mae_cli->nombre,str(rta,10,2)
            endif
         endif
         par:= !par
         saldacum+= rta
         SAY("TARJETAS ACTIVAS:"+str(saldacum,12,2),22, 5)
      endif
   endif
   dbSkip()
   work()
EndDo
setCourier(.t.,12)
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
if vdetalla
   eject
endif
Return

Function tTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FAMA S.R.L.                                       HOJA N§",Str(h,4)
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

/***********************
funcion utilizada hasta el 14/2/99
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
            if cup_item->(dbSeek(str(cta_tarj->cupon)+xtope,.f.))
               ctas:= cup_item->cuota
               msald+=cupones->impcuota*ctas
            else
               if cup_item->(dbSeek(str(cta_tarj->cupon),.f.))
                  if cup_item->(str(ano,4)+str(mes,2) <= xtope)
                     ctas:= cupones->cuotas
                     msald+=cupones->impcuota*ctas
                  endif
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
*/

Procedure tjInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
Select caj_tarj
index on fecha to ppp for fecha<=fechatope
Go bottom
While !Bof()
   select tarjetas
   set order to 1
   tarjetas->(dbSeek(caj_tarj->titular))
   rta:= tjTarjSaldo(titular)
   Select tarjetas
   if round(rta,2)>0.01
      if !par
         setCourier(.t.,12)
         tjtitinvent(@h)
         setCourier(.t.,22)
      endif
      if vdetalla
         mae_cli->(dbSeek(tarjetas->titular,.f.))
         if par
            ?? " ³ ",NTARJ,mae_cli->nombre,str(rta,10,2)
         else
            ? "    ",NTARJ,mae_cli->nombre,str(rta,10,2)
         endif
      endif
      par:= !par
      saldacum+= rta
      SAY("TARJETAS LEGALES:"+str(saldacum,12,2),23, 5)
   endif
   select caj_tarj
   dbSkip(-1)
   work()
EndDo
setCourier(.t.,12)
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
   ? "     FAMA S.R.L.                                       HOJA N§",Str(h,4)
   ?
   ? "                INVENTARIO DE TARJETAS EN LEGALES AL",fechatope
   ?
   setCourier(.t.,22)
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "       TARJETA           TITULAR                                       SALDO      TARJETA           TITULAR                                       SALDO"
   ? "     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ    ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   setCourier(.t.,12)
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
if msald<>0
   msald:= max(mlSald,0)
endif
return mSald
