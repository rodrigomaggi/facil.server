#include "print.ch"

carred(.f.)
fechatope:= date()
Inven()
Return


Procedure Inven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
StartPrn(,1)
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
            titinvent(@h)
            setCourier(.t.,22)
         endif
         mae_cli->(dbSeek(tarjetas->titular,.f.))
         if par
            ?? " ³ ",NTARJ,mae_cli->nombre,str(rta,10,2)
         else
            ? "    ",NTARJ,mae_cli->nombre,str(rta,10,2)
         endif
         par:= !par
         saldacum+= rta
      endif
   endif
   dbSkip()
   work()
EndDo
setCourier(.t.,12)
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
eject
EndPrn(1,.f.)
Return

Function TitInvent(h)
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
xtope:= str(year(fechatope+1),4)+str(month(fechatope+1),2)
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
