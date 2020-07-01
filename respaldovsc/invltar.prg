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
Select caj_tarj
index on fecha to ppp for fecha<=fechatope
Go bottom
While !Bof()
   select tarjetas
   set order to 1
   tarjetas->(dbSeek(caj_tarj->titular))
   rta:= TarjSaldo(titular)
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
   select caj_tarj
   dbSkip(-1)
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


Function TarjSaldo(titu)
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
