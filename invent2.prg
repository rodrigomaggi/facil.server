#include "print.ch"

carred(.f.)
fechatope:= ctod('31/05/97')
Inven()
//JudInven()
Return


Procedure Inven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
StartPrn(,1)
Select mae_cred
dbSetOrder(4)
Go Bottom
dbSeek(dtos(fechatope+1),.t.)
While !Bof()
   if Caj_Cred->(dbSeek(mae_Cred->(CODOP+STR(NROCRED)),.f.)) .AND. Caj_cred->fecha<fechatope
      rta:= 0
   else
      rta:= CredSaldo(codop,nrocred)
   endif
   Select mae_cred
   if round(rta,2)>0.01
      if .t. //!redondeo(saldacum+rta)
         if !par
            setCourier(.t.,12)
            titinvent(@h)
            setCourier(.t.,22)
         endif
         mae_cli->(dbSeek(mae_cred->codsolic,.f.))
         if par
            ?? " ³ ",codop,nrocred,mae_cli->nombre,str(rta,10,2)
         else
            ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2)
         endif
         par:= !par
         saldacum+= rta
         if saldacum>=679259.53
            exit
         endif
      endif
   endif
   dbSkip(-1)
   work()
EndDo
setCourier(.t.,12)
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
eject
EndPrn()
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
StartPrn(,1)
Select mae_cred
dbSetOrder(4)
Go Bottom
While !Eof()
   if Caj_Cred->(dbSeek(mae_Cred->(CODOP+STR(NROCRED)),.f.)) .AND. Caj_cred->fecha<fechatope
      rta:= CredSaldo(codop,nrocred)
   else
      rta:= 0
   endif
   Select mae_cred
   if round(rta,2)>0.01
      if .t. //!JUDredondeo(saldacum+rta)
         if !par
            setCourier(.t.,12)
            JUDtitinvent(@h)
            setCourier(.t.,22)
         endif
         mae_cli->(dbSeek(mae_cred->codsolic,.f.))
         if par
            ?? " ³ ",codop,nrocred,mae_cli->nombre,str(rta,10,2)
         else
            ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2)
         endif
         par:= !par
         saldacum+= rta
         /*
         if jrfin(saldacum)
            exit
         endif
         */
      endif
   endif
   dbSkip()
   work()
EndDo
setCourier(.t.,12)
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
eject
EndPrn()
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


Function CredSaldo(cod,cred)
local mSald:= 0
local mLSald:= 0
local barg
local dfound
local xpos
select cta_cte
set order to 1
barg=cod+str(cred,10)
dfound=dbSeek(barg,.f.)
if !dfound
    select cta_hist
    dfound=dbSeek(barg,.f.)
    if !dfound
       return 0
    endif
endif
mLSald:= 0
while !EOF() .and. codop+str(nrocred)==barg
   if fecalt<=fechatope
      if codint=1                            //monto doc
         mlsald+= mae_cred->capital
      endif
      if codint=2                            //2 - pagos
         mlsald+=debe-haber
      endif
   endif
   dbskip()
enddo
if mlsald<>0
   mlsald:= max(mlsald,0)
endif
return mlSald
