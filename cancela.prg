// listado de cancelados judiciales de tarjeta bc. con saldo

#INCLUDE "PRINT.CH"
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

carred(.f.)

startPrn(,1)
select aj_tarj
set order to 1
select caj_tarj
set order to 1
go top
h:= 1
while !Eof()
   xsaldo:= 0
   aj_tarj->(dbSeek(str(caj_tarj->titular,8),.f.))
   while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
      xsaldo+= aj_tarj->(debe-haber)
      work()
      aj_tarj->(dbskip())
   enddo
   consaldo:= abs(xsaldo)>0.05
   canc_ctacte:= xsaldo<=0.01
   canc_fec:= !Empty(caj_tarj->cancela)
   ok:= .f.
   do case
      case consaldo .and. canc_fec
         ok:= .f.
      case canc_ctacte .and. canc_fec
         ok:= .t.
      case !canc_ctacte .and. !canc_fec
         ok:= .t.
   endcase
   if !ok
      titulst(@h)
      ? caj_tarj->titular,caj_tarj->ntarj,caj_tarj->cancela,Str(xsaldo,10,2)
   endif
   work()
   skip
EndDo
eject
EndPrn()
Return

function titulst(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Listado de Cancelaciones con errores.",date(),"   Hoja:",Str(h,4)
   ?
   ? " TITULAR TARJETA             CANCELA.    SALDO  "
   H++
endif
return
