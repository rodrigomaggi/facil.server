#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")
carred(.f.)
startprn(,1)
setcomp(.t.)
select caj_tarj
go top
h:= 1
while !Eof()
   if empty(cancela) .and. !empty(fec2) .and. empty(fec3)
      if h==1 .or. prow()>55
         if h>1
            eject
         endif
         ? "hoja:",str(h,4),"fecha:",date()
         ? "TITULAR  NOMBRE                            TIPO FECHA   FECHA JUDI ABOGADO"
         h++
      endif
      ? titular,mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),""
      //veo si tiene deuda inicial cargada
      if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
         ?? "M ",caj_tarj->fecjudi,str(caj_tarj->deudajudi,10,2)
      else
         if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
            ?? "D*",cuentas->fecenv,str(cuentas->saldo,10,2)
         else
            ?? "* ","********","**********"
         endif
      endif
      ?? "",fec2,abogado->(cmpReturn(caj_tarj->abogado,{|| nombre},1,.f.))
   endif
   dbskip()
enddo
setcomp(.f.)
eject
endprn()
