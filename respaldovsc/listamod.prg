#include "print.ch"
carred(.f.)
nRecu(10,10,15,70)
xFecha1:= xFecha2:= date()
@ 11,11 Say "Cambios desde:" Get xFecha1 valid !Empty(xFecha1)
@ 12,11 Say "        hasta:" Get xFecha2 valid xFecha2>=xFecha1
read
h:= 1
modi_tar->(dbSetOrder(1))
modi_tar->(dbSeek(dtos(xFecha1),.t.))
StartPrn(,1)
setComp(.t.)
while modi_tar->(!Eof() .and. FecAlt<=xFecha2)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "FECHA:",Date(),"             PERIODO:",xFecha1,"-",xFecha2
      ? "                                                       HOJA:",Str(h,3)
      ? "  FECHA       DNI ABOGADO    PROCESO  JUICIO   ULT.PAGO UL.COMP. UL.P.LEG."
      h++
   endif
   ? modi_tar->fecAlt,modi_tar->titular,abogado->(cmpReturn(modi_tar->nabogado,{|| left(nombre,10) },1,.f.))
   ?? '',modi_tar->nfecha,modi_tar->nfec2
   //ver ultimo pago en cta_tarj y ultimo cupon
   fultpago:= fultcupon:= fultpagol:= ctod('')
   if cta_tarj->(dbSeek(str(modi_tar->titular),.f.))
      while cta_tarj->(!Eof() .and. titular==modi_tar->titular)
         if cta_tarj->codint==2
            if cta_tarj->fecalt>fultpago
               fultpago:= cta_tarj->fecalt
            endif
         endif
         if cta_tarj->codint==1
            if cta_tarj->fecalt>fultcupon
               fultcupon:= cta_tarj->fecalt
            endif
         endif
         cta_tarj->(dbSkip())
         work()
      EndDo
   endif
   if aj_tarj->(dbSeek(str(modi_tar->titular),.f.))
      while aj_tarj->(!Eof() .and. titular==modi_tar->titular)
         if aj_tarj->codint==2
            if aj_tarj->fecmov>fultpagol
               fultpagol:= aj_tarj->fecmov
            endif
         endif
         aj_tarj->(dbSkip())
         work()
      EndDo
   endif
   ?? '',fultpago,fultcupon,fultpagol
   modi_tar->(dbSkip())
EndDo
setComp(.f.)
Eject
EndPrn()
Close Data
Return
