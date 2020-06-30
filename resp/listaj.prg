#include "print.ch"
carred(.f.)
StartPrn(,1)
h:= 1
nUse("f:\sdf\abob",{"f:\sdf\abob1"},.t.,.t.)
cta_tarj->(dbSetOrder(1))
caj_tarj->(dbSetOrder(1))
caj_tarj->(dbGoTop())
setComp(.t.)
while caj_tarj->(!Eof())
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "FECHA:",Date()
      ? "                                                       HOJA:",Str(h,3)
      ? "     DNI ABOGADO    PROCESO  JUICIO   CANCEL.1 CANCEL.2 ULT.PAGO UL.COMP. UL.P.LEG."
      h++
   endif
   ? caj_tarj->titular,abogado->(cmpReturn(caj_tarj->abogado,{|| left(nombre,10) },1,.f.))
   if abob->(dbSeek(StrTran(Str(caj_tarj->titular,9),' ','0'),.f.))
     ?? '',abob->fecha,abob->mtipo2
   else
     ?? '',caj_tarj->fecha,caj_tarj->fec2
   endif
   ?? '',caj_tarj->cancela,abob->cancelacio
   //ver ultimo pago en cta_tarj y ultimo cupon
   fultpago:= fultcupon:= fultpagol:= ctod('')
   if cta_tarj->(dbSeek(str(caj_tarj->titular),.f.))
      while cta_tarj->(!Eof() .and. titular==caj_tarj->titular)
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
   if aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
      while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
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
   caj_tarj->(dbSkip())
EndDo
setComp(.f.)
Eject
EndPrn()
Close Data
Return
