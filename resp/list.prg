#include "print.ch"

carred(.f.)

select mae_Cred
Set Order To 3
Go Top
Startprn(,1)
h:= 1
While !Eof()
   xCod:= codop
   titu(@h)
   ? "*************** Codigo:",xcod
   xcont:= 1
   While !Eof() .and. codop==xcod
      ok:= .f.
      if !CAJ_Cred->(dbSeek(mae_Cred->codop+str(mae_Cred->nrocred),.f.))
         ok:= .t.
      else
         if Empty(caj_cred->fec2)
            ok:= .t.
         endif
      endif
      if ok
         if Mae_Cred->CuotAdeu>0
            if xcont==1
               titu(@h)
               ? space(5)
            endif
            if str(nrocred,6)=='******'
               xnrocred:= nrocred-9000000000
               ?? "  A"+strtran(str(xnrocred,3)," ","0")
            else
               ?? str(nrocred,6)
            endif
            xcont++
            if xcont==12
               xcont:= 1
            endif
         endif
      endIf
      dbSkip()
      Say(mae_cred->(codop+str(nrocred)),24,5)
   EndDo
EndDo
EndPrn()
Return

Function titu(h)
if h==1 .or. prow()>60
   if h>1
      eject()
   endif
   ? "Listado de creditos al",date(),time(),"             Hoja:",str(h++,3)
   ? replicate("Ä",80)
endif
return
