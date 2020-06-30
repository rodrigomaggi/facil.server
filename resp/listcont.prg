#include "print.ch"
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")
carred(.f.)

startprn(,1)
mae_Cred->(dbSetOrder(3))
cta_cte->(dbSetOrder(1))
caj_cred->(dbGoTop())
while caj_cred->(!Eof())
   if empty(caj_Cred->cancela)
      if cta_cte->(dbSeek(caj_Cred->(codop+Str(nrocred)),.f.))
         while cta_Cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
            if empty(caj_cred->fec2) .or. cta_Cte->fecalt<=caj_cred->fec2
               if cta_Cte->codint==2
                  //es un pago anterior al juicio. ver si tiene intereses en la cta.cte el dia de pago en esa cuota en ese recibo
                  if !interes(cta_Cte->recibo,cta_cte->fecalt,cta_Cte->cuota)
                     ? caj_Cred->codop,caj_Cred->nrocred,"JUICIO:",caj_cred->fec2," INCOBRABLE:",caj_cred->fec3
                     exit
                  endif
               endif
            else
               exit
            endif
            cta_cte->(dbSkip())
         enddo
      endif
   endif
   work()
   caj_cred->(dbSkip())
endDo
endprn()
Return

function interes(rec,fecha,cta)
local rn:= 0,rta:= .f.
mae_Cred->(dbSeek(caj_Cred->(codop+Str(nrocred)),.f.))
if vencimCuot(cta)<fecha
    rn:= cta_cte->(recno())
   //es un pago con atrazo
   //ver si tiene los intereses en el recibo sobre esa cuota
   if cta_cte->(dbSeek(caj_Cred->(codop+Str(nrocred)+Str(cta,2)),.f.))
      while cta_Cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred .and. cuota==cta)
//         if cta_cte->recibo==rec .and. cta_cte->fecalt==fecha
            if cta_cte->codint==3
               rta:= .t.
               exit
            endif
//         endif
         cta_Cte->(dbSkip())
      endDo
   endif
   cta_Cte->(dbGoto(rn))
else
   rta:= .t.
endif
return rta

Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)
