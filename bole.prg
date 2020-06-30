#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"

carred(.f.)

startprn(,1)
select boletin
dbsetorder(2)
dbgotop()
while !eof()
   xtitu:= titular
   ximprime:= .t.
   xleg:= .f.
   if tarjetas->(dbSeek(xtitu,.f.))
      if tarjetas->venc<date()
         if tarjetas->venc<date()-90
            if boletin->codigo>=4 .and. boletin->codigo<=6
               //extraviada o devuelta o no autorizada
               ximprime:= .f.
            else
               if "FALLE"$boletin->motivo
                  ximprime:= .f.
               endif
            endif
         endif
         xleg:= .f.
         if caj_tarj->(dbSeek(xtitu,.f.))
            xleg:= .t.
         else
            mae_cred->(dbSetOrder(1))
            if mae_cred->(dbSeek(xtitu,.f.))
               while mae_cred->(!eof() .and. codsolic==xtitu)
                  if mae_cred->propio$" S"
                     if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        xleg:= .t.
                        exit
                     endif
                  endif
                  mae_cred->(dbSkip())
               enddo
            endif
            if !xleg
               mae_cred->(dbSetOrder(2))
               if mae_cred->(dbSeek(xtitu,.f.))
                  while mae_cred->(!eof() .and. codgara==xtitu)
                     if mae_cred->propio$" S"
                        if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           xleg:= .t.
                           exit
                        endif
                     endif
                     mae_cred->(dbSkip())
                  enddo
               endif
            endif
         endif
         if xleg
            ximprime:= .f.
         endif
      else
         if caj_tarj->(dbSeek(xtitu,.f.))
            xleg:= .t.
         else
            mae_cred->(dbSetOrder(1))
            if mae_cred->(dbSeek(xtitu,.f.))
               while mae_cred->(!eof() .and. codsolic==xtitu)
                  if mae_cred->propio$" S"
                     if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        xleg:= .t.
                        exit
                     endif
                  endif
                  mae_cred->(dbSkip())
               enddo
            endif
            if !xleg
               mae_cred->(dbSetOrder(2))
               if mae_cred->(dbSeek(xtitu,.f.))
                  while mae_cred->(!eof() .and. codgara==xtitu)
                     if mae_cred->propio$" S"
                        if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           xleg:= .t.
                           exit
                        endif
                     endif
                     mae_cred->(dbSkip())
                  enddo
               endif
            endif
         endif
      endif
   endif
   if imprime=="N"
      if ximprime
         //es un error
         ? ntarj,titular,motivo,fecha,codigo,"SI - CORREGIDO"
         nrlock()
         boletin->imprime:= " "
      else
         ? ntarj,titular,motivo,fecha,codigo,"NO - OK       "
      endif
   else
      if !ximprime
         if tarjetas->venc<date()-90
            //es un error
            ? ntarj,titular,motivo,fecha,codigo,"NO - CORREGIDO"
            nrlock()
            boletin->imprime:= "N"
         else
            ? ntarj,titular,motivo,fecha,codigo,"SI - OK       "
         endif
      else
         ? ntarj,titular,motivo,fecha,codigo,"SI - OK       "
      endif
   endif
   ?? "",tarjetas->venc,if(xleg,"LEGALES","       ")
   dbskip()
   work()
enddo
endprn(, ,,,,"BOLE.TXT",)
