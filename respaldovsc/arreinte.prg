

carred(.f.)

nrdesde:= 0
nridesde:= 0
nrihasta:= 0
xfecha:= date()
@ 4,5 Say "FECHA:" Get xfecha
@ 5,5 Say "RECIBO INTERNO DESDE:" Get nridesde picture "9999999999"
@ 6,5 Say "               HASTA:" Get nrihasta picture "9999999999"
@ 7,5 Say "RECIBO IMPRESO......:" Get nrdesde picture "9999999999"
read
if nrdesde<nridesde
   //el numero interno va mas grande que el externo
   //se empieza desde el primero hasta el ultimo y se va corrijiendo
   for nreci:= nridesde to nrihasta

       puntos->(dbSetOrder(2))
       while puntos->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          puntos->(nrLock())
          replace puntos->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          puntos->(ndbunlock())
          puntos->(dbCommit())
       endDo
       puntos->(dbSetOrder(1))


       impupago->(dbSetOrder(2))
       while impupago->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          impupago->(nrLock())
          replace impupago->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          impupago->(ndbunlock())
          impupago->(dbCommit())
       endDo
       impupago->(dbSetOrder(1))

       cta_Cte->(dbSetOrder(3))
       cta_Cte->(dbSeek('B2-'+AllTrim(Str(nreci,10)),.f.))
       while cta_Cte->(!eof() .and.  alltrim(recibo)=='B2-'+AllTrim(Str(nreci,10)))
          cta_cte->(dbSkip())
          xrr:= cta_cte->(recno())
          cta_cte->(dbSkip(-1))
          if cta_Cte->fecalt==xfecha
             cta_Cte->(nrLock())
             replace cta_Cte->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
             cta_Cte->(ndbunlock())
             cta_Cte->(dbCommit())
          endif
          cta_cte->(dbgoto(xrr))
       endDo
       cta_Cte->(dbSetOrder(1))

       moracpag->(dbSetOrder(3))
       while moracpag->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          moracpag->(nrLock())
          replace moracpag->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          moracpag->(ndbunlock())
          moracpag->(dbCommit())
       endDo
       moracpag->(dbSetOrder(1))

       rec_fac->(dbSetOrder(1))
       while rec_fac->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          rec_fac->(nrLock())
          replace rec_fac->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          rec_fac->(ndbunlock())
          rec_fac->(dbCommit())
       endDo
       rec_fac->(dbSetOrder(1))


       cta_tarj->(dbSetOrder(3))
       cta_tarj->(dbSeek('B2-'+AllTrim(Str(nreci,10)),.f.))
       xtitular:= 0
       while cta_tarj->(!eof() .and. alltrim(nrorec)=='B2-'+AllTrim(Str(nreci,10)))
          cta_tarj->(dbSkip())
          xrr:= cta_tarj->(recno())
          cta_tarj->(dbSkip(-1))
          if cta_tarj->fecalt==xfecha
             xtitular:= cta_tarj->titular
             cta_tarj->(nrLock())
             replace cta_tarj->nrorec with 'B2-'+AllTrim(Str(nrdesde,10))
             cta_tarj->(ndbunlock())
             cta_tarj->(dbCommit())
          endif
          cta_tarj->(dbgoto(xrr))
       endDo
       cta_tarj->(dbSetOrder(1))

       //falta
       if xtitular<>0
          imputarj->(dbSetOrder(1))
          imputarj->(dbSeek(str(xtitular,8),.f.))
          while imputarj->(!Eof() .and. titular==xtitular)
             if alltrim(imputarj->RECIBO)=='B2-'+AllTrim(Str(nreci,10))
                impuTarj->(nRLock())
                replace imputarj->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
                impuTarj->(ndbunlock())
                impuTarj->(dbCommit())
             EndIf
             imputarj->(dbSkip())
          EndDo
       endif

       nrdesde++

   endfor

else
   //el numero interno va mas grande que el externo
   //se empieza desde el primero hasta el ultimo y se va corrijiendo
   nrdesde:= nrdesde + (nrihasta - nridesde)
   for nreci:= nrihasta to nridesde step -1

       puntos->(dbSetOrder(2))
       while puntos->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          puntos->(nrLock())
          replace puntos->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          puntos->(ndbunlock())
          puntos->(dbCommit())
       endDo
       puntos->(dbSetOrder(1))


       impupago->(dbSetOrder(2))
       while impupago->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          impupago->(nrLock())
          replace impupago->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          impupago->(ndbunlock())
          impupago->(dbCommit())
       endDo
       impupago->(dbSetOrder(1))

       cta_Cte->(dbSetOrder(3))
       cta_Cte->(dbSeek('B2-'+AllTrim(Str(nreci,10)),.f.))
       while cta_Cte->(!eof() .and.  alltrim(recibo)=='B2-'+AllTrim(Str(nreci,10)))
          cta_cte->(dbSkip())
          xrr:= cta_cte->(recno())
          cta_cte->(dbSkip(-1))
          if cta_Cte->fecalt==xfecha
             cta_Cte->(nrLock())
             replace cta_Cte->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
             cta_Cte->(ndbunlock())
             cta_Cte->(dbCommit())
          endif
          cta_cte->(dbgoto(xrr))
       endDo
       cta_Cte->(dbSetOrder(1))

       moracpag->(dbSetOrder(3))
       while moracpag->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          moracpag->(nrLock())
          replace moracpag->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          moracpag->(ndbunlock())
          moracpag->(dbCommit())
       endDo
       moracpag->(dbSetOrder(1))

       rec_fac->(dbSetOrder(1))
       while rec_fac->(dbSeek(Dtos(xfecha)+'B2-'+AllTrim(Str(nreci,10)),.f.))
          rec_fac->(nrLock())
          replace rec_fac->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
          rec_fac->(ndbunlock())
          rec_fac->(dbCommit())
       endDo
       rec_fac->(dbSetOrder(1))


       cta_tarj->(dbSetOrder(3))
       cta_tarj->(dbSeek('B2-'+AllTrim(Str(nreci,10)),.f.))
       xtitular:= 0
       while cta_tarj->(!eof() .and. alltrim(nrorec)=='B2-'+AllTrim(Str(nreci,10)))
          cta_tarj->(dbSkip())
          xrr:= cta_tarj->(recno())
          cta_tarj->(dbSkip(-1))
          if cta_tarj->fecalt==xfecha
             xtitular:= cta_tarj->titular
             cta_tarj->(nrLock())
             replace cta_tarj->nrorec with 'B2-'+AllTrim(Str(nrdesde,10))
             cta_tarj->(ndbunlock())
             cta_tarj->(dbCommit())
          endif
          cta_tarj->(dbgoto(xrr))
       endDo
       cta_tarj->(dbSetOrder(1))

       //falta
       if xtitular<>0
          imputarj->(dbSetOrder(1))
          imputarj->(dbSeek(str(xtitular,8),.f.))
          while imputarj->(!Eof() .and. titular==xtitular)
             if alltrim(imputarj->RECIBO)=='B2-'+AllTrim(Str(nreci,10))
                impuTarj->(nRLock())
                replace imputarj->recibo with 'B2-'+AllTrim(Str(nrdesde,10))
                impuTarj->(ndbunlock())
                impuTarj->(dbCommit())
             EndIf
             imputarj->(dbSkip())
          EndDo
       endif

       nrdesde--

   endfor

endif
return
