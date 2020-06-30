#include "print.ch"
carred(.f.)
nRecu(10,10,15,70)
while .t.
   ndni:= 0
   xFecp:= xFecj:= ctod('')
   xAbo:= 0
   @ 11,11 Say "DNI:" get ndni Picture "99999999" valid {|| xx:= caj_tarj->(dbSeek(ndni,.f.)),xFecp:= caj_tarj->fecha,xFecj:= caj_tarj->fec2,xAbo:= caj_tarj->Abogado,xx}
   @ 12,11 Say "FECHA PROCESO.:" get xfecp
   @ 13,11 Say "FECHA JUDICIAL:" get xfecj
   @ 14,11 Say "ABOGADO.......:" get xAbo picture "999" valid abogado->(dbSeek(xAbo,.f.))
   Read
   if LastKey()==27
      exit
   endif
   if caj_tarj->fecha!=xFecp .or. caj_tarj->fec2!=xFecj .or. caj_tarj->abogado!=xAbo
      modi_tar->(ndbAppend())
      replace modi_tar->titular  with ndni
      replace modi_tar->fecalt   with date()
      replace modi_tar->fecha    with caj_tarj->Fecha
      replace modi_tar->fec2     with caj_tarj->Fec2
      replace modi_tar->abogado  with caj_tarj->abogado
      replace modi_tar->nfecha   with xfecp
      replace modi_tar->nfec2    with xfecj
      replace modi_tar->nabogado with xabo
      modi_tar->(dbUnLock())
      modi_tar->(dbCommit())
      caj_tarj->(nrLock())
      replace caj_tarj->Fecha   with xFecp
      replace caj_tarj->Fec2    with xFecj
      replace caj_tarj->Abogado with xAbo
      caj_tarj->(dbUnLock())
      caj_tarj->(dbCommit())
   endif
EndDo
Return
