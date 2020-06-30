#include "print.ch"

REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

carred(.f.)
modibole->(dbSetOrder(1))
auxFec:= {ctod('22/08/96'),;
          ctod('24/08/96'),;
          ctod('26/08/96'),;
          ctod('27/08/96'),;
          ctod('28/08/96'),;
          ctod('04/09/96'),;
          ctod('05/09/96')}
for i:= 1 to len(auxfec)
   modibole->(dbSeek(auxFec[i],.f.))
   while modibole->fecmod==auxfec[i]
      if modibole->operacion=="B"
         tarjetas->(cmpreturn(modibole->ntarj,,3,.f.))
         boletin->(ndbAppend())
         boletin->NTARJ           := modibole->ntarj
         boletin->TITULAR         := tarjetas->titular
         boletin->MOTIVO          := modibole->VieMotiv
         boletin->FECHA           := modibole->viefec
         boletin->USERID          := modibole->userid
         boletin->IMPRIME         := "N"
         modibole->(nrlock())
         modibole->Operacion      := "R"
      endif
      modibole->(dbSkip())
      work()
   endDo
EndFor
dbUnLockAll()
dbCommitAll()
close data
