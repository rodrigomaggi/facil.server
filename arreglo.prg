REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")
carred(.f.)

   recanu:= "B1-22410"
   impupago->(dbSetOrder(2))
   if impupago->(dbSeek(Dtos(Date())+recanu,.f.))
      //cambiar
      impupago->(dbSetOrder(2))
      while impupago->(dbSeek(Dtos(Date())+recanu,.f.))
         impupago->(nrLock())
         replace impupago->recibo with "M1-0"
         impupago->(dbUnLock())
         impupago->(dbCommit())
         work()
      endDo
      impupago->(dbSetOrder(1))
      cta_Cte->(dbSetOrder(3))
      while cta_Cte->(dbSeek(recanu,.f.))
         cta_Cte->(nrLock())
         replace cta_Cte->recibo with "M1-0"
         cta_Cte->(dbUnLock())
         cta_Cte->(dbCommit())
         work()
      endDo
      cta_Cte->(dbSetOrder(1))
      rec_fac->(dbSetOrder(1))
      while rec_fac->(dbSeek(Dtos(Date())+recanu,.f.))
         rec_fac->(nrLock())
         replace rec_fac->recibo with "M1-0"
         rec_fac->(dbUnLock())
         rec_fac->(dbCommit())
         work()
      endDo
      rec_fac->(dbSetOrder(1))
   endif

