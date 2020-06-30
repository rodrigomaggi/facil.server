REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

carred(.f.)
gastoscr->(dbSetOrder(1))
gastoscr->(dbSeek(dtos(date()),.f.))
While gastoscr->(!Eof() .and. fecha==date())
   if mae_Cred->(cmpreturn(gastoscr->(codop+str(nrocred)),,3,.f.))
      mae_cred->(nRLock())
      Replace mae_cred->Gastos with mae_cred->Gastos-gastoscr->Monto
      mae_cred->(ndbunlock())
      mae_cred->(dbCommit())
      gastoscr->(nrlock())
      gastoscr->(dbDelete())
   endif
   gastoscr->(dbSkip())
   Work()
EndDo
Close Data
Return
