
carred(.f.)

select mae_cli
while !eof()
   if empty(emprecod)
      codaux:= 0
      rn:= 0
      mae_cred->(dbSetOrder(1))
      mae_cred->(dbSeek(mae_cli->codigo,.f.))
      while mae_cred->(!eof() .and. codsolic==mae_cli->codigo)
         if !empty(mae_cred->emprecod)
            if mae_cred->(recno())>rn
               rn:= mae_cred->(recno())
               codaux:= mae_cred->emprecod
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      mae_cred->(dbSetOrder(2))
      mae_cred->(dbSeek(mae_cli->codigo,.f.))
      while mae_cred->(!eof() .and. codgara==mae_cli->codigo)
         if !empty(mae_cred->empregar)
            if mae_cred->(recno())>rn
               rn:= mae_cred->(recno())
               codaux:= mae_cred->empregar
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      if !empty(codaux)
         mae_cli->(nrlock())
         mae_cli->emprecod:= codaux
         mae_cli->(dbunlock())
         mae_cli->(dbCommitall())
      else
         ? "***",mae_cli->codigo
      endif
   endif
   mae_cli->(dbSkip())
enddo
