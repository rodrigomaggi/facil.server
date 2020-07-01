
carred(.f.)

select mae_cred
dbsetorder(3)

dbSeek("0  ",.f.)
while !Eof() .and. codop<="1"
   mae_cli->(dbSeek(mae_Cred->codsolic,.f.))
   if mae_cli->conocio==9
      mae_cli->(nrlock())
      mae_cli->conocio := 10
   endif
   if mae_Cred->codgara<>0
      mae_cli->(dbSeek(mae_Cred->codgara,.f.))
      if mae_cli->conocio==9
         mae_cli->(nrlock())
         mae_cli->conocio := 10
      endif
   endif
   mae_cred->(dbSkip())
enddo
