
carred(.f.)

select promesas
dbsetorder(1)
select mae_Cred
dbsetorder(3)
select rec_fac
dbGoTop()
dbSeek('19990419',.t.)
While !Eof()
   if !empty(codop)
      mae_Cred->(dbSeek(rec_fac->(codop+str(nrocred)),.f.))
      xtitu:= mae_Cred->codsolic
   else
      xtitu:= titular
   endif
   promesas->(dbSeek(str(xtitu,8),.f.))
   while promesas->(!Eof() .and. codigo==xtitu)
      if promesas->fecha <= fecha .and. empty(promesas->recibo)
         promesas->(nrlock())
         promesas->recibo:= recibo
         promesas->fecrecibo:= fecha
      endif
      promesas->(dbSkip())
   enddo
   dbSkip()
Enddo
