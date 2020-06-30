
carred(.f.)

select mc
while !eof()
      codaux:= 0
      rn:= 0
      xdni := mc->codsolic
      mae_cred->(dbSetOrder(1))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!eof() .and. codsolic==xdni)
         if !empty(mae_cred->emprecod)
            if mae_cred->(recno())>rn
               rn:= mae_cred->(recno())
               codaux:= mae_cred->emprecod
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      mae_cred->(dbSetOrder(2))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!eof() .and. codgara==xdni)
         if !empty(mae_cred->empregar)
            if mae_cred->(recno())>rn
               rn:= mae_cred->(recno())
               codaux:= mae_cred->empregar
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      if !empty(codaux)
         mc->(nrlock())
         mc->emprecod:= codaux
         mc->(dbunlock())
         mc->(dbCommitall())
      else
         ? "***",xdni
      endif
      if mc->codgara<>0
         codaux:= 0
         rn:= 0
         xdni := mc->codgara
         mae_cred->(dbSetOrder(1))
         mae_cred->(dbSeek(xdni,.f.))
         while mae_cred->(!eof() .and. codsolic==xdni)
            if !empty(mae_cred->emprecod)
               if mae_cred->(recno())>rn
                  rn:= mae_cred->(recno())
                  codaux:= mae_cred->emprecod
               endif
            endif
            mae_cred->(dbSkip())
         enddo
         mae_cred->(dbSetOrder(2))
         mae_cred->(dbSeek(xdni,.f.))
         while mae_cred->(!eof() .and. codgara==xdni)
            if !empty(mae_cred->empregar)
               if mae_cred->(recno())>rn
                  rn:= mae_cred->(recno())
                  codaux:= mae_cred->empregar
               endif
            endif
            mae_cred->(dbSkip())
         enddo
         if !empty(codaux)
            mc->(nrlock())
            mc->empregar:= codaux
            mc->(dbunlock())
            mc->(dbCommitall())
         else
            ? "***",xdni
         endif
      endif
      mc->(dbSkip())
enddo
