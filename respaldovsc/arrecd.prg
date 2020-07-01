
carred(.f.)

select confdat
dbgotop()
while !eof()
   if empty(codop) .and. (datosok=="N" .OR. datosokemp=="N") .and. fecha<=date()-30
      //ver si no se otorgo algun credito
      xcod:= ""
      xrn:= 10000000000000000
      xdni:= confdat->dni
      mae_cred->(dbSetOrder(1))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!eof() .and. codsolic==xdni)
         if mae_cred->fecalta>=confdat->fecha
            if mae_cred->(recno())<xrn
               xcod:= mae_cred->codop
               xcre:= mae_cred->nrocred
               xrn:= mae_cred->(recno())
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      mae_cred->(dbSetOrder(2))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!eof() .and. codgara==xdni)
         if mae_cred->fecalta>=confdat->fecha
            if mae_cred->(recno())<xrn
               xcod:= mae_cred->codop
               xcre:= mae_cred->nrocred
               xrn:= mae_cred->(recno())
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      if !empty(xcod)
         nrlock()
         confdat->codop:= xcod
         confdat->nrocred:= xcre
      endif
   endif
   dbSkip()
enddo


