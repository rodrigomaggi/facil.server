
carred(.f.)

select cheq_ter
dbSetOrder("CHEQ_TE2")
select cambioch
dbSetOrder(2)
dbGoTop()
while !eof()
   if !anulada
      if !mutuo
         nfac:= left(compr,8)
         xtotch:= 0
         cheq_ter->(dbSeek(nfac,.f.))
         while cheq_ter->(!Eof() .and. nrofactura==nfac)
            xtotch+= cheq_ter->importe_ch
            cheq_Ter->(dbSkip())
         enddo
         if cambioch->capital<>0
            cambioch->(nrlock())
         else
            cambioch->(nrlock())
            cambioch->capital:= xtotch
         endif
      endif
   endif
   dbSkip()
enddo
