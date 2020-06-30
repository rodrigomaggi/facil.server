#INCLUDE "PRINT.CH"

carred(.f.)

startprn(,1)

select sol_tarj
dbSetOrder(3)
select tarjetas

go top
while !Eof()
   if dni==titular
      xdni:= dni
      xsol:= nrosol
      sol_tarj->(dbSetOrder(3))
      sol_tarj->(dbSeek(xdni,.f.))
      while sol_tarj->(!Eof() .and. titular==xdni)
         if sol_tarj->nsolic<>xsol
            ? xdni,xsol,sol_tarj->nsolic
         endif
         sol_tarj->(dbSkip())
      Enddo
   else
      xdni:= dni
      xsol:= nrosol
      sol_tarj->(dbSetOrder(4))
      sol_tarj->(dbSeek(xdni,.f.))
      while sol_tarj->(!Eof() .and. adicional==xdni)
         if sol_tarj->nsolic<>xsol
            ? xdni,xsol,sol_tarj->nsolic
         endif
         sol_tarj->(dbSkip())
      Enddo
   endif
   dbskip()
enddo
eject
endprn()
