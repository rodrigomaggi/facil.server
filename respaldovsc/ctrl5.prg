#INCLUDE "PRINT.CH"

carred(.f.)

startprn(,1)

select sol_tarj
dbSetOrder(4)
set filter to adicional<>0
go top
while !Eof()
   xtitular:= adicional
   xsol:= nsolic
   while !Eof() .and. xtitular == adicional
      if xsol <> nsolic
         ? xtitular,xsol,nsolic
      endif
      dbskip()
   enddo
enddo
eject
endprn()
