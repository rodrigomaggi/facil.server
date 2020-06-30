#INCLUDE "PRINT.CH"

carred(.f.)

startprn(,1)

select tarjetas
index on titular to xxx

go top
while !Eof()
   xtitular:= titular
   xnrosol:= nrosol
   While !Eof() .and. xtitular==titular
      if xnrosol<>nrosol
         ? xtitular,titular,xnrosol,nrosol
      endif
      dbskip()
   enddo
enddo
eject
endprn()
