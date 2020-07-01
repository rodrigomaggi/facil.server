#INCLUDE "PRINT.CH"

carred(.f.)

startprn(,1)

select tarjetas
index on str(nrosol)+str(titular) to xxx

go top
while !Eof()
   xnrosol:= nrosol
   xtitular:= titular
   While !Eof() .and. xnrosol==nrosol
      if xtitular<>titular
         ? xtitular,titular,xnrosol
      endif
      dbskip()
   enddo
enddo
eject
endprn()
