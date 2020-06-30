#include "print.ch"

carred(.f.)

select imputarj

startprn(,1)
xtope:= ctod('21/06/99')
go top
while !Eof()
   xtt:= titular
   ttt:= 0
   while !Eof() .and. titular==xtt
      if fecha<=xtope
         ttt+= acuenta
      endif
      dbskip()
   enddo
   if ttt<>0
      ? xtt,ttt
   endif
enddo
eject
endprn()
