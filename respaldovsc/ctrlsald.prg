#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
#include "button.ch"   // Menu definitions

pLaser:= "\\SERVER\LASER\"+upper(alltrim(netname()))+".PRN"
prnDef(pLaser)

carred(.f.)

startprn(,1)
select cta_cte
dbSetOrder(2)
xsaldo:= 0
dbGoTop()
while !Eof()
   xfec:= fecalt
   while !eof() .and. fecalt==xfec
      if propio$"S "
         xsaldo+= debe-haber
      endif
      dbSkip()
   enddo
   if xsaldo<>0
      ? xfec,str(xsaldo,12,2)
   endif
enddo
eject
endprn()
return
