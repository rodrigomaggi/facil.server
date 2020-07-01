#INCLUDE "PRINT.CH"

carred(.f.)

prnDef("\\server\Laser\xxx.txt")

startprn(,1)
select boletin
index on str(titular)+substr(ntarj,16,2) to xxx for !(codigo==4 .or. codigo==5)
dbgotop()
while !eof()
   xtit:= titular
   xcodigo:= codigo
   xmotivo:= motivo
   while !eof() .and. titular==xtit
      if codigo<>xcodigo
         ? titular,ntarj,motivo,fecha,codigo,xcodigo,xmotivo
      endif
      dbskip()
   enddo
enddo
eject
endprn()
