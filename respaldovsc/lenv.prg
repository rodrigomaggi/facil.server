#INCLUDE "PRINT.CH"

carred(.f.)

prnDef("\\SERVER\LEXMARK\LST")

startprn(,1)
select sol_tarj
dbSetOrder(1)
while !eof()
   xreng:= str(nsolic)+" - "+ntarj+" - "+dtoc(venc)
   xreci:= 0
   ultcod:= 0
   xrecno:= 0
   xtarj:= STR(NSOLIC)+NTARJ+DTOS(VENC)
   while !eof() .and. xtarj==STR(NSOLIC)+NTARJ+DTOS(VENC)
      if recno() > xrecno
         ultcod:= codint
         xrecno:= recno()
         xreci:= recibo
      endif
      dbskip()
   enddo
   if ultcod==4
      ? xreng,xreci
   endif
enddo
eject
endprn()

