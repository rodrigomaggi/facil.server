#INCLUDE "PRINT.CH"

carred(.f.)

prnDef("\\SERVER\LEXMARK\LST")

startprn(,1)
select limcre
dbSetOrder(1)
while !eof()
   xdni:= dni
   mlimcre:= 0
   mlimcom:= 0
   mmlimcre:= 0
   mmlimcom:= 0
   xlimcre:= limcre
   xlimcom:= limcom
   ultuser:= ""
   while !eof() .and. dni==xdni
      if userid=="CARGAINI" .or. userid=="19000001"
         mlimcre:= limcre
         mlimcom:= limcom
      endif
      if userid=="19000001"
         mmlimcre:= limcre
         mmlimcom:= limcom
      endif
      xlimcre:= limcre
      xlimcom:= limcom
      ultuser:= userid
      dbskip()
   enddo
   if tarjetas->(dbseek(xdni,.f.))
      if tarjetas->limcre<>xlimcre .or. tarjetas->limcom<>xlimcom
         ? "error ",xdni,tarjetas->limcre,xlimcre,tarjetas->limcom,xlimcom
      endif
      if tarjetas->limcre<>mlimcre .or. tarjetas->limcom<>mlimcom
         ? xdni,tarjetas->nrosol,tarjetas->limcre,tarjetas->limcom,n_whoami(ultuser)
         if mmlimcre<>0
            ?? "",mmlimcre,mmlimcom
         endif
      endif
   endif
enddo
eject
endprn()

