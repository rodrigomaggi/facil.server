#INCLUDE "PRINT.CH"

carred(.f.)

startprn(,1)

select tarjetas
dbSetOrder(1)
select sol_tarj
go top
while !Eof()
   xdni:= titular
   if tarjetas->(dbSeek(xdni,.f.))
      if nsolic<>tarjetas->nrosol
         ? "T",xdni,nsolic,tarjetas->nrosol
      endif
   endif
   if adicional<>titular .and. adicional<>0
      xdni:= adicional
      if tarjetas->(dbSeek(xdni,.f.))
         if nsolic<>tarjetas->nrosol
            ? "A",xdni,nsolic,tarjetas->nrosol
         endif
      endif
   endif
   dbskip()
enddo
eject
endprn()
