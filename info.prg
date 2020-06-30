#include "print.ch"
carred(.f.)

startprn(,1)
select infabog
set order to 3
go top
setComp(.t.)
While !Eof()
   xdni:= dni
   ? dni
   pv:= .t.
   ns:= 0
   pf:= .f.
   while !Eof() .and. dni==xdni
      if !pv
         ? space(8)
      endif
      if empty(tarjeta)
         ?? "",padc(codop+"-"+alltrim(str(nrocredito)),19)
      else
         ?? "",tarjeta
      endif
      if !empty(nrosecreta) .and. nrosecreta<>ns
         ns:= nrosecreta
         pf:= .t.
         SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
         ?? "",secretar->(STR(JUZGADO)+'-'+SECRETARIA)
      else
         ?? "",space(28)
      endif
      ?? "",fecha
      if !empty(obs1+obs2+obs3)
         xxcol:= pcol()
         ?? "",obs1
         if !Empty(obs2)
            ? space(xxcol),obs2
         endif
         if !Empty(obs3)
            ? space(xxcol),obs3
         endif
      endif
      pv:= .f.
      dbSkip()
   enddo
   ? Replicate("Ä",80)
endDo
setComp(.f.)
eject
endprn()

