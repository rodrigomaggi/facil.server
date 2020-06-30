#include "print.ch"

carred(.f.)

select tarjetas
index on nrosol to ppp
cont:= 0

startprn(,1)
For i:= 1 to 2300
   if !tarjetas->(dbSeek(i,.f.))
      if pcol()>73
         ?
      endif
      ?? "-"+str(i,4)
      cont++
   endif
endfor
? "CANTIDAD",CONT
eject
endprn()
