
carred(.f.)

use plastico new
index on tarjeta+dtos(vto) to ppp for !deleted() .and. norden<>0 .and. left(tarjeta,2)$"^10^25^"
go top
while !Eof()
   xtarj:= tarjeta
   gtarj:= strtran(xtarj," ","-")
   xvto:= strzero(month(vto),2)+"/"+str(year(vto),4)
   xvenc:= fstday(vto)
   xcant:= 0
   while !Eof() .and. xtarj == tarjeta .and. xvto == strzero(month(vto),2)+"/"+str(year(vto),4)
      if xcant==0
         //que paso con esta tarjeta
         //ver si se activo
         xdni:= titular
         //ojo el titular con el que se pide un plastico a veces lo cambian por otro dni cuando son adicionales
         xtarjacti:= .f.
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            anro1:= val(substr(tarjetas->ntarj,16,2))
            anro2:= val(substr(gtarj,16,2))
            if anro1==anro2
               xnro1:= val(substr(tarjetas->ntarj,4,2))
               xnro2:= val(substr(gtarj,4,2))
               do case
               case xnro1==xnro2
                  if fstday(tarjetas->venc)>=xvenc
                     xtarjacti:= .t.
                  endif
               case xnro1>xnro2
                  xtarjacti:= .t.
               endcase
            endif
         endif
         if xtarjacti
            plastico->(nrlock())
            plastico->status:= "A"
         else
            plastico->(nrlock())
            plastico->status:= "N"
         endif
      else
         plastico->(nrlock())
         plastico->status:= "R"
      endif
      xcant++
      dbskip()
   enddo
enddo

