#include "print.ch"

/*
**************************************************
PLASTICO.DBF   ---->
PLASTIC1.NTX  >>>>  DTOS(FECHA)+STR(TITULAR)
PLASTIC2.NTX  >>>>  STR(TITULAR)+DTOS(FECHA)

**************************************************
TARJETAS.DBF   ---->
TARJETA1.NTX  >>>>  DNI
TARJETA2.NTX  >>>>  TITULAR
TARJETA3.NTX  >>>>  NTARJ
TARJETA4.NTX  >>>>  GARANTE
*/
carred(.f.)

h:= 1
startprn(,1)
select tarjetas
set order to 3

select plastico
index on nombre to plastmp for left(tarjeta,2)=="10" .and. norden<>0
go top
While !Eof()
   xxtarj:= tarjeta
   xxtarj:= strtran(xxtarj," ","-")+"  "
   if !tarjetas->(dbSeek(xxtarj,.f.))
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ?
         ? "Listado de plasticos sin entregar al",date(),time()
         ? "                                       Hoja",str(h++,3)
         ?
      endif
      ? tarjeta,nombre,vto
   endif
   dbskip()
enddo
eject
endprn()
close data
