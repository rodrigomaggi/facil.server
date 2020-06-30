#INCLUDE "PRINT.CH"
local i
local h

carred(.f.)

cls

While .t.

    select pagos
    dbSetOrder(3) //PAGOS3.NTX    >>>>  DTOS(FECPRES)+STR(COMERCIO)

    xFec:= date()
    @ 5,5 Say "Fecha desde:" Get xFec
    Read
    if lastkey()==27
       exit
    endif

    startprn(,1)

    dbSeek(dtos(xFec),.t.)
    aComer:= {}

    While !Eof()
      if aScan(aComer,comercio) == 0
         aAdd(aComer,comercio)
      endif
      dbSkip()
      work()
    EndDo
    h:= 1
    aComer:= asort(aComer)
    for i:= 1 to len(aComer)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? DATE(),"                                       HOJA N§:",STR(H++,3)
         ? "LISTADO DE COMERCIOS CON CUPONES PRESENTADOS DESDE EL",xFec
         ?
      endif
      comercio->(dbSeek(aComer[i],.f.))
      ? aComer[i],comercio->nombre,comercio->domicilio,comercio->telefono
    endFor
    eject
    endprn()
enddo


