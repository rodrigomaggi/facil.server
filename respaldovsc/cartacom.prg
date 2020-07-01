#include "print.ch"

carred(.f.)

mailcom()
//marcaComercio()
return


Procedure mailCom()
Select comercio
go top
While !eof()
   xcom:= comercio->comercio
   if !mailcom->(dbSeek(xcom,.f.))
      startprint(,1)
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ? "                                                    ",tmes(date()),"   ",Str(year(date()),4)
      ?
      ? "            ",comercio->nombre
      ? "            ",comercio->responsab
      ? "            ",comercio->domicilio,barrios->(cmpreturn(comercio->barrio,{|| descrip},1,.f.))
      eject()
      endprint()
   endif
   dbSkip()
   work()
enddo
Return

Procedure MarcaComercio()
xcom:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Comercio" Get xcom Picture "99999" valid comercio->(dbSeek(xcom,.f.))
   Read
   if lastkey()==27
      exit
   endif
   @ 7,6 Say comercio->Nombre
   if mailcom->(dbSeek(xcom,.f.))
      if Confirm("comercio ya marcado",{"Ok","Borra"})==2
         mailcom->(nrlock())
         mailcom->(dbDelete())
      endif
   else
      mailcom->(ndbAppend())
      mailcom->Comercio:= xcom
      nInkey(.5)
   endif
   dbunlockall()
   dbCommitAll()
enddo
Return

