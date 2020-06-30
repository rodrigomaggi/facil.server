#include "print.ch"

carred(.f.)

startprn(,1)
h:= 1
tarjetas->(dbSetOrder(1))
mae_cred->(dbSetOrder(1))
ftope:= ctod("01/05/1999")
select mae_cli
dbsetorder(1)
dbSeek(100000,.t.)
While !Eof()
   xdni:= codigo
   subd:= right(alltrim(Str(xdni)),2)+"\"
   f1:= file("F:\FIRMAS\"+subd+alltrim(Str(xdni)))
   if !f1
      xok:= .f.
      if mae_cred->(dbSeek(xdni,.f.))
         While mae_cred->(!Eof() .and. codsolic==xdni)
            if mae_cred->propio$"S "
               xok:= .t.
               exit
            endif
            mae_Cred->(dbSkip())
         enddo
      endif
      if !xok
         //veo si tiene tarjeta.
         if tarjetas->(dbSeek(xdni,.f.))
            xok:= .t.
         endif
      endif
      if xok
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? "Listado de personas que falta escanear la firma   Hoja N§",str(h++,3)
            //y tienen credito o tarjeta sacada despues del a¤o 99
         endif
         ? codigo,nombre
      endif
   endif
   dbSkip()
EndDo
eject
endprn()
