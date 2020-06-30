Procedure main()

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)

While .t.

cls

   if !n_Login()
      Return
   endif

   uid:= n_userid()
   @ 5,5 Say "Usuario: "+n_WhoAmi()

   //controlar
   error:= .f.
   xing:= .t.
   cantmarc:= 0
   select reloj
   if dbSeek(uid+dtos(date()),.f.)
      while !eof() .and. userid==uid .and. fecha==date()
         xing:= !xing
         if xing
            if difHoras(xhoraant,hora) < 25
               error:= .t.
            endif
         else
            xhoraant:= hora
         endif
         cantmarc++
         dbskip()
      enddo
      if !xing
         if difHoras(xhoraant,time()) < 25
            error:= .t.
         endif
      endif
      if error
         Error("Usuario ya marco")
         loop
      endif
   endif
   @ 6,6 Say "Fecha..: "+dtoc(date())
   @ 7,6 Say "Hora...: "+time()
   dbSeek(uid,.f.,.t.)
   @ 15,6 Say "Ultima marcaci¢n: "+dtoc(reloj->fecha)+" - "+reloj->hora
   if confirm("Confirma datos:",{"No","Si"})==2
      ndbappend()
      reloj->userid := uid
      reloj->fecha  := date()
      reloj->hora   := time()
      dbunlockall()
      dbcommitall()
   endif
enddo
return

Function difHoras(xhd,xhh)
local xmind
local xminh
xmind := (Val(SubStr(xhd,1,2))*60) + (Val(subStr(xhd,4,2)))
xminh := (Val(SubStr(xhh,1,2))*60) + (Val(subStr(xhh,4,2)))
Return (xminh-xmind)
