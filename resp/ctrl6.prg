#INCLUDE "PRINT.CH"

carred(.f.)

startprn(,1)

select tarjetas
go top
while !Eof()
   if titular==dni
      //fijarse si esta en seven por la tarjeta
      //por accion judicial y no esta en ac_jud
      if estaenseven(titular,alltrim(str(titular)))
         if moroso->quien=="AJ"


         endif
      endif
   endif
   dbskip()
enddo
eject
endprn()
return

***************
Function estaenseven(xDni,credi)
local mDni:= StrTran(Str(xDni,8),' ','0'),rta:= .f.
if moroso->(cmpReturn(mDni))
   while moroso->(!eof() .and. doc==mdni)
      if moroso->adh=="1813" .and. (credi==nil .or. alltrim(moroso->cred)==alltrim(credi))
         rta:= .t.
         exit
      endif
      moroso->(dbSkip())
   enddo
endif
Return rta

