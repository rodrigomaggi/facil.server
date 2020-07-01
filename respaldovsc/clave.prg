#include "print.ch"
CLS
/*
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
*/
if !getClave("R9¨")
   Return
EndIf
ERRORLEVEL(1)
QUIT
