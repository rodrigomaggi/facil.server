#include "print.ch"
CLS
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
SUC:= 0
@ 10,10 SAY "SUCURSAL N§" GET SUC PICTURE "9" VALID SUC=1 .OR. SUC=2
READ
IF LASTKEY()!=27
   ERRORLEVEL(SUC)
   QUIT
ENDIF
CLS
RETURN
