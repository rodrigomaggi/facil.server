

//PROGRAMA PARA PONER EL ESTADO DE PROPIO

carred()

xred:= 1 // 1 es facil
         // 2 es credirap


nUse("divcred",{},.f.,.t.)
index on codop+str(nrocredito) to div

/*

nUse("mae_cred",{},.f.,.t.)
go top
While !Eof()
   mae_cred->propio:= mae_cred->(FPropio(codop,nrocred))
   dbskip()
   work()
Enddo
mae_cred->(nuse())

nUse("cta_cte",{},.f.,.t.)
go top
While !Eof()
   cta_cte->propio:= cta_cte->(FPropio(codop,nrocred))
   dbskip()
   work()
Enddo
cta_cte->(nuse())

nUse("aj_cred",{},.f.,.t.)
go top
While !Eof()
   aj_cred->propio:= aj_cred->(FPropio(codop,nrocred))
   dbskip()
   work()
Enddo
aj_cred->(nuse())
*/

nUse("caj_cred",{},.f.,.t.)
go top
While !Eof()
   caj_cred->propio:= caj_cred->(FPropio(codop,nrocred))
   dbskip()
   work()
Enddo
caj_cred->(nuse())

nUse("impupago",{},.f.,.t.)
go top
While !Eof()
   impupago->propio:= impupago->(FPropio(codop,nrocred))
   dbskip()
   work()
Enddo
impupago->(nuse())
Return

Function FPropio(xcod,xnro)
local rta:= 'F'
if divcred->(dbSeek(xcod+str(xnro,10),.f.))
   do case
   case divcred->empresa == 1
      if xred==1
         rta:= 'S'
      else
         rta:= 'N'
      endif
   case divcred->empresa == 2
      if xred==1
         rta:= 'N'
      else
         rta:= 'S'
      endif
   endcase
endif
Return rta
