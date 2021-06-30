#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions

Procedure main()

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)

if !n_Login()
   return
endif
/*
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
*/

select tiras
set filter to empty(userid_vis)
dbgotop()

aDatos:= {}

aAdd(aDatos,{"ID"                  ,"V","verID()"          ,"@!"        ,".T.",".T."           ,Nil   })
aAdd(aDatos,{"RENG"                ,"M","RENG"             ,"@!"        ,".T.",".T."           ,Nil   })

ok6:= setkey(K_F6,{|| marcatira()})
while .t.
    @ 0,0 Say "F6 - MARCA COMO VISTA "
    abmTabla(1,,,,aDatos,0,{|| .f.}, ,{|| .f.} , ,)
    if confirm("Sale del sistema de tiras",{"No","Si"})==2
		exit
    endif
enddo
return

function marcatira()
local xtira:= tiras->id
local aRn:= {}
local rn:= tiras->(recno())
local i:= 0
local xtime:= time()
while tiras->(!bof() .and. id==xtira)
    aAdd(aRn,tiras->(recno()))
    tiras->(dbskip(-1))
enddo
tiras->(dbgoto(rn))
tiras->(dbskip())
while tiras->(!eof() .and. id==xtira)
    aAdd(aRn,tiras->(recno()))
    tiras->(dbskip())
enddo
rn:= tiras->(recno())
for i:= 1 to len(aRN)
    tiras->(dbgoto(aRN[i]))
    tiras->(nrlock())
    tiras->fecha_vis:= date()
    tiras->hora_vis:= xtime
    tiras->userid_vis:= n_userid()
endfor
tiras->(dbunlockall())
tiras->(dbcommitall())
tiras->(dbgoto(rn))
return .t.

Function verid()
local rta:= space(1+8+5)
if cab
    rta:= dtoc(fecha)+" "+left(hora,5)
endif
Return rta