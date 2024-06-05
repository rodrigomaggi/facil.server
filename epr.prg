#include "print.ch"
#include "inkey.ch"

/*
Procedure testqpr()
aParam:= {}
xini:= time()
aAdd(aParam,{"FECHA",date()})
aAdd(aParam,{"HORA",xini})
xid:= qpr("TEST",aParam)
//esperar la respuesta.
mendesde("aguarde hasta recibir respuesta del servidor",time(),str(xid,10))
while !file("/srv/sistema/rta/"+strzero(xid,8)+".txt.rta")
   hb_idlestate()
enddo
menhasta()
aRta:= leerrta("/srv/sistema/rta/"+strzero(xid,8)+".txt.rta")
fecha:= respuesta(aRta,"FECHA")[2]
hora:= respuesta(aRta,"HORA")[2]
Error("HORA:"+hora,"HORA ini:"+xini,str(et(date(),xini)))
return
*/

//poner en cola los procesos remotos
Procedure qpr(p,aParametros)
local nhandle
local id
local arch
local xReng
local i
local j
local aPar
id:= actrecurso(78)
arch:= "/srv/sistema/qpr/"+strzero(id,8)+".txt"
if (nHandle:= fcreate(arch,0)) == -1 
   Error("Error creando archivo QPR")
   return -1
endif
FWrite(nHandle,"PROCESO"+chr(9)+alltrim(p)+chr(10))
For i:= 1 to len(aParametros)
    aPar:= aParametros[i]
    xReng:= ""
    For j:= 1 to len(aPar)
        xReng+= xtos(aPar[j])
        if j<len(aPar)
            xReng+= chr(9)
        else
            xReng+= chr(10)
        endif
    End For
    FWrite(nHandle,xReng)
Endfor
FWrite(nHandle,"EOF")
FClose(nHandle)
Return id

function respuesta(aPar,p)
local rta:= nil
local xpos
xpos:= ascan(aPar,{|x| alltrim(upper(x[1]))==alltrim(upper(p))})
if xpos>0
    rta:= aPar[xpos]
endif
return rta

function leerrta(xarch)
local xpar
local aPar:= {}
local xpos
local i

local buff
local xsec:= second()+240

while second()<xsec
   buff:= memoread(xarch)
   if right(buff,3)=="EOF"
      exit
   endif
enddo

//leer parametros
while !empty(buff)
    xpos:= at(chr(10),buff)
    if xpos>0
    	xreng:= left(buff,xpos-1)
	    buff:= substr(buff,xpos+1)
    else
	    xreng:= buff
	    buff:= ""
    endif

    if !empty(xreng)
	    aAdd(aPar,{})
	    i:= len(aPar)
    endif    
    while len(xreng)>0
        xpos:= at(chr(9),xreng)
        if xpos>0
            xpar:= left(xreng,xpos-1)
            xreng:= substr(xreng,xpos+1)
        else
            xpar:= xreng
            xreng:= ""
        endif
        aAdd(aPar[i],xpar)
    enddo
enddo
return aPar
