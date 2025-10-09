#include "error.ch"
#include "inkey.ch"
#include "print.ch"
#include "button.ch"

procedure main()
local aDir
_sourcedbf:= '/datos'
carred(.f.)
_auxsec:= seconds()
_auxfec:= date()

while .t.
    //hb_idlestate()
    hb_idlesleep(1)
    _senactu:= .f.
    if date()>_auxfec .or. seconds()>_auxsec 
        procrem->(nrlock())
        procrem->fecha:= date()
        procrem->hora:= time()
        procrem->status:= "0"
        procrem->(dbunlock())
        procrem->(dbcommit())
        //_auxsec:= seconds()+(60*10)
        _auxsec:= seconds()+10
        _auxfec:= date()
        _senactu:= .t.
    endif

    aDir:= Directory("sqpr/*.txt")
    aDir:= aSort(aDir,,,{|x,y| val(left(x[1],8))<val(left(y[1],8))})
    aEval(aDir,{|aFile| epr(aFile)})

    if _senactu
        procrem->(nrlock())
        procrem->fecha1:= date()
        procrem->hora1:= time()
        procrem->status:= "1"
        procrem->(dbunlock())
        procrem->(dbcommit())
   endif
    //hacer pausas de 3 minutos
    if len(aDir)==0
      hb_idlesleep(1)
      /*
      __fec:= date()
      _sec:= second()+15

      while second()<_sec
         if __fec<>date()
            exit
         endif
         hb_idlestate()
      enddo
      */
    endif
   

enddo
return

procedure epr(aFile)
local nHandle
local aPar
local i
local xtab:= chr(9)
local xlf:= chr(10)

hb_idlestate()
aPar:= leerparam(aFile[1])

arch:= "srta/"+aFile[1]+".rta"

IF len(aPar)>0
    frename('sqpr/'+aFile[1],'sprexec/'+aFile[1])
    pproc:= parametro(aPar,"PROCESO")
    if pproc<>nil
        proceso:= &("{|aPar| "+alltrim(pproc[2])+"(aPar) }")
		   aRta:= eval(proceso, aPar)
        frename('sprexec/'+aFile[1],'sprexec2/'+aFile[1])

		if aRta<>nil
	   	IF (nHandle := FCREATE(arch, 0)) == -1
				? "File cannot be created:", FERROR()
		   ELSE
				FOR i:= 1 to len(aRta)
			    	for j:= 1 to len(aRta[i])
						FWRITE(nHandle, aRta[i,j])
						if j==len(aRta[i])
						    FWRITE(nHandle, xlf)
						else
						    FWRITE(nHandle, xtab)
						endif
				    end for
				END FOR
				FWRITE(nHandle,"EOF")
				FCLOSE(nHandle)
				//copiar al servidor.
				reintentos:= 0
				while reintentos<10
               __run("./rta.local.sh "+arch+" > "+afile[1]+".res")
               buff:= memoread(afile[1]+".res")
               if "transferido"$buff
                  ferase(aFile[1]+".res")
                  exit
               endif
               reintentos++
				enddo
		    ENDIF
		endif
	else
		frename('sqpr/'+aFile[1],'sprnoexec/'+aFile[1])
	endif
else
    frename('sqpr/'+aFile[1],'sprnoexec/'+aFile[1])
ENDIF
close data
return

function ractrecurso(aPar)
local n
local xid
local can
local i
local aRta:= {}
can:= val(parametro(aPar,"CANTIDAD")[2])
for i:= 1 to can
   n:= val(parametro(aPar,"RECURSO"+strzero(i,2))[2])
   c:= val(parametro(aPar,"RECURSO"+strzero(i,2))[3])
   xid:= ActRecurso(n,c)-c+1
   aAdd(aRta,{"RECURSO"+strzero(i,2),str(xid,10)})
end for
return aClone(aRta)

Function ActRecurso(x,c)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),Field->NUMERO:= Field->NUMERO+c,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta


Function DelConc(aPar)
xintorig:= val(parametro(aPar,"INTERORI")[2])
decrbco->(dbsetorder(2))
if decrbco->(dbseek(xIntOrig,.f.))
   while decrbco->(!eof() .and. interori==xIntOrig)
      ctaban->(dbsetorder(2)) //ctabanc+dtos(fecemis)
      ctaban->(dbseek(decrbco->(bco+dtos(fecha)),.f.))
      while ctaban->(!eof() .and. ctabanc==decrbco->bco .and. fecemis==decrbco->fecha)
         if ctaban->nromov==decrbco->id
            //borrar
            ctaban->(nrlock())
            ctaban->(dbdelete())
         endif
         ctaban->(dbskip())
      enddo
      //borrar
      decrbco->(nrlock())
      decrbco->(dbdelete())
      decrbco->(dbskip())
   enddo
   dbunlockall()
   dbcommitall()
endif
Return nil

Function f6xmil(aPar)
xLeyChe:= val(parametro(aPar,"MONTO")[2])
xbanco:= parametro(aPar,"BCO")[2]
xFecha:= CTOD(parametro(aPar,"FECHA")[2])
xid:= val(parametro(aPar,"ID")[2])
xHora:= parametro(aPar,"HORA")[2]
xdeta:= parametro(aPar,"DETALLE")[2]
xdebcre:= parametro(aPar,"DEBCRE")[2]
xintori:= val(parametro(aPar,"INTERORI")[2])
ninterno:= val(parametro(aPar,"INTERNO")[2])
xcodmov:= parametro(aPar,"CODMOV")[2]
xsigno:= val(parametro(aPar,"SIGNO")[2])

   decrbco->(ndbAppend())
   decrbco->ID         := xid
   decrbco->FECHA      := xfecha
   decrbco->HORA       := xhora
   decrbco->FECCOMP    := xfecha
   decrbco->MONTO      := xleyche
   decrbco->BCO        := xbanco
   decrbco->DETALLE    := xdeta
   decrbco->DEBCRE     := xdebcre
   decrbco->interori   := xintori

   ctaban->(ndbAppend())
   ctaban->nromov  := xID
   ctaban->ctabanc := xBanco
   ctaban->fecemis := xfecha
   ctaban->fecacre := xfecha
   ctaban->fecconf := xfecha
   ctaban->detalle := xDeta
   ctaban->codmov  := xcodmov
 
   if xsigno==1
      ctaban->haber   := xLeyChe
   else
      ctaban->debe    := -xLeyChe
   endif
   CtaBan->NroInt := nInterno
   decrbco->interno  := nInterno
   dbunlockall()
   dbcommitall()
return nil //antes no decia nada

Function f12xmil(aPar)
    xLeyChe:= val(parametro(aPar,"MONTO")[2])
    xbanco:= parametro(aPar,"BCO")[2]
    xFecha:= CTOD(parametro(aPar,"FECHA")[2])
    xid:= val(parametro(aPar,"ID")[2])
    xHora:= parametro(aPar,"HORA")[2]
    xdeta:= parametro(aPar,"DETALLE")[2]
    xdebcre:= parametro(aPar,"DEBCRE")[2]
    xintori:= val(parametro(aPar,"INTERORI")[2])
    ninterno:= val(parametro(aPar,"INTERNO")[2])
    xcodmov:= parametro(aPar,"CODMOV")[2]
    xsigno:= val(parametro(aPar,"SIGNO")[2])
    
       decrbco->(ndbAppend())
       decrbco->ID         := xid
       decrbco->FECHA      := xfecha
       decrbco->HORA       := xhora
       decrbco->FECCOMP    := xfecha
       decrbco->MONTO      := xleyche
       decrbco->BCO        := xbanco
       decrbco->DETALLE    := xdeta
       decrbco->DEBCRE     := xdebcre
       decrbco->interori   := xintori
    
       ctaban->(ndbAppend())
       ctaban->nromov  := xID
       ctaban->ctabanc := xBanco
       ctaban->fecemis := xfecha
       ctaban->fecacre := xfecha
       ctaban->fecconf := xfecha
       ctaban->detalle := xDeta
       ctaban->codmov  := xcodmov
     
       if xsigno==1
          ctaban->haber   := xLeyChe
       else
          ctaban->debe    := -xLeyChe
       endif
       CtaBan->NroInt := nInterno
       decrbco->interno  := nInterno
       dbunlockall()
       dbcommitall()
    return nil //antes no decia nada
    

Function f49xmil(aPar)
xIngBru:= val(parametro(aPar,"MONTO")[2])
xbanco:= parametro(aPar,"BCO")[2]
xFecha:= CTOD(parametro(aPar,"FECHA")[2])
xid:= val(parametro(aPar,"ID")[2])
xHora:= parametro(aPar,"HORA")[2]
xdeta:= parametro(aPar,"DETALLE")[2]
xdebcre:= parametro(aPar,"DEBCRE")[2]
xintori:= val(parametro(aPar,"INTERORI")[2])
ninterno:= val(parametro(aPar,"INTERNO")[2])
xcodmov:= parametro(aPar,"CODMOV")[2]
xsigno:= val(parametro(aPar,"SIGNO")[2])

   decrbco->(ndbAppend())
   decrbco->ID         := xid
   decrbco->FECHA      := xfecha
   decrbco->HORA       := xhora
   decrbco->FECCOMP    := xfecha
   decrbco->MONTO      := xingbru
   decrbco->BCO        := xbanco
   decrbco->DETALLE    := xdeta
   decrbco->DEBCRE     := xdebcre
   decrbco->interori   := xintori

   ctaban->(ndbAppend())
   ctaban->nromov  := xID
   ctaban->ctabanc := xBanco
   ctaban->fecemis := xfecha
   ctaban->fecacre := xfecha
   ctaban->fecconf := xfecha
   ctaban->detalle := xDeta
   ctaban->codmov  := xcodmov
 
   if xsigno==1
      ctaban->haber   := xIngBru
   else
      ctaban->debe    := -xIngBru
   endif
   CtaBan->NroInt := nInterno
   decrbco->interno  := nInterno
   dbunlockall()
   dbcommitall()
return nil


function test(aPar)
local aRta:= {}
aAdd(aRta,{"FECHA",dtoc(date())})
aAdd(aRta,{"HORA",time()})
return aClone(aRta)

function parametro(aPar,p)
local rta:= nil
local xpos
xpos:= ascan(aPar,{|x| alltrim(upper(x[1]))==alltrim(upper(p))})
if xpos>0
    rta:= aPar[xpos]
endif
return rta

function leerparam(xarch)
local xpar
local aPar:= {}
local xpos
local i

local buff:= ""
local xsec:= second()+240

while second()<xsec
   buff:= memoread("sqpr/"+xarch)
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
    while !empty(xreng)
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

