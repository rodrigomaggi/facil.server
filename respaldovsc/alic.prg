#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions

procedure main()
local cant:= 0
local canterror:= 0
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

Carred(.f.)

_per:= lstday(date())+1

_f1:= getenv("HOME")+"/Descargas/LUA_RETENCION_01-"+strzero(month(_per),2)+"-"+substr(str(year(_per),4),3,2)+"_AL_"+strzero(day(lstday(_per)),2)+"-"+strzero(month(_per),2)+"-"+substr(str(year(_per),4),3,2)+".txt"

if !file(_f1)
	_f1:= getenv("HOME")+"/Descargas/LUA_RETENCION_01-"+strzero(month(_per),2)+"-"+str(year(_per),4)+"_AL_"+strzero(day(lstday(_per)),2)+"-"+strzero(month(_per),2)+"-"+str(year(_per),4)+".txt"
endif 
if !file(_f1)
	? "Archivos no encontrados"
	? _f1
	?
	return .f.
endif

select alic
locate for desde==_per
if found()
	? 'Periodo ',_per,'ya cargado'
	?
	borra_archivo(_f1)
	return .f.
endif

__pv:= .t.

buff:= memoread(_f1)
if !empty(buff)
	fin:= .f.
	while !fin
		pos:= at(chr(13),buff)
		if pos>0
			//? left(buff,pos-1)
			reng:= left(buff,pos-1)
			buff:= substr(buff,pos+2)
		else
			reng:= buff
			fin:= .t.
		endif
		rengaux:= reng
		error:= .f.
		reng+= ";"
		campo:= 1
		while .t.
			pos:= at(";",reng)
			if pos>0
				val:= left(reng,pos-1)
				reng:= substr(reng,pos+1)
				do case
				case campo==1 //reg
					if len(val)==1
						_reg:= val
					else
						error:= .t.
						exit
					endif
				case campo==2 //fecha
					if len(val)==8
						_fecha:= val
					else
						error:= .t.
						exit
					endif
				case campo==3 //desde
					if len(val)==8
						_desde:= val
					else
						error:= .t.
						exit
					endif
				case campo==4 //hasta
					if len(val)==8
						_hasta:= val
					else
						error:= .t.
						exit
					endif
				case campo==5 //cuit
					if len(val)==11
						_cuit:= val
					else
						error:= .t.
						exit
					endif
				case campo==6 //tc
					if len(val)==1
						_tc:= val
					else
						error:= .t.
						exit
					endif
				case campo==7 //marca
					if len(val)==1
						_marca:= val
					else
						error:= .t.
						exit
					endif
				case campo==8 //cambio
					if len(val)==1
						_cambio:= val
					else
						error:= .t.
						exit
					endif
				case campo==9 //alicuota
					if len(val)==5
						_alicuota:= val
					else
						error:= .t.
						exit
					endif
				case campo==10
					error:= .t.
					exit
				end case
				campo++
			else
				exit
			endif
		enddo
		if !error
			if __pv
				addproceso("ALICUOTAS RETENCION IIBB",strzero(month(_per),2)+"-"+str(year(_per),4))
				__pv:= .f.
			endif

			alic->(ndbappend())
			alic->reg:= _reg
			alic->fecha:= stod(_fecha)
			alic->desde:= stod(_desde)
			alic->hasta:= stod(_hasta)
			alic->cuit:= val(_cuit)
			alic->tc:= _tc
			alic->marca:= _marca
			alic->cambio:= _cambio
			alic->alicuota:= val(strtran(_alicuota,",","."))
			cant++
		else
			canterror++
			? "Error",rengaux,campo
		endif
	enddo
endif

dbunlockall()
dbcommitall()

borra_archivo(_f1)

if !__pv
	modiproceso(,strzero(month(_per),2)+"-"+str(year(_per),4)+" Reg Ok:"+alltrim(str(cant))+" Errores:"+alltrim(str(canterror)))
	endproceso()
endif

? "Proceso completado OK"

return .t.

function borra_archivo(f)
//pasa a back y borra el archivo)
__run("mv "+f+" "+f+".bak")
return

function stod(s)
return ctod(substr(s,1,2)+"/"+substr(s,3,2)+"/"+substr(s,5,4))

function addProceso(p,d,f)
ifnil(@f,"")
procesos->(ndbappend())
procesos->id:= actrecurso(73)
procesos->fecha:= mydate()
procesos->hora:= time()
procesos->proceso:= p
procesos->detalle:= d
procesos->finalidad:= f
procesos->userid:= n_userid()
procesos->(dbunlock())
procesos->(dbcommit())
return procesos->id

function modiProceso(d,rn)
if rn<>nil
   procesos->(dbgoto(rn))
endif
procesos->(nrlock())
procesos->detalle:= d
procesos->(dbunlock())
procesos->(dbcommit())
return procesos->id



procedure endProceso(m,rn)
if rn<>nil
   procesos->(dbgoto(rn))
endif
procesos->(nrlock())
if m==nil
   procesos->horafin:= time()
else
   procesos->parcial:= time()+" "+m
endif
procesos->(dbunlock())
procesos->(dbcommit())
return

Function ActRecurso(x,lpt,tprn)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
