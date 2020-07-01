procedure main()
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif
Carred(.f.)
xfecper:= date()-day(date())+1
xper:= left(dtos(xfecper),6)
xcant:= 1
home:= getenv("HOME")
while .t.
    if file(home+"/Descargas/"+xper+"DEUDORES.7Z")
	exit
    else
	xfecper:= xfecper-1
	xfecper:= xfecper-day(xfecper)+1
	xper:= left(dtos(xfecper),6)
	xcant++
	if xcant>5
	    xfecper:= date()-day(date())+1
	    xper:= left(dtos(xfecper),6)
	    exit
	endif
    endif
enddo

@ 10,1 Say "Periodo: " Get xper Picture "999999" valid file(home+"/Descargas/"+xper+"DEUDORES.7Z")
read
if lastkey()==27
    return
endif
p:= addProceso("CDSF",XPER+" CARGA CD CENTRAL DEUDORES SISTEMA FINANCIERO")
arch:= xper+"DEUDORES.7Z"
? "DESCOMPRIMIENTO ARCHIVOS"
endproceso("DESCOMPRIMIENDO ARCHIVOS "+arch)
hb_run("/srv/cuits/actu_deudores.sh "+arch)
error:= .f.

if file("/srv/cuits/deudores.txt")
    endproceso("ESPERANDO ABRIR DBF DEUDORES")
    ? "ABRIENDO DEUDORES.DBF"
    use /datos/cuits/deudores.dbf exclusive new
    While NetErr()
	use /datos/cuits/deudores.dbf exclusive new
    EndDo
    endproceso("ARCHIVO ABIERTO DBF DEUDORES")
    ? "ZAP DEUDORES.DBF"
    zap
    endproceso("ZAP DBF DEUDORES OK")

    ? "APPEND DEUDORES.DBF"
    endproceso("APPEND DBF DEUDORES INICIADO")
    appe from /datos/cuits/deudores.txt sdf
    ferase("/datos/cuits/deudores.txt")
    endproceso("APPEND DBF DEUDORES OK - INICIO DE INDEXADO")
    ? "indexando archivos DEUDORES.DBF"
    index on iden to /datos/cuits/deudore1.ntx 
    use
    hb_run("chmod 777 /datos/cuits/deudores.dbf")
    hb_run("chmod 777 /datos/cuits/deudore1.ntx")
    endproceso("INDEXADO DEUDORES OK")
else
    error:= .t.
    endproceso("NO EXISTE deudores.txt")
endif
if file("/srv/cuits/Maeent.txt")
    endproceso("ESPERANDO ABRIR DBF MAEENT")
    ? "ABRIENDO MAEENT.DBF"
    use /datos/cuits/maeent.dbf exclusive new
    While NetErr()
	use /datos/cuits/maeent.dbf exclusive new
    EndDo
    endproceso("ARCHIVO ABIERTO DBF MAEENT")
    ? "ZAP MAEENT.DBF"
    zap
    endproceso("ZAP DBF MAEENT OK")

    ? "APPEND MAEENT.DBF"
    endproceso("APPEND DBF MAEENT INICIADO")
    appe from /datos/cuits/Maeent.txt sdf
    ferase("/datos/cuits/Maeent.txt")
    endproceso("APPEND DBF MAEENT OK - INICIO DE INDEXADO")
    ? "indexando archivos MAEENT.DBF"
    index on men_codent to /datos/cuits/maeent1.ntx 
    use
    hb_run("chmod 777 /datos/cuits/maeent.dbf")
    hb_run("chmod 777 /datos/cuits/maeent1.ntx")
    endproceso("INDEXADO MAEENT OK")
else
    error:= .t.
    endproceso("NO EXISTE Maeent.txt")
endif
if error
    ? "fin del proceso con error"
    endproceso("con error")
else
    ? "fin del proceso ok"
    endproceso()
endif
return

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

*********************
Function ActRecurso(x,lpt,tprn)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
