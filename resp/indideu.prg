procedure main()
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif
Carred(.f.)
p:= addProceso("CDSF","CARGA CD CENTRAL DEUDORES SISTEMA FINANCIERO")
? "copiando archivos"
endproceso("copiando archivo")
copy file /media/cdrom/data/cendeu.DBF to /datos/cuits/cendeu.dbf
endproceso("archivo copiado - indexando archivo")
use /datos/cuits/cendeu.dbf exclusive new
? "indexando archivos"
select cendeu
index on iden to /datos/cuits/cendeu1.ntx 
use
endproceso("archivo indexado - renombrando archivo")
? "renombrando archivos"
copy file /datos/cuits/cendeu.dbf to /datos/cuits/deudores.dbf
copy file /datos/cuits/cendeu1.ntx to /datos/cuits/deudore1.ntx
ferase("/datos/cuits/cendeu.dbf")
ferase("/datos/cuits/cendeu1.ntx")
endproceso("archivo renombrado - retirar cd")
? "retirar cd"
endproceso()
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
