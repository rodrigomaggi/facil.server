procedure main()
/*este proceso hay que hacerlo tipo 13:00 para que tome todos los procesos 
de la madrugada y los procesos de la noche*/
ProceOk:= {}
ProceMal:= {}

SET DATE FRENCH

use ctrlproc index ctrlpro1 new shared
dbgotop()
while !eof()
    if left(ctrlproc->proceso,2)=="LP" 
		xok:= (day(date())==12 .or. day(date())==28)
    else
		xok:= .t.
    endif
    if xok
		if ctrlproc->iniciado=="S" .and. ctrlproc->terminado=="S"
			if ctrlproc->fecha==date()
				//esta ok
				aAdd(ProceOk,ctrlproc->proceso)
			else
				//no esta ok
				aAdd(ProceMal,ctrlproc->(proceso+" "+dtoc(fecha)+" "+hora+" "+iniciado+" "+terminado))
			endif
		else
			//no esta ok	
			aAdd(ProceMal,ctrlproc->(proceso+" "+dtoc(fecha)+" "+hora+" "+iniciado+" "+terminado))
		endif
	endif
	nrlock()
	ctrlproc->iniciado:= " "
	ctrlproc->terminado:= " "
	dbunlock()
	dbcommit()
	dbskip()
enddo
xtema:= "PROCESOS DIARIOS "+dtoc(date())
if len(ProceMal)>0
    //hay procesos mal
    xtema:= "PROCESOS DIARIOS CON ERRORES "+dtoc(date())
endif
lf:= chr(10)
datos:= "<?php"+lf
datos+= "$email  = 'gerencia.facilsa@gmail.com';"+lf
if len(ProceMal)>0
	datos+= "$mail->AddCC('rodrigomaggi@gmail.com', 'Rodrigo Maggi');"+lf
	datos+= "$mail->AddCC('facilcardsa@gmail.com', 'Facil Card SA');"+lf
endif
datos+= "$tema   = '"+xtema+"';"+lf
xprocemal:= ""
if len(ProceMal)>0
	xprocemal+= "<table>"
	xprocemal+= "<tr><th>Procesos con Errores</th></tr>"
	for i:= 1 to len(ProceMal)
		xprocemal+= "<tr><td>"+ProceMal[i]+"</td></tr>"
	endfor
	xprocemal+= "<tr><td>Avisar a Matilde</td></tr>"
	xprocemal+= "</table>"
endif
datos+= "$procemal = '"+xprocemal+"';"+lf
xproceok:= ""
if len(ProceOk)>0
	xproceok+= "<table>"
	xproceok+= "<tr><th>Procesos OK</th></tr>"
	for i:= 1 to len(ProceOk)
		xproceok+= "<tr><td>"+ProceOk[i]+"</td></tr>"
	endfor
	xproceok+= "</table>"
endif
datos+= "$proceok = '"+xproceok+"';"+lf

datos+= "$body = file_get_contents('/var/www/phpmailer/ctrlproc.html', dirname(__FILE__));"+lf

datos+= "$body = str_replace('%proceok%',$proceok,$body);"+lf
datos+= "$body = str_replace('%procemal%',$procemal,$body);"+lf
datos+= "$body = str_replace('%email%',$email,$body);"+lf
datos+= "?>"
memowrit('/datos/sistema/datos.php',datos)
__run('php -f /var/www/phpmailer/enviargerencia.php')


return

**********

Function nRLock()

Local Rta:= .T.
While !RLock()
EndDo
Return Rta
