procedure main()
/*control que qpr y procremoto esta funcionando 
sino lo cierra y envia un mail*/
ProceOk:= {}
ProceMal:= {}

SET DATE FRENCH

use qpr/qpr new shared
dbgotop()
//while .t.
    xtime:= time()
    xdate:= date()
    if qpr->fecha == xdate
       //pasar las horas a minutos y ver que no hayan pasado mas de 30 minutos
       _minutos1:= val(left(qpr->hora,2))*60+val(substr(qpr->hora,4,2))
       _minutos2:= val(left(xtime,2))*60+val(substr(xtime,4,2))
       if _minutos2 > _minutos1 + 30
    	    //ya pasaron mas de 30 minutos
	    enviarmail(qpr->fecha,qpr->hora,qpr->status,1,_minutos2-_minutos1)
       endif
    else	
	if qpr->fecha < xdate
	    if qpr->fecha < xdate-1
		//ya paso mas de un dia. imposible pero por si las moscas
		enviarmail(qpr->fecha,qpr->hora,qpr->status,1,999999999)
	    else
		//esto es en el dia de ayer
		//para comparar los minutos hay q pasar todo a minutos
		//pero los minutos actuales sumarle todo un dia
    		_minutos1:= val(left(qpr->hora,2))*60+val(substr(qpr->hora,4,2))
    		_minutos2:= val(left(xtime,2))*60+val(substr(xtime,4,2))+(24*60)
    		if _minutos2 > _minutos1 + 30
    		    //ya pasaron mas de 30 minutos
		    enviarmail(qpr->fecha,qpr->hora,qpr->status,1,_minutos2-_minutos1)
    		endif
	    endif
	endif
    endif
//enddo
close data
use procrem new shared
dbgotop()
//while .t.
    if procrem->fecha == xdate
       //pasar las horas a minutos y ver que no hayan pasado mas de 30 minutos
       _minutos1:= val(left(procrem->hora,2))*60+val(substr(procrem->hora,4,2))
       _minutos2:= val(left(xtime,2))*60+val(substr(xtime,4,2))
       if _minutos2 > _minutos1 + 30
    	    //ya pasaron mas de 30 minutos
	    enviarmail(procrem->fecha,procrem->hora,procrem->status,2,_minutos2-_minutos1)
       endif
    else	
	if procrem->fecha < xdate
	    if procrem->fecha < xdate-1
		//ya paso mas de un dia. imposible pero por si las moscas
		enviarmail(procrem->fecha,procrem->hora,procrem->status,2,999999999)
	    else
		//esto es en el dia de ayer
		//para comparar los minutos hay q pasar todo a minutos
		//pero los minutos actuales sumarle todo un dia
    		_minutos1:= val(left(procrem->hora,2))*60+val(substr(procrem->hora,4,2))
    		_minutos2:= val(left(xtime,2))*60+val(substr(xtime,4,2))+(24*60)
    		if _minutos2 > _minutos1 + 30
    		    //ya pasaron mas de 30 minutos
		    enviarmail(procrem->fecha,procrem->hora,procrem->status,2,_minutos2-_minutos1)
    		endif
	    endif
	endif
    endif
//enddo
close data

return

function enviarmail(f,h,s,m,dif)

if m==1
   xtema:= "QPR SE DETUVO "+dtoc(f)+" "+h+" "+s
else
   //M==2
   xtema:= "PROCREMOTO SE DETUVO "+dtoc(f)+" "+h+" "+s
endif
	       lf:= chr(10)
	       datos:= "<?php"+lf
               datos+= "$email  = 'rodrigomaggi@gmail.com';"+lf
	       datos+= "$tema   = '"+xtema+"';"+lf
	       xprocemal:= xtema+"<br>Hace: "+alltrim(str(dif))+" minutos.<br>El mail fue enviado el"+dtoc(xdate)+" a las "+xtime
               datos+= "$procemal = '"+xprocemal+"';"+lf
               datos+= "$proceok = '';"+lf

               datos+= "$body = file_get_contents('/var/www/phpmailer/ctrlproc.html', dirname(__FILE__));"+lf
               //datos+= "$body = eregi_replace('[\]','',$body);"+lf

               datos+= "$body = str_replace('%proceok%',$proceok,$body);"+lf
               datos+= "$body = str_replace('%procemal%',$procemal,$body);"+lf
               datos+= "$body = str_replace('%email%',$email,$body);"+lf
	       datos+= "?>"
	       memowrit('/datos/sistema/datos.php',datos)
	    
	       __run('php -f /var/www/phpmailer/enviar.php')

if m==1
    __run('sudo killall qpr')
else
    __run('sudo killall proc_remoto')
endif

return