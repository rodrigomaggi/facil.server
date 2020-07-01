
procedure main()

use ctrlproc index ctrlpro1 new shared
if dbseek("ENCUESTA       ",.f.)
    nrlock()
    ctrlproc->fecha:= date()
    ctrlproc->hora:= time()
    ctrlproc->iniciado:= "S"
    ctrlproc->terminado:= " "
    dbunlock()
    dbcommit()
endif
use mae_cli index mae_cli1 new shared
use mae_cred index mae_cre1, mae_cre2,mae_cre3,mae_cre4 new shared
dbsetorder(4) //dtos(fecalta)
dbseek(dtos(date()),.f.)
while !eof() .and. fecalta<=date()
    if mae_cli->(dbseek(mae_cred->codsoic,.f.))
        xmail:= getmail(mae_cli->email)
        if !empty(xmail) 
	    ctrlcart->(dbappend())
	    ctrlcart->fecha:= date()
	    ctrlcart->hora:= time()
	    ctrlcart->dni:= mae_cli->codigo
	    ctrlcart->tipocart:= "ENCUESTA"
	    ctrlcart->email:= xmail
	    ctrlcart->adj:= 'encuesta1.html'
	    ctrlcart->(dbunlock())
	    ctrlcart->(dbcommit())

	    lf:= chr(10)
	    datos:= "<?php"+lf
	    if mae_cli->sexo<>"F"
   		datos+= "$querido = 'Estimado';"+lf
	    else
   		datos+= "$querido = 'Estimada';"+lf
	    endif
	    datos+= "$dni = '"+alltrim(str(mae_cli->codigo))+"';"+lf
	    datos+= "$ccrn = '"+alltrim(str(ctrlcart->(recno())))+"';"+lf
	    datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
	    datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
            datos+= "$email  = '"+xmail+"';"+lf
	    datos+= "$tema   = 'Control de Calidad - Encuesta de Satisfaccion';"+lf

            datos+= "$body = file_get_contents('/var/www/phpmailer/encuesta1.html', dirname(__FILE__));"+lf
            //datos+= "$body = eregi_replace('[\]','',$body);"+lf

            datos+= "$body = str_replace('%dni%',$dni,$body);"+lf
            datos+= "$body = str_replace('%ccrn%',$ccrn,$body);"+lf
            datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
            datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
            datos+= "$body = str_replace('%querido%',$querido,$body);"+lf
            datos+= "$body = str_replace('%email%',$email,$body);"+lf
	    datos+= "?>"
	    memowrit('/datos/sistema/datos.php',datos)
	    
	    __run('php -f /var/www/phpmailer/enviar.php')

	endif
    endif
    dbskip()
enddo
select ctrlproc
if dbseek("ENCUESTA       ",.f.)
    nrlock()
    ctrlproc->terminado:= "S"
    dbunlock()
    dbcommit()
endif
Return

Function nRLock(Sec)

Local Rta:= .T., ForEver:= .F.
If PCount()=0
   ForEver= .T.
   Sec= 0
EndIf
While !RLock()
      Errort("Espere un momento.... ","Registro o Archivo "+Alias()," bloqueado por otro usuario.")
      If !ForEver
         If Sec>0
            Sec=Sec-1
	    Inkey(1)
         Else
            Rta= .F.
            Exit
         EndIf
      EndIf
EndDo
Return Rta


function enabogado(x)
local rta:= .f.
if caj_tarj->(dbseek(x,.f.))
    if !str(caj_tarj->abogado,1)$"045"
	rta:= .t.
    endif
endif
if !rta
    mae_cred->(dbsetorder(1))
    if mae_cred->(dbseek(x,.f.,.t.))
	//que el ultimo credito no este en abogado
        if caj_cred->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
    	    if !str(caj_cred->abogado,1)$"045"
		rta:= .t.
	    endif
        endif
    endif
endif
return rta

procedure getmail(x)
if !empty(x)
   if "@"$x .and. "."$x
      x:= alltrim(x)
   else
      x:= ""
   endif
endif
return alltrim(x)


procedure str2html(x)
x:= strtran(x,"¥","&Ntilde;")
x:= strtran(x,"¤","&Ntilde;")
x:= strtran(x,"ñ","&Ntilde;")
x:= strtran(x,"š","&Uuml;")
return x

