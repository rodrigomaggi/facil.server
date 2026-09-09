
procedure main()

SET DELETE ON

use ctrlproc index ctrlpro1 new shared
if dbseek("CUMPLE         ",.f.)
    nrlock()
    ctrlproc->fecha:= date()
    ctrlproc->hora:= time()
    ctrlproc->iniciado:= "S"
    ctrlproc->terminado:= " "
    dbunlock()
    dbcommit()
endif
use caj_tarj index caj_tar1 new shared
use mae_cred index mae_cre1, mae_cre2,mae_cre3,mae_cre4 new shared
use caj_cred index caj_cre1 new shared
use ctrlcart index ctrlcar1,ctrlcar2,ctrlcar3 new shared
use defunc index defunc1 new shared
use mae_cli new shared
mae_cli->(dbgotop())

while mae_cli->(!eof())
   if day(mae_cli->fecnac)==day(date()) .and. month(mae_cli->fecnac)==month(date())
      xmail:= getmail(mae_cli->email)
      if !empty(xmail) 
        //ver que no este fallecido
         if !defunc->(dbseek(mae_cli->codigo,.f.))
            //ver que no este en legales
            if !enabogado(mae_cli->codigo)

               ctrlcart->(dbappend())
               ctrlcart->fecha:= date()
               ctrlcart->hora:= time()
               ctrlcart->dni:= mae_cli->codigo
               ctrlcart->tipocart:= "CUMPLE"
               ctrlcart->email:= xmail
               ctrlcart->adj:= 'cumple.html'

               lf:= chr(10)
               datos:= "<?php"+lf

               datos+= "$recno = "+str(ctrlcart->(recno()))+";"+lf
               respuesta := '/srv/sistema/mails/'+dtos(date())+strtran(ctrlcart->hora,':','')+strzero(ctrlcart->dni,8)+'.rta'
               datos+= "$respuesta = '"+respuesta+"';"+lf

               if mae_cli->sexo<>"F"
                  datos+= "$querido = 'Estimado';"+lf
               else
                  datos+= "$querido = 'Estimada';"+lf
               endif
               datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
               datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
               datos+= "$email  = '"+xmail+"';"+lf
               datos+= "$tema   = 'Feliz cumple!';"+lf

               datos+= "$body = file_get_contents('/var/www/phpmailer/cumple"+str(year(date()),4)+".html', dirname(__FILE__));"+lf
               //datos+= "$body = eregi_replace('[\]','',$body);"+lf

               datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
               datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
               datos+= "$body = str_replace('%querido%',$querido,$body);"+lf
               datos+= "$body = str_replace('%email%',$email,$body);"+lf
               datos+= "?>"
               memowrit('/datos/sistema/datos.php',datos)

               __run('php -f /var/www/phpmailer/enviar.php')

               while !file(respuesta)
               enddo
               buff:= memoread(respuesta)
               _mailok:= "mail enviado ok"$buff
               if _mailok
                  ferase(respuesta) //si esta ok la borro
               endif    

               ctrlcart->respfile:= strtran(respuesta,"/srv/sistema/mails/","")
               ctrlcart->respuesta:= buff

               ctrlcart->(dbunlock())
               ctrlcart->(dbcommit())
      	   endif
         endif
      endif	       
   endif
   mae_cli->(dbskip())
enddo
select ctrlproc
if dbseek("CUMPLE         ",.f.)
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
      //Errort("Espere un momento.... ","Registro o Archivo "+Alias()," bloqueado por otro usuario.")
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
x:= strtran(x,"�","&Ntilde;")
x:= strtran(x,"�","&Ntilde;")
x:= strtran(x,"�","&Ntilde;")
x:= strtran(x,"�","&Uuml;")
return x

