
procedure main()

   use mae_cli index mae_cli1,mae_cli2 new shared
   use ctrlcart index ctrlcar1,ctrlcar2,ctrlcar3 new shared
   dbsetorder(1)

   bloq:= memoread('/var/www/phpmailer/mailsprog/bloqueado.txt')
   if !empty(bloq)
      if bloq>dtos(date())+time()
         return
      endif
   endif

   //bloqueo el proceso cada ves que ingreso a este programa
   //y lo desbloqueo a las 24 horas y solo permito 450 mails por vez
   //por que gmail permite 500 mails diarios
   memowrit('/var/www/phpmailer/mailsprog/bloqueado.txt',dtos(date()+1)+time())
   
   topemails:= 950
   finmails:= .f.
   aRec:= {}
   contador:= 0
   ctrlcart->(dbseek(dtos(date()-10),.t.))
   while ctrlcart->(!eof() .and. fecha<=date())
      if alltrim(ctrlcart->adj)=="MAILING" .and. empty(ctrlcart->hora) .and. file('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
         mailnuevo:= ""
	      mailviejo:= alltrim(ctrlcart->email)
         ctrlcart->(nrlock())
   	   mae_cli->(dbseek(ctrlcart->dni,.f.))
	      if alltrim(upper(ctrlcart->email))<>alltrim(upper(mae_cli->email))
	         //el mail a cambiado
	         if "."$mae_cli->email .and. "@"$mae_cli->email
	            mailnuevo:= alltrim(mae_cli->email)
	         else
	            mailnuevo:= "NO ENVIAR"
	         endif
	      endif
         __run("chmod 777 /datos/sistema/datos.php")
	      do case
         case mailnuevo==""
            if finmails
               aAdd(aRec,ctrlcart->(recno()))
            else
               copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/datos/sistema/datos.php')
               __run("chmod 777 /datos/sistema/datos.php")
               buff:= memoread("/datos/sistema/datos.php")
               posrta:= at("respuesta",buff)
               if posrta>0
                  posfin:= at(".rta",substr(buff,posrta+13))                 
                  if posfin>0
                     _respuesta:= substr(buff,posrta+13,posfin+3)
                  else
                     _respuesta:= ""
                  endif
               else
                  _respuesta:= ""
               endif
               if contador>450
                  _mm:= "2"
                  __run('php -f /var/www/phpmailer/enviar2.php')
               else
                  _mm:= "1"
                  __run('php -f /var/www/phpmailer/enviar.php')
               endif
               if !empty(_respuesta)
                  while !file(_respuesta)
                  enddo
                  buff:= memoread(_respuesta)
                  mailok:= "mail enviado ok"$buff
                  if mailok
                     ferase(_respuesta)
                  endif
               else
                  buff:= "sin archivo rta"
                  mailok:= .t.
               endif
               if mailok
                  copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/var/www/phpmailer/mailsend/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
               endif
               ? ctrlcart->(recno()),ctrlcart->fecha,_mm,buff
   	         ctrlcart->hora:= time()
               ctrlcart->respfile:= strtran(_respuesta,"/srv/sistema/mails/","")
               ctrlcart->respuesta:= alltrim(buff)+"."+_mm
               ctrlcart->(dbunlock())
               ctrlcart->(dbcommit())
               contador++
            endif
	      case mailnuevo=="NO ENVIAR"
            copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/var/www/phpmailer/mailsnoenviados/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
   	      ctrlcart->(dbdelete())
            ctrlcart->(dbunlock())
            ctrlcart->(dbcommit())
	      otherwise
            //cambio el mail
            if finmails
               aAdd(aRec,ctrlcart->(recno()))
            else
               __run("chmod 777 /var/www/phpmailer/mailsprog/"+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
               xxx:= memoread('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
               xxx:= strtran(xxx,mailviejo,mailnuevo)
               memowrit('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7),xxx)
               copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/datos/sistema/datos.php')
               __run("chmod 777 /datos/sistema/datos.php")
               __run('php -f /var/www/phpmailer/enviar.php')
               copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/var/www/phpmailer/mailsend/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
               ctrlcart->email:= mailnuevo
               ctrlcart->hora:= time()
               ctrlcart->(dbunlock())
               ctrlcart->(dbcommit())
               contador++
            endif
         endcase
         if !finmails
            ferase(('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)))
   	      //esperar 20 segundos
            hb_idlesleep(3) 
            if contador==topemails
               finmails:= .t.
            endif
         endif
      endif
      ctrlcart->(dbskip())
   enddo

   for m:= 1 to len(aRec)
      ctrlcart->(dbgoto(arec[m]))
      ctrlcart->(nrlock())
      __run("chmod 777 /var/www/phpmailer/mailsprog/"+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
      frename('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7),'/var/www/phpmailer/mailsprog/'+dtos(date()+1)+strzero(ctrlcart->(recno()),7))
      ctrlcart->fecha:= date()+1
      ctrlcart->(dbunlock())
      ctrlcart->(dbcommit())
   endfor

   ? 'fin'

Return
