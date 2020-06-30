
procedure main()

   use mae_cli index mae_cli1,mae_cli2 new shared
   use ctrlcart index ctrlcar1,ctrlcar2,ctrlcar3 new shared
   dbsetorder(1)
   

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
            copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/datos/sistema/datos.php')
            __run("chmod 777 /datos/sistema/datos.php")
            __run('php -f /var/www/phpmailer/enviar.php')
            copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/var/www/phpmailer/mailsend/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
   	    ctrlcart->hora:= time()
            ctrlcart->(dbunlock())
            ctrlcart->(dbcommit())
	 case mailnuevo=="NO ENVIAR"
            copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/var/www/phpmailer/mailsnoenviados/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
   	    ctrlcart->(dbdelete())
            ctrlcart->(dbunlock())
            ctrlcart->(dbcommit())
	 otherwise
	    //cambio el mail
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
         endcase
	 ferase(('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)))
	 //esperar 20 segundos
         hb_idlesleep(20)
      endif
      ctrlcart->(dbskip())
   enddo

Return
