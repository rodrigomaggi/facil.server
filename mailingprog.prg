
procedure main()

   use mae_cli index mae_cli1,mae_cli2 new shared
   use ctrlcart index ctrlcar1,ctrlcar2,ctrlcar3 new shared
   dbsetorder(1)

   _x:= 0
   abort:= .f.
   topemails:= 100 //mando de a 100
   finmails:= .f.
   aRec:= {}
   contador:= 0
   ctrlcart->(dbseek(dtos(date()-10),.t.))
   while ctrlcart->(!eof() .and. fecha<=date())
      _error:= .f.
      if alltrim(ctrlcart->adj)=="MAILING" 
         if empty(ctrlcart->hora) 
            if !file('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
               //if !file('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha+1)+strzero(ctrlcart->(recno()),7))
                  ? 'error',ctrlcart->(recno()),ctrlcart->fecha,"falta archivo /var/www/phpmailer/mailsprog/"+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)
               //else
               //   frename('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha+1)+strzero(ctrlcart->(recno()),7),'/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
               //endif
            endif
         endif
      endif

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
               //pasan para mañana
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

               _x:= get_x(_x)
               if _x==nil
                  //todo bloqueado
                  finmails:= .t.
                  aAdd(aRec,ctrlcart->(recno()))
                  abort:= .t.
               else
                  //
                  do case
                  case _x==2
                     _mm:= str(_x,1) //"2" //facil.sa.prestamos@gmail.com
                     __run('php -f /var/www/phpmailer/enviar2.php')
                  case _x==3
                     _mm:= str(_x,1) //"3" //noreply.facil.sa@gmail.com
                     __run('php -f /var/www/phpmailer/enviarmailing.php')
                  case _x==4
                     _mm:= str(_X,1) //"4" //noreply.1.facil.sa@gmail.com
                     __run('php -f /var/www/phpmailer/enviarmailing1.php')
                  case _x==5 //no se usa mas
                     _mm:= str(_x,1) //"5" //info@facilsa.com.ar
                     __run('php -f /var/www/phpmailer/enviarmailing2.php')
                  endcase               

                  if !empty(_respuesta)
                     while !file(_respuesta)
                     enddo
                     buff:= memoread(_respuesta)
                     mailok:= "mail enviado ok"$buff
                     if mailok
                        ferase(_respuesta)
                     else
                        if "Daily user sending limit exceeded"$buff
                           memowrit('/var/www/phpmailer/mailsprog/bloqueado.'+str(_x,1)+'.txt',dtos(date()+1)+time())
                           ? 'bloqueado',_x,ctrlcart->(recno())
                           //bloqueo este canal y reintento
                           loop
                        endif         
                     endif
                  else
                     buff:= "sin archivo rta"
                     mailok:= .t.
                  endif
                  if mailok
                     copy file ('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7)) to ('/var/www/phpmailer/mailsend/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
                  endif      
                  if !abort         
                     ? ctrlcart->(recno()),ctrlcart->fecha,_mm,buff
                     ctrlcart->hora:= time()
                     ctrlcart->respfile:= strtran(_respuesta,"/srv/sistema/mails/","")
                     ctrlcart->respuesta:= alltrim(buff)+"."+_mm
                     ctrlcart->(dbunlock())
                     ctrlcart->(dbcommit())
                     contador++
                  endif
               endif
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
            hb_idlesleep(2) 
            if contador==topemails
               finmails:= .t.
            endif
         endif
      endif
      ctrlcart->(dbskip())
   enddo

   if abort .and. time()>="21:00:00" //solamente si se aborto (todo bloqueado) por el problema de limites 
                                    //y si la hora del dia es mayor a las 21hs
                                    //paso todo lo que no se hizo para mañana
      for m:= 1 to len(aRec)
         ctrlcart->(dbgoto(arec[m]))
         ctrlcart->(nrlock())
         __run("chmod 777 /var/www/phpmailer/mailsprog/"+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7))
         frename('/var/www/phpmailer/mailsprog/'+dtos(ctrlcart->fecha)+strzero(ctrlcart->(recno()),7),'/var/www/phpmailer/mailsprog/'+dtos(date()+1)+strzero(ctrlcart->(recno()),7))
         ctrlcart->fecha:= date()+1
         ctrlcart->(dbunlock())
         ctrlcart->(dbcommit())
      end for
   end if

   ? 'fin'

Return


function get_x(_x)
   local rta
   local aBloqueados:= {}
   while .t.
      do case
         case _x==0 .or. _x==4
            rta:= 2
         case _x==2
            rta:= 3
         case _x==3
            rta:= 4
      endcase

      bloq:= memoread('/var/www/phpmailer/mailsprog/bloqueado.'+str(rta,1)+'.txt')
      if !empty(bloq)
         if bloq>dtos(date())+time()
            //este canal rta esta bloqueado
            _x:= rta
            aAdd(aBloqueados,rta)
            if len(aBloqueados)>=3
               rta:= nil
               exit
            endif
         else
            ferase('/var/www/phpmailer/mailsprog/bloqueado.'+str(rta,1)+'.txt')
            exit
         endif
      else
         exit
      endif
   enddo
return rta