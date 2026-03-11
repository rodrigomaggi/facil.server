#include "print.ch"

function mailmoraalq()
local c:= 0

if !(day(mydate())==6 .or. day(mydate())==15 .or. day(mydate())==25)
   return
endif


openalq()
deptos->(dbSetOrder(1))
deptos->(dbgotop())
while deptos->(!eof())
   acontratos:= {}
   xcontrato:= getContrato(deptos->prop_id,deptos->id,@acontratos)
   if xcontrato>0
	   contrato->(dbSetOrder(1))
      if contrato->(dbSeek(xcontrato,.f.))
 	      propi->(cmpreturn(deptos->prop_id,,1,.f.))
         xcred:= deptos->(alltrim(propi->denom2)+" "+alltrim(piso)+" "+alltrim(dpto))
			xdomi:= propi->(alltrim(domicilio)+" "+alltrim(localidad)+" ("+alltrim(codpost)+") "+alltrim(provincia))
         s:= {}
         enleg:= enlegales(xcontrato,,@s)
         rta:= StatusContrato(xcontrato)
         if rta<>nil
            /*
            rta[1] es el ultimo periodo con pagos. completo o a cuenta
                  si rta[2] es 0---- es el periodo completo
               sino es pago a cuenta y el monto es rta[2]
            rta[3] es el dia de vencimiento 10 17 20... etc
            si nunca hubo pagos. rta[1] es el mes anterior al inicio del contrato
            */
		      if !enleg
		         acuenta:= .f.
		         ultpercomp:= rta[1]
		         if rta[2]>0
			         //es con pago a cuenta
			         ultpercomp:= fstday(fstday(rta[1])-1)
			         acuenta:= .t.
		         endif
		         mora:= (((year(mydate())-year(ultpercomp))*12)+(month(mydate())-month(ultpercomp)))
		         if mora<0
			         mora:= 0
		         endif
		         if mora>0 .and. day(mydate())<=rta[3]
    			      mora--
		         endif
               if mora==1 //tengo que ver si tuvo pago a cuenta
                  if acuenta
                     //si tengo pago acuenta
                     mora:= 0 //lo pongo en 0 para que no salga
                  endif
               endif
		         if mora>0
			         garantede:= "garante de: "
                  if apersonas->(dbSeek(contrato->locador,.f.))
			            garantede+= alltrim(apersonas->nombre)
			            sendmail_alq(apersonas->mail,apersonas->cuit,apersonas->nombre,mora,xcred,"Locador",xdomi)
			         endif
                  if !empty(contrato->locador2)
            	      if apersonas->(dbSeek(contrato->locador2,.f.))
				            garantede+= ", "+alltrim(apersonas->nombre)
				            sendmail_alq(apersonas->mail,apersonas->cuit,apersonas->nombre,mora,xcred,"Locador",xdomi)
			            endif
			         endif
                  if !empty(contrato->locador3)
            	      if apersonas->(dbSeek(contrato->locador3,.f.))
				            garantede+= ", "+alltrim(apersonas->nombre)
				            sendmail_alq(apersonas->mail,apersonas->cuit,apersonas->nombre,mora,xcred,"Locador",xdomi)
			            endif
			         endif
                  if mora>=2
                     if !empty(contrato->garante)
                        if apersonas->(dbSeek(contrato->garante,.f.))
                           sendmail_alq(apersonas->mail,apersonas->cuit,apersonas->nombre,mora,xcred,garantede,xdomi)
                        endif
                     endif
                     if !empty(contrato->garante2)
                        if apersonas->(dbSeek(contrato->garante2,.f.))
                           sendmail_alq(apersonas->mail,apersonas->cuit,apersonas->nombre,mora,xcred,garantede,xdomi)
                        endif
                     endif
                  endif
		         endif
		      endif
         endif
      endif
   endif
   deptos->(dbskip())
enddo
Error("Cartas enviadas")
Return

function sendmail_alq(xmail,xdni,xnombre,xmora,xpropiedad,xgarantede,xdomi)
if !empty(xmail) .and. "@"$xmail .and. "."$xmail

   xmail:= alltrim(xmail)
   xtc:= "M"+alltrim(STR(xmora,3))+"-ALQ"

   ctrlcart->(ndbappend())
   ctrlcart->fecha:= mydate()
   ctrlcart->hora:= time()
   ctrlcart->dni:= xdni
   ctrlcart->tipocart:= xtc
   ctrlcart->email:= xmail

   lf:= chr(10)
   datos:= "<?php"+lf
   datos+= "$recno = "+str(ctrlcart->(recno()))+";"+lf
   respuesta := '/srv/sistema/mails/'+dtos(mydate())+strtran(ctrlcart->hora,':','')+strzero(xdni,8)+'.rta'
   datos+= "$respuesta = '"+respuesta+"';"+lf
   datos+= "$nombre = '"+alltrim(xnombre)+"';"+lf
   datos+= "$htmlnombre = '"+alltrim(str2html(xnombre))+"';"+lf
   datos+= "$email  = '"+email(xmail)+"';"+lf
   datos+= "$tema   = 'AVISO DE DEUDA (M"+alltrim(STR(xmora,3))+")';"+lf
   datos+= "$cuenta = '"+xpropiedad+"';"+lf
   datos+= "$domicilio = '"+xdomi+"';"+lf
   datos+= "$locatario = '"+xgarantede+"';"+lf
   datos+= "$body = file_get_contents('/var/www/phpmailer/alqmora"+str(if(xmora>=4,4,xmora),1)+"n.html', dirname(__FILE__));"+lf
   xadj:= "alqmora"+str(if(xmora>=4,4,xmora),1)
   //datos+= "$body = eregi_replace('[\]','',$body);"+lf
   ctrlcart->adj:= xadj
   ctrlcart->respuesta:= "sin respuesta"

   datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
   datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
   datos+= "$body = str_replace('%email%',$email,$body);"+lf
   datos+= "$body = str_replace('%cuenta%',$cuenta,$body);"+lf
   datos+= "$body = str_replace('%domicilio%',$domicilio,$body);"+lf
   datos+= "$body = str_replace('%locatario%',$locatario,$body);"+lf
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
return


function trmoramail()
// llamados  para facil card
local mMora:= 0,xMora:= xMora2:= 0
local f:= myDate()
local xTSP:= "T"
local cOk:=  .t.
local auxmora:= 0

if (day(mydate())==5 .or. day(mydate())==10 .or. day(mydate())==20) //.or. mydate()==lstday(mydate()))
   auxmora:= 3
endif
if (day(mydate())==14 .or. day(mydate())==23)
   auxmora:= 2
endif

if auxmora==0
   return
endif


if auxmora==2
   xMora:= 2
   xMora2:= 2
endif
if auxmora==3
   xMora:= 3
   xMora2:= 999
endif

   idp:= addproceso("MAIL MORA TARJ.","TARJETAS EN MORA:"+str(auxMora,3))

   tarjetas->(ordSetFocus(1))
   tarjetas->(dbGoTop())
   GetCAnt()
   if cierres->(!bof())
      dCierreAct:= cierres->feccierre
      dCierreAnt:= nCierre(dCierreAct,-1)
      dCierreNext:= nCierre(dCierreAct,1)
   else
      Return
   endif
   while tarjetas->(!eof())
      ok:= .t.
      if tarjetas->titular==tarjetas->dni .and. mae_cli->(dbSeek(tarjetas->titular,,1,.f.))
         if !empty(mae_cli->fecdef)
            ok:= .f.
         else
            if empty(mae_cli->email)
               ok:= .f.
            else
               if !("@"$mae_cli->email .and. "."$mae_cli->email)
      	          ok:= .f.
   	       endif
  	    endif    
         endif
      else
         ok:= .f.
      endif 
      xaj:= .f.
      if ok
         mMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct)
          if mMora>=xMora .and. mMora<=xMora2
            if Promesa(tarjetas->titular)
               ok:= .f.
            endif
	    /*
	    if ok
               mensajes->(dbSetOrder(1))
               mensajes->(dbSeek(str(tarjetas->titular,8)+dtos(myDate()-10),.t.))
               if mensajes->codigo==tarjetas->titular
                  ok:= .f.
               endif
	    endif
	    */
	    if ok
               xaj:= en_ajt(tarjetas->titular)
               if xaj  
                  if !((caj_tarj->abogado==0 .or. caj_tarj->abogado==4 .or. caj_tarj->abogado==5) .and. empty(caj_tarj->cancela) .and. empty(caj_tarj->fec3))
                     ok:= .f.
                  endif
               endif
	    endif
	    //fecha ultimo pago
	    if ok
	       up:= ctod("")
               Cta_Tarj->(ordSetFocus(1))
               Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8),,1,.f.))
               While Cta_Tarj->(!Eof() .and. Titular==tarjetas->titular)
                  if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 .or. Cta_Tarj->CodInt==13
		     up:= cta_tarj->fecmov
                  endif
                  Cta_Tarj->(dbSkip())
               EndDo
	       if up>mydate()-30
	          //si hace mas de xx dias que no paga y esta en mora sale el mails
	          ok:= .f.
	       endif
	    endif
         else
            ok:= .f.
         endif
      endif
      if ok 
         lf:= chr(10)
         xmail:= alltrim(mae_cli->email)
         datos:= "<?php"+lf
         datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
         datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
         datos+= "$email = '"+email(xmail)+"';"+lf
         if auxmora==2
            if xaj
               xtc:= "M2-AJ"
               datos+= "$tema   = 'ULTIMO AVISO DE DEUDA';"+lf
            else
               xtc:= "M2-ACT"
               datos+= "$tema   = 'AVISO DE DEUDA';"+lf
            endif	 
         else
            if xaj
               xtc:= "M3-AJ"
               datos+= "$tema   = 'ULTIMO AVISO DE DEUDA';"+lf
            else
               xtc:= "M3-ACT"
               datos+= "$tema   = 'AVISO DE DEUDA';"+lf
            endif	 
         endif
         //datos+= "$vencimiento = '"+dtoc(vto)+"';"+lf
         datos+= "$cuenta = '"+tarjetas->ntarj+"';"+lf
         if auxmora==2
            if xaj
               datos+= "$body = file_get_contents('/var/www/phpmailer/tajmora2.html', dirname(__FILE__));"+lf
               xadj:= "tajmora2"
            else                                                       
               datos+= "$body = file_get_contents('/var/www/phpmailer/tacmora2.html', dirname(__FILE__));"+lf
   	       xadj:= "tacmora2"
            endif
         else
            if xaj
               datos+= "$body = file_get_contents('/var/www/phpmailer/tajmora3.html', dirname(__FILE__));"+lf
               xadj:= "tajmora3"
            else
               datos+= "$body = file_get_contents('/var/www/phpmailer/tacmora3.html', dirname(__FILE__));"+lf
    	       xadj:= "tacmora3"
            endif
         endif
         //datos+= "$body = eregi_replace('[\]','',$body);"+lf

         datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
         datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
         datos+= "$body = str_replace('%email%',$email,$body);"+lf
         datos+= "$body = str_replace('%vencimiento%',$vencimiento,$body);"+lf
         datos+= "$body = str_replace('%cuenta%',$cuenta,$body);"+lf
         datos+= "?>"
         memowrit('/datos/sistema/datos.php',datos)
	 
	      Error("tarjeta",str(tarjetas->titular))
	    
         __run('php -f /var/www/phpmailer/enviar.php')
      
         ctrlcart->(ndbappend())
         ctrlcart->fecha:= mydate()
         ctrlcart->hora:= time()
         ctrlcart->dni:= mae_cli->codigo
         ctrlcart->tipocart:= xtc
         ctrlcart->titular:= tarjetas->titular
         ctrlcart->email:= xmail
         ctrlcart->adj:= xadj
         ctrlcart->(dbunlock())
         ctrlcart->(dbcommit())
	 
      endif
      Say(tarjetas->(Str(titular)),maxRow(),1)
      tarjetas->(dbSkip())
      work()
   endDo
   tarjetas->(ordSetFocus(1))
   endproceso()
return nil

procedure mail_aviso_vto_alquiler()
   openalq()
   deptos->(dbSetOrder(1))
   deptos->(dbgotop())
   while deptos->(!eof())
      acontratos:= {}
      xcontrato:= getContrato(deptos->prop_id,deptos->id,@acontratos)
      if xcontrato<>0
         //buscar las personas que estan en este contrato
         contrato->(dbSetOrder(1))
         if contrato->(dbSeek(xcontrato,.f.))
            enleg:= enlegales(xcontrato)
            if !enleg
               propi->(cmpreturn(contrato->prop_id,,1,.f.))
               xcred:= contrato->(alltrim(prop_id)+" "+alltrim(depto_id))+"/"+alltrim(str(xcontrato))	    
               if contrato->locador<>0
                  if apersonas->(dbSeek(contrato->locador,.f.))
                     if "@"$apersonas->mail .and. "."$apersonas->mail
                        //apersonas->nombre,apersonas->mail
                        enviar_mail_aviso_alq(xcred,apersonas->nombre,apersonas->mail,apersonas->cuit)
                     endif
                  endif
               endif
               if contrato->locador2<>0
                  if apersonas->(dbSeek(contrato->locador2,.f.))
                     if "@"$apersonas->mail .and. "."$apersonas->mail
                        enviar_mail_aviso_alq(xcred,apersonas->nombre,apersonas->mail,apersonas->cuit)
                     endif
                  endif
               endif
               if contrato->locador3<>0
                  if apersonas->(dbSeek(contrato->locador3,.f.))
                     if "@"$apersonas->mail .and. "."$apersonas->mail
                        enviar_mail_aviso_alq(xcred,apersonas->nombre,apersonas->mail,apersonas->cuit)
                     endif
                  endif
               endif
            endif
         endif
      endif
      deptos->(dbskip())
   enddo      
return

function enviar_mail_aviso_alq(_prop,_nombre,_mail,_cuit)

   xadj:= "alqaviso"
   xmail:= alltrim(_mail)

   /*
   ctrlcart->(ndbappend())
   ctrlcart->fecha:= mydate()
   ctrlcart->hora:= time()
   ctrlcart->dni:= _cuit
   ctrlcart->tipocart:= xtc
   ctrlcart->codop:= mae_cred->codop
   ctrlcart->nrocred:= mae_cred->nrocred
   ctrlcart->titular:= 0
   ctrlcart->email:= email(_mail)
   ctrlcart->adj:= xadj
   ctrlcart->(dbunlock())
   ctrlcart->(dbcommit())
   */

   lf:= chr(10)
   datos:= "<?php"+lf
   datos+= "$nombre = '"+alltrim(_nombre)+"';"+lf
   datos+= "$htmlnombre = '"+alltrim(str2html(_nombre))+"';"+lf
   datos+= "$email = '"+email(_mail)+"';"+lf
   datos+= "$tema   = 'RECORDATORIO DE PAGO DE ALQUILER ("+_prop+")';"+lf
   _vto := fstday(mydate())+9
   datos+= "$vencimiento = '"+dtoc(_vto)+"';"+lf
   datos+= "$cuenta = '"+_prop+"';"+lf
   datos+= "$body = file_get_contents('/var/www/phpmailer/alq_aviso.html', dirname(__FILE__));"+lf

   datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
   datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
   datos+= "$body = str_replace('%email%',$email,$body);"+lf
   datos+= "$body = str_replace('%vencimiento%',$vencimiento,$body);"+lf
   datos+= "$body = str_replace('%cuenta%',$cuenta,$body);"+lf
   datos+= "?>"
   memowrit('/datos/sistema/datos.php',datos)
    
   __run('php -f /var/www/phpmailer/enviar.php')
  
   /*
   ctrlcart->(ndbappend())
   ctrlcart->fecha:= mydate()
   ctrlcart->hora:= time()
   ctrlcart->dni:= mae_cli->codigo
   ctrlcart->tipocart:= xtc
   ctrlcart->codop:= mae_cred->codop
   ctrlcart->nrocred:= mae_cred->nrocred
   ctrlcart->titular:= 0
   ctrlcart->email:= xmail
   ctrlcart->adj:= xadj
   ctrlcart->(dbunlock())
   ctrlcart->(dbcommit())
   */

return


function crmoramail()
// mail para mora 3 o mas activo o exj.
// se envian en forma automatica los dias 10,20 y el ultimo dia del mes
local cOk:=  .t.,f:= myDate(),mMora:= 0,xMora:= 0,xCod:= "   "
local auxmora:= 0

if (day(mydate())==7 .or. day(mydate())==13 .or. day(mydate())==23  .or. day(mydate())==28) //10 x 18
   auxmora:= 3
endif
if (day(mydate())==5 .or. day(mydate())==14 .or. day(mydate())==24) //14 por 18
   auxmora:= 2
endif
if (day(mydate())==6 .or. day(mydate())==15 .or. day(mydate())==25) //14 por 18
   auxmora:= 1
endif

if auxmora==0
   return
endif

mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
while mae_cred->(!eof() .and. if(empty(xcod),.t.,mae_Cred->codop==xCod))
   ok:= .t.
   if !mae_cred->propio$NOPROPIO .and. !(mae_cred->codop$"^NH ^NP ^")
      if mae_cli->(dbSeek(mae_cred->codsolic,,1,.f.))
         if !empty(mae_cli->fecdef)
            ok:= .f.
         else
            if empty(mae_cli->email)
               ok:= .f.
            else
               if !("@"$mae_cli->email .and. "."$mae_cli->email)
      	          ok:= .f.
   	         endif
  	         endif    
         endif
      else
         ok:= .f.
      endif 
   else
      ok:= .f.
   endif
   if ok
      //if Promesa(mae_Cred->codsolic)
      //   ok:= .f.
      //endif
      xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
      if xaj
         if !str(caj_cred->abogado,1)$'0456'
            ok:= .f.
	      endif
      endif
   endif
   if ok
      pagoreciente:= .f.
      cta_cte->(ordSetFocus(1))
      if cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED,10)),.f.))
         while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            if cta_cte->codint==2 .and. cta_cte->fecmov>mydate()-30
               pagoreciente:= .t.
               exit
            endif
            cta_cte->(dbSkip())
         enddo
      endif
      //if pagoreciente
      //   ok:= .f.
      //endif
   endif
   xsalcta:= 0
   vto:= ctod("")  
   if ok 
      if auxmora==3 
         ok := mailxatrazom3(@vto)
      elseif auxmora==2
         ok := mailxatrazom2(@vto)
      elseif auxmora==1
         ok := mailxatrazom1(@vto)
      endif
   endif
   if ok

      xmail:= alltrim(mae_cli->email)

      ctrlcart->(ndbappend())
      ctrlcart->fecha:= mydate()
      ctrlcart->hora:= time()
      ctrlcart->dni:= mae_cli->codigo
      ctrlcart->codop:= mae_cred->codop
      ctrlcart->nrocred:= mae_cred->nrocred
      ctrlcart->titular:= 0
      ctrlcart->email:= xmail
      ctrlcart->respuesta:= "sin respuesta"
      ctrlcart->(dbcommit())

      respuesta := '/srv/sistema/mails/'+dtos(mydate())+strtran(ctrlcart->hora,':','')+strzero(mae_cli->codigo,8)+'.rta'
      lf:= chr(10)
      datos:= "<?php"+lf
      datos+= "$recno = "+str(ctrlcart->(recno()))+";"+lf
      datos+= "$respuesta = '"+respuesta+"';"+lf
      datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
      datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
      datos+= "$email = '"+email(xmail)+"';"+lf
      if auxmora==2
         if xaj
            xtc:= "M2-AJ"
            datos+= "$tema   = 'ULTIMO AVISO DE DEUDA';"+lf
         else
            xtc:= "M2-ACT"
            datos+= "$tema   = 'AVISO DE DEUDA';"+lf
         endif	 
      elseif auxmora==3
         if xaj
            xtc:= "M3-AJ"
            datos+= "$tema   = 'ULTIMO AVISO DE DEUDA';"+lf
         else
            xtc:= "M3-ACT"
            datos+= "$tema   = 'AVISO DE DEUDA';"+lf
         endif	 
      elseif auxmora==1
         if xaj
            xtc:= "M1-AJ"
            datos+= "$tema   = 'ULTIMO AVISO DE DEUDA';"+lf
         else
            xtc:= "M1-ACT"
            datos+= "$tema   = 'AVISO DE DEUDA';"+lf
         endif	 
      endif
      datos+= "$vencimiento = '"+dtoc(vto)+"';"+lf
      datos+= "$cuenta = '"+mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"';"+lf
      if auxmora==2
         if xaj
            datos+= "$body = file_get_contents('/var/www/phpmailer/ajmora2.html', dirname(__FILE__));"+lf
      	    xadj:= "ajmora2"
         else
            datos+= "$body = file_get_contents('/var/www/phpmailer/actmora2.html', dirname(__FILE__));"+lf
	         xadj:= "actmora2"
         endif
      elseif auxmora==3
         if xaj
            datos+= "$body = file_get_contents('/var/www/phpmailer/ajmora3.html', dirname(__FILE__));"+lf
      	   xadj:= "ajmora3"
         else
            datos+= "$body = file_get_contents('/var/www/phpmailer/actmora3.html', dirname(__FILE__));"+lf
	         xadj:= "actmora3"
         endif
      elseif auxmora==1
         if xaj
            datos+= "$body = file_get_contents('/var/www/phpmailer/ajmora1.html', dirname(__FILE__));"+lf
      	   xadj:= "ajmora1"
         else
            datos+= "$body = file_get_contents('/var/www/phpmailer/actmora1.html', dirname(__FILE__));"+lf
	         xadj:= "actmora1"
         endif
      endif
      //datos+= "$body = eregi_replace('[\]','',$body);"+lf

      datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
      datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
      datos+= "$body = str_replace('%email%',$email,$body);"+lf
      datos+= "$body = str_replace('%vencimiento%',$vencimiento,$body);"+lf
      datos+= "$body = str_replace('%cuenta%',$cuenta,$body);"+lf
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

      ctrlcart->adj:= xadj
      ctrlcart->tipocart:= xtc
      ctrlcart->respfile:= strtran(respuesta,"/srv/sistema/mails/","")
      ctrlcart->respuesta:= buff
      ctrlcart->(dbunlock())
      ctrlcart->(dbcommit())

   endif
   @ 1,1 Say mae_cred->(codop+str(nrocred))
   mae_cred->(dbSkip())
   work()
endDo
mae_cred->(ordSetFocus(1))
return nil

Function mailxatrazom2(vto)
* Determina si mando carta o no
*
* si en el mes ya tuvo carta no mando otra
local rta:= .f.,cta,saldocuot,punitaux
local c
local sc
   mm:= getmora()
   if mm==2
      //veo si esta en mora con la moratoria
      rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.t.)
      if rtamorato[1] 
         //si esta en moratoria no mando ningun mail
         rta:= .f.
      else
         rta:= .t.
      endif
      //fin de mora de moratoria
      
      if rta
         c:= PrimCuotAdeu()
         sc:= SaldoCuota(c)
         vto:= vencimcuot(c)
      endif
   endif
return rta

Function mailxatrazom3(vto)
* Determina si mando carta o no
*
* si en el mes ya tuvo carta no mando otra
local rta:= .f.,cta,saldocuot,punitaux
local c
local sc
   mm:= getmora()
   if mm>=3
      //veo si esta en mora con la moratoria
      rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.t.)
      if rtamorato[1] 
         //si esta en moratoria no mando ningun mail
         rta:= .f.
      else
         rta:= .t.
      endif
      //fin de mora de moratoria
      
      if rta
         c:= PrimCuotAdeu()
         sc:= SaldoCuota(c)
         vto:= vencimcuot(c)
         rta:= .t.
      endif
   endif
return rta


*********************
function crmail()
// llamados mora 1, 2 y 3 para prestamos personales
local cOk:=  .t.,f:= myDate(),mMora:= 0,xMora:= 0,xCod:= "   "

mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
while mae_cred->(!eof() .and. if(empty(xcod),.t.,mae_Cred->codop==xCod))
   if !mae_cred->propio$NOPROPIO .and. !(mae_cred->codop$"^NH ^NP ^")
      ok:= .t.
      //if Promesa(mae_Cred->codsolic) anulado por el conta 24/12/24
      //   ok:= .f.
      //endif
      /*
      mensajes->(dbSetOrder(1))
      mensajes->(dbSeek(str(mae_Cred->codsolic,8)+dtos(myDate()-10),.t.))
      if mensajes->codigo==mae_Cred->codsolic
         ok:= .f.
      endif
      */
      xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
      if xaj
         ok:= .f.
      endif
   else
      ok:= .f.
   endif
   xsalcta:= 0
   if mae_cli->(dbSeek(mae_cred->codsolic,,1,.f.))
      if !empty(mae_cli->fecdef)
         ok:= .f.
      else
         if empty(mae_cli->email)
            ok:= .f.
         else
            if !("@"$mae_cli->email .and. "."$mae_cli->email)
   	       ok:= .f.
	    endif
	 endif    
      endif
   else
      ok:= .f.
   endif 
   vto:= ctod("")  
   if ok .and. mailxatrazom1(@vto)
      lf:= chr(10)
      xmail:= alltrim(mae_cli->email)
      datos:= "<?php"+lf
      datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
      datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
      datos+= "$email = '"+email(xmail)+"';"+lf
      datos+= "$tema = 'Recordatorio';"+lf
      datos+= "$vencimiento = '"+dtoc(vto)+"';"+lf
      datos+= "$cuenta = '"+mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"';"+lf

      datos+= "$body = file_get_contents('/var/www/phpmailer/atrazo.html', dirname(__FILE__));"+lf
      //datos+= "$body = eregi_replace('[\]','',$body);"+lf

      datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
      datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
      datos+= "$body = str_replace('%email%',$email,$body);"+lf
      datos+= "$body = str_replace('%vencimiento%',$vencimiento,$body);"+lf
      datos+= "$body = str_replace('%cuenta%',$cuenta,$body);"+lf
      datos+= "?>"
      memowrit('/datos/sistema/datos.php',datos)
	    
      __run('php -f /var/www/phpmailer/enviar.php')

      ctrlcart->(ndbappend())
      ctrlcart->fecha:= mydate()
      ctrlcart->hora:= time()
      ctrlcart->dni:= mae_cli->codigo
      ctrlcart->tipocart:= 'M1-CREDITO'
      ctrlcart->codop:= mae_cred->codop
      ctrlcart->nrocred:= mae_cred->nrocred
      ctrlcart->titular:= 0
      ctrlcart->email:= xmail
      ctrlcart->adj:= 'atrazo.html'
      ctrlcart->(dbunlock())
      ctrlcart->(dbcommit())
      //NO SE USA MAS
      
   endif
   mae_cred->(dbSkip())
endDo
mae_cred->(ordSetFocus(1))
return nil

Function mailxatrazom1(vto)
* Determina si mando carta o no
*
* si en el mes ya tuvo carta no mando otra
local rta:= .f.,cta,saldocuot,punitaux
local c
local sc
   mm:= getmora()
   //veo si esta en mora con la moratoria
   rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.t.)
   if rtamorato[1] 
      //si esta en moratoria no mando ningun mail
      return .f.
   endif
   //fin de mora de moratoria

   if mm == 1 
      
      c:= PrimCuotAdeu()
      sc:= SaldoCuota(c)
      vto:= vencimcuot(c)
      //if vto == mydate()-1
         if sc>10000 //20 cambiado por rodrigo
            //enviar mail de que esta ese saldo
            rta:= .t. 	 
	      endif
      //endif
   endif
return rta
   

Procedure cartadiamadre()
local xfecha
aCliente:= {}
__fecha:= date()
while year(__fecha)>=2009
    mae_cred->(dbsetorder(4))
    mae_cred->(dbseek(dtos(__fecha),.f.))
    while mae_cred->(!eof() .and. fecalta==__fecha)
	if mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
    	    if mae_cli->sexo=="F" .and. mae_cli->estciv==2 .and. empty(mae_cli->fecdef)
        	if aScan(aCliente,mae_cred->codsolic)==0
		    //ver si el cliente esta ok para mandar carta
		    if vercliok(mae_cred->codsolic)
			aAdd(aCliente,mae_cred->codsolic)
		    endif
		endif         
    	    endif
	endif   
	mae_cred->(dbskip())
    enddo
    cupones->(dbsetorder(4))
    cupones->(dbseek(dtos(__fecha),.f.))
    while cupones->(!eof() .and. fecpres==__fecha)
	if mae_cli->(cmpreturn(cupones->titular,,1,.f.))
    	    if mae_cli->sexo=="F" .and. mae_cli->estciv==2 .and. empty(mae_cli->fecdef)
        	if aScan(aCliente,cupones->titular)==0
		    //ver si el cliente esta ok para mandar carta
		    if vercliok(cupones->titular)
		       aAdd(aCliente,cupones->titular)
		    endif
		endif         
    	    endif
	endif   
	cupones->(dbskip())
    enddo
    __fecha:= __fecha-1
    @ 1,1 Say dtoc(__fecha)
    @ 2,1 Say str(len(aCliente))
    if len(aCliente)>=1500
       exit
    endif
enddo
error("parte1")
tarjetas->(dbsetorder(1))
For i:= 1 to len(aCliente)
    mae_cli->(cmpreturn(aCliente[i],,1,.f.))
    if tarjetas->(dbseek(aCliente[i],.f.))
       if tarjetas->resumen .and. !mae_cli->nomandardo .and. empty(mae_cli->fecdef)
	  if tarjetas->endomi
             AddCarta(0,mae_cli->codigo,"DIA DE LA MADRE","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","DIA DE LA MADRE")
          else
             AddCarta(0,mae_cli->codigo,"DIA DE LA MADRE","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","DIA DE LA MADRE")
          endif
       endif
    else
       AddCarta(0,mae_cli->codigo,"DIA DE LA MADRE","",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","DIA DE LA MADRE")
    endif
endfor
Error("fin proceso")
return

Procedure cartanavidad()
local xfecha
/*
select clientes
dbsetorder(0)
dbgoto(190280)
while !eof()
   if alltrim(motivo)=="FIESTAS"
      nrlock()
      dbdelete()
   endif
   dbskip()
enddo
dbsetorder(1)
error("12222222111111111111")

select ctrlcart
dbsetorder(0)
dbgoto(175962)
while !eof()
   if alltrim(tipocart)=="FIESTAS"
      nrlock()
      dbdelete()
   endif
   dbskip()
enddo
dbsetorder(1)
error("11111111111111111")
*/

GetCAnt()
if cierres->(!bof())
   mdCierreAct:= cierres->feccierre
   mdCierreNext:= nCierre(mdCierreAct,1)
endif

aCliente:= {}
__fecha:= ctod("15/04/2012") // date()
while year(__fecha)>=2012
    mae_cred->(dbsetorder(4))
    mae_cred->(dbseek(dtos(__fecha),.f.))
    while mae_cred->(!eof() .and. fecalta==__fecha)
	if mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.)) 
    	    if empty(mae_cli->fecdef)
        	if aScan(aCliente,mae_cred->codsolic)==0
		    //ver si el cliente esta ok para mandar carta
		    if vercliok(mae_cred->codsolic)
			aAdd(aCliente,mae_cred->codsolic)
		    endif
		endif         
    	    endif
	endif   
	mae_cred->(dbskip())
    enddo
    /*
    cupones->(dbsetorder(4))
    cupones->(dbseek(dtos(__fecha),.f.))
    while cupones->(!eof() .and. fecpres==__fecha)
	if mae_cli->(cmpreturn(cupones->titular,,1,.f.))
    	    if empty(mae_cli->fecdef)
        	if aScan(aCliente,cupones->titular)==0
		    //ver si el cliente esta ok para mandar carta
		    if vercliok(cupones->titular)
		       aAdd(aCliente,cupones->titular)
		    endif
		endif         
    	    endif
	endif   
	cupones->(dbskip())
    enddo
    */
    __fecha:= __fecha+1
    @ 1,1 Say dtoc(__fecha)
    @ 2,1 Say str(len(aCliente))
    if len(aCliente)>200
       exit
    endif
enddo
error("parte1")
aCliente:= asort(aCliente,,,{|x,y| x<y})
tarjetas->(dbsetorder(1))
For i:= 1 to len(aCliente)
    mae_cli->(cmpreturn(aCliente[i],,1,.f.))
    if tarjetas->(dbseek(aCliente[i],.f.))
       if tarjetas->resumen .and. !mae_cli->nomandardo .and. empty(mae_cli->fecdef)
	  if tarjetas->endomi
             AddCarta(0,mae_cli->codigo,"FIESTAS","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","FIESTAS")
          else
             AddCarta(0,mae_cli->codigo,"FIESTAS","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","FIESTAS")
          endif
       endif
    else
       AddCarta(0,mae_cli->codigo,"FIESTAS","",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","FIESTAS")
    endif
endfor
Error("fin proceso")
return

Function vercliok(xdni)
local xrn1:= cupones->(recno())
local xrn2:= mae_cred->(recno())
local rta:= .t.
if tarjetas->(dbseek(xdni,.f.))
   if en_Ajt(xdni)
      rta:= .f.
   else
      if GetMoraTarj(tarjetas->titular,mdCierreNext,mdCierreAct)>0
         rta:= .f.
      endif
   endif
   cup_item->(dbsetorder(3))
   if cup_item->(dbseek(str(tarjetas->titular)+"2013 1",.f.))
      rta:= .f.
   endif
endif
if rta
   mae_cred->(dbsetorder(1))
   mae_cred->(dbseek(xdni,.f.))
   while mae_cred->(!eof() .and. codsolic==xdni)
      if en_ajc(mae_cred->codop,mae_cred->nrocred)
         rta:= .f.
         exit
      endif
      if getmora()>0
         rta:= .f.
	 exit
      endif
      mae_cred->(dbskip())
   enddo
endif
if rta
   mae_cred->(dbsetorder(2))
   mae_cred->(dbseek(xdni,.f.))
   while mae_cred->(!eof() .and. codgara==xdni)
      if en_ajc(mae_cred->codop,mae_cred->nrocred)
         rta:= .f.
         exit
      endif
      if getmora()>0
         rta:= .f.
	 exit
      endif
      mae_cred->(dbskip())
   enddo
endif
mae_cred->(dbsetorder(4))
mae_cred->(dbgoto(xrn2))
cupones->(dbsetorder(4))
cupones->(dbgoto(xrn1))
return rta

Procedure promodiamadre()
local ca:= select()
local xok
local dfeccierre
local dfecvencim
local dtasaint:= param->tasa_tar/30
local dmes,dano,dMesAnt,dAnoAnt,xmes,xano,xPer
local scr:= saveScreen()
local xIntCob:=0,xOtrosGastos:= 0,xAjuste:= xDAjuste:= 0
local xtarjcanc
local xfeccanc:= ctod("")
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

GetCAnt()
if cierres->(!bof())
   mdCierreAct:= cierres->feccierre
   mdCierreAnt:= nCierre(mdCierreAct,-1)
   mdCierreNext:= nCierre(mdCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif




xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
xmes:= dmes
xano:= dano
if cierres->feccierre!=myDate()
//   Error("El cierre debe ser realizado el dia",dtoc(cierres->feccierre),"verifique!!!")
//   Restore Screen From Scr
//   Return
endif
if cierres->cerrado
   Error("El cierre ya fue realizado","verifique!!!")
   Restore Screen From Scr
   Return
endif
if Confirm("Confirma Operaci¢n:",{"Si","No"})==1
//   Startprn(,1)
   dfeccierre:= cierres->feccierre
   dfecvencim:= cierres->fecvenc
   _pm:= cierres->pagomin
   _tasaant:= cierres->tem
   dmes++
   if dmes>12
      dmes:=1
      dano++
   endif
   cierres->(ordSetFocus(1))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      xCierreAnt:= cierres->FECCIERRE
      xVencAnt:=   cierres->FECVENC
      cierres->(dbSkip())
   else
      xCierreAnt:= ctod('')
      xVencAnt:=   ctod('')
   endif
   // generacion de resumenes
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   lr:= Tarjetas->(LastRec())
   cr:= 0
   While Tarjetas->(!Eof())
      cr++
      //@ 10,05 Say PadR(Replicate('.',70/lr*cr),70,'.') Color "W+"
      xleg:= " "
      xAbo:= 0
      if Tarjetas->DNI==Tarjetas->TITULAR
         xtarjcanc:= .f.
         xfeccanc:= ctod("")
         xok:= .t.
         if en_Ajt(Tarjetas->Titular,,Tarjetas->nTarj)
            if t_en_abo()
               xleg:= "J"
               xok:= .f.
            else
               xleg:= "E"
            endif
            xAbo:= caj_Tarj->abogado
            xtarjcanc:= !empty(caj_Tarj->cancela)
            xfeccanc:= caj_Tarj->cancela
         endif
         if xok
            if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
               // liquidacion ya realizada
               Error("Liquidaci¢n ya realizada",Tarjetas->nTarj,"Verifique!!!")
               tarjetas->(dbSkip())
               Loop 
            endif
            liquida->(cmpreturn(str(Tarjetas->titular)+str(xano,4)+str(xmes,2),,2,.f.))
            xPagosAnt:= 0
            xDPagosAnt:= 0
            if liquida->Titular==tarjetas->titular
               xSald_Ant:= liquida->SALD_ACT
               xDSald_Ant:= liquida->DSALD_ACT
            else
               xSald_Ant:= 0
               xDSald_Ant:= 0
            endif
            aCER:= {0,0,0,0} //CERTar(Tarjetas->Titular,dFecVencim) //3 es el monto del cer
            xDCompras:= 0
            xCompDS3:= {}
            xCompras:= ComprasTar(Tarjetas->Titular,dmes,dano,@xDCompras,@xCompDS3)
            xCompras-= xDCompras
            xIntCob:= 0
            xDIntCob:= 0
            xOtrosGastos:= 0
            xDOtrosGastos:= aCER[3]
            xDescuTarj:= 0
            xDDescuTarj:= 0
            xAjuste:= 0
            xDAjuste:= 0
            rInt:= InteresTar(Tarjetas->Titular,xCierreAnt,dFecCierre,xVencAnt,dtasaint,@xPagosAnt,xSald_Ant,@xintCob,@xOtrosGastos,@xDescuTarj,@xAjuste,@xDPagosAnt,xDSald_Ant,@xDintCob,,@xDDescuTarj,,@xDAjuste,,,_pm,_tasaant)
            if xtarjcanc
               xIntereses:= 0
               xDIntereses:= 0
            else
               xIntereses:= rInt[1]
               xDIntereses:= rInt[2]
            endif
            ggc:= 0
            senggc:= .f.
            tDebitos:= 0
            if xleg=="E"
               if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
                  While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
                     if debitos->codigo==2000
                        tDebitos+= debitos->importe
                     endif
                     debitos->(dbSkip())
                  EndDo
               endif
            else
               if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
                  While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
                     tDebitos+= debitos->importe
                     debitos->(dbSkip())
                  EndDo
               endif
               if round(xSald_Ant+xDSald_Ant,2)>20
                  if round(xPagosAnt+xDPagosAnt,2)==0
                     //ver si alguna ves se le cargo el gasto de gestion de cobranza
                     senggc:= .f.
                     cta_tarj->(dbSetOrder(1))
                     cta_tarj->(dbSeek(str(tarjetas->titular),.f.,.t.))
                     while cta_tarj->(!bof() .and. titular==tarjetas->titular)
                        if alltrim(cta_Tarj->USERID)=="GGC" .or. alltrim(cta_Tarj->USERID)=="GGA"
                           senggc:= .t.
                           exit
                        endif
                        cta_tarj->(dbSkip(-1))
                     enddo
                     if senggc
                        ggc:= 3
                        xOtrosGastos+= 3
                     else
                        ggc:= 15
                        xOtrosGastos+= 15
                     endif
                  endif
               endif
            endif
            xCompras:= Round(xCompras+tDebitos,2)
            hExceso:=0
            if xtarjcanc
               hExceso:= 0
            else
               if (xCompras+xDCompras)-tarjetas->limcom>0
                  hExceso:= round(((xCompras+xDCompras)-tarjetas->limcom)*param->Exceso,2)
               endif
            endif
            if xtarjcanc
               if xfeccanc>=ctod("04/07/2002")
                  hSellados:= max(Round((xCompras+xIntereses+xIntCob+hExceso+xOtrosGastos)*param->sellado,2),0)
                  hDSellados:= max(Round((xDCompras+xDIntereses+xDIntCob+xDOtrosGastos)*param->sellado,2),0)
               else
                  hSellados:= 0
                  hDSellados:= 0
               endif
            else
               hSellados:= max(Round((xCompras+xIntereses+xIntCob+hExceso+xOtrosGastos)*param->sellado,2),0)
               hDSellados:= max(Round((xDCompras+xDIntereses+xDIntCob+xDOtrosGastos)*param->sellado,2),0)
            endif
            xmontores:= 0
            hSaldoActual:= Round(xSald_ant-xPagosAnt+xCompras+hSellados+xIntereses+xIntCob+hExceso+xOtrosGastos+xAjuste-xDescuTarj,2)
            hDSaldoActual:= Round(xDSald_ant-xDPagosAnt+xDCompras+hDSellados+xDIntereses+xDIntCob+xDOtrosGastos+xDAjuste-xDDescuTarj,2)
            ////

            ///ver si hay que generar descuento
            for jj:= 1 to len(xCompDS3)
               //ver si las 2 liquidaciones anteriores se abono el 50%
               lrec:= liquida->(recno())
               liquida->(dbSetOrder(2))
               liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
               liquida->(dbSkip(-1))
               xpagook:= .t.
               for xaux:= 1 to xCompDS3[jj,1]-1
                  if liquida->titular==tarjetas->titular
                     if liquida->(sald_act+dsald_act) > 0
                        //ver pagos
                        pagores:= 0
                        Cta_Tarj->(ordSetFocus(1))
                        Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8)+dtos(liquida->feccierre+1),,1,.t.))
                        While Cta_Tarj->(!Eof() .and. Titular==tarjetas->titular .and. fecmov<=liquida->fecvenc)
                           if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 .or. Cta_Tarj->CodInt==13
                              Pagores+= Cta_tarj->(Haber-Debe)
                           endif
                           Cta_Tarj->(dbSkip())
                        EndDo
			//aca control del pago minimo antes 0.48
                        if pagores < liquida->((sald_act+dsald_act)*((pagomin-5)/100)) //para dar margen
                           xpagook:= .f.
                           exit
                        endif
                     endif
                     liquida->(dbSkip(-1))
                  else
                     exit
                  endif
               endfor
               liquida->(dbgoto(lrec))
               if !xpagook
                  //poner a cero todo los planes sig
                  for hh:= jj to len(xCompDS3)
                     xcompds3[hh,2]:= 0
                  endfor
               endif
               // fin
            endfor
            tcompds3:= 0
            for jj:= 1 to len(xCompDS3)
               tcompds3+= xcompds3[jj,2]
            endfor

            gds3:= 0
            if tCompds3>0
               if hSaldoActual <= tCompds3+1
                  //generar un descuento por valor de tCompds3
                  hSaldoActual-= round(tCompds3,2)
                  gds3:= round(tCompds3,2)
               endif
            endif
            ////

            if gtores->(dbSeek(str(tarjetas->titular,8),.f.,.t.))
               xgtores:= gtores->importe
            else
               xgtores:= param->montores
            endif
            if xgtores>0 .and. xleg==" " .and. round(hSaldoActual+hDSaldoActual,2)>=1
               xOtrosGastos += xgtores
               xmontores:= xgtores
               if xtarjcanc
                  if xfeccanc>=ctod("04/07/2002")
                     hSellados:= max(Round((xCompras+xIntereses+xIntCob+hExceso+xOtrosGastos)*param->sellado,2),0)
                  else
                     hSellados:= 0
                  endif
               else
                  hSellados:= max(Round((xCompras+xIntereses+xIntCob+hExceso+xOtrosGastos)*param->sellado,2),0)
               endif
               hSaldoActual:= Round(xSald_ant-xPagosAnt+xCompras+hSellados+xIntereses+xIntCob+hExceso+xOtrosGastos+xAjuste,2)
            endif
	    if xLeg==" "
	       xsvok:= .t.
               segvida->(dbsetorder(2))
               if segvida->(dbseek(tarjetas->titular,.f.)) 
                  if !empty(segvida->fh)
                     xsvok:= .f.
                  endif
               endif
               segvida->(dbsetorder(1))
               if xsvok
  	          //calcular el seguro de vida....
	          //se calcula sobre el saldo actual del resumen (hSaldoActual + hdSaldoActual) 
	          //sin el sellado (hSellados + hDSellados)
	          //mas las compras futuras
	          //y a ese monto le calculo el 4 por mil si es positivo
	          //y eso es el Seguro de Vida
	          //luego recalculo el sellado y el saldo
	          xxMes:= dMes+1
	          xxAno:= dAno
                  if xxMes>12
                     xxMes:= 1
                     xxAno++
                  endif
 	          xCF:= fcomprastar(tarjetas->Titular,xxMes,xxAno)
	          xSEGVIDA:= round(max(((hSaldoActual+hDSaldoActual)-(hSellados+hDSellados)+xCF)*0.004,0),2)
                  if xSegVida>0
		     hSellados+= round(xSEGVIDA*param->sellado,2)
	             hSaldoActual+= xSEGVIDA+round((xSEGVIDA*param->sellado),2)         
                     xOtrosGastos += xSEGVIDA		  
	          endif	        
	       else
	          xSegvida:= 0
	       endif	  
	    else
	       xSegVida:= 0  
	    endif   

            if Round(xCompras+xDCompras,2)!=0 .or. Round(xIntereses+xDIntereses,2)!=0 .or. Round(xIntCob+xDIntCob,2)!=0 .or. Round(xOtrosGastos+xDOtrosGastos,2)!=0 .or. Round(hSaldoActual,2)!=0 .or. Round(hDSaldoActual,2)!=0
	       //aca hay una liquidacion
	       
	    else
               if xleg==" "
	          //tambien fijarse que no este en mora
		  
		  //say(5,5,str(tarjetas->titular))
		  
		  mm:= GetMoraTarj(tarjetas->titular,mdCierreNext,mdCierreAct,.t.,0.10)
		  
		  if mm==0
		     //fijarse en el credito
		     crok:= .t.
                     mae_cred->(dbsetorder(1))
                     if mae_cred->(dbseek(tarjetas->titular,.f.))
                        while mae_cred->(!eof() .and. codsolic==tarjetas->titular)
                           if en_ajc(mae_cred->codop,mae_cred->nrocred)
                              crok:= .f.
                  	      exit
			   else
                              if mae_cred->propio$"S "
			         if getmora() >= 2
				    crok:= .f.
				    exit
				 endif
			      endif      
                           endif      
                           mae_cred->(dbskip())
                           work()
                        enddo
                     endif    
		     if crok
                        mae_cred->(dbsetorder(2))
                        if mae_cred->(dbseek(tarjetas->titular,.f.))
                           while mae_cred->(!eof() .and. codgara==tarjetas->titular)
                              if en_ajc(mae_cred->codop,mae_cred->nrocred)
                                 crok:= .f.
                  	         exit
			      else
                                 if mae_cred->propio$"S "
			            if getmora() >= 2
				       crok:= .f.
				       exit
				    endif
			         endif      
                              endif      
                              mae_cred->(dbskip())
                              work()
                           enddo
                        endif    
		     endif
		     //
		     if crok
  		        //fijarse el seven 
		        xsexo:= ""
                        sevdni:= val(rdni(tarjetas->titular,@xsexo))
                        cantseven:= iSeven(sevdni,xsexo,,.t.)
                        if !(cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0)
                           mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
                           if !mae_cli->nomandardo
                              if tarjetas->endomi
                                 AddCarta(0,mae_cli->codigo,"DIA DE LA MADRE","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","DIA DE LA MADRE")
                              else
                                 AddCarta(0,mae_cli->codigo,"DIA DE LA MADRE","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","DIA DE LA MADRE")
                              endif
                           endif
  		        endif
		     endif
		  endif
		  
	          /*
	          carta()
                  tarjetas->titular
                  tarjetas->ntarj
  	          */
	       endif
            EndIf
         Endif
      EndIf
      
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   dbCommitAll() //nota este proceso fue modificado para no commit y no unlock
   ndbunlockAll() //para que sea mas rapido
//   endprn()
endif
restore Screen From Scr
Return nil

Procedure cartaPP1()
local xcant:= 0
local x2005:= 0
local xCD:= 0
local xcantcarta:= 0
startprn(,1)
select mae_cli
dbsetorder(1)
dbgotop()
while !eof()
   xdni:= mae_cli->codigo
   ultop:= ctod("")
   xcondeuda:= .f.
   xok:= .t.
   mae_cred->(dbsetorder(1))
   if mae_cred->(dbseek(xdni,.f.))
      xok:= .f.
      while mae_cred->(!eof() .and. codsolic==xdni)
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            xok:= .f.
	    exit
         endif      
         if mae_cred->propio$"S "
	    xok:= .t.      
	    if ultop<mae_cred->fecalta
	       ultop:= mae_cred->fecalta
	    endif 
	    if mae_cred->cuotadeu>3
	       xok:= .f.
	       exit
	    endif
	    if mae_cred->cuotadeu>0
	       xcondeuda:= .t.
	    endif	       
         endif
         mae_cred->(dbskip())
         work()
      enddo
   else
      xok:= .f.    
   endif    
   if xok
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         if en_ajt(tarjetas->titular)
 	    xok:= .f.
	 endif
      endif
      if xok
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            if en_ajt(tarjetas->titular)
    	       xok:= .f.
	    endif
         endif
      endif	
      if xok
         if btarjeta->(cmpreturn(xdni,,1,.f.))
            if bcaj_tar->(dbSeek(btarjeta->titular,.f.))
	       xok:= .f.
	    endif     
         endif
      endif
   endif     
   select mae_cli
   if xok
      //ver seven
      xsexo:= ""
      sevdni:= val(rdni(xdni,@xsexo))
      cantseven:= iSeven(sevdni,xsexo,,.t.)
      if !(cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0)
         xcant++
         ? xdni,mae_cli->nombre
	 if xcondeuda
	    ?? " DEUDA "
	    xcd++
	 endif
	 if year(ultop)<=2005
	    ?? " 2005 "
	    x2005++
	    if !tienecarta(mae_cli->codigo,"PROMO PP1")
  	       xcantcarta++
               param->(nrlock())
               ncar:= param->numcarta+1
               param->numcarta:= ncar
               param->(dbunlock())
               param->(dbcommit())
               AddCarta(nCar,mae_cli->codigo,"PROMO PP1","",0,mae_cli->codigo,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","PROMO PP1")
	       IF xcantcarta>=500
	          exit
	       endif
	    endif   
	 endif
      endif      
   endif   
   dbskip()
   work()
enddo
? "total:",xcant
? "Con deuda:",xCD
? "2005 o menos:",x2005
eject()
endprn()
Return

Function tienecarta(xdni,tc)
return ctrlcart->(cmpreturn(str(xdni,8)+padr(tc,8),,3,.f.))




Procedure CartasFaltaPapel()
//listar las tarjetas entregadas por promotoras
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xFec1:= myDate()-(dow(myDate()))
xFec2:= myDate()
nRecu(5,5,10,70)
@ 6,6 Say "Fecha Desde:" Get xFec1
@ 7,6 Say "Fecha Hasta:" Get xFec2 valid xFec2>=xFec1
Read
if lastkey()==27
   return
endif
cant:= 0
startprn(,1)
? "Fecha:",myDate(),time()
? "Tarjetas sin activar entregadas por promociones:",xfec1,xfec2
select enviost
dbsetorder(3)
dbseek(dtos(xFec1),.t.)
while !eof() .and. fecdev<=xFec2
   if entsal=="E" .and. solic==-1
      //fijarse si se activo...
      if !tarjetas->(cmpreturn(enviost->ntarj,,3,.f.))
         //mandar carta	
	 xcodigo:= val(substr(enviost->ntarj,7,8))
	 if mae_cli->(cmpreturn(xcodigo,,1,.f.))
            param->(nrlock())
            ncar:= param->numcarta+1
            param->numcarta:= ncar
            param->(dbunlock())
            param->(dbcommit())
	    ? ncar,xcodigo,mae_cli->nombre
            AddCarta(nCar,mae_cli->codigo,"PAPELERIA","",0,mae_cli->codigo,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","PAPELERIA")
	    cant++
         endif	
      endif
   endif
   dbskip()
enddo
? "Total tarjetas sin activar:",str(cant,10)
dbsetorder(1)
eject
endprn()
Return



Procedure CtrldeCartas()
xFec1:= xFec2:= myDate()
xDeta:= " "
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xmot:= space(30)
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2 Valid xFec2>=xFec1
   @ 8,6 Say "  Detallado:" get xDeta Picture "!" valid xDeta$"SN"
   @ 9,6 Say "Motivo:" get xmot Picture "@!"
   read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   h:= 1
   Select Clientes
   auxntx:= getnomdbfaux("cli",".NTX")
   if !empty(xmot)
      index on dtos(Fecha)+motivo to (auxntx) for fecha >= xFec1 .and. fecha<=xFec2 .and. alltrim(xmot)$motivo
   else
      index on dtos(Fecha)+motivo to (auxntx) for fecha >= xFec1 .and. fecha<=xFec2
   endif
   xtotal:= 0
   While !eof()
      xfecha:= fecha
      xmotivo:= motivo
      xcant:= 0
      if h==1 .or. prow()>60
         if h>1
	    eject
	 endif
	 ? "Listado de Cartas Emitidas entre el:",xFec1,xFec2,"  Hoja Nro",str(h++,3)
	 ?
	 ? "  Fecha  Motivo                      Cantidad"
	 ? "---------------------------------------------"
      endif
      while !eof() .and. fecha==xfecha .and. motivo==xmotivo
         if xdeta=="S"
            if h==1 .or. prow()>60
              if h>1
	         eject
   	      endif
 	      ? "Listado de Cartas Emitidas entre el:",xFec1,xFec2,"  Hoja Nro",str(h++,3)
	      ?
	      ? "  Fecha  Motivo                      Cantidad"
	      ? "---------------------------------------------"
            endif
	    ? numcarta,codigo,nombre,referencia,motivo,nombemp,domicilio,nombarrio,codpost,localidad
	 endif
         xcant++
	 xtotal++
         dbskip()
      enddo
      if h==1 .or. prow()>60
         if h>1
	    eject
	 endif
	 ? "Listado de Cartas Emitidas entre el:",xFec1,xFec2,"  Hoja Nro",str(h++,3)
	 ?
	 ? "  Fecha  Motivo                      Cantidad"
	 ? "---------------------------------------------"
      endif
      ? xfecha,xmotivo,str(xcant,10)
   enddo
   ? "Total General                    ",str(xtotal,10)
   close index
   ferase(auxntx)
   eject
   endprn()
enddo
Return

Procedure LogLlamadas()
xFec1:= xFec2:= myDate()
if !n_Login()
   Return
endif
if !Autorizado("LLAMADOS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2 Valid xFec2>=xFec1
   read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   h:= 1
   tpcall->(dbSetOrder(1))
   tpcall->(dbSeek("1"+dtos(xfec1),.t.))
   while tpcall->(!eof() .and. rta==1 .and. fecha<=xfec2)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Proceso Automatico de llamadas   Periodo",xfec1,xfec2," Hoja",Str(h++,3)
         ? "Lista de Personas con telefono OK"
         SetComp(.t.)
         ? "--------------------------------------------------------------------------------------------------------------------"
         ? "Fecha      Credito      DNI      Cliente                                 Mora S Area  Telefono   Respuesta    Hora  "
         ? "--------------------------------------------------------------------------------------------------------------------"
          //12345678 123 1234567890 12345678 1234567890123456789012345679801234567890 123 1 12345 1234567890 1234567890 12345678
         SetComp(.f.)
      endif
      setcomp(.t.)
      scuenta:= ""
      if !empty(tpcall->codop)
         scuenta+= alltrim(tpcall->codop)+"-"+alltrim(str(tpcall->nrocred))
      endif
      if !empty(tpcall->tarjeta)
         scuenta+= " TARJ"
      endif
      scuenta:= padr(scuenta,14)
      ? tpcall->fecha,scuenta,tpcall->dni,mae_cli->(cmpreturn(tpcall->dni,{|| nombre},1,.f.)),str(tpcall->mora,3),tpcall->status,tpcall->codarea,tpcall->telefono,tpcall->tprta,tpcall->llamadahor
      setcomp(.f.)
      tpcall->(dbSkip())
   enddo
   ?
   pvez:= .t.
   aMora:= {}
   tpcall->(dbSetOrder(1))
   tpcall->(dbSeek("2"+dtos(xfec1),.t.))
   while tpcall->(!eof() .and. rta==2 .and. fecha<=xfec2)
      aAdd(aMora,{tpcall->(recno()),tpcall->mora})
      tpcall->(dbSkip())
   enddo

   aMora:= aSort(aMora,,,{|x,y| x[2]<y[2]})
   for x:= 1 to len(aMora)
      tpcall->(dbgoto(aMora[x,1]))
      if pvez .or. prow()>60
         pvez:= .f.
         if prow()>60
            eject
            ? "Proceso Automatico de llamadas   Periodo",xfec1,xfec2," Hoja",Str(h++,3)
         endif
         ? "Lista de Personas con telefono MAL"
         SetComp(.t.)
         ? "--------------------------------------------------------------------------------------------------"
         ? "Fecha      Credito      DNI      Cliente                                  Telefono            Mora"
         ? "--------------------------------------------------------------------------------------------------"
          //12345678 123 1234567890 12345678 1234567890123456789012345679801234567890 12345678901234567890 123
         SetComp(.f.)
      endif
      setcomp(.t.)
      ? tpcall->fecha,tpcall->codop,tpcall->nrocred,tpcall->dni,mae_cli->(cmpreturn(tpcall->dni,{|| nombre},1,.f.)),tpcall->telcli,tpcall->mora
      setcomp(.f.)
   endfor
   ?
   procesos->(dbseek(xfec1,.t.))
   while procesos->(!eof() .and. fecha<=xfec2)
      if left(procesos->proceso,14)=="CARGO LLAMADOS" .or. left(procesos->proceso,20)=="GRABO MENS. TELEPROM"
         setcomp(.t.)
	 ? procesos->fecha,procesos->hora,alltrim(procesos->proceso)+" - "+alltrim(procesos->detalle)
	 if empty(procesos->horafin)
	    ?? " PROCESO SIN CONCLUIR"
	 endif
         setcomp(.f.)
      endif
      procesos->(dbskip())
   enddo
   Eject
   Endprn()
enddo

Return

Procedure LogWsp()
xFec1:= xFec2:= myDate()
if !n_Login()
   Return
endif
if !Autorizado("LLAMADOS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2 Valid xFec2>=xFec1
   read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   h:= 1
   wsp_reg->(dbSetOrder(1))
   wsp_reg->(dbSeek(dtos(xfec1),.t.))
   while wsp_reg->(!eof() .and. fecha<=xfec2)
	  if wsp_reg->escelular .and. !wsp_reg->sinwsp
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Proceso Automatico de Whatsapp   Periodo",xfec1,xfec2," Hoja",Str(h++,3)
         ? "Lista de Personas con telefono OK"
         SetComp(.t.)
         ? "--------------------------------------------------------------------------------------------------------------------"
         ? "Fecha      Credito      DNI      Cliente                                 Mora S Telefono   "
         ? "--------------------------------------------------------------------------------------------------------------------"
          //12345678 123 1234567890 12345678 1234567890123456789012345679801234567890 123 1 12345 1234567890 1234567890 12345678
         SetComp(.f.)
      endif
      setcomp(.t.)
      scuenta:= ""
      if !empty(wsp_reg->codop)
         scuenta+= alltrim(wsp_reg->codop)+"-"+alltrim(str(wsp_reg->nrocred))
      endif
      scuenta:= padr(scuenta,14)
      ? wsp_reg->fecha,scuenta,wsp_reg->dni,mae_cli->(cmpreturn(wsp_reg->dni,{|| nombre},1,.f.)),str(wsp_reg->mora,3),wsp_reg->act_ej,wsp_reg->telefono
      setcomp(.f.)
	  endif
      wsp_reg->(dbSkip())
   enddo
   ?
   pvez:= .t.
   aMora:= {}
   wsp_reg->(dbSetOrder(1))
   wsp_reg->(dbSeek(dtos(xfec1),.t.))
   while wsp_reg->(!eof() .and. fecha<=xfec2)
	  if !(wsp_reg->escelular .and. !wsp_reg->sinwsp)
	      aAdd(aMora,{wsp_reg->(recno()),wsp_reg->mora})
	  endif
      wsp_reg->(dbSkip())
   enddo

   aMora:= aSort(aMora,,,{|x,y| x[2]<y[2]})
   for x:= 1 to len(aMora)
      wsp_reg->(dbgoto(aMora[x,1]))
      if pvez .or. prow()>60
         pvez:= .f.
         if prow()>60
            eject
            ? "Proceso Automatico de Whatsapp   Periodo",xfec1,xfec2," Hoja",Str(h++,3)
         endif
         ? "Lista de Personas con telefono MAL o sin WSP"
         SetComp(.t.)
         ? "--------------------------------------------------------------------------------------------------"
         ? "Fecha      Credito      DNI      Cliente                                  Telefono            Mora"
         ? "--------------------------------------------------------------------------------------------------"
          //12345678 123 1234567890 12345678 1234567890123456789012345679801234567890 12345678901234567890 123
         SetComp(.f.)
      endif
      setcomp(.t.)
      ? wsp_reg->fecha,wsp_reg->codop,wsp_reg->nrocred,wsp_reg->dni,mae_cli->(cmpreturn(wsp_reg->dni,{|| nombre},1,.f.)),mae_cli->telefono,mae_cli->celular,wsp_reg->mora,wsp_reg->act_ej
      setcomp(.f.)
   endfor
   Eject
   Endprn()
enddo

Return


*********************
function grabollamadas()
local xop
if !n_Login()
   Return
endif
if !Autorizado("LLAMADOS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xop:= confirm("Seleccione mora:",{"Mora 1","Mora 2","Mora 3 o mas"})
if xop==0
   return
endif
xdir:= ""
select tplog
rec:= tplog->(lastrec())
do case
case xop==1
   if !file(xdir+"tpmora1.log")
      error("archivo de teleprom no generado")
      return
   endif
   append from (xdir+"tpmora1.log") delimited
   copy file (xdir+"tpmora1.log") to tpmora1.ult
   ferase(xdir+"tpmora1.log")
case xop==2
   if !file(xdir+"tpmora2.log")
      error("archivo de teleprom no generado")
      return
   endif
   append from (xdir+"tpmora2.log") delimited
   copy file (xdir+"tpmora2.log") to tpmora2.ult
   ferase(xdir+"tpmora2.log")
case xop==3
   if !file(xdir+"tpmora3.log")
      error("archivo de teleprom no generado")
      return
   endif
   append from (xdir+"tpmora3.log") delimited
   copy file (xdir+"tpmora3.log") to tpmora3.ult
   ferase(xdir+"tpmora3.log")
endcase
idp:= addproceso("GRABO MENS. TELEPROM","MORA "+str(xop,1)+" TRANSFIERO LAS RESPUESTAS DEL TELEPROM COMO MENSAJES")
dbgoto(rec+1)
while !eof()
   xdni:= val(tplog->dni)
   if xdni>0
      xfec:= ctod(fecha)
      if tpcall->(dbseek("1"+dtos(xfec)+str(xdni,8)+tplog->telefono,.f.))
         tpcall->(nrlock())
         tpcall->tprta:= upper(alltrim(resultado))
         tpcall->llamadafec:= ctod(fecha)
         tpcall->llamadahor:= hora
         if upper(alltrim(resultado))=="ATENDIERON"
            nromen:= actrecurso(61)
            mensajes->(ndbappend())
            mensajes->id:= nromen
            mensajes->FECHA:= xfec
            mensajes->CODIGO:= xdni
            mensajes->MENSAJE:= "LLAMADO P/MORA "+left(tpcall->llamadahor,5)+" TE:"+alltrim(tplog->telefono)
            mensajes->userid:= "TELEPROM"
         endif
      endif
   endif
   select tplog
   dbskip()
enddo
endproceso()
dbunlockall()
dbcommitall()
return

function trllamadas()
// llamados  para facil card
local mMora:= 0,xMora:= xMora2:= 0
local f:= myDate()
local xTSP:= "T"
   if !n_Login()
      Return
   endif
   if !Autorizado("LLAMADOS")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   nRecu(4,4,11,70)
   xMora:= 1
   xTSP:= " "
   xtipo:= " "
   xFEJ1:= ctod("")
   xFEJ2:= ctod("")
   @ 5,5 Say "Mora desde:" Get xMora Picture "999"  valid xmora>=1
   @ 6,5 Say "Mora hasta:" Get xMora2 Picture "999" valid xmora2>=xmora
   @ 8,6 Say "[A]ctivo/[E]xtrajud.:" Get xTipo Picture "!" valid xTipo$"AE"
   @ 9,10 Say "Fecha ExtraJudicial Desde:" Get xFEJ1 when xtipo=="E"
   @10,10 Say "                    Hasta:" Get xFEJ2 when xtipo=="E" valid xFEJ2>=xFEJ1
   Read
   if lastkey()==27
      return
   endif
   IF confirm("Confirma llamados a la mora de Tarjetas?",{"No","Si"})!=2
      return
   endif
   idp:= addproceso("CARGO LLAMADOS TARJ.",if(xTipo=="A","ACTIVOS","EXTRAJUDICIAL")+"-MORA:"+str(xMora,3)+"-"+str(xMora2,3)+"-"+if(!empty(xFEJ1),dtoc(xFEJ1)+" "+dtoc(xFEJ2),""))
   tarjetas->(ordSetFocus(1))
   tarjetas->(dbGoTop())
   GetCAnt()
   if cierres->(!bof())
      dCierreAct:= cierres->feccierre
      dCierreAnt:= nCierre(dCierreAct,-1)
      dCierreNext:= nCierre(dCierreAct,1)
   else
      Error("Error en archivo de cierres")
      Return
   endif
   while tarjetas->(!eof())
      ok:= .t.
      mMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct)
      if mMora>=xMora .and. mMora<=xMora2
         if Promesa(tarjetas->titular)
            ok:= .f.
         endif
	 /* 17/07/14
         mensajes->(dbSetOrder(1))
         mensajes->(dbSeek(str(tarjetas->titular,8)+dtos(myDate()-10),.t.))
         if mensajes->codigo==tarjetas->titular
            ok:= .f.
         endif
	 */
         if xTipo=="E"
            xaj:= en_ajt(tarjetas->titular)
	    if xaj
               if !((caj_tarj->abogado==0 .or. caj_tarj->abogado==4 .or. caj_tarj->abogado==5) .and. empty(caj_tarj->cancela) .and. empty(caj_tarj->fec3))
	          ok:= .f.
	       else	  
                  if !(if(empty(xFEJ1),.t.,caj_tarj->fecha>=xFEJ1) .and. if(empty(xFEJ2),.t.,caj_tarj->fecha<=xFEJ2))
                     ok:= .f.
		     
		  endif
               endif
	    else
	       ok:= .f.
	    endif   
         else
            xaj:= en_ajt(tarjetas->titular)
            if xaj
               ok:= .f.
            endif
         endif
      else
         ok:= .f.
      endif
      if ok 
         mae_cli->(dbSeek(tarjetas->titular,,1,.f.))
         sphono:= mae_cli->telefono
         scodarea:= ""
         rt:= getphono(@sphono,@scodarea)
         Start_TTS()
	 //fijarse si en el dia de mydate()
	 //no hay otro registro para este dni
	 if !tpcall->(dbseek(if(rt,"1","2")+dtos(mydate())+str(tarjetas->titular)+sphono,.f.))
            tpcall->(ndbappend())
            tpcall->dni:= tarjetas->titular
            tpcall->telefono:= sphono
            tpcall->codarea:= scodarea
            tpcall->telcli:= mae_cli->telefono
            tpcall->rta:= if(rt,1,2)
            tpcall->fecha:= myDate()
            tpcall->hora:= time()
            tpcall->mora:= mMora
            tpcall->tarjeta:= tarjetas->ntarj
	 else
            tpcall->(nrlock())
            tpcall->tarjeta:= tarjetas->ntarj
	 endif
         tpcall->(dbunlock())
         tpcall->(dbcommit())
         End_TTS()
      endif
      Say(tarjetas->(Str(titular)),maxRow(),1)
      tarjetas->(dbSkip())
      work()
   endDo
   tarjetas->(ordSetFocus(1))
   endproceso()
return nil

*********************
function wspllamadas()
// llamados mora 1, 2 y 3 para prestamos personales
local cOk:=  .t.,f:= myDate(),mMora:= 0,xMora:= 0,xCod:= "   "
if !n_Login()
   Return
endif
if !Autorizado("LLAMADOS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xm:= " "
xCSP:= " "
xFEJ1:= ctod("")
xFEJ2:= ctod("")
xjubi:= "T"
nRecu(9,9,17,50)
@ 10,10 Say "[A]ctivos/[E]xtraJudi.:" Get xM Picture "!" valid xm$"AE"
@ 11,10 Say "Mora:" Get xMora Picture "9" valid Rangos(xMora,0,3)
@ 12,10 Say "Codigo (nada -> total):" Get xCod Picture "@!" valid Empty(xCod) .or. ayucodoper(xCod)
@ 13,10 Say "Alguna vez pago algo? [S/N/T]:" Get xCSP Picture "!" valid xCSP$"SNT"
@ 14,10 Say "Fecha ExtraJudicial Desde:" Get xFEJ1 when xm=="E"
@ 15,10 Say "                    Hasta:" Get xFEJ2 when xm=="E" valid xFEJ2>=xFEJ1
Read
if lastkey()==27 .or. confirm("Confirma llamados a la mora?",{"No","Si"})!=2
   return
endif
idp:= addproceso("CARGO WHATSAPP CRED.",;
                 if(xM=="A","ACTIVOS","EXTRAJUDICIAL")+;
		 "-MORA:"+str(xMora,1)+;
		 "-"+alltrim(xCod)+;
		 "-"+mif(xCSP,{{"S","CON ALGUN PAGO"},{"N","NUNCA PAGO"},{"T",""}})+;
		 "-"+if(!empty(xFEJ1),dtoc(xFEJ1)+" "+dtoc(xFEJ2),""))
if !empty(xFEJ1)
   select caj_cred
   set filter to fecha>=xFEJ1 .and. fecha<=xFEJ2
endif
caj_cred->(dbGotop())
mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
if !empty(xcod)
   mae_Cred->(dbSeek(xcod,.f.))
   caj_cred->(dbSeek(xcod,.f.))
endif
if xm=="E"
   mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
endif
while mae_cred->(!eof() .and. if(empty(xcod),.t.,mae_Cred->codop==xCod))
   if !mae_cred->propio$NOPROPIO .and. !(mae_cred->codop$"^NH ^NP ^")
      if !empty(xCod)
         ok:= mae_cred->codop==xCod
      else
         ok:= .t.
      endif
      if Promesa(mae_Cred->codsolic)
         ok:= .f.
      endif
      if xm=="E"
         xaj:= .t.
         if !((caj_cred->abogado==0 .or. caj_cred->abogado==4 .or. caj_cred->abogado==5) .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3) .and. empty(caj_cred->fec4))
            ok:= .f.
         endif
      else
         xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
         if xaj
            ok:= .f.
		 else
			//ver que no este cancelado el credito
			if !(mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12")
				ok:= .f.
			endif
         endif
      endif
   else
      ok:= .f.
   endif
   xsalcta:= 0
   if ok .and. llamar(@mMora,xMora,xCSP)
      mae_cli->(dbSeek(mae_cred->codsolic,,1,.f.))
      if empty(mae_cli->fecdef)
        Start_TTS()
        wsp_reg->(ndbappend())
        wsp_reg->dni:= mae_cred->codsolic
        wsp_reg->codop:= mae_cred->codop
        wsp_reg->nrocred:= mae_cred->nrocred
		_pais:= 54
		if mae_cli->pais<>0
			_pais:= mae_cli->pais
		endif
		if !empty(mae_cli->celular)
	        wsp_reg->telefono:= str(_pais,2)+"9"+str(mae_cli->celular,10)
			wsp_reg->escelular:= .t.
		else
	        wsp_reg->telefono:= mae_cli->telefono
			wsp_reg->escelular:= .f.
		endif
        wsp_reg->fecha:= myDate()
        wsp_reg->hora:= time()
        wsp_reg->mora:= mMora
		wsp_reg->act_ej:= xM
        wsp_reg->(dbunlock())
        wsp_reg->(dbcommit())
        End_TTS()
      endif
   endif
   Say(mae_cred->(codop+Str(nroCred)),maxRow(),1)
   if xm=="E"
      caj_cred->(dbSkip())
      mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
   else
      mae_cred->(dbSkip())
   endif
endDo
if !empty(xFEJ1)
   select caj_cred
   set filter to
endif
mae_cred->(ordSetFocus(1))
endproceso()
return nil




*********************
function crllamadas()
// llamados mora 1, 2 y 3 para prestamos personales
local cOk:=  .t.,f:= myDate(),mMora:= 0,xMora:= 0,xCod:= "   "
if !n_Login()
   Return
endif
if !Autorizado("LLAMADOS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xm:= " "
xCSP:= " "
xFEJ1:= ctod("")
xFEJ2:= ctod("")
xjubi:= "T"
nRecu(9,9,17,50)
@ 10,10 Say "[A]ctivos/[E]xtraJudi.:" Get xM Picture "!" valid xm$"AE"
@ 11,10 Say "Mora:" Get xMora Picture "9" valid Rangos(xMora,1,3)
@ 12,10 Say "Codigo (nada -> total):" Get xCod Picture "@!" valid Empty(xCod) .or. ayucodoper(xCod)
@ 13,10 Say "Alguna vez pago algo? [S/N/T]:" Get xCSP Picture "!" valid xCSP$"SNT"
@ 14,10 Say "Fecha ExtraJudicial Desde:" Get xFEJ1 when xm=="E"
@ 15,10 Say "                    Hasta:" Get xFEJ2 when xm=="E" valid xFEJ2>=xFEJ1
Read
if lastkey()==27 .or. confirm("Confirma llamados a la mora?",{"No","Si"})!=2
   return
endif
idp:= addproceso("CARGO LLAMADOS CRED.",;
                 if(xM=="A","ACTIVOS","EXTRAJUDICIAL")+;
		 "-MORA:"+str(xMora,1)+;
		 "-"+alltrim(xCod)+;
		 "-"+mif(xCSP,{{"S","CON ALGUN PAGO"},{"N","NUNCA PAGO"},{"T",""}})+;
		 "-"+if(!empty(xFEJ1),dtoc(xFEJ1)+" "+dtoc(xFEJ2),""))
if !empty(xFEJ1)
   select caj_cred
   set filter to fecha>=xFEJ1 .and. fecha<=xFEJ2
endif
caj_cred->(dbGotop())
mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
if !empty(xcod)
   mae_Cred->(dbSeek(xcod,.f.))
   caj_cred->(dbSeek(xcod,.f.))
endif
if xm=="E"
   mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
endif
while mae_cred->(!eof() .and. if(empty(xcod),.t.,mae_Cred->codop==xCod))
   if !mae_cred->propio$NOPROPIO .and. !(mae_cred->codop$"^NH ^NP ^")
      if !empty(xCod)
         ok:= mae_cred->codop==xCod
      else
         ok:= .t.
      endif
      if Promesa(mae_Cred->codsolic)
         ok:= .f.
      endif
      /* quitado el 17/07/2014
      mensajes->(dbSetOrder(1))
      mensajes->(dbSeek(str(mae_Cred->codsolic,8)+dtos(myDate()-10),.t.))
      if mensajes->codigo==mae_Cred->codsolic
         ok:= .f.
      endif
      */
      if xm=="E"
         xaj:= .t.
         if !((caj_cred->abogado==0 .or. caj_cred->abogado==4 .or. caj_cred->abogado==5) .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3) .and. empty(caj_cred->fec4))
            ok:= .f.
         endif
      else
         xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
         if xaj
            ok:= .f.
         endif
      endif
   else
      ok:= .f.
   endif
   xsalcta:= 0
   if ok .and. llamar(@mMora,xMora,xCSP)
      mae_cli->(dbSeek(mae_cred->codsolic,,1,.f.))
      if empty(mae_cli->fecdef)
        sphono:= mae_cli->telefono
        scodarea:= ""
        rt:= getphono(@sphono,@scodarea)
        Start_TTS()
        tpcall->(ndbappend())
        tpcall->dni:= mae_cred->codsolic
        tpcall->codop:= mae_cred->codop
        tpcall->nrocred:= mae_cred->nrocred
        tpcall->telefono:= sphono
        tpcall->codarea:= scodarea
        tpcall->telcli:= mae_cli->telefono
        tpcall->rta:= if(rt,1,2)
        tpcall->fecha:= myDate()
        tpcall->hora:= time()
        tpcall->mora:= mMora
        tpcall->(dbunlock())
        tpcall->(dbcommit())
        End_TTS()
      endif
   endif
   Say(mae_cred->(codop+Str(nroCred)),maxRow(),1)
   if xm=="E"
      caj_cred->(dbSkip())
      mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
   else
      mae_cred->(dbSkip())
   endif
endDo
if !empty(xFEJ1)
   select caj_cred
   set filter to
endif
mae_cred->(ordSetFocus(1))
endproceso()
return nil

function getphono(t,xcodarea)
local rta:= .t.
local celular:= .f.
local t2
local l
local c
local xpos1
local xpos2
xcodarea:= ""
t:= alltrim(t)
//quitarle a t todas las letras
t2:= ""
for l:= 1 to len(t)
   c:= substr(t,l,1)
   do case
   case isdigit(c)
      t2+= c
   case c$"()-/ "
      t2+= c
   otherwise
      //si tiene letras no sale
      rta:= .f.
   endcase
endfor
if !rta
   return rta
endif
t:= alltrim(t2)
if !empty(t)
   while .t.
      //primero borro el codigo de area
      //suelen empezar con 0 o con (0 y terminar con ) o con - o con espacio
      if left(t,1)=="0"
         xpos1:= at(" ",t)
         xpos2:= at("-",t)
         if xpos1==0 .or. xpos2==0
            xpos:= max(xpos1,xpos2)
         else
            xpos:= min(xpos1,xpos2)
         endif
         if xpos==0
            rta:= .f.
            exit
         else
            xcodarea:= left(t,xpos-1)
            t:= alltrim(substr(t,xpos+1))
         endif
      else
         if left(t,2)=="(0"
            xpos:= at(")",t)
            if xpos>0
               xcodarea:= substr(t,2,xpos-2)
               t:= alltrim(substr(t,xpos+1))
            else
               rta:= .f.
               exit
            endif
         endif
      endif
      if !(empty(xcodarea) .or. xcodarea=="0351")
         rta:= .f.
         exit
      endif
      if left(t,2)=="15"
         celular:= .t.
         rta:= .f.
         exit
      endif
      if left(t,1)<>"4"
         rta:= .f.
         exit
      endif
      if empty(t)
         rta:= .f.
         exit
      endif
      rta:= .t.
      exit
   enddo
else
   rta:= .f.
endif
return rta

Function Llamar(mm,mmm,xCSP)
* Determina si mando carta o no
*
* si en el mes ya tuvo carta no mando otra
local rta:= .f.,cta,saldocuot,punitaux
   ifnil(@xCSP,"T")
   mm:= getmora()
   //veo si esta en mora con la moratoria
   mvto:= ctod("")
   msaldoven:= 0
   mctavenc:= 0
   moramora:= 0
   rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.t.)
   if rtamorato[1] .and. rtaMorato[7]=="C"
      //esta en moratoria
      For i:= 1 to len(rtaMorato[12])
         if rtaMorato[12,i,2]<myDate() .and. rtaMorato[12,i,3]>0
            if empty(mvto)
               mvto:= rtaMorato[12,i,2]
            endif
            msaldoven+= rtaMorato[12,i,1]
            mctavenc++
         endif
      EndFor
   endif
   if !empty(mvto)
      //tiene una moratoria atrazada
      moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
      if day(mvto)<day(myDate())
         moramora++
      endif
   endif
   if rtamorato[1] .and. rtaMorato[7]=="C"
      mm:= min(mm,moramora)
   endif
   //fin de mora de moratoria
   if if(mmm==3,mm>=3,mm==mmm)
      do case
      case xCSP=="S"
         rta:= RegPagos()
      case xCSP=="N"
         rta:= !RegPagos()
      case xCSP=="T"
         rta:= .t.
      endcase
      if rta
         rta:= !pago_mes(myDate(),mm)
      endif
   endif
Return rta



Procedure CartaGastos()
startprn(,1)
sol_tarj->(dbSetOrder(3))
tarjetas->(dbSetOrder(2))
tarjetas->(dbGotop())
while tarjetas->(!eof())
   if tarjetas->titular==tarjetas->dni
      if tarjetas->venc >= ctod("01/10/2003")
         if !en_ajt(tarjetas->titular,,tarjetas->ntarj)
            mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
            if tarjetas->resumen .and. !mae_cli->nomandardo .and. empty(mae_cli->fecdef)
               param->(nrlock())
               ncar:= param->numcarta+1
               param->numcarta:= ncar
               param->(dbunlock())
               param->(dbcommit())
               if tarjetas->endomi
                  AddCarta(nCar,mae_cli->codigo,"GASTOS DE TARJETA","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","GASTOS DE TARJETA")
               else
                  AddCarta(ncar,mae_cli->codigo,"GASTOS DE TARJETA","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","GASTOS DE TARJETA")
               endif
            else
               ? mae_cli->codigo,mae_cli->nombre
            endif
         endif
      else
         //ver si renueva
         xrenov:= .f.
         sol_tarj->(dbSeek(tarjetas->titular,.f.))
         while sol_tarj->(!eof() .and. titular==tarjetas->titular)
            if sol_tarj->codint==9 .and. sol_tarj->fecha>=myDate()-120
               xrenov:= .t.
               exit
            endif
            sol_tarj->(dbSkip())
         enddo
         if xrenov
            mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
            if tarjetas->resumen .and. !mae_cli->nomandardo .and. empty(mae_cli->fecdef)
               param->(nrlock())
               ncar:= param->numcarta+1
               param->numcarta:= ncar
               param->(dbunlock())
               param->(dbcommit())
               if tarjetas->endomi
                  AddCarta(nCar,mae_cli->codigo,"GASTOS DE TARJETA","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","GASTOS DE TARJETA")
               else
                  AddCarta(ncar,mae_cli->codigo,"GASTOS DE TARJETA","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","GASTOS DE TARJETA")
               endif
            else
               ? mae_cli->codigo,mae_cli->nombre
            endif
         endif
      endif
   endif
   tarjetas->(dbSkip())
   work()
enddo
eject
endprn()
Return

Procedure CursoCarta()
local xnumcarta:= 0
local xliq:= space(14)
while .t.
   nRecu(4,5,20,70)
   @ 5,6 Say "Liquidacion:" Get xLiq Picture "@!" valid empty(xLiq) .or. liquida->(cmpreturn(xliq,,1,.f.))
   @ 6,6 Say "Nø Carta:" Get xnumcarta Picture "9999999999" when {|| xnumcarta:= if(!empty(xliq),liquida->cartanum,xnumcarta),.t.} valid xnumcarta>0
   read
   if lastkey()==27
      exit
   endif
   xobs:= space(50)
   xent:= " "
   ctrlcart->(dbSetOrder(2))
   if ctrlcart->(dbseek(str(xnumcarta,10),.f.))
         @ 7,6 Say "Fecha: "+dtoc(ctrlcart->fecha)
         @ 8,6 Say "Tipo: "+ctrlcart->tipocart
         @ 9,6 Say "Dni: "+str(ctrlcart->dni)+" Nombre: "+mae_cli->(cmpreturn(ctrlcart->dni,{|| nombre},1,.f.))
         xref:= ""
         if !empty(ctrlcart->codop)
            xref:= ctrlcart->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
         endif
         if !empty(ctrlcart->titular)
            xref+= "Tarj: "+tarjetas->(cmpreturn(ctrlcart->titular,{|| ntarj},1,.f.))
         endif
         @10,6 Say "Ref.: "+xref
         @11,6 Say "Domicilio: "+ctrlcart->domicilio
         @12,6 Say "Barrio: "+barrios->(cmpReturn(ctrlcart->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
         @13,6 Say "Localidad: "+ctrlcart->localidad
         @14,6 Say "Codigo Postal: "+str(ctrlcart->codpost)
         @15,6 Say "Empresa: "+ctrlcart->empresa
         if !empty(ctrlcart->obs)
            xobs:= ctrlcart->obs
            xent:= ctrlcart->entregada
         endif
         if !empty(ctrlcart->fecrecep)
            @ 17,50 Say "Fecha de Carga: "+dtoc(ctrlcart->fecrecep)
         endif
         @17,6 Say "Entregada:" Get xent Picture "!" valid xent$"SN"
         @18,6 Say "Obs:" Get xobs Picture "@!" valid !empty(xobs)
         read
         if lastkey()<>27 .and. confirm("Confirma datos",{"Si","No"})==1
    	    while ctrlcart->(!eof() .and. cartanum==xnumcarta)
        	ctrlcart->(nrlock())
        	ctrlcart->fecrecep:= myDate()
        	ctrlcart->entregada:= xent
        	ctrlcart->obs:= xobs
        	ctrlcart->(dbunlock())
        	ctrlcart->(dbcommit())
        	ctrlcart->(dbSkip())
    	    enddo
         endif
   else
      Error("Carta no registrada")
   endif
enddo
Return


Procedure LisCtrl(xModo)
local scr:= saveScreen()
xfec1:= xfec2:= myDate()
xEnt:= "A"
ifnil(@xModo,1)
/*
1 listado de control
2 listado para efrain
3 listado para sercor
*/
while .t.
   h:= 1
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1 valid !empty(xfec1)
   @ 7,6 Say "      hasta:" get xfec2 valid xfec2>=xfec1
   if xmodo==1
      @ 8,6 Say "Entregadas: (S/N/A/P)" get xEnt Picture "!" valid xEnt$"SNAP"
   endif
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   ctrlcart->(dbSetOrder(1))
   if xmodo==1
      select ctrlcart
      set filter to alltrim(tipocart)<>"CUMPLE"
   endif
   if xmodo==2
      select ctrlcart
      set filter to tipocart=="RESUTARJ" .and. barrio==1
   endif
   if xmodo==3
      select ctrlcart
      set filter to tipocart=="RESUTARJ" .and. barrio<>1 .and. empty(fecrecep)
   endif
   ctrlcart->(dbSeek(dtos(xfec1),.t.))
   while ctrlcart->(!eof() .and. fecha<=xfec2)
         titLC(@h,xfec1,xfec2,xmodo)
         xfec:= ctrlcart->fecha
	 if xmodo==1
            ?
            ? "Cartas de Fecha:",xfec
            ? "-------------------------------"
	 endif
         while ctrlcart->(!eof() .and. fecha==xfec)
	    xok:= .t. 
            if "CLUB"$ctrlcart->tipocart 
	       xok:= .f.
            endif
            if "PROMO"$ctrlcart->tipocart 
	       xok:= .f.
            endif
            if ctrlcart->cartanum<=0
	       xok:= .f.
	    endif
	    if xok	 
               do case
               case xEnt=="P"
                  xok:= empty(ctrlcart->fecrecep)
               case xEnt=="S"
                  xok:= !empty(ctrlcart->fecrecep) .and. ctrlcart->entregada=="S"
               case xEnt=="N"
                  xok:= !empty(ctrlcart->fecrecep) .and. ctrlcart->entregada=="N"
               case xEnt=="A"
                  xok:= .t.
               endcase
	    endif
            if xok
               titLC(@h,xfec1,xfec2,xmodo)
               setcomp(.t.)
	       do case
	       case xmodo==1
                  ? ctrlcart->cartanum,ctrlcart->tipocart,ctrlcart->dni,mae_cli->(cmpreturn(ctrlcart->dni,{|| nombre},1,.f.)),;
                    ctrlcart->codop,ctrlcart->nrocred,ctrlcart->titular
                  if !empty(ctrlcart->fecrecep)
                     ? "    +-->",ctrlcart->fecrecep,ctrlcart->entregada,ctrlcart->obs
                  endif
	       case xmodo==2
                  ? str(ctrlcart->cartanum)+"|"+mae_cli->(cmpreturn(ctrlcart->dni,{|| nombre},1,.f.))+"|                                  "
                  ? "          |                                        |                                             "
                  ? "-------------------------------------------------------------------------------------------------------------------------------"
	       case xmodo==3
                  ? str(ctrlcart->cartanum)+" "+mae_cli->(cmpreturn(ctrlcart->dni,{|| nombre},1,.f.))
	       endcase	
               setcomp(.f.)
            endif
            ctrlcart->(dbSkip())
            work()
         enddo
   enddo
   if xmodo>1
      select ctrlcart
      set filter to
   endif
   eject
   endprn()
enddo
restore Screen From scr
return

function titLC(h,xfec1,xfec2,xmodo)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   do case
   case xmodo==1
      ? "Listado de control de cartas - Periodo",xfec1,xfec2," Hoja",str(h++,3)
   case xmodo==2
      ? "Resumenes de Tarjetas (Efrain) - Periodo",xfec1,xfec2," Hoja",str(h++,3)
   case xmodo==3
      ? "Resumenes de Tarjetas (SerCor) - Periodo",xfec1,xfec2," Hoja",str(h++,3)
   endcase
   ?
   setcomp(.t.)
   do case
   case xmodo==1
      ? "  Carta Nø TIPO CART.   DNI    NOMBRE                                   CREDITO        TARJETA "
   //    1234567890 1234567890 12345678 1324567890123456789012345678901234567890 123 1234567890 12345678
   case xmodo==2
      ? "-------------------------------------------------------------------------------------------------------------------------------"
      ? "  Carta Nø|NOMBRE                                  |FIRMA/ACLARACION/OBSERVACION"
      ? "-------------------------------------------------------------------------------------------------------------------------------"
   //    1234567890 1324567890123456789012345678901234567890 1234567890123456 1234567890123456
   case xmodo==3
      ? "------------------------------------------------------------"
      ? "  Carta Nø|NOMBRE                                  "
      ? "------------------------------------------------------------"
   //    1234567890 1324567890123456789012345678901234567890
   endcase
   setcomp(.f.)


endif

Function AtrazoMoratoria(lconsu,c_mora,t_mora)
local scr:= saveScreen(),h:= 1
local rta:= .f.
   c_mora:= "N"
   t_mora:= "N"
   h:= 1
   ifnil(@lconsu,.f.)
   select moracred
   go top
   while !Eof()
      if moracred->planact=="C" .and. moracred->fecven>myDate()
         if en_ajc(moracred->codop,moracred->nrocred)
           xok:= empty(caj_cred->cancela)
         else
           xok:= .f.
         endif
      else
         xok:= .f.
      endif
      if xok
         xok:= str(caj_cred->abogado,1)$"045"
      endif
      if xok
          //ver si va pagando las cuotas
          mae_cred->(cmpreturn(moracred->(codop+str(nrocred)),,3,.f.))
          xvto:= ctod("")
          xfec:= moracred->fecha
          xsaldoven:= 0
          ultimavenc:= .f.
          xctavenc:= 0
          rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred)
          if rtaMorato[1]
             C_MORA:= "S"
             For i:= 1 to len(rtaMorato[12])
                if rtaMorato[12,i,2]<myDate() .and. rtaMorato[12,i,3]>0
                   if empty(xvto)
                      xvto:= rtaMorato[12,i,2]
                   endif
                   xsaldoven+= rtaMorato[12,i,1]
                   xctavenc++
                   if i==len(rtaMorato[12])
                      ultimavenc:= .t.
                   endif
                endif
             EndFor
             if xctavenc>0
                C_MORA:= "M"
             endif
          endif
          if xctavenc==2 .and. !ultimavenc
             if !lconsu
                cm2(mae_cred->codsolic,mae_cred->codop,mae_cred->nrocred,0,xsaldoven,xvto,xfec)
             endif
          endif
      endif
      moracred->(dbSkip())
   enddo
   select moratarj
   go top
   while !Eof()
      if moratarj->planact=="C" .and. moratarj->fecven>myDate()
         if en_ajt(moratarj->titular)
           xok:= empty(caj_tarj->cancela)
         else
           xok:= .f.
         endif
      else
         xok:= .f.
      endif
      if xok
         xok:= str(caj_tarj->abogado,1)$"045"
      endif
      if xok
         //ver si va pagando las cuotas
          tarjetas->(cmpreturn(moratarj->titular,,1,.f.))
          xvto:= ctod("")
          xfec:= moratarj->fecha
          xsaldoven:= 0
          xctavenc:= 0
          ultimavenc:= .f.
          rtaMorato:= enMoratoria(,,moratarj->titular)
          if rtaMorato[2]
             t_mora:= "S"
             For i:= 1 to len(rtaMorato[14])
                if rtaMorato[14,i,2]<myDate() .and. rtaMorato[14,i,3]>0
                   if empty(xvto)
                      xvto:= rtaMorato[14,i,2]
                   endif
                   xsaldoven+= rtaMorato[14,i,1]
                   xctavenc++
                   if i==len(rtaMorato[14])
                      ultimavenc:= .t.
                   endif
                endif
             EndFor
             if xctavenc>0
                T_MORA:= "M"
             endif
          endif
          if xctavenc==2 .and. !ultimavenc
             if !lconsu
                cm2(tarjetas->titular,"",0,tarjetas->titular,xsaldoven,xvto,xfec)
             endif
          endif
      endif
      moratarj->(dbSkip())
   enddo

restore Screen From Scr
Return

Procedure cm2(xdni,cod,cre,xtitu,xsaldoven,xvto,xfec)
param->(nrlock())
ncar:= param->numcarta+1
param->numcarta:= ncar
param->(dbunlock())
param->(dbcommit())
startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Prestamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)+nNegrita("  Nø"+Str(nCar,10))
?
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
mae_cli->(cmpreturn(xdni,,1,.f.))
? "     SE¥Or/a:",mae_cli->nombre
? "             ",mae_cli->domicilio
? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
? "             ",mae_cli->localidad
? "             ",mae_cli->codpost
AddCarta(ncar,mae_cli->codigo,"DECAMORA",cod,cre,xtitu,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"EXTRAJUDICIAL","DECAIMIENTO DE MORATORIA")
?
?
?
? '                                     Decaimiento de moratoria por'
if !empty(cod)
   ? '                                     Cr‚dito Nø'+alltrim(cod)+"/"+alltrim(str(cre))
else
   ? '                                     Tarjeta Nø'+tarjetas->ntarj
endif
?
?
? '   Emplazamosle t‚rmino de 48 hs, abone la suma de $'+str(xsaldoven,7,2)+' correspon'
?
? '   diente a las cuotas vencidas de fecha '+dtoc(xvto)+' mas intereses puni-'
?
? '   torios, correspondientes a plan de refinanciaci¢n con quita de in-'
?
? '   tereses de fecha '+dtoc(xfec)
?
? '   Caso contrario procederemos a decaer la moratoria suscripta, y vol'
?
? '   ver a la deuda original m s punitorios y gastos, tomando sus pagos'
?
? '   como "Pagos a Cuenta", e iniciando sin m s tr mites la acci¢n judi'
?
? '   cial con embargo de bienes y haberes.'
?
? '   Queda notificado.'
?
?
?
?
?
?
? '                                    FACIL S.A.'
eject
endprint()
return

/*
Procedure nprocCarDola2()
cardolar->(dbSetorder(1))
cardolar->(dbGotop())
while cardolar->(!eof())
   if cardolar->deuda==0
      mae_cred->(cmpReturn(cardolar->(codop+str(nrocred)),,3,.f.))
      carta2dolar(mae_cred->codsolic)
   endif
   cardolar->(dbSkip())
enddo

return
*/

Procedure nprocCarDola3()
cardolar->(dbSetorder(1))
cardolar->(dbGotop())
while cardolar->(!eof())
   if cardolar->deuda<>0
      xdeuda := cardolar->deuda
      xcuotas:= cardolar->cuotas
      xvto   := cardolar->vto
      xsaldo := cardolar->deuda
      xtotpago:= 0
      cobdolar->(dbSeek(cardolar->(codop+str(nrocred)),.f.))
      while cobdolar->(!eof() .and. codop+str(nrocred)==cardolar->(codop+str(nrocred)))
         xtotpago+= cobdolar->total
         cobdolar->(dbSkip())
      enddo
      auxpago:= xtotpago
      xpvto:= ctod('')
      xsaldovenc:= 0
      xultimavenc:= .f.
      For i:= 1 to xcuotas
         xsalcta:= round(xdeuda/xcuotas,2)
         if auxpago>xsalcta
            auxpago-=xsalcta
            xsalcta:= 0
         else
            xsalcta-= auxpago
            auxpago:= 0
         endif
         xsalcta:= round(xsalcta,2)
         if xsalcta>0 .and. xvto<myDate()
            if xvto<=myDate()-30
               if empty(xpvto)
                  xpvto:= xvto
               endif
            endif
            xsaldovenc+= xsalcta
            if i==xcuotas
               xultimavenc:= .t.
            endif
         endif
         xvto:= incmonth(xvto,1)
      EndFor
      rta:= .f.
      if !empty(xpvto)
         if xsaldovenc>5
            //acta vencida
            rta:= .t.
         else
            ? "ver"
            rta:= .f.
         endif
      else
         rta:= .f.
      endif
      if rta
         mae_cred->(cmpReturn(cardolar->(codop+str(nrocred)),,3,.f.))
         carta3dolar(mae_cred->codsolic,xsaldovenc,cardolar->fecacta)
      endif
   endif
   cardolar->(dbSkip())
enddo

return


Procedure carta2dolar(xdni)
param->(nrlock())
ncar:= param->numcarta+1
param->numcarta:= ncar
param->(dbunlock())
param->(dbcommit())
startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)+nNegrita("  Nø"+Str(nCar,10))
?
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
mae_cli->(cmpreturn(xdni,,1,.f.))
? "     SE¥Or/a:",mae_cli->nombre
? "             ",mae_cli->domicilio
? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
? "             ",mae_cli->localidad
? "             ",mae_cli->codpost
AddCarta(ncar,mae_cli->codigo,"U$SII",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION CLIENTES","CREDITOS EN DOLARES")
?
?
? '                       Ref. Cr‚dito en DOLARES Nø',alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
?
?
?
?
?
?
? 'De nuestra consideraci¢n :'
?
? '                          Le informamos que a raiz de no llegar a'
?
? 'un acuerdo por su cr‚dito obtenido en moneda de origen Dolares bi'
?
? 'lletes estadounidense, comunicado en carta de invitaci¢n de fecha'
?
? 'Agosto/02; es que nos vemos en la obligaci¢n de informar ante  el'
?
? 'SEVEN y VERAZ su situaci¢n de mora.  No obstante estamos  dispues'
?
? 'tos a llegar a un entendimiento y es por ello que reiteramos nues'
?
? 'tro pedido de acercarse por la firma.'
?
? '                         Sin otro particular saludamosle muy atte.'
?
?
?
? '                                    FACIL S.A.'
eject
endprint()
return

Procedure carta3dolar(xdni,xsaldovenc,xfec)
param->(nrlock())
ncar:= param->numcarta+1
param->numcarta:= ncar
param->(dbunlock())
param->(dbcommit())
startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)+nNegrita("  Nø"+Str(nCar,10))
?
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
mae_cli->(cmpreturn(xdni,,1,.f.))
? "     SE¥Or/a:",mae_cli->nombre
? "             ",mae_cli->domicilio
? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
? "             ",mae_cli->localidad
? "             ",mae_cli->codpost
AddCarta(ncar,mae_cli->codigo,"U$SVENC",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION CLIENTES","CREDITOS EN DOLARES")
?
?
? '                       Ref. Cr‚dito en DOLARES Nø',alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
?
?
?
?
?
?
? '   De nuestra consideraci¢n :'
?
? '                             Le informamos que se encuentra  vencida'
?
? '   la suma de $ '+str(xsaldovenc,10,2)+' por compromiso firmado en Acta de  Recom-'
?
? '   posicion de Deuda en Moneda Extranjera de fecha '+dtoc(xfec)+'.'
?
? '                             Por ello, solicitamos que dentro de las'
?
? '   48 hs de recibida la presente abone la suma indicada;  caso  con-'
?
? '   trario procederemos a la ejecucion de su deuda; con la  inclusi¢n'
?
? '   en el Sistema de Informaci¢n a Morosos Seven y Veraz.'
?
?
?
? '                            Sin otro particular saludamosle muy atte.'
?
?
?
? '                                    FACIL S.A.'
eject
endprint()
return


Procedure proccardolar()
startprn(,1)
mae_cred->(dbsetorder(3))
mae_oper->(dbGotop())
while mae_oper->(!eof())
   if mae_oper->moneda==2
      mae_cred->(dbSeek(mae_oper->codop,.f.))
      while mae_cred->(!eof() .and. codop==mae_oper->codop)
         if !mae_cred->propio$NOPROPIO
            if !cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                  cod:= mae_cred->codop
                  cre:= mae_cred->nrocred
                  xok:= .f.
                  xvto:= fstday(vencimcuot(mae_cred->cuotas))
                  //if xvto<ctod("01/04/2003")
                     For i:= 1 to mae_cred->cuotas
                        xvto:= fstday(vencimcuot(I))
                        if xvto>=ctod("01/02/2002")
                           xok:= .t.
                           exit
                        endif
                     endfor
                  //endif
                  if xok
                     //controlar el saldo 0
                     xfup:= ctod("")
                     xsaldo:= 0
                     cta_cte->(dbSetOrder(1))
                     if cta_cte->(dbSeek(cod+str(cre,10),.f.))
                        while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
                           xsaldo+= cta_cte->(debe-haber)
                           if xfup < cta_cte->fecalt
                              xfup:= cta_cte->fecalt
                           endif
                           cta_cte->(dbSkip())
                        enddo
                     endif
                     xsaldo:= round(xsaldo,2)
                     if xsaldo<=0
                        if xfup < ctod("04/06/2002")
                           xok:= .f.
                        endif
                     endif
                  endif
                  if xok
                     mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                     ? "ACT",mae_cred->codsolic,mae_cli->nombre,mae_cred->codop,mae_cred->nrocred
                  endif
               else
                  if str(caj_cred->abogado,1)$"045" .and. empty(caj_cred->fec3) .and. empty(caj_cred->cancela)
                     cod:= mae_cred->codop
                     cre:= mae_cred->nrocred
                     xok:= .f.
                     xvto:= fstday(vencimcuot(mae_cred->cuotas))
                     //if xvto<ctod("01/04/2003")
                        For i:= 1 to mae_cred->cuotas
                           xvto:= fstday(vencimcuot(I))
                           if xvto>=ctod("01/02/2002")
                              xok:= .t.
                              exit
                           endif
                        endfor
                     //endif
                     if xok
                        mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                        ? "LEG",mae_cred->codsolic,mae_cli->nombre,mae_cred->codop,mae_cred->nrocred
                     endif
                  endif
               endif
            endif
         endif
         mae_cred->(dbskip())
      enddo
   endif
   mae_oper->(dbSkip())
enddo
eject
endprn()
return

/*
Procedure ProcCarta1()
//carta de agradecimiento a empresa
xfec1:= myDate()-30
xfec2:= myDate()
ctrlcart->(dbSetOrder(1))
ctrlcart->(dbSeek(dtos(xfec1),.f.))
while ctrlcart->(!eof() .and. fecha<=xfec2)
   if left(ctrlcart->tipocart,6)=="EMPREJ" .and. ctrlcart->entregada=="S"
      //ver si regularizo
      nmora:= 0
      xref:= ""
      if !empty(ctrlcart->codop)
         xref:= ctrlcart->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
         //ver si el credito regularizo
         mae_cred->(cmpReturn(ctrlcart->(codop+Str(nroCred)),,3,.f.))
         nmora:= getmora()
      endif
      if !empty(ctrlcart->titular)
         xref+= "Tarj: "+tarjetas->(cmpreturn(ctrlcart->titular,{|| ntarj},1,.f.))
         nmora:= max(GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30),nmora)
      endif

      ctrlcart->fecha
      @ 9,6 Say "Dni: "+str(ctrlcart->dni)+" Nombre: "+mae_cli->(cmpreturn(ctrlcart->dni,{|| nombre},1,.f.))
      xref:= ""
      if !empty(ctrlcart->codop)
         xref:= ctrlcart->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
      endif
      if !empty(ctrlcart->titular)
         xref+= "Tarj: "+tarjetas->(cmpreturn(ctrlcart->titular,{|| ntarj},1,.f.))
      endif
      //ver
      @10,6 Say "Ref.: "+xref
      @11,6 Say "Domicilio: "+ctrlcart->domicilio
      @12,6 Say "Barrio: "+barrios->(cmpReturn(ctrlcart->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      @13,6 Say "Localidad: "+ctrlcart->localidad
      @14,6 Say "Codigo Postal: "+str(ctrlcart->codpost)
      @15,6 Say "Empresa: "+ctrlcart->empresa
      xobs:= ctrlcart->obs
      xent:= ctrlcart->entregada
      if !empty(ctrlcart->fecrecep)
         @ 17,50 Say "Fecha de Carga: "+dtoc(ctrlcart->fecrecep)
      endif
      @17,6 Say "Entregada:" Get xent Picture "!" valid xent$"SN"
      @18,6 Say "Obs:" Get xobs Picture "@!" valid !empty(xobs)
      read

   endif
   ctrlcart->(dbSkip())
enddo
Return
*/

Procedure ProcCartaTrab()
local xok
local aCarta:= {}
if !n_Login()
   Return
endif
if !Autorizado("CARTAS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma Emision de Cartas a Empresas",{"Si","No"})<>1
   return
endif
caj_cred->(dbGoTop())
while caj_cred->(!Eof())
   if !caj_cred->propio$NOPROPIO .and. empty(caj_cred->cancela) .and. (str(caj_cred->abogado,1)$"0456" .or. caj_Cred->abogado==30)
      if !empty(caj_cred->fec3)
         /*
         //ver si es por saldo minimo
         sm:= .f.
         xbuscar:= space(19)+caj_cred->codop+str(caj_cred->nrocred)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  sm:= .t.
                  exit
               endif
               infabog->(dbSkip())
            enddo
         endif
         xok:= sm
         */
         xok:= .f.
      else
         xok:= .t.
	 //ver si pago en los ultimos noventa dias
	 //ver si estan en preparacion para juicio
	 //ver si no tienen moratoria cargada
	 pj:= .f.
         mae_cred->(cmpReturn(caj_cred->(codop+Str(nroCred)),,3,.f.))
         prepjud->(dbsetorder(1))
	 prepjud->(dbseek(str(mae_cred->codsolic),.f.))
	 while prepjud->(!eof() .and. dni==mae_cred->codsolic)
	    if prepjud->codint==2 .or. prepjud->codint==5
	       ///preparar juicio
	       pj:= .t.
	    else
               if prepjud->codint==4 .or. prepjud->codint==8
	          //esperar juicio
	          pj:= .f.
	       endif	
	    endif
	    prepjud->(dbskip())
	 enddo
	 if pj
	    xok:= .f.
	 endif
	 if xok
	    //ver si pago en los ultimos 90 dias
            cta_cte->(dbSeek(Caj_cred->(codop+str(nrocred)),.t.))
            ultpag:= ctod('')
            while cta_cte->(!eof()) .and. cta_cte->codop==caj_cred->codop .and. cta_cte->nrocred==caj_cred->nrocred
               if cta_cte->codint==2
                  if ultpag<cta_cte->fecalt
                     ultpag:= cta_cte->fecalt
                  endif
               endif
               cta_cte->(dbSkip())
            EndDo
            if ultpag>=mydate()-90
               xok:= .f.
            endif
         endif
	 if xok
            //ver si no tienen moratoria cargada
            moracred->(cmpreturn(Caj_cred->(codop+Str(nroCred))+DTOS(myDate()),,1,.t.))
            if moracred->(codop+Str(nroCred))==Caj_cred->(codop+Str(nroCred))
               xok:= .f.
	    endif
         endif
      endif
      if xok
         if mae_cred->(cmpReturn(caj_cred->(codop+Str(nroCred)),,3,.f.))
	    mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
            if empty(mae_cli->fecdef)
               aAdd(aCarta,{mae_cred->codsolic,"S",caj_cred->codop,caj_cred->nrocred,0,.t.,""})
            endif	       
            if mae_cred->codgara<>0
	       mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
               if empty(mae_cli->fecdef)
                  aAdd(aCarta,{mae_cred->codgara,"G",caj_cred->codop,caj_cred->nrocred,0,.t.,""})
	       endif	  
            endif
         endif
      endif
   endif
   work()
   caj_cred->(dbSkip())
enddo
caj_tarj->(dbGoTop())
while caj_tarj->(!Eof())
   if !caj_tarj->propio$NOPROPIO .and. empty(caj_tarj->cancela) .and. (str(caj_tarj->abogado,1)$"0456" .or. caj_tarj->abogado==30)
      if !empty(caj_tarj->fec3)
         //ver si es por saldo minimo
         /*
         sm:= .f.
         tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
         xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  sm:= .t.
                  exit
               endif
               infabog->(dbSkip())
            enddo
         endif
         xok:= sm
         */
         xok:= .f.
      else
         xok:= .t.
	 //ver si pago en los ultimos noventa dias
	 //ver si estan en preparacion para juicio
	 //ver si no tienen moratoria cargada
	 pj:= .f.
         prepjud->(dbsetorder(1))
	 prepjud->(dbseek(str(caj_tarj->titular),.f.))
	 while prepjud->(!eof() .and. dni==caj_tarj->titular)
	    if prepjud->codint==3 .or. prepjud->codint==5
	       ///preparar juicio
	       pj:= .t.
	    else
               if prepjud->codint==4 .or. prepjud->codint==9
	          //esperar juicio
	          pj:= .f.
	       endif	
	    endif
	    prepjud->(dbskip())
	 enddo
	 if pj
	    xok:= .f.
	 endif
	 if xok
            cta_tarj->(dbSeek(str(caj_tarj->titular,8)+dtos(myDate()-90),.t.))
            While cta_tarj->(!Eof() .and. titular==caj_tarj->titular)
               if cta_Tarj->codint==2 .or. cta_Tarj->codint==10 .or. cta_tarj->codint==13
                  xok:= .f.
                  exit
               endif
               cta_tarj->(dbSkip())
            EndDo
	 endif
	 if xok
            //ver si no tienen moratoria cargada
            moratarj->(cmpreturn(Caj_tarj->(str(titular))+DTOS(myDate()),,1,.t.))
            if moratarj->titular==Caj_tarj->titular
               xok:= .f.
	    endif
         endif
	
      endif
      if xok
         if tarjetas->(cmpReturn(Caj_Tarj->titular,,1,.f.))
	    mae_cli->(cmpreturn(caj_tarj->titular,,1,.f.))
            if empty(mae_cli->fecdef)
               xpos:= aScan(aCarta,{|x| x[1]==Caj_Tarj->titular .and. x[2]=="S"})
               if xpos>0
                  aCarta[xpos,5]:= Caj_Tarj->titular
               else
                  aAdd(aCarta,{caj_tarj->titular,"S","",0,Caj_Tarj->titular,.t.,""})
               endif
	    endif
            if tarjetas->garante<>0
	       mae_cli->(cmpreturn(tarjetas->garante,,1,.f.))
               if empty(mae_cli->fecdef)
                  aAdd(aCarta,{tarjetas->garante,"G","",0,Caj_Tarj->titular,.t.,""})
               endif
	    endif
         endif
      endif
   endif
   work()
   caj_tarj->(dbSkip())
enddo
aEmpre:= {}
cta_cte->(dbsetorder(1))
cta_tarj->(dbSetOrder(1))
aCarta:= asort(aCarta,,,{|x,y| x[1]<y[1]})
for i:= 1 to len(aCarta)
   if aCarta[i,2]=="S"
      tc:= "EMPEJ"
   else
      tc:= "EMPEJG"
   endif
   if buscoCarta(aCarta[i,1],tc,aCarta[i,3],aCarta[i,4],aCarta[i,5],ctod(''))>0
      aCarta[i,6]:= .f.
   else
      Mae_Cli->(cmpreturn(aCarta[i,1],,1,.f.))
      if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
         xnombemp:= str(mae_cli->emprecod)+"-"+empresas->nombre
         if empresas->correo=="N"
            aCarta[i,6]:= .f.
         endif
      else
         xnombemp:= str(mae_cli->emprecod)+"-"+mae_cli->trab
      endif
      if aCarta[i,6]
         if aScan(aEmpre,xnombemp+" ")==0
            aAdd(aEmpre,xnombemp+" ")
         endif
         aCarta[i,7]:= xnombemp
      endif
   endif
endfor
@ 2,30 Say "Tildar las empresas que no se envian"
aEmpre2:= nPickLst(aEmpre,3,30)
for i:= 1 to len(aEmpre2)
   xnombemp:= left(aEmpre[aEmpre2[i]],36)
   if empresas->(cmpReturn(val(left(xnombemp,5)),,1,.f.))
      empresas->(nrlock())
      empresas->correo:= "N"
      empresas->(dbunlock())
      empresas->(dbcommit())
   endif
   for j:= 1 to len(aCarta)
      if aCarta[j,6]
         if aCarta[j,7]==xnombemp
            aCarta[j,6]:= .f.
         endif
      endif
   endfor
endfor
idp:= addproceso("IMPR. CARTA EMPRESAS","IMPRESION DE CARTAS A LAS EMPRESAS")
for i := 1 to len(aCarta)
   if aCarta[i,6]
      //ver si pago tarjeta y/o credito
      if !empty(aCarta[i,3]) .and. aCarta[i,2]=="S"
         if aCarta[i,3]$"^V  ^MTC^J  ^K  ^"
            xok:= .f.
         else
            xok:= .t.
         endif
      else
         xok:= .t.
         mae_cred->(dbSetOrder(1))
         mae_cred->(dbSeek(aCarta[i,1],.f.))
         while mae_cred->(!eof() .and. codsolic==aCarta[i,1])
            if mae_cred->codop$"^V  ^MTC^J  ^K  ^"
               xok:= .f.
            endif
            mae_cred->(dbSkip())
         enddo
      endif
      if xok
         /*
         xpago:= .f.
         if aCarta[i,5]<>0
            aj_tarj->(dbSeek(Str(aCarta[i,5],8)+dtos(myDate()-30),.t.))
            While aj_tarj->(!Eof() .and. titular==aCarta[i,5])
               if aj_tarj->codint==2
                  xpago:= .t.
                  exit
               endif
               aj_tarj->(dbSkip())
            EndDo
            if !xpago
               cta_tarj->(dbSeek(str(aCarta[i,5],8)+dtos(myDate()-30),.t.))
               While cta_tarj->(!Eof() .and. titular==aCarta[i,5])
                  if cta_Tarj->codint==2 .or. cta_Tarj->codint==10 .or. cta_tarj->codint==13
                     xpago:= .t.
                     exit
                  endif
                  cta_tarj->(dbSkip())
               EndDo
            endif
            if !xpago
               if !empty(aCarta[i,3])
                  cta_cte->(dbseek(aCarta[i,3]+STR(aCarta[i,4],10),.f.))
                  while cta_cte->(!Eof() .and. codop==aCarta[i,3] .and. nrocred==aCarta[i,4])
                     if cta_cte->codint==2 .and. cta_cte->fecmov>=myDate()-30
                        xpago:= .t.
                        exit
                     endif
                     cta_cte->(dbSkip())
                  enddo
               endif
            endif
         else
            cta_cte->(dbseek(aCarta[i,3]+STR(aCarta[i,4],10),.f.))
            while cta_cte->(!Eof() .and. codop==aCarta[i,3] .and. nrocred==aCarta[i,4])
               if cta_cte->codint==2 .and. cta_cte->fecmov>=myDate()-30
                  xpago:= .t.
                  exit
               endif
               cta_cte->(dbSkip())
            enddo
         endif
         if !xpago
	 */
            //mando carta
            CartaTrabajo(aCarta[i,1],aCarta[i,2],aCarta[i,3],aCarta[i,4],aCarta[i,5])
         //endif
      endif
   endif
endfor
endproceso()
Return


Procedure CartaTrabajo(xdni,sg,cod,cre,xtarj)
param->(nrlock())
ncar:= param->numcarta+1
param->numcarta:= ncar
param->(dbunlock())
param->(dbcommit())
startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)+nNegrita("  Nø"+Str(nCar,10))
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
setTimes(.t.,24)
? "     DEPARTAMENTO PREJUDICIAL"
setTimes(.f.)
?
?
? "     AT.SR.JEFE DE PERSONAL: "
tarjetas->(cmpReturn(xtarj,,1,.f.))
Mae_Cli->(cmpreturn(xdni,,1,.f.))
if sg=="S"
   if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      ?? empresas->nombre
      ? "     DOMICILIO:",empresas->Domicilio
      ? "     BARRIO...:",barrios->(cmpReturn(empresas->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "     LOCALIDAD:",empresas->localidad
      ? "     COD.POST.:",empresas->codpost
      AddCarta(ncar,mae_cli->codigo,"EMPEJ",cod,cre,xtarj,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
   else
      ?? mae_cli->trab
      ? "     DOMICILIO:",mae_cli->dirt
      ? "     COD.POST.:",mae_cli->codt
      AddCarta(ncar,mae_cli->codigo,"EMPEJ",cod,cre,xtarj,mae_cli->dirt,0,mae_cli->codt,"",mae_cli->trab,0,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
   endif
   if !empty(cod)
      ? "                       REF.CREDITO Nø",alltrim(cod)+"-"+alltrim(str(cre))
   endif
   if !empty(xtarj)
      ? "                       REF.TARJ.FACIL CARD:",tarjetas->ntarj
   endif
else
   if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      ?? empresas->nombre
      ? "     DOMICILIO:",empresas->Domicilio
      ? "     BARRIO...:",barrios->(cmpReturn(empresas->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "     LOCALIDAD:",empresas->localidad
      ? "     COD.POST.:",empresas->codpost
      AddCarta(ncar,mae_cli->codigo,"EMPEJG",cod,cre,xtarj,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
   else
      ?? mae_cli->trab
      ? "     DOMICILIO:",mae_cli->dirt
      ? "     COD.POST.:",mae_cli->codt
      AddCarta(ncar,mae_cli->codigo,"EMPEJG",cod,cre,xtarj,mae_cli->dirt,0,mae_cli->codt,"",mae_cli->trab,0,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
   endif
   if !empty(cod)
      ? "                       REF.GARANTE CREDITO Nø",alltrim(cod)+"-"+alltrim(str(cre))
   endif
   if !empty(xtarj)
      ? "                       REF.GARANTE TARJ.FACIL CARD:",tarjetas->ntarj
   endif
endif
?
?
?
? 'De nuestra mayor consideracion:'
?
? '                               Por intermedio de la presente nos  dirigimos'
?
? 'a Ud. a fin de hacerle saber que el Sr',mae_cli->nombre
?
? 'dependiente de esa firma, se encuentra en mora en el pago del  cr‚dito  y/o'
?
if sg=="S"
   ? 'tarjeta de Referencia obtenida en Facil S.A.'
else
   ? 'tarjeta de Referencia obtenida en Facil S.A.,  como  garante  del  Se¤or/a:'
   if xtarj<>0
      Mae_Cli->(cmpreturn(xtarj,,1,.f.))
   else
      mae_cred->(cmpReturn(cod+Str(Cre,10),,3,.f.))
      Mae_Cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
   endif
   ?
   ? mae_cli->nombre
endif
?
? '                               Teniendo en cuenta el atraso operado  en  el'
?
? 'cumplimiento de la obligacion descripta, solicitamosle  su  intervencion  a'
?
? 'fin que el mismo se presente a regularizar su deuda ya que, en caso contra-'
?
? 'rio nos veremos en la obligacion de derivar su legajo al Departamento Juri-'
?
? 'dico, a fin de iniciar las acciones  legales  correspondientes, requiriendo'
?
? 'el embargo de sus haberes.'
?
? '                               Agradeciendo la atencion dispensada, saluda-'
?
? 'mosle muy atte.'
?
?
?
?
? '                                             Dto.Cobranzas'
eject
endprint()
Return

Function buscoCarta(xdni,tc,cod,cre,titu,ft,sse)
local rta:= 0
local xok
local or:= ctrlcart->(indexord())
local rn:= ctrlcart->(recno())
ifnil(@ft,ctod(''))
ifnil(@sse,.f.)  // solo sin entregar
ctrlcart->(dbSetOrder(3))
tc:= left(padr(tc,8),8)
if ctrlcart->(dbSeek(str(xdni,8)+tc+cod+str(cre,10)+str(titu,8),.f.))
   while ctrlcart->(!eof() .and. dni==xdni .and. tipocart==tc ;
         .and. codop==cod .and. nrocred==cre .and. titular==titu)
      if ctrlcart->fecha>=ft
         if sse
            xok:= empty(ctrlcart->fecrecep)
         else
            xok:= .t.
         endif
         if xok
            rta:= ctrlcart->cartanum
            exit
         endif
      endif
      ctrlcart->(dbSkip())
   enddo
endif
ctrlcart->(dbSetOrder(or))
ctrlcart->(dbgoto(rn))
Return rta

Procedure AddCarta(nro,xdni,tc,cod,cre,titu,domi,xbarrio,cp,loc,emp,codemp,xdepto,xmotivo,xtexto1,xtexto2,xtexto3,xtexto4,xtexto5,xtexto6,xxfec)
ifnil(@nro,0)
ifnil(@emp,"")
ifnil(@codemp,0)
ifnil(@xdepto,"")
ifnil(@xmotivo,"")
ifnil(@xtexto1,"")
ifnil(@xtexto2,"")
ifnil(@xtexto3,"")
ifnil(@xtexto4,"")
ifnil(@xtexto5,"")
ifnil(@xtexto6,"")
ifnil(@xxfec,mydate())
ctrlcart->(ndbappend())
ctrlcart->cartanum:= nro
ctrlcart->fecha:= xxfec
ctrlcart->hora:= time()
ctrlcart->dni:= xdni
ctrlcart->tipocart:= tc
if !empty(cod) .and. cre==nil
	ctrlcart->codop:= "VAR"
	ctrlcart->ref:= cod
else
	ctrlcart->codop:= cod
	ctrlcart->nrocred:= cre
endif
ctrlcart->titular:= titu
ctrlcart->domicilio:= domi
ctrlcart->barrio:= xbarrio
ctrlcart->codpost:= cp
ctrlcart->localidad:= loc
ctrlcart->empresa:= emp
ctrlcart->empcod:= codemp
ctrlcart->(dbunlock())
ctrlcart->(dbcommit())
clientes->(ndbAppend())
clientes->fecha     := xxfec
clientes->numcarta  := nro
if !empty(cod) .and. cre==nil
	clientes->codop     := "VAR"
else
	clientes->codop     := cod
	clientes->nrocred   := cre
endif
clientes->tarjeta   := tarjetas->(cmpReturn(titu,{|| ntarj},1,.f.,.t.))
xref:= ""
if !empty(cod)
	if cre==nil
		xref:= "CREDITOS: "+cod
	else
		xref+= "CREDITO: "+alltrim(cod)+"/"+alltrim(str(cre,10,0))+" "
	endif
endif
if !empty(titu)
   xref+= "TARJETA Nø: "+alltrim(clientes->tarjeta)
endif
clientes->referencia:= xref
clientes->dpto      := xdepto
clientes->motivo    := xmotivo
clientes->emprecod  := ctrlcart->empcod
clientes->nombemp   := emp
clientes->nombre    := mae_cli->nombre
clientes->codigo    := mae_cli->codigo
clientes->apecas    := mae_cli->apecas
clientes->estciv    := mae_cli->estciv
clientes->sexo      := mae_cli->sexo
clientes->fecnac    := mae_cli->fecnac
clientes->tipodoc   := mae_cli->tipodoc
clientes->domicilio := domi
clientes->barrio    := xbarrio
barrios->(cmpreturn(xbarrio,,1,.f.))
clientes->nombarrio := barrios->descrip
clientes->codpost   := alltrim(str(cp))
clientes->telefono  := mae_cli->telefono
clientes->localidad := loc
clientes->email     := mae_cli->email
clientes->texto1:= xtexto1
clientes->texto2:= xtexto2
clientes->texto3:= xtexto3
clientes->texto4:= xtexto4
clientes->texto5:= xtexto5
clientes->texto6:= xtexto6
clientes->(dbunlock())
clientes->(dbcommit())
Return

Procedure AddMail(xdni,tc,cod,cre,titu,xmail,xfile,escobranza,xabog)
local datos
local lf
local respuesta
local buff
local _mailok

   ifnil(@escobranza,.f.)
   //si es cobranza... ya viene le rec_Fac posicionado

	if xabog==nil
      ctrlcart->(ndbappend())
      ctrlcart->fecha:= mydate()
      ctrlcart->hora:= time()
      ctrlcart->dni:= xdni
      ctrlcart->email:= xmail
      ctrlcart->tipocart:= tc
      ctrlcart->respuesta:= "sin respuesta"
      ctrlcart->(dbcommit())
      if escobranza
         ctrlcart->obs:= rec_fac->fiscal
      endif
      ctrlcart->adj:= strtran(xfile,"/var/www/phpmailer/","")
   endif

   //envio mail
   lf:= chr(10)
   datos:= "<?php"+lf
	if xabog==nil
      datos+= "$recno = "+str(ctrlcart->(recno()))+";"+lf
      respuesta := '/srv/sistema/mails/'+dtos(date())+strtran(time(),':','')+strzero(mae_cli->codigo,8)+'.rta'
      datos+= "$respuesta = '"+respuesta+"';"+lf
		datos+= "$nombre = '"+sacarcomillas(alltrim(mae_cli->nombre))+"';"+lf
		datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
		datos+= "$email = '"+email(mae_cli->email)+"';"+lf
		//datos+= "$email  = '"+"rodrigomaggi@gmail.com"+"';"+lf
	else
      respuesta := '/srv/sistema/mails/'+dtos(date())+strtran(time(),':','')+strzero(abogado->codigo,4)+'.rta'
      datos+= "$respuesta = '"+respuesta+"';"+lf
		datos+= "$nombre = '"+alltrim(abogado->nombre)+"';"+lf
		datos+= "$htmlnombre = '"+alltrim(str2html(abogado->nombre))+"';"+lf
		datos+= "$email  = '"+email(abogado->mail)+"';"+lf
      if !empty(abogado->ccmail)
         datos+= "$ccemail  = '"+email(abogado->ccmail)+"';"+lf
      endif
	endif
	if escobranza 
      if xabog==nil
         datos+= "$tema   = 'Comprobante de Pago "+rec_fac->fiscal+" - Facil Prestamos Personales';"+lf
      else
         datos+= "$tema   = 'Comprobante de Pago "+alltrim(rec_fac->recibo)+" - Facil Prestamos Personales';"+lf
      endif
	else
		datos+= "$tema   = 'Facil Prestamos Personales';"+lf
	endif

	datos+= "$body = file_get_contents('"+xfile+"', dirname(__FILE__));"+lf

	datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
	datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
	datos+= "$body = str_replace('%email%',$email,$body);"+lf

	if escobranza

      if xabog==nil
         datos+= "$recibo  = '"+alltrim(rec_fac->fiscal)+"';"+lf
      else
         datos+= "$recibo  = '"+alltrim(rec_fac->recibo)+"';"+lf
      endif
		datos+= "$body = str_replace('%recibo%',$recibo,$body);"+lf

		datos+= "$fecha  = '"+dtoc(rec_fac->fecha)+"';"+lf
		datos+= "$body = str_replace('%fecha%',$fecha,$body);"+lf

      if xabog==nil
         datos+= "$pdf = '/srv/sistema/fe/"+rec_fac->fiscal+".pdf';"+lf
      else
         datos+= "$pdf = '/srv/sistema/fe/"+alltrim(rec_fac->recibo)+".pdf';"+lf
      endif

	endif


	datos+= "?>"
	memowrit('/datos/sistema/datos.php',datos)

	__run('php -f /var/www/phpmailer/enviar.php')

	if xabog==nil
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
Return

Procedure LSTCartasCCD2()
local scr:= saveScreen()
local nzona1:= nzona2:= 0
xFec1:= xFec2:= myDate()
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Zona Desde" get nzona1 Picture "999"
   @ 7,6 Say "     Hasta" get nzona2 Picture "999"
   @ 8,6 Say "Fecha Desde:" get xFec1
   @ 9,6 Say "      Hasta:" get xFec2
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   ? "Cartas Zona Nø",nzona1,nzona2,"Periodo:",xFec1,xFec2
   ?
   clubcd2->(dbSetOrder(1))
   clubcd2->(dbSeek(str(nzona1,3),.t.))
   while clubcd2->(!eof() .and. zona<=nzona2)
      if !empty(clubcd2->nrocarta) .and. clubcd2->fecha>=xFec1 .and. clubcd2->fecha<=xFec2
         mae_cli->(cmpreturn(clubcd2->dni,,1,.f.))
         ? clubcd2->zona,clubcd2->dni,mae_cli->nombre,clubcd2->nrocarta
      endif
      clubcd2->(dbSkip())
   enddo
   eject
   endprn()
enddo
restore screen from scr
return

Procedure CartasCCD2()
local scr:= saveScreen()
local nzona:= 0
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Zona Nø" get nzona Picture "999"
   read
   if lastkey()==27
      exit
   endif
   clubcd2->(dbSetOrder(1))
   clubcd2->(dbSeek(str(nzona,3),.f.))
   while clubcd2->(!eof() .and. zona==nzona)
      if empty(clubcd2->nrocarta)
         xsexo:= ""
         sevdni:= val(rdni(clubcd2->dni,@xsexo))
         cantseven:= iSeven(sevdni,xsexo,,.t.)
         if !(cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0)
            mae_cli->(cmpreturn(clubcd2->dni,,1,.f.))
            param->(nrlock())
            ncarta:= param->numcarta+1
            param->numcarta:= ncarta
            param->(dbunlock())
            param->(dbcommit())
            clubcd2->(nrlock())
            clubcd2->nrocarta:= ncarta
            AddCarta(ncarta,mae_cli->codigo,"CD2","",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","OFRECIMIENTO DE TARJETA")
            startprint(,1)
            ?
            ?
            ? nExpande(empresa)
            ? nNegrita("Pr‚stamos personales")
            ? "---------------------------------------------------------------------------"
            ? nExpande(direcc+" - "+telef+"    Carta Nø "+alltrim(str(ncarta)))
            ?
            ?
            setCourier(.t.,8)
            setnegrita(.t.)
            ? "     SE¥OR/A:",mae_cli->nombre
            ? "             ",mae_cli->domicilio
            ? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
            ? "             ",mae_cli->localidad
            ? "             ",mae_cli->codpost
            ?
            ?
            ?
            ? PADL("CORDOBA, OCTUBRE DE 2002",60)
            ?
            ?
            ?
            ? "     ESTIMADO CLIENTE:"
            ?
            ?
            ? "                       NOS DIRIJIMOS A USTED, A FIN DE  OFRE-"
            ? "     CERLE UNA NUEVA LINEA DE CREDITOS O ADELANTOS  EN  EFEC-"
            ? "     TIVO MEDIANTE NUESTRA TARJETA FACIL CARD, EL MISMO PUEDE"
            ? "     SER OBTENIDO EN BONOS LECOP CORDOBA O EN PESOS, HASTA EL"
            ? "     MONTO DE SU SUELDO Y EN 12 CUOTAS FIJAS. PARA ELLO  TEN-"
            ? "     DRA QUE PRESENTAR:"
            ?
            ? "                        1) ULTIMO RECIBO DE SUELDO."
            ? "                        2) DNI."
            ? "                        3) APORTES AL ANSES MEDIANTE LA AFJP,"
            ? "                           O CARNET DE IPAM."
            ? "                        4) NO ESTAR INCLUIDO EN  EL  SEVEN  O"
            ? "                           VERAZ."
            ?
            ? "                       DEBERA PRESENTARSE CON ESTA  CARTA  EN"
            ? "     NUESTRAS  OFICINAS, O BIEN SOLICITAR SU CREDITO  VIA TE-"
            ? "     LEFONICA AL 351-5551330."
            ?
            ?
            ?
            ?
            ? "                                  SALUDAMOSLE MUY ATTE. "
            ?
            ?
            ?
            ? "                                      MATILDE BEJAR"
            ? "                                         DIRECTORA"
            setnegrita(.f.)
            setCourier(.f.)
            eject
            endprint()
         endif
      endif
      clubcd2->(dbSkip())
   enddo
enddo
restore screen from scr
return


Procedure Acuerdo120()
local scr:= saveScreen()
local cod:= space(3)
local cre:= 0
local xsaldo:= 0
local xcuotas:= 0
local xdeuda:= 0
local i
local xvto
local auxvto
local xtope
local auxpuni:= 0
local copia
local xctaaven:= 0
local xcotcambio:= .f.
if !n_Login()
   Return
endif
while .t.
   nRecu(5,5,20,70)
   @ 07,06 Say "Codigo:      Cr‚dito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   if !cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      Error("Carta no enviada")
      Loop
   endif
   if cardolar->deuda <> 0
      error("Acta ya firmada")
      if !Autorizado("EXTRASUP")
         Loop
      endif
   endif
   enabo:= .f.
   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      if aScan({0,4,5,6,30},caj_cred->abogado)==0
         Error("Error credito en abogado")
         enabo:= .t.
         xcarga:= .f.
         gastoscr->(dbsetOrder(2))
         if gastoscr->(dbSeek(cod+str(cre,10),.f.))
            while gastoscr->(!eof() .and. codop==cod .and. nrocred==cre)
               if gastoscr->codigo==20
                  Error("Gastos por acta ya cargados")
                  xcarga:= .t.
                  exit
               endif
               gastoscr->(dbskip())
            enddo
         endif
         gastoscr->(dbsetOrder(1))
         if xcarga
            if !Autorizado("EXTRASUP")
               Loop
            endif
         endif
      endif
   endif
   if mae_cred->gastos>0
      Error("Credito con gastos")
      if !Autorizado("EXTRASUP")
         Loop
      endif
   endif
   thono:= 0
   saldoh:= getHono(cod,cre) //caj_cred->hono
   for ha:= 1 to len(saldoh)
       thono+= saldoh[ha,5]
   endfor
   if thono>0
      Error("Credito con Honorarios de Abogado","Total de Honorarios $"+str(thono,10,2))
      if !Autorizado("EXTRASUP")
         Loop
      endif
   endif
   //controlar el saldo 0
   xsaldo:= 0
   cta_cte->(dbSetOrder(1))
   if cta_cte->(dbSeek(cod+str(cre,10),.f.))
      while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
         xsaldo+= cta_cte->(debe-haber)
         cta_cte->(dbSkip())
      enddo
   endif
   xsaldo:= round(xsaldo,2)
   if round(xsaldo,2)>0
      xcot:= 1.4 //1.3 10/03/2003
   else
      xcot:= 1.4 //1.2 10/03/2003
   endif
   if Autorizado("EXTRASUP")
      auxcot:= xcot
      @ 12,06 Say "COTIZACION:" Get xcot Picture "99.9999" valid xcot > 0
      read
      if lastkey()==27
         loop
      endif
      xcotcambio:= !(abs(xcot-auxcot)<=0.001)
   endif
   auxpv:= ctod('')
   xdeuda:= 0
   xcuotas:= 1
   xctaaven:= 0
   For i:= 1 to mae_cred->cuotas
      xvto:= fstday(vencimcuot(I))
      if vencimcuot(I)>=lstday(myDate())
         if empty(auxpv)
            auxpv:= vencimcuot(I)
         endif
         xctaaven++
      endif
      if xvto>=ctod("01/02/2002")
         xdeuda+= mae_cred->impcuota*(xcot-1)
         //auxpuni:= Round(SaldoCuota(I)*(Punitorios(I,mae_oper->TasaInt/30))*(xcot-1),2)
         //if auxpuni>0
         //   xdeuda+= auxpuni
         //endif
      endif
   endfor
   xdeuda:= round(xdeuda,2)
   if xdeuda==0
      Error("Credito sin deuda")
      Loop
   endif
   /*
   xtope:= 2
   do case
   case xdeuda<=100
      xtope:= 2
   case xdeuda>100 .and. xdeuda<=300
      xtope:= 3
   case xdeuda>300
      xtope:= 5
   endcase
   */
   if !empty(auxpv)
      xvto:= auxpv
   else                    //para que cuando falten menos de 10 dias se pase al otro mes
      xvto:= lstday(myDate()+10)+10
   endif
   auxcot:= xdeuda
   if !enabo
      @ 9,6 Say " Deuda:" Get xdeuda Picture "9999999.99" when Autorizado("EXTRASUP")
      @10,6 Say "Cuotas:" Get xcuotas Picture "99" valid vc(xcuotas,xdeuda)
      @11,6 Say "1ø Vto:" Get xvto when Autorizado("EXTRASUP")
      Read
      if lastkey()==27
         loop
      endif
      if Autorizado("EXTRASUP")
         if !xcotcambio
            xcotcambio:= !(abs(xdeuda-auxcot)<=0.001)
         endif
      endif
      if xCuotas>3
         //recargo del 4% mensual sobre el excedente de 3 cuotas
         xDeuda:= xDeuda*(1+((4*(xCuotas-3))/100))
      else
         /*
         if xCuotas==1
            xDeuda:= xdeuda-(xDeuda*0.20)
         else
            if xCuotas==2
               xDeuda:= xdeuda-(xDeuda*0.10)
            endif
         endif
         */
      endif
      xdeuda:= round(round(xdeuda/xcuotas,2)*xcuotas,2)
      @ 9,6 Say " Deuda: "+Str(xdeuda,10,2)
      @ 12,06 Say "COTIZACION: "+str(xcot,7,4)
      xok:= Confirm("Confirma Acta de Cancelaci¢n",{"Si","No"})==1
      if !xok
         loop
      endif
      cardolar->(nrlock())
      cardolar->fecacta := myDate()
      cardolar->deuda   := xdeuda
      cardolar->cuotas  := xcuotas
      cardolar->vto     := xvto
      cardolar->cotiza  := xcot
      cardolar->saldo   := xsaldo
      if xsaldo<=0.001
         startprint(,1)
         for copia:= 1 to 2
         ?
         ?
         ? nExpande(empresa)
         ? nNegrita("Pr‚stamos personales")
         ? "---------------------------------------------------------------------------"
         ? nComprime(direcc+" - "+telef)
         ?
         ? nNegrita("     ACTA DE CANCELACION DE DEUDA POR CREDITO MONEDA DE ORIGEN DOLAR")
         ? nNegrita("     ESTADOUNIDENSE.")
         ?
         ?
         ? "                                     REFERENCIA CREDITO:",alltrim(cod)+"/"+alltrim(str(cre))
         ? "                                     CREDITO EN MONEDA EXTRANJERA"
         ?
         ? "     DEUDOR:",mae_cli->nombre,"   FECHA:",myDate()
         ?
         ? "        Entre la firma Facil S.A en su calidad de Acreedora del Cr‚dito"
         ? "     de referencia, y el Deudor",PadR(alltrim(mae_cli->nombre),38,"-")+","
         ? "     convienen en celebrar el presente acta de cancelaci¢n de deuda  de"
         ? "     moneda de origen Dolar Estadounidense, considerando que:          "
         ? "        La acreedora se ha visto gravemente perjudicada por los efectos"
         ? "     negativos de la conversion a pesos de deudas en moneda  extranjera"
         ? "     dispuesta por la ley 25.561 y decreto 214/02 del PEN. Que en meri-"
         ? "     to de ello y a los fines de encontrar una soluci¢n justa,  equita-"
         ? "     tiva y definitiva para ambas partes.                              "
         ? "        Se conviene en fijar un resarcimiento a la acreedora fijando un"
         ? "     valor del dolar estadounidense de $"+strtran(str(xcot,7,2),".",",")+" por cada dolar adeudado"
         ? "     desde la cuota con vencimento a partir del 10/02/2002, por ello el"
         ? "     deudor pagando la suma de $"+str(xdeuda,7,2)+", se libera de todo lo  adeudado"
         ? "     y se le otorga carta de PAGO Y CANCELACION TOTAL  del  cr‚dito  de"
         ? "     referencia. Por otra parte  Facil  S.A.  renuncia  expresamente  a"
         ? "     cualquier compensacion monetaria que fije el Estado  Nacional  por"
         ? "     aplicaci¢n del decreto 214/02 y su modificatoria  decreto  762/02,"
         ? "     como asi tambi¢n a la aplicaci¢n de clausulas de imprevisi¢n  con-"
         ? "     tractual reglamentado por el C.C."
         ? "        El deudor presta conformidad al presente convenio y se  compro-"
         if xcuotas>1
         ? "     mete a pagar la suma de $"+str(xdeuda,7,2)+" en "+str(xcuotas,2,0)+" cuotas iguales mensuales  y"
         ? "     consecutivas de $"+str(xdeuda/xcuotas,7,2)+", 1ø vto. "+dtoc(xvto)+" sin ning£n tipo de  in-"
         ? "     tereses y actualizaci¢n.                                          "
         else
         ? "     mete a pagar la suma de $"+str(xdeuda,7,2)+" en un pago con vencimento el     "
         ? "     "+dtoc(xvto)+" sin ning£n tipo de intereses y actualizaci¢n.          "
         endif
         ? "        Asimismo autorizo a Facil S.A. a utilizar y efectuar el trata- "
         ? "     miento de mis datos personales en relaci¢n  al  presente  acuerdo,"
         ? "     formando el presente acuerdo parte de la  solicitud  original  del"
         ? "     cr‚dito por lo tanto la falta de cumplimiento de este acuerdo  fa-"
         ? "     culta a Facil S.A. a comunicar a las organizaciones de riesgo cre-"
         ? "     diticio y efectuar declaraci¢n de solvencia que crea entender.    "
         ? "                                                                       "
         ? "        En prueba de conformidad suscriben las partes.                 "
         if copia==2
            ?
            ?
            ?
            ? "                        Recibi Copia: _______________________________"
            ? "                                         Firma, Aclaracion y DNI."
         endif
         eject
         endfor
         endprint()
      else
         startprint(,1)
         for copia:= 1 to 2
         h:= 1
         linActa( nExpande(empresa) )
         linActa( nNegrita("Pr‚stamos personales") )
         linActa( "---------------------------------------------------------------------------" )
         linActa( nComprime(direcc+" - "+telef) )
         linActa( )
         linActa( nNegrita("     ACTA DE ACTUALIZACION MONETARIA") )
         linActa( )
         linActa( )
         linActa( "                                     REFERENCIA CREDITO:",alltrim(cod)+"/"+alltrim(str(cre)) )
         linActa( "                                     CREDITO EN MONEDA EXTRANJERA" )
         linActa( )
         linActa( "     DEUDOR:",mae_cli->nombre,"   FECHA:",myDate() )
         linActa( )
         linActa( "        Entre FACIL S.A., representada en este acto por el Sr. Isaac Mawas" )
         linActa( "     Rahmane con domicilio a todos los efectos en la calle Av.Olmos 20 SS." )
         linActa( "     Loc. A, denominado de ahora en mas como FACIL, y la otra parte el Sr." )
         linActa( "     /a. "+PadR(alltrim(mae_cli->nombre),40,"-")+" DNI: "+str(mae_cli->codigo)+" con  domi-" )
         linActa( "     cilio en la Calle "+PadR(alltrim(mae_cli->domicilio),40,"-")+" de la Ciu-" )
         linActa( "     dad de "+PadR(alltrim(mae_cli->localidad),20,"-")+" en adelante llamado EL DEUDOR,  convienen" )
         linActa( "     en celebrar el presente acuerdo y considerando que:                  " )
         linActa( "        1) ANTECEDENTES                                                   " )
         linActa( "           A) Que FACIL ha otorgado al deudor mediante (prestamo,  hipote-" )
         linActa( "           ca, prenda) un cr‚dito designado como, en dolares billetes  es-" )
         linActa( "           tadounidense, con mas  sus  intereses,  instrumentado  mediante" )
         linActa( "           (pagar , y detalle de prenda o hipoteca completando  todos  los" )
         linActa( "           datos) en fecha "+dtoc(mae_cred->fecalta) )
         linActa( "           B) Que el deudor entrego a Facil la garantia de (prenda,  hipo-" )
         linActa( "           teca o pagar ), la que subsiste a la fecha para este tipo de o-" )
         linActa( "           peraciones, consistentes en (hipoteca, pagar‚, prenda)         " )
         linActa( "           C) El deudor reconoce los efectos patrimoniales  negativos  su-" )
         linActa( "           fridos por Facil, a causa de la  pesificaci¢n  asimetrica,  sin" )
         linActa( "           ning£n tipo de resarcimiento por parte del Estado Nacional  por" )
         linActa( "           la reglamentaci¢n conforme a los art.11 de Ley Nø25.561 y art.8" )
         linActa( "           del decreto 214/02 y sus modificatorias o complementarias.     " )
         linActa( "           D) Las partes convienen  negociar  la  reestructraci¢n  de  sus" )
         linActa( "           obligaciones   rec¡procas ,  procurando   compartir  en   forma" )
         linActa( "           equitativa los efectos de  la  modificaci¢n   de  la   relaci¢n" )
         linActa( "           de  cambio  resultante  de  la  aplicaci¢n  de   normas   supra" )
         linActa( "           mencionadas ." )
         linActa( "           E) Que las partes en uso de las facultades  conferidas  por  la" )
         linActa( "           citada norma , tienen voluntad  libre  y  concurrente  para  la" )
         linActa( "           suscripci¢n del presente contrato, el que  se  regir   por  las" )
         linActa( "           siguientes cl usulas y estipuladas a saber :" )
         linActa( "" )
         linActa( "                                PRIMERA" )
         linActa( "" )
         linActa( "           A) El deudor se compromete a compensar a FACIL, la desvaloriza-" )
         linActa( "           ci¢n sufrida hasta el presente, en el valor de las cuotas  ori-" )
         linActa( "           ginalmente convenidas en DOLARES BILLETES ESTADOUNIDENSES,  cu-" )
         linActa( "           yos vencimientos operaron con fecha posterior al 06 de  Febrero" )
         linActa( "           de 2002 mediante la aplicaci¢n de un valor  d¢lar  de $"+strtran(str(xcot,7,2),".",",")+"," )
         linActa( "           por cada d¢lar suscripto en operaci¢n de cr‚dito mencionada." )
         linActa( "" )
         linActa( "           B) Los vencimientos a£n no  operados, se pagar n  conjuntamente" )
         linActa( "           con los conceptos descriptos en el punto anterior,  conformando" )
         linActa( "           la acreencia del  deudor  que  se  obliga  a  pagar  y  que  se" )
         linActa( "           encuentra totalmente a partir de la presente PESIFICADA." )
         linActa( "" )
         linActa( "           Diferencia por pesificaci¢n con intereses punitorios a $"+strtran(str(xcot,7,2),".",",") )
         linActa( "           por cada Dolar Estadounidense es igual a $"+str(xdeuda,10,2) )
         linActa( "" )
         linActa( "              cuotas a vencer con acuerdo" )
         linActa( "" )
         auxpv:= xvto
         xauxct:= 1
         For i:= 1 to mae_cred->cuotas
            auxvto:= fstday(vencimcuot(I))
            if auxvto>=ctod("01/02/2002")
               mcta:= SaldoCuota(I)
               if mcta>0
                  auxpuni:= Round(mcta*(Punitorios(I,mae_oper->TasaInt/30)),2)
                  if auxpuni>0
                     mcta+= auxpuni
                  endif
                  linActa( "                 Vto "+dtoc(vencimcuot(I))+"   $"+str(mcta,8,2) )
                  if vencimcuot(I)>=xvto
                     if xauxct<=xcuotas
                        ?? " + "+str(xdeuda/xcuotas,8,2)+" = "+str(mcta+(xdeuda/xcuotas),8,2)
                        xauxct++
                        auxpv:= incmonth(auxpv,1)
                     endif
                  endif
               endif
            endif
         endfor
         for i:= xauxct to xcuotas
            linActa( "                 Vto "+dtoc(auxpv)+"            " )
            ?? "   "+str(xdeuda/xcuotas,8,2)
            auxpv:= incmonth(auxpv,1)
         endfor
         linActa( "" )
         linActa( "" )
         linActa( "                                SEGUNDA" )
         linActa( "" )
         linActa( "           Que por lo mencionado en  el  considerando  a  los  efectos  de" )
         linActa( "           repartir las cargas en forma equitativa y justa, FACIL renuncia" )
         linActa( "           a  la  aplicaci¢n  del  m‚todo  de  ajuste  (CVS)  reglamentado" )
         linActa( "           mediante decreto 762/2002 o cualquier  otro  m‚todo  de  ajuste" )
         linActa( "           a crearse que modifique los pactados en este acuerdo y el valor" )
         linActa( "           de las cuotas detalladas en el punto primero." )
         linActa( "" )
         linActa( "" )
         linActa( "                                TERCERA" )
         linActa( "" )
         linActa( "           Ambas partes declaran haber evaluado minuciosamente  el  riesgo" )
         linActa( "           asumido . En consecuencia  no se  puede  esgrimir  imprevisi¢n," )
         linActa( "           excesiva onerosidad sobreviniente , lesi¢n abuso de derecho, en" )
         linActa( "           orden de cancelar  cualquiera  de  sus  obligaciones  de  pago." )
         linActa( "           Consecuentemente el Deudor asume y toma a  su  cargo  cualquier" )
         linActa( "           circunstancia presente o futura que pudiera afectar lo pactado." )
         linActa( "" )
         linActa( "" )
         linActa( "                                CUARTA" )
         linActa( "" )
         linActa( "           FACIL podr  exigir la cancelaci¢n anticipada de la totalidad de" )
         linActa( "           las obligaciones emergentes en este contrato, como si fuera  de" )
         linActa( "           plazo vencido en caso de que: a) fuera decretado en contra  del" )
         linActa( "           deudor embargos, inhibiciones o cualquiera otras medidas  simi-" )
         linActa( "           lares y dichas cautelares o definitivas no  fueran  canceladas," )
         linActa( "           garantizadas o levantadas dentro de los treinta d¡as. b)  Si el" )
         linActa( "           Deudor formara concurso preventivo  de  acreedores  o  Club  de" )
         linActa( "           Bancos  o solicitare quiebra por el o sus acreedores. c) Si  el" )
         linActa( "           deudor incumpliera parte del presente contrato." )
         linActa( "" )
         linActa( "" )
         linActa( "                                QUINTA" )
         linActa( "" )
         linActa( "           Las prorrogas o plazos que FACIL conceda eventualmente al  DEU-" )
         linActa( "           DOR para que el pago de las cuotas y los intereses  compensato-" )
         linActa( "           rios asi como los pagos que acepte en cualquier forma o  condi-" )
         linActa( "           ci¢n, no importan novaci¢n, renunciando expresamente el  DEUDOR" )
         linActa( "           a hacer valer la presunci¢n consagrada en el art. 746 del  C.C." )
         linActa( "           Por lo que la tenecia de un pago no justifica haber abonado los" )
         linActa( "           vencimientos anteriores." )
         linActa( "" )
         linActa( "" )
         linActa( "                                SEXTA" )
         linActa( "" )
         linActa( "           Todos los pagos deber n ser efectuados en el domicilio cito  en" )
         linActa( "           Avda. Olmos 20 subsuelo local A, dentro del horario de atenci¢n" )
         linActa( "           al p£blico, o donde FACIL disponga en el futuro" )
         linActa( "" )
         linActa( "" )
         linActa( "                                 SEPTIMA" )
         linActa( "" )
         linActa( "           Las partes expresamente pactan el presente contrato que implica" )
         linActa( "           la novaci¢n de la deuda reconocida. Los t‚rminos y  condiciones" )
         linActa( "           por el presente convienen importar la suscripci¢n de  un  nuevo" )
         linActa( "           contrato." )
         linActa( "" )
         linActa( "                                 OCTAVA" )
         linActa( "" )
         linActa( "           GARANTIAS: El Sr./a ............................DNI............" )
         linActa( "           con domicilio...............................,denominada en este" )
         linActa( "           instrumento la fiadora, enterada del contenido del presente, se" )
         linActa( "           constituye y mantiene su caracter de fiadora, solidaria, lisa ," )
         linActa( "           y llana principal pagadora de las obligaciones  asumidas por el" )
         linActa( "           Deudor, renunciando a los beneficios  de  exclusi¢n,  divisi¢n," )
         linActa( "           interpelaci¢n, aviso previo y a todos los que la ley acuerda  a" )
         linActa( "           los fiadores, firmando de prueba conformidad." )
         linActa( "" )
         linActa( "" )
         linActa( "                                 NOVENA" )
         linActa( "" )
         linActa( "           En caso de ejecuci¢n, la interposici¢n del Deudor y/o la fiado-" )
         linActa( "           ra de cualquier excepci¢n o defensa salvo el pago  del documen-" )
         linActa( "           tado, determinara autom ticamente la aplicaci¢n de los  intere-" )
         linActa( "           ses y sansi¢n que determina los art. 565 segunda parte del  c¢-" )
         linActa( "           digo de comercio." )
         linActa( "" )
         linActa( "" )
         linActa( "                                 DECIMA" )
         linActa( "" )
         linActa( "           Las partes convienen que el presente tiene car cter  de  t¡tulo" )
         linActa( "           EJECUTIVO." )
         linActa( "" )
         linActa( "" )
         linActa( "                                 DECIMA PRIMERA" )
         linActa( "" )
         linActa( "           Los impuestos a los sellos, Iva que gravan los intereses  ser n" )
         linActa( "           soportados tal cual el convenio original  por  el  Deudor.  Las" )
         linActa( "           partes constituyen domicilio legal los  fijados  supra   y  por" )
         linActa( "           cualquier divergencia se someten a la jurisdicci¢n Ordinaria de" )
         linActa( "           los Tribunales de la Ciudad de C¢rdoba ,  conforme  las  partes" )
         linActa( "           firman dos ejemplares de igual tenor y a un solo efecto." )
         if copia==2
            linActa( )
            linActa( )
            linActa( )
            linActa( "                        Recibi Copia: _______________________________" )
            linActa( "                                         Firma, Aclaracion y DNI." )
         endif
         eject
         endfor
         endprint()
      endif
   else
      xdeuda:= round(xdeuda,2)
      @ 9,6 Say " Deuda: "+Str(xdeuda,10,2)
      @ 12,06 Say "COTIZACION: "+str(xcot,7,4)
      xok:= Confirm("Confirma Gastos por Actualizacion Monetaria",{"Si","No"})==1
      if xok
         mae_cred->(nRLock())
         Replace mae_cred->Gastos with mae_cred->Gastos+xdeuda
         gastoscr->(ndbAppend())
         Replace gastoscr->userid with "ACTA"
         Replace gastoscr->codop with cod
         Replace gastoscr->nrocred with cre
         Replace gastoscr->monto with xdeuda
         Replace gastoscr->fecha with myDate()
         Replace gastoscr->codigo with 20
      endif
   endif
   dbunlockall()
   dbcommitall()
Enddo
restore Screen From scr
Return

Procedure linActa(sLin)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                                                HOJA:",Str(h++,1),"de 3."
   ? "                                     REFERENCIA CREDITO:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
   ?
endif
if slin==nil
   ?
else
   ? sLin
endif
return

Function VC(xcuotas,xdeuda)
local rta
local ximpo:= 0
rta:= rangos(xcuotas,1,10)
@ 10,30 Say space(40)
if rta
   do case
   case xCuotas>3
      //recargo del 4% mensual sobre el excedente de 3 cuotas
      ximpo:= xDeuda*(1+((4*(xCuotas-3))/100))
   case xCuotas==1
      ximpo:= xdeuda-(xDeuda*0.20)
   case xCuotas==2
      ximpo:= xdeuda-(xDeuda*0.10)
   otherwise
      ximpo:= xdeuda
   endcase
   ximpo:= round(round(ximpo/xcuotas,2)*xcuotas,2)
   @ 10,30 Say "cuotas de "+alltrim(str(ximpo/xcuotas,10,2))+" = "+alltrim(str(ximpo,10,2))
endif
return rta


Procedure prochipoteca()
startprn(,1)
mae_cred->(dbsetorder(3))
mae_oper->(dbGotop())
while mae_oper->(!eof())
   if mae_oper->moneda==2 .and. alltrim(mae_oper->linea)=="HIPO"
      mae_cred->(dbSeek(mae_oper->codop,.f.))
      while mae_cred->(!eof() .and. codop==mae_oper->codop)
         if !mae_cred->propio$NOPROPIO
            xxxok:= .f.
            if !cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               xxxok:= .t.
            else
               xxxok:= cardolar->deuda==0
            endif
            if xxxok
               if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                  cod:= mae_cred->codop
                  cre:= mae_cred->nrocred
                  xok:= .f.
                  For i:= 1 to mae_cred->cuotas
                     xvto:= fstday(vencimcuot(I))
                     if xvto>=ctod("01/02/2002")
                        xok:= .t.
                        exit
                     endif
                  endfor
                  if xok
                     //controlar el saldo 0
                     xfup:= ctod("")
                     xsaldo:= 0
                     cta_cte->(dbSetOrder(1))
                     if cta_cte->(dbSeek(cod+str(cre,10),.f.))
                        while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
                           xsaldo+= cta_cte->(debe-haber)
                           if xfup < cta_cte->fecalt
                              xfup:= cta_cte->fecalt
                           endif
                           cta_cte->(dbSkip())
                        enddo
                     endif
                     xsaldo:= round(xsaldo,2)
                     if xsaldo<=0
                        if xfup < ctod("04/06/2002")
                           xok:= .f.
                        endif
                     endif
                  endif
                  if xok
                     mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                     ? "ACT",mae_cred->codsolic,mae_cli->nombre,mae_cred->codop,mae_cred->nrocred
                  endif
               else
                  if str(caj_cred->abogado,1)$"045" .and. empty(caj_cred->fec3) .and. empty(caj_cred->cancela)
                     cod:= mae_cred->codop
                     cre:= mae_cred->nrocred
                     xok:= .f.
                     For i:= 1 to mae_cred->cuotas
                        xvto:= fstday(vencimcuot(I))
                        if xvto>=ctod("01/02/2002")
                           xok:= .t.
                           exit
                        endif
                     endfor
                     if xok
                        mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                        ? "LEG",mae_cred->codsolic,mae_cli->nombre,mae_cred->codop,mae_cred->nrocred
                     endif
                  endif
               endif
            endif
         endif
         mae_cred->(dbskip())
      enddo
   endif
   mae_oper->(dbSkip())
enddo
eject
endprn()
return


Procedure InfoHipo()
local scr:= saveScreen()
local cod:= space(3)
local cre:= 0
local xsaldo:= 0
local xcuotas:= 0
local xdeuda:= 0
local i
local xvto
local auxvto
local xtope
local auxpuni:= 0
local copia
local xctaaven:= 0
local xcotcambio:= .f.
if !n_Login()
   Return
endif
while .t.
   nRecu(5,5,20,70)
   @ 07,06 Say "Codigo:      Cr‚dito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   if !carhipo->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      Error("Carta no enviada")
      Loop
   endif
   xVU:= " "
   xObs:= Space(50)
   @ 9,6 Say "Es Vivienda Unica:" Get xVU Picture "!" valid xVU$"SN"
   @10,6 Say "Obs:" Get xObs Picture "@!"
   Read
   if lastkey()==27
      loop
   endif
   xok:= Confirm("Confirma Datos",{"Si","No"})==1
   if !xok
      loop
   endif
   carhipo->(nrlock())
   carhipo->fecinfo := myDate()
   carhipo->VU  := xVU
   carhipo->Obs := xObs
   dbunlockall()
   dbcommitall()
Enddo
restore Screen From scr
Return

Procedure CarHipo()
local scr:= saveScreen()
local cod:= space(3)
local cre:= 0
local xsaldo:= 0
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 07,06 Say "Codigo:      Cr‚dito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      if !empty(caj_cred->cancela)
         Error("Credito cancelado")
         Loop
      endif
   endif
   if carhipo->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      xok:= Confirm("Carta ya enviada. Reimprime?",{"No","Si"})==2
   else
      xok:= confirm("confirma carta Vivienda Unica",{"Si","No"})==1
   endif
   if !xok
      loop
   endif
   if !carhipo->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      carhipo->(ndbAppend())
      carhipo->userid := n_userid()
      carhipo->codop  := cod
      carhipo->nrocred:= cre
      carhipo->fecha  := myDate()
   endif
   param->(nrlock())
   ncarta:= param->numcarta+1
   param->numcarta:= ncarta
   param->(dbunlock())
   param->(dbcommit())
   carhipo->(nrlock())
   carhipo->numcarta:= ncarta
   AddCarta(ncarta,mae_cli->codigo,"HD",cod,cre,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","CREDITOS HIPOTECARIOS DECRETO 1242/2002")
   startprint(,1)
   ?
   ?
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nExpande(direcc+" - "+telef+"    Carta Nø "+alltrim(str(ncarta)))
   ?
   ?
   ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
   ?
   ?
   ? "                               REFERENCIA CREDITO:",alltrim(cod)+"/"+alltrim(str(cre))
   ? "                               CREDITO HIPOTECARIO EN MONEDA EXTRANJERA"
   ?
   ? "     Se¤or/a:",mae_cli->nombre
   ? "             ",mae_cli->domicilio
   ? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
   ? "             ",mae_cli->localidad
   ? "             ",mae_cli->codpost
   ?
   ? "     DE NUESTRA CONSIDERACION:"
   ?
   ? "                               Nos dirigimos a Usted, a los efectos de in-"
   ? "     formarle que a la fecha no ha comunicado lo reglamentado en el art.3ø"
   ? '     del Decreto 1242/2002 "Vivienda £nica, familiar y permanente". Recor-'
   ? "     damos que deber  hacerlo mediante declaraci¢n jurada con firma certi-"
   ? "     ficada, indicando que la garantia hipotecaria recae sobre un bien que"
   ? "     reviste tal caracter. Adem s deber  aportar las pruebas que  hagan  a"
   ? "     este derecho."
   ? "                               Se le recuerda que si en el plazo de 72 ho-"
   ? "     ras no aportara la documentaci¢n, entenderemos que su cr‚dito hipote-"
   ? "     cario, no est  regido por la aplicaci¢n del indice C.V.S. y a  partir"
   ? "     del 01 de Octubre de 2002, se le aplicar  el coeficiente C.E.R. sobre"
   ? "     su deuda, segun art.5 del mencionado Decreto."
   ?
   ? "                           SALUDAMOSLE CON LA MAYOR ESTIMA FACIL S.A.  "
   eject
   ?
   ?
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nComprime(direcc+" - "+telef)
   ?
   ?
   ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
   ?
   ?
   ? "                               REFERENCIA CREDITO:",alltrim(cod)+"/"+alltrim(str(cre))
   ? "                               CREDITO HIPOTECARIO EN MONEDA EXTRANJERA"
   ?
   ? "     Se¤or/a:",mae_cli->nombre
   ? "             ",mae_cli->domicilio
   ? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
   ? "             ",mae_cli->localidad
   ? "             ",mae_cli->codpost
   ?
   ? "     DE NUESTRA CONSIDERACION:"
   ?
   ? "                               Nos dirigimos a Usted, a los efectos de in-"
   ? "     formarle que a la fecha no ha comunicado lo reglamentado en el art.3ø"
   ? '     del Decreto 1242/2002 "Vivienda £nica, familiar y permanente". Recor-'
   ? "     damos que deber  hacerlo mediante declaraci¢n jurada con firma certi-"
   ? "     ficada, indicando que la garantia hipotecaria recae sobre un bien que"
   ? "     reviste tal caracter. Adem s deber  aportar las pruebas que  hagan  a"
   ? "     este derecho."
   ? "                               Se le recuerda que si en el plazo de 72 ho-"
   ? "     ras no aportara la documentaci¢n, entenderemos que su cr‚dito hipote-"
   ? "     cario, no est  regido por la aplicaci¢n del ¡ndice C.V.S. y a  partir"
   ? "     del 01 de Octubre de 2002, se le aplicar  el coeficiente C.E.R. sobre"
   ? "     su deuda, segun art.5 del mencionado Decreto."
   ?
   ? "                           SALUDAMOSLE CON LA MAYOR ESTIMA FACIL S.A.  "
   ?
   ?
   ?
   ? "                        Recibi Copia: _______________________________"
   ? "                                         Firma, Aclaracion y DNI."
   eject
   endprint()
   dbunlockall()
   dbcommitall()
Enddo
restore Screen From scr
Return


Procedure Cartadolar()
local scr:= saveScreen()
local cod:= space(3)
local cre:= 0
local xsaldo:= 0
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 07,06 Say "Codigo:      Cr‚dito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      if !empty(caj_cred->cancela)
         Error("Credito cancelado")
         Loop
      endif
   endif
   //controlar el saldo 0
   /*
   xsaldo:= 0
   cta_cte->(dbSetOrder(1))
   if cta_cte->(dbSeek(cod+str(cre,10),.f.))
      while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
         xsaldo+= cta_cte->(debe-haber)
         cta_cte->(dbSkip())
      enddo
   endif
   if round(xsaldo,2)>0
      Error("Credito con saldo")
      Loop
   endif
   */
   if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      xok:= Confirm("Carta ya enviada. Reimprime?",{"No","Si"})==2
   else
      xok:= confirm("confirma carta ACUERDO DOLAR",{"Si","No"})==1
   endif
   if !xok
      loop
   endif
   if !cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      cardolar->(ndbAppend())
      cardolar->userid := n_userid()
      cardolar->codop  := cod
      cardolar->nrocred:= cre
      cardolar->fecha  := myDate()
      cardolar->cotiza := 1.20
   endif
   param->(nrlock())
   ncarta:= param->numcarta+1
   param->numcarta:= ncarta
   param->(dbunlock())
   param->(dbcommit())
   cardolar->(nrlock())
   cardolar->numcarta:= ncarta
   AddCarta(ncarta,mae_cli->codigo,"U$S",COD,CRE,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","CREDITOS EN DOLARES")
   startprint(,1)
   ?
   ?
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nExpande(direcc+" - "+telef+"    Carta Nø "+alltrim(str(ncarta)))
   ?
   ?
   ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
   ?
   ?
   ? "                                     REFERENCIA CREDITO:",alltrim(cod)+"/"+alltrim(str(cre))
   ? "                                     CREDITO EN MONEDA EXTRANJERA"
   ?
   ? "     Se¤or/a:",mae_cli->nombre
   ? "             ",mae_cli->domicilio
   ? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
   ? "             ",mae_cli->localidad
   ? "             ",mae_cli->codpost
   ?
   ? "     DE NUESTRA CONSIDERACION:"
   ? "                               Nos dirigimos a Usted,  con  motivo  del"
   ? "     credito de referencia que se le otorgo en su oportunidad y pactado"
   ? "     en dolar billete estadounidense, que fuera parcialmente  cancelado"
   ? "     en pesos segun los recibos otorgados quedando un saldo impago;  la"
   ? "     firma FACIL S.A., se ha visto gravemente prejudicada por los efec-"
   ? "     tos negativos de la conversion a pesos de las deudas en moneda ex-"
   ? "     tranjera dispuesta por la Ley 25.561 DCTO 214/02 modificada por el"
   ? "     762/02 del P.E.N.                                                 "
   ? "                               En merito de ello le solicitamos tenga a"
   ? "     bien concurrir dentro de las 72 horas de recibida la  presente  en"
   ? "     nuestro horario comercial de lunes a viernes, a los fines de ACOR-"
   ? "     DAR una adecuada recomposicion de vuestra  prestacion  con  motivo"
   ? "     del credito aludido. Todo en el marco del art.8 y 11 del DCTO 214/"
   ? "     02, buscando una solucion en forma justa, equitativa y definitoria"
   ? "     para ambas partes.                                                "
   ? "                               De no concretarse la visita en el  plazo"
   ? "     indicado entenderemos que no existe voluntad de  vuestra  parte  y"
   ? "     procederemos a iniciar las acciones legales por  imprevision  con-"
   ? "     tractual.                                                         "
   ? "                                                                       "
   ? "                                                                       "
   ? "                           SALUDAMOSLE CON LA MAYOR ESTIMA FACIL S.A.  "
   eject
   ?
   ?
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nComprime(direcc+" - "+telef)
   ?
   ?
   ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
   ?
   ?
   ? "                                     REFERENCIA CREDITO:",alltrim(cod)+"/"+alltrim(str(cre))
   ? "                                     CREDITO EN MONEDA EXTRANJERA"
   ?
   ? "     Se¤or/a:",mae_cli->nombre
   ? "             ",mae_cli->domicilio
   ? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
   ? "             ",mae_cli->localidad
   ? "             ",mae_cli->codpost
   ?
   ? "     DE NUESTRA CONSIDERACION:"
   ? "                               Nos dirigimos a Usted,  con  motivo  del"
   ? "     credito de referencia que se le otorgo en su oportunidad y pactado"
   ? "     en dolar billete estadounidense, que fuera parcialmente  cancelado"
   ? "     en pesos segun los recibos otorgados quedando un saldo impago;  la"
   ? "     firma FACIL S.A., se ha visto gravemente prejudicada por los efec-"
   ? "     tos negativos de la conversion a pesos de las deudas en moneda ex-"
   ? "     tranjera dispuesta por la Ley 25.561 DCTO 214/02 modificada por el"
   ? "     762/02 del P.E.N.                                                 "
   ? "                               En merito de ello le solicitamos tenga a"
   ? "     bien concurrir dentro de las 72 horas de recibida la  presente  en"
   ? "     nuestro horario comercial de lunes a viernes, a los fines de ACOR-"
   ? "     DAR una adecuada recomposicion de vuestra  prestacion  con  motivo"
   ? "     del credito aludido. Todo en el marco del art.8 y 11 del DCTO 214/"
   ? "     02, buscando una solucion en forma justa, equitativa y definitoria"
   ? "     para ambas partes.                                                "
   ? "                               De no concretarse la visita en el  plazo"
   ? "     indicado entenderemos que no existe voluntad de  vuestra  parte  y"
   ? "     procederemos a iniciar las acciones legales por  imprevision  con-"
   ? "     tractual.                                                         "
   ? "                                                                       "
   ? "                                                                       "
   ? "                           SALUDAMOSLE CON LA MAYOR ESTIMA FACIL S.A.  "
   ?
   ?
   ?
   ? "                        Recibi Copia: _______________________________"
   ? "                                         Firma, Aclaracion y DNI."
   eject
   endprint()
   dbunlockall()
   dbcommitall()
Enddo
restore Screen From scr
Return

Procedure LstCartasSeven()
xfec1:= xfec2:= myDate()
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1
   @ 7,6 Say "      hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   carseven->(dbSetOrder(4))
   carseven->(dbSeek(dtos(xFec1),.t.))
   while carseven->(!Eof() .and. fecha <= xFec2)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? nExpande(empresa)
         ? nNegrita("Listado de Notificacion de Seven No recibidas")
         ? nNegrita("Periodo: "+dtoc(xFec1)+" - "+dtoc(xFec2)+"        Hoja Nø "+Str(h++,3))
         ?
         ? "CRED/TARJ     MODO NOMBRE"
      endif
      if carseven->recibida=="N"
         if !empty(carseven->codop)
            ? carseven->codop,carseven->nrocred,carseven->MODO
            mae_cred->(cmpReturn(CarSeven->(codop+Str(nroCred)),,3,.f.))
            if carseven->modo=="GC"
               mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
            else
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
            endif
            ?? "",mae_cli->Nombre
         else
            ? str(carseven->titular,14),carseven->MODO
            tarjetas->(cmpReturn(CarSeven->titular,,1,.f.))
            if carseven->modo=="GT"
               mae_cli->(cmpreturn(tarjetas->garante,,1,.f.))
            else
               mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
            endif
            ?? "",mae_cli->Nombre
         endif
      endif
      carseven->(dbskip())
   enddo
   eject
   endprn()
enddo
Return



Procedure RecepSeven()
Local scr:= saveScreen()
Local nCar:= 0
While .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Nø Carta:" Get nCar Picture "9999999999"
   Read
   if lastkey()==27
      exit
   endif
   /*
   modo = C    solo credito
          T    solo tarjeta
          CT   credito y tarjeta /no existe mas
          GC   garante de credito
          GT   garante de tarjeta
   */
   xCr:= " "
   xTr:= " "
   xCT:= " "
   xGC:= " "
   xGT:= " "
   xRow:= 7
   Select CarSeven
   Set Order To 3 //str(numcarta)+modo
   if dbSeek(Str(nCar,10))
      while !Eof() .and. numcarta==ncar
         if empty(fecha_rec)
            do case
            case MODO=="C "
               @ xrow,6 Say "Credito: "+AllTrim(codop)+"/"+AllTrim(str(nrocred)) Get xCr Picture "!" valid xCr$"RN "
            case MODO=="T "
               @ xrow,6 Say "Tarjeta: "+AllTrim(str(titular)) Get xTr Picture "!" valid xTr$"RN "
            case MODO=="CT"
               @ xrow,6 Say "Credito: "+AllTrim(codop)+"/"+AllTrim(str(nrocred))+"y Tarjeta: "+AllTrim(str(titular)) Get xCT Picture "!" valid xCT$"RN "
            case MODO=="GC"
               @ xrow,6 Say "Garante Credito: "+AllTrim(codop)+"/"+AllTrim(str(nrocred)) Get xGC Picture "!" valid xGC$"RN "
            case MODO=="GT"
               @ xrow,6 Say "Garante Tarjeta: "+AllTrim(str(titular)) Get xGT Picture "!" valid xGT$"RN "
            endcase
            xRow++
         endif
         dbSkip()
      EndDo
      if xRow>7
         Read
         If lastkey()==13 .and. !empty(xCr+xTr+xCT+xGC+xGT)
            if confirm("Confirma los datos:",{"Si","No"})==1
               Select CarSeven
               Set Order To 3 //str(numcarta)+modo
               dbSeek(Str(nCar,10))
               while !Eof() .and. numcarta==ncar
                  if empty(fecha_rec)
                     nrlock()
                     do case
                     case MODO=="C "
                        If !Empty(xCr)
                           carseven->fecha_rec := myDate()
                           carseven->recibida  := xCr
                        EndIf
                     case MODO=="T "
                        If !Empty(xTr)
                           carseven->fecha_rec := myDate()
                           carseven->recibida  := xTr
                        EndIf
                     case MODO=="CT"
                        If !Empty(xCT)
                           carseven->fecha_rec := myDate()
                           carseven->recibida  := xCT
                        EndIf
                     case MODO=="GC"
                        If !Empty(xGC)
                           carseven->fecha_rec := myDate()
                           carseven->recibida  := xGC
                        EndIf
                     case MODO=="GT"
                        If !Empty(xGT)
                           carseven->fecha_rec := myDate()
                           carseven->recibida  := xGT
                        EndIf
                     endcase
                  endif
                  dbSkip()
               EndDo
            endif
         endif
      Else
         Error("Carta ya cargada la recepcion","verifique")
      endif
   else
      Error("Carta no registrada","Verifique")
   endif
Enddo
Restore Screen From Scr
Return


function Cartas_CT()
local f:= myDate(),scr:= SaveScreen(),nMora:= 0
if !n_Login()
   Return
endif
if !Autorizado("CARTAS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   xm:= " "
   xncd:= xnch:= 0
   nRecu(10,10,16,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   @ 14,10 Say "Numero de Carta Desde:" Get xNCD Picture "9999999999" valid xNCD>=0
   @ 15,10 Say "                Hasta:" Get xNCH Picture "9999999999" valid xNCH>=0
   Read
   if lastkey()==27
      exit
   endif
   idp:= addproceso("IMPR. CARTAS TAR/CRE",;
                 dtoc(f)+;
		 if(xNCD>0,"-DESDE: "+alltrim(str(xNCD,10)),"")+;
		 if(xNCH>0,"-HASTA: "+alltrim(str(xNCH,10)),""))
   Select CarBlue
   CarBlue->(ordSetFocus(1))
   Carblue->(cmpReturn(dtos(f),,1,.f.))
   btmpntx:= getnomdbfaux("blu",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on nrocarta to (btmpntx) while dtos(fecha)==&auxi.
   dbGoBottom()
   car2:= nrocarta
   dbGoTop()
   car1:= nrocarta
   Select Cartas
   Cartas->(ordSetFocus(1))
   Cartas->(cmpReturn(dtos(f),,1,.f.))
   tmpntx:= getnomdbfaux("car",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on numcarta to (tmpntx) while dtos(fecha)==&auxi.
   dbGoBottom()
   if car2<numcarta
      car2:= numcarta
   endif
   dbGotop()
   if car1>numcarta .or. car1==0
      car1:= numcarta
   endif
   if xncd>0
      if car1<xncd
         car1:= xncd
      endif
   endif
   if xnch>0
      if car2>xnch
         car2:= xnch
      endif
   endif
   xcantcar:= 0
   For ncar:= car1 to car2
      if xcantcar==10
         Error("Inserte papel para 10 cartas mas")
         xcantcar:= 0
      endif
      auxgas:= 0
      xAJ:= .f.
      cmora:= 0
      tmora:= 0
      xtipocar:= ""
      xgarante:= .f.
	  aGarantes:= {}
	  aCreditos:= {}
      xnmds:= .f.
      if cartas->(dbSeek(ncar,.f.))
    	 xtipocar+= "C"
		 while cartas->(!eof() .and. numcarta==ncar)
			 auxgas+= cartas->montocarta
			 if cartas->garante > 0
				if ascan(aGarantes,{|x| x[1]==cartas->garante})==0
					aAdd(aGarantes,{cartas->garante,cartas->nmdg})
				endif
        	 	xgarante:= .t.
			 endif
			 
			 if !xnmds
	         	xnmds:= cartas->nmds
			 endif
		     xnmdg:= cartas->nmdg

        	 cartas->(nrlock())
	         mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
    	     cartas->mora:= getmora()
			 if cmora<cartas->mora
        	 	cmora:= cartas->mora
			 endif
			 if !xAJ
			 	xAJ:= en_ajc(mae_cred->codop,mae_cred->nrocred)
			 endif
			 aAdd(aCreditos,mae_cred->(recno()))
			 cartas->(dbskip())
		enddo
      	cartas->(dbSeek(ncar,.f.))
      endif
      if carblue->(dbSeek(ncar,.f.))
		 auxgas+= carblue->montocarta
         xtipocar+= "T"
		 if carblue->garante > 0
			xgarante:= .t.
			if ascan(aGarantes,{|x| x[1]==carblues->garante})==0
				aAdd(aGarantes,{carblue->garante,carblue->nmdg})
			endif
		 endif
		 if !xnmds
         	xnmds:= carblue->nmds
		 endif
         tmora:= carblue->mora
		 if !xAJ
		 	xAJ:= en_ajt(carblue->titular)
		 endif
      endif
      if !empty(xtipocar)
         xcantcar++
         StartPrint(pLaser,1)
         if "C"$xtipocar
            mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
         else
            mae_cred->(dbGoto(lastrec()+1))
         endif
         if "T"$xtipocar
            tarjetas->(cmpReturn(CarBlue->titular,,1,.f.))
         else
            tarjetas->(dbGoto(lastrec()+1))
         endif
         if !xgarante
		    if xAJ
               pCartaPreJud(xTipoCar,0,ncar,.f.,aCreditos)
	    	else
		       //aca auxgas
               pCarta_TC(nCar,xtipocar,cmora,tmora,0,xnmds,auxgas,aCreditos)
               pCartaSeven(nCar,xtipocar,cmora,tmora,0,xnmds,aCreditos)
		    endif
       	 else
			for g:= 1 to len(aGarantes)
	           	if "T"$xtipocar
		    		if tarjetas->garante==aGarantes[g,1]
    		    	    if xAJ
        		    	    pCartaPreJud("T",tarjetas->garante,ncar,.f.)
						else
            	    		pCarta_TC(nCar,"T",cmora,tmora,tarjetas->garante,aGarantes[g,2],auxgas)
                	    	pCartaSeven(nCar,"T",cmora,tmora,tarjetas->garante,aGarantes[g,2])
						endif     
    	       		endif
	    	    endif
            	if "C"$xtipocar
					for _c:= 1 to len(aCreditos)
						mae_cred->(dbgoto(aCreditos[_c]))
	            		if mae_cred->Codgara==aGarantes[g,1]
	            			if xAJ
    	            			pCartaPreJud("C",mae_cred->codgara,ncar,.f.)
							else
    	    	            	pCarta_TC(nCar,"C",cmora,tmora,mae_cred->Codgara,aGarantes[g,2],auxgas)
        	    	        	pCartaSeven(nCar,"C",cmora,tmora,mae_cred->Codgara,aGarantes[g,2])
							endif     
                		endif
					endfor
	            endif
			endfor
         endif
         EndPrint()
      endif
   EndFor
   Cartas->(nuse())
   fErase(tmpntx)
   CarBlue->(nuse())
   fErase(btmpntx)
   endproceso()
   Error("Cartas Impresas")
   exit
enddo
Restore Screen From Scr
Return

Procedure pCartaSeven(nCar,tipoop,cmora,tmora,gar,xdomi)
//ver si esta en seven es mora 2 o mas
Local xmandoCr:= .f.
Local xmandoTr:= .f.
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}
   xmandocr:= "C"$tipoop
   xmandotr:= "T"$tipoop
   if xmandocr
      carseven->(dbSetOrder(3))
      if gar>0
         xmandocr:= carseven->(dbSeek(str(nCar,10)+"GC",.f.))
      else
         xmandocr:= carseven->(dbSeek(str(nCar,10)+"C ",.f.))
      endif
   endif
   if xmandotr
      carseven->(dbSetOrder(3))
      if gar>0
         xmandotr:= carseven->(dbSeek(str(nCar,10)+"GT",.f.))
      else
         xmandotr:= carseven->(dbSeek(str(nCar,10)+"T ",.f.))
      endif
   endif
   if xmandotr .or. xmandocr
      For jc:= 1 to 2
         ?
         ?
         ? nExpande(empresa)
         ? nNegrita("Pr‚stamos personales")
         ? "---------------------------------------------------------------------------"
         ? nComprime(direcc+" - "+telef)+nNegrita("  Nø"+Str(nCar,10))
         if jc==1
            ?? "       Original"
         Else
            ?? "       Duplicado"
         EndIf
         ?
         ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
         ?
         setTimes(.t.,24)
         ? "           NOTIFICACION PREVIA"
         setTimes(.f.)
         ?
         ?
         ?
         ? "            Por la presente le comunicamos a usted que la obligaci¢n emergente"
         ? "   del contrato o cr‚dito se encuentra pendiente de pago a la fecha."
         ? ""
         ? "            A los fines de regularizar la situaci¢n del cr‚dito (pendiente  de"
         ? "   pago), y/o ratificar o rectificar los datos  consignados  deber   concurrir"
         ? "   dentro de los cinco (5) d¡as h biles de recibida la presente a FACIL  S.A.,"
         ? "   "+__horario1
         ? "   "+__horario2
         ? ""
         ? "            Transcurrido el plazo establecido  precedentemente  de  cinco  (5)"
         ? "   d¡as sin respuesta de vuestra parte de lo requerido, se proceder  a la  in-"
         ? "   clusi¢n de los datos abajo consignados en la Base de Datos de  Deudores  de"
         ? "   Seven S.R.L."
         ? ""
         ? "            Sus datos a publicar ser n:"
         ? ""
         if Gar>0
            rdni:= val(rdni(Gar))
            mae_cli->(cmpreturn(Gar,,1,.f.))
            ? "            * Tipo y Numero de Documento: "
            If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
               ?? aTD[mae_cli->tipodoc]
            else
               ?? "DNI "
            endif
            ?? "",Str(rdni,8)
            ? "            * Apellido y nombre:",mae_cli->nombre
            ? "            * Domicilio:",mae_cli->domicilio
            ? "            * Numero de cuenta(s):"
            if xMandoCr
               ?? "",mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop))
            endif
            if xMandoTr
               ?? "",strTran(str(tarjetas->titular),' ','0')
            endif
            ? "            * Condici¢n: MG/JG"
         else
            if xMandoCr
               rdni:= val(rdni(mae_cred->codsolic))
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
            else
               rdni:= val(rdni(tarjetas->titular))
               mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
            endif
            ? "            * Tipo y Numero de Documento: "
            If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
               ?? aTD[mae_cli->tipodoc]
            else
               ?? "DNI "
            endif
            ?? "",Str(rdni,8)
            ? "            * Apellido y nombre:",mae_cli->nombre
            ? "            * Domicilio:",mae_cli->domicilio
            ? "            * Numero de cuenta(s):"
            if xMandoCr
               ?? "",mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop))
            endif
            if xMandoTr
               ?? "",strTran(str(tarjetas->titular),' ','0')
            endif
            ? "            * Condici¢n: M/AJ"
         endif
         ?
         ?
         ? "                               Firma:_________________________________        "
         ? ""
         ? "                          Aclaracion:_________________________________        "
         ? ""
         ? "              Tipo y Nø de Documento:_________________________________        "
         Eject
      endFor
   endif
Return

Function pCarta2Incob(tipoop,gar,xdeuda)
local taj:= .f.
nCar:= 0
param->(nrlock())
ncar:= param->numcarta+1
param->numcarta:= ncar
param->(dbunlock())
param->(dbcommit())

/////////////////////

StartPrint(,1)
? nExpande("Dr. ICIKSON GUSTAVO")
? nNegrita("Abogado")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
if nCar>0
   ? nNegrita(PADL("Carta Nø "+alltrim(str(nCar)),70))
endif
?
if gar>0
   if "C"$tipoop
       ? "     SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "     DOMICILIO:",mae_cli->Domicilio
       ? "     BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "     LOCALIDAD:",mae_cli->localidad
       ? "     COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"INC2",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","INCOBRABLES")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   else
       ? "     SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "     DOMICILIO:",mae_cli->Domicilio
       ? "     BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "     LOCALIDAD:",mae_cli->localidad
       ? "     COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"INC2","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","INCOBRABLES")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(tarjetas->titular)+' '+Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.)))
   endif
else
   if "C"$tipoop
       ? "     SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
       ? "     DOMICILIO:",mae_cli->Domicilio
       ? "     BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "     LOCALIDAD:",mae_cli->localidad
       ? "     COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"INC2",mae_cred->codop,mae_cred->nrocred,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","INCOBRABLES")
       if "T"$tipoop
           ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       endif
   else
       ? "     SE¥OR/A..:",Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
       ? "     DOMICILIO:",mae_cli->Domicilio
       ? "     BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "     LOCALIDAD:",mae_cli->localidad
       ? "     COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"INC2","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","INCOBRABLES")
   endif
endif
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("     ESTIMADO CLIENTE:")
   ?
   ?
   ?
   ? nNegrita("                       EN MI CARACTER DE ABOGADO DE FACIL SA, ME DIRIJO A")
   ?
   ? nNegrita("     USTED POR LA DEUDA DE REFERENCIA. DADO EL MONTO, NO JUSTIFICA EROGA-")
   ?
   ? nNegrita("     CION EN CONCEPTO DE GASTOS JUDICIALES Y HONORARIOS, POR  TAL  MOTIVO")
   ?
   ? nNegrita("     SOLICITO DENTRO DE UN PLAZO DE 72 HORAS, ABONE LA SUMA DE $ "+str(xdeuda,8,2))
   ?
   ? nNegrita("     A LOS EFECTOS DE CANCELAR SU DEUDA Y LIBERACION DE SU REGISTRO  ANTE")
   ?
   ? nNegrita("     EL SEVEN Y VERAZ. CASO CONTRARIO SE HAN DADO  LAS  INSTRUCCIONES  DE")
   ?
   ? nNegrita("     RECALCULAR LA DEUDA A VALORES ACTUALES CON APLICACION DE INTERES POR")
   ?
   ? nNegrita("     MORA, GASTOS JUDICIALES Y HONORARIOS A LOS FINES DE INICIAR LAS  AC-")
   ?
   ? nNegrita("     CIONES JUDICIALES CORRESPONDIENTES.")
   ?
   ?
   ? nNegrita("                                          SALUDO ATTE DR. ICIKSON GUSTAVO")
   ?
   ?
   ? nNegrita("                         CONSULTE PARA REFINANCIAR SU DEUDA")
   ?
   ? nNegrita("                Concurra a nuestras oficinas de Av.Olmos 20 2do SS")
   ? nNegrita("                               Galeria de las Americas")
   ? nNegrita("                                 en los horarios de")
   ? nNegrita("                             Lunes a Viernes de 9 a 18hs")
   ? nNegrita("                                 Sabados de 9 a 13hs")
   ? nNegrita("                       y no olvide traer la presente carta")
eject
EndPrint()
Return nCar

Procedure pCartaIncob(tipoop,gar)
local taj:= .f.
nCar:= 0
if gar>0
   if "C"$tipoop
       if cartas->(dbSeek(dtos(myDate())+mae_cred->(codop+str(nrocred)),.f.))
          nCar:= Cartas->numcarta
       endif
   else
       if carblue->(dbSeek(dtos(myDate())+str(tarjetas->titular),.f.))
          nCar:= CarBlue->nrocarta
       endif
   endif
else
   if "C"$tipoop
       if cartas->(dbSeek(dtos(myDate())+mae_cred->(codop+str(nrocred)),.f.))
          nCar:= Cartas->numcarta
       endif
       if "T"$tipoop
          if carblue->(dbSeek(dtos(myDate())+str(tarjetas->titular),.f.))
             nCar:= CarBlue->nrocarta
          endif
       endif
   else
       if carblue->(dbSeek(dtos(myDate())+str(tarjetas->titular),.f.))
          nCar:= CarBlue->nrocarta
       endif
   endif
endif
if ncar==0
   param->(nrlock())
   ncar:= param->numcarta+1
   param->numcarta:= ncar
   param->(dbunlock())
   param->(dbcommit())
endif
/////////////////////

StartPrint(,1)
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
if nCar>0
   ? nNegrita(PADL("Carta Nø "+alltrim(str(nCar)),70))
endif
?
if gar>0
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"INCO",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","GARANTE INCOBRABLES")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"INCO","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","GARANTE INCOBRABLES")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(tarjetas->titular)+' '+Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.)))
   endif
else
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"INCO",mae_cred->codop,mae_cred->nrocred,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","INCOBRABLES")
       if "T"$tipoop
           ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       endif
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"INCO","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"MOROSOS","INCOBRABLES")
   endif
endif
?
?
?
?
?
do case
case AllTrim(tipoop)=="C"
   ? nNegrita("     Estimado cliente:")
   ?
   ? nNegrita("                       Nos dirigimos a Usted a los efectos de informarle que")
   ?
   ? nNegrita("     su cr‚dito, ha pasado en el d¡a de la fecha a Situaci¢n de  Incobrable.")
   ?
   ? nNegrita("     Esto significa que dado el monto de la deuda no justifica mayores  gas-")
   ?
   ? nNegrita("     tos como el Judicial para proseguir con su cobro.")
   ?
   ? nNegrita("                       Pero es nuestra obligaci¢n el informarle que su  nom-")
   ?
   ? nNegrita("     bre ha sido ya registrado en los servicios informativos de morosos como")
   ?
   ? nNegrita("     Seven y Veraz; por lo que en el futuro se encontrar  imposibilitado  de")
   ?
   ? nNegrita("     obtener cr‚ditos.")
   ?
   ? nNegrita("                       Sin duda que por el monto que se debe, puede  corres-")
   ?
   ? nNegrita("     ponder a un olvido. Es por ello que lo invitamos por nuestras  oficinas")
   ?
   ? nNegrita("     a los fines de encontrarle una soluci¢n a su cuenta  y  liberaci¢n  del")
   ?
   ? nNegrita("     Seven.")
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                                              Saluda Atte. FACIL S.A.       ")
case AllTrim(tipoop)=="T"
   ? nNegrita("     Estimado cliente:")
   ?
   ? nNegrita("                       Nos dirigimos a Usted a los efectos de informarle que")
   ?
   ? nNegrita("     su Tarjeta de cr‚dito FACIL CARD, ha pasado en el d¡a de la fecha a Si-")
   ?
   ? nNegrita("     tuaci¢n de Incobrable. Esto significa que dado el monto de la deuda  no")
   ?
   ? nNegrita("     justifica mayores gastos como el Judicial para proseguir con su cobro. ")
   ?
   ? nNegrita("                       Pero es nuestra obligaci¢n el informarle que su  nom-")
   ?
   ? nNegrita("     bre ha sido ya registrado en los servicios informativos de morosos como")
   ?
   ? nNegrita("     Seven y Veraz; por lo que en el futuro se encontrar  imposibilitado  de")
   ?
   ? nNegrita("     obtener cr‚ditos.")
   ?
   ? nNegrita("                       Sin duda que por el monto que se debe, puede  corres-")
   ?
   ? nNegrita("     ponder a un olvido. Es por ello que lo invitamos por nuestras  oficinas")
   ?
   ? nNegrita("     a los fines de encontrarle una soluci¢n a su cuenta  y  liberaci¢n  del")
   ?
   ? nNegrita("     Seven.")
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                                              Saluda Atte. FACIL S.A.       ")
otherwise
   ? nNegrita("     Estimado cliente:")
   ?
   ? nNegrita("                       Nos dirigimos a Usted a los efectos de informarle que")
   ?
   ? nNegrita("     su Cr‚dito y Tarjeta FACIL CARD, ha pasado en el d¡a de la fecha a  Si-")
   ?
   ? nNegrita("     tuaci¢n de Incobrable. Esto significa que dado el monto de la deuda  no")
   ?
   ? nNegrita("     justifica mayores gastos como el Judicial para proseguir con su cobro. ")
   ?
   ? nNegrita("                       Pero es nuestra obligaci¢n el informarle que su  nom-")
   ?
   ? nNegrita("     bre ha sido ya registrado en los servicios informativos de morosos como")
   ?
   ? nNegrita("     Seven y Veraz; por lo que en el futuro se encontrar  imposibilitado  de")
   ?
   ? nNegrita("     obtener cr‚ditos.")
   ?
   ? nNegrita("                       Sin duda que por el monto que se debe, puede  corres-")
   ?
   ? nNegrita("     ponder a un olvido. Es por ello que lo invitamos por nuestras  oficinas")
   ?
   ? nNegrita("     a los fines de encontrarle una soluci¢n a su cuenta  y  liberaci¢n  del")
   ?
   ? nNegrita("     Seven.")
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                                              Saluda Atte. FACIL S.A.       ")
endcase
eject
EndPrint()
Return

Procedure pCartaExJud(tipoop,gar)
local taj:= .f.
local auxgas:= 0
nCar:= 0
if gar>0
   if "C"$tipoop
       if cartas->(dbSeek(dtos(myDate())+mae_cred->(codop+str(nrocred)),.f.))
          nCar:= Cartas->numcarta
          auxgas:= cartas->montocarta
       endif
   else
       if carblue->(dbSeek(dtos(myDate())+str(tarjetas->titular),.f.))
          nCar:= CarBlue->nrocarta
          auxgas:= carBlue->montocarta
       endif
   endif
else
   if "C"$tipoop
       if cartas->(dbSeek(dtos(myDate())+mae_cred->(codop+str(nrocred)),.f.))
          nCar:= Cartas->numcarta
          auxgas:= cartas->montocarta
       endif
       if "T"$tipoop
          if carblue->(dbSeek(dtos(myDate())+str(tarjetas->titular),.f.))
             nCar:= CarBlue->nrocarta
             auxgas:= CarBlue->montocarta
          endif
       endif
   else
       if carblue->(dbSeek(dtos(myDate())+str(tarjetas->titular),.f.))
          nCar:= CarBlue->nrocarta
          auxgas:= CarBlue->montocarta
       endif
   endif
endif
if ncar==0
   param->(nrlock())
   ncar:= param->numcarta+1
   param->numcarta:= ncar
   param->(dbunlock())
   param->(dbcommit())
endif
/////////////////////

StartPrint(,1)
? nExpande("DR. ICIKSON GUSTAVO")
? nNegrita(direcc+" - "+telef)
? "---------------------------------------------------------------------------"
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
if nCar>0
   ? nNegrita(PADL("Carta Nø "+alltrim(str(nCar)),70))
endif
?
setTimes(.t.,24)
? "              DEPARTAMENTO LEGAL"
setTimes(.f.)
?
if gar>0
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"LEGAL",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A EXTRAJUDICIAL")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"LEGAL","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A EXTRAJUDICIAL")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(tarjetas->titular)+' '+Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.)))
   endif
else
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"LEGAL",mae_cred->codop,mae_cred->nrocred,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A EXTRAJUDICIAL")
       if "T"$tipoop
           ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       endif
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"LEGAL","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A EXTRAJUDICIAL")
   endif
endif
?
?
setTimes(.t.,32)
? "               !ULTIMO AVISO!"
setTimes(.f.)
?
?
?
?
do case
case AllTrim(tipoop)=="C"
   if gar>0
      ? nNegrita("     Sr/a. garante del cr‚dito de referencia:")
   else
      ? nNegrita("     Sr/a. titular del cr‚dito de referencia:")
   endif
   ?
   ? nNegrita("                                              Se comunica a Ud., que el cr‚-")
   ?
   ? nNegrita("     dito de referencia ha sido incorporado para su cobro via EXTRAJUDICIAL,")
   ?
   ? nNegrita("     por mora en el pago del mismo.                                         ")
   ?
   ? nNegrita("     A tales efectos es nuestra obligaci¢n comunicarle que sus datos  perso-")
   ?
   ? nNegrita("     nales han sido informados al servicio de datos de MOROSOS  SEVEN,  como")
   ?
   ? nNegrita("     asi tambien se ha incorporado un cargo de $"+str(auxgas,3)+" a su deuda  por  gesti¢n")
   ?
   ? nNegrita("     administrativa.                                                        ")
   ?
   ? nNegrita("                                              Por lo mencionado  es  que  le")
   ?
   ? nNegrita("     solicitamos dentro de las 48 horas se apersone por nuestras oficinas en")
   ?
   ? nNegrita("     el horario comercial a los fines de regularizar su situacion, a los  e-")
   ?
   ? nNegrita("     fectos de evitar mayores cargos por costas judiciales y embargos  sobre")
   ?
   ? nNegrita("     sus haberes o remate de bienes oportunamente.                          ")
   ?
   ? nNegrita("                                              Importante: Si al  momento  de")
   ?
   ? nNegrita("     la recepci¢n hubiese regularizado su situaci¢n haga  caso  omiso  a  la")
   ?
   ? nNegrita("     presente nota.                                                         ")
   ?
   ?
   ?
   ?
   ? nNegrita("                                              Dr. ICIKSON GUSTAVO")
   ? nNegrita("                                                        ABOGADO           ")
case AllTrim(tipoop)=="T"
   if gar>0
      ? nNegrita("     Sr/a. garante de tarjeta de referencia:")
   else
      ? nNegrita("     Sr/a. titular de tarjeta de referencia:")
   endif
   ?
   ? nNegrita("                                              Se comunica a Ud., que la tar-")
   ?
   ? nNegrita("     jeta de referencia ha sido incorporado para su cobro via EXTRAJUDICIAL,")
   ?
   ? nNegrita("     por mora en el pago de la misma.                                       ")
   ?
   ? nNegrita("     A tales efectos es nuestra obligaci¢n comunicarle que sus datos  perso-")
   ?
   ? nNegrita("     nales han sido informados al servicio de datos de MOROSOS  SEVEN,  como")
   ?
   ? nNegrita("     asi tambien se ha incorporado un cargo de $"+str(auxgas,3)+" a su deuda  por  gesti¢n")
   ?
   ? nNegrita("     administrativa.                                                        ")
   ?
   ? nNegrita("                                              Por lo mencionado  es  que  le")
   ?
   ? nNegrita("     solicitamos dentro de las 48 horas se apersone por nuestras oficinas en")
   ?
   ? nNegrita("     el horario comercial a los fines de regularizar su situacion, a los  e-")
   ?
   ? nNegrita("     fectos de evitar mayores cargos por costas judiciales y embargos  sobre")
   ?
   ? nNegrita("     sus haberes o remate de bienes oportunamente.                          ")
   ?
   ? nNegrita("                                              Importante: Si al  momento  de")
   ?
   ? nNegrita("     la recepci¢n hubiese regularizado su situaci¢n haga  caso  omiso  a  la")
   ?
   ? nNegrita("     presente nota.                                                         ")
   ?
   ?
   ?
   ?
   ? nNegrita("                                              Dr. ICIKSON GUSTAVO")
   ? nNegrita("                                                      ABOGADO           ")
otherwise
   ? nNegrita("     Sr/a. titular del cr‚dito y tarjeta de referencia:")
   ?
   ?
   ? nNegrita("                                              Se comunica a Ud., que el cr‚-")
   ?
   ? nNegrita("     dito y tarjeta de referancia han sido incorporados para  su  cobro  via")
   ?
   ? nNegrita("     EXTRAJUDICIAL, por mora en el pago de los mismos.                      ")
   ?
   ? nNegrita("     A tales efectos es nuestra obligaci¢n comunicarle que sus datos  perso-")
   ?
   ? nNegrita("     nales han sido informados al servicio de datos de MOROSOS  SEVEN,  como")
   ?
   ? nNegrita("     asi tambien se ha incorporado un cargo de $"+str(auxgas,3)+" a su deuda  por  gesti¢n")
   ?
   ? nNegrita("     administrativa.                                                        ")
   ?
   ? nNegrita("                                              Por lo mencionado  es  que  le")
   ?
   ? nNegrita("     solicitamos dentro de las 48 horas se apersone por nuestras oficinas en")
   ?
   ? nNegrita("     el horario comercial a los fines de regularizar su situacion, a los  e-")
   ?
   ? nNegrita("     fectos de evitar mayores cargos por costas judiciales y embargos  sobre")
   ?
   ? nNegrita("     sus haberes o remate de bienes oportunamente.                          ")
   ?
   ? nNegrita("                                              Importante: Si al  momento  de")
   ?
   ? nNegrita("     la recepci¢n hubiese regularizado su situaci¢n haga  caso  omiso  a  la")
   ?
   ? nNegrita("     presente nota.                                                         ")
   ?
   ?
   ?
   ?
   ? nNegrita("                                              Dr. ICIKSON GUSTAVO")
   ? nNegrita("                                                     ABOGADO           ")
endcase
eject
EndPrint()
Return

procedure arrecarta()
aCartas:= {}
select car
dbgotop()
while !eof()
   aAdd(aCartas,{numcarta,codop,nrocred,0,fecha})
   dbskip()
enddo

select cart
dbgotop()
while !eof()
   xpos:= ascan(aCartas,{|x| x[1]==nrocarta})
   if xpos==0
      aAdd(aCartas,{nrocarta,"",0,titular,fecha})
   else
      aCartas[xpos,4]:= titular
   endif          
   dbskip()
enddo

aCartas:= aSort(aCartas,,,{|x,y| x[1]<y[1]})

for i:= 1 to len(aCartas)
    nCar:= aCartas[i,1]
    ndni:= aCartas[i,4]
    if ndni==0
       mae_cred->(cmpreturn(aCartas[i,2]+str(aCartas[i,3],10),,3,.f.))
       ndni:= mae_cred->codsolic
    endif
    Mae_Cli->(cmpreturn(ndni,{|| nombre},1,.f.))
    barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
    if ncar>121890
       AddCarta(nCar,mae_cli->codigo,"PREJUD",aCartas[i,2],aCartas[i,3],aCartas[i,4],mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PRONTO PASE A JUICIO",,,,,,,aCartas[i,5])
    endif       
    ///acaaaaaaaaaaa
endfor

return

Procedure pCartaPreJud(tipoop,gar,_car,xmodo,aCreditos)
local taj:= .f.
if xmodo==nil
   xmodo:= .t.
endif
if _car==nil
   param->(nrlock())
   ncar:= param->numcarta+1
   param->numcarta:= ncar
   param->(dbunlock())
   param->(dbcommit())
else
   ncar:= _car
endif
if xmodo
   StartPrint(,1)
endif
? nExpande("DR. ICIKSON GUSTAVO")
? nNegrita(direcc+" - "+telef)
? "---------------------------------------------------------------------------"
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
if nCar>0
   ? nNegrita(PADL("Carta Nø "+alltrim(str(nCar)),70))
endif
?
setTimes(.t.,24)
? "              DEPARTAMENTO LEGAL"
setTimes(.f.)
?
if gar>0
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"PREJUD",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PRONTO PASE A JUICIO")
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"PREJUD","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PRONTO PASE A JUICIO")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(tarjetas->titular)+' '+Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.)))
   endif
else
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
		ref:= ""
		if aCreditos<>nil
			for _c:= 1 to len(aCreditos)
				mae_cred->(dbgoto(aCreditos[_c]))
				ref+= mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
				if _c<len(aCreditos)
					ref+= "|"
				endif
			endfor
		else
			ref+= mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
		endif
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",ref
		if aCreditos<>nil .and. len(aCreditos)>1
	       AddCarta(nCar,mae_cli->codigo,"PREJUD",ref,,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PRONTO PASE A JUICIO")
		else
	       AddCarta(nCar,mae_cli->codigo,"PREJUD",mae_cred->codop,mae_cred->nrocred,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PRONTO PASE A JUICIO")
		endif
       if "T"$tipoop
           ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       endif
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"PREJUD","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PRONTO PASE A JUICIO")
   endif
endif
?
?
setTimes(.t.,32)
? "                !ULTIMO AVISO!"
setTimes(.f.)
?
?
do case
case AllTrim(tipoop)=="C"
   if gar>0
      ? nNegrita("     Sr/a. garante del cr‚dito de referencia:")
   else
      ? nNegrita("     Sr/a. titular del cr‚dito de referencia:")
   endif
   ?
   ? nNegrita("                                              Se comunica a Ud. que la falta")
   ?
   ? nNegrita("     de pago de una sola de las cuotas pactadas del citado cr‚dito  autoriza")
   ?
   ? nNegrita("     la ejecuci¢n judicial de la totalidad del saldo adeudado  con  m s  los")
   ?
   ? nNegrita("     intereses punitorios y/o compensatorios  convenidos;  haciendo  caducar")
   ?
   ? nNegrita("     todos los plazos acordados y exigible el total de la deuda como si fue-")
   ?
   ? nNegrita("     ra de plazo vencido.                                                   ")
   ?
   ? nNegrita("                                              Por lo tanto se  solicita  que")
   ?
   ? nNegrita("     dentro del termino de 48 hs. de recibida la presente, concurra a  nues-")
   ?
   ? nNegrita("     tras oficinas sita en la calle Av.Olmos 20 S.S. a los efectos de  poder")
   ?
   ? nNegrita("     regularizar la deuda con sus intereses y gastos con un plan de  pago  a")
   ?
   ? nNegrita("     convenir.")
   ?
   ? nNegrita("     Bajo apercibimiento de proceder sin m s tramite a la acci¢n judicial de")
   ?
   ? nNegrita("     embargo de haberes o remate p£blico de sus bienes, con el agravante  de")
   ?
   ? nNegrita("     incrementar significativamente los gastos y honorarios  por  iniciaci¢n")
   ?
   ? nNegrita("     de juicio.                                                             ")
   ?
   ? nNegrita("                                              Si hubiese regularizado su si-")
   ?
   ? nNegrita("     tuaci¢n, haga caso omiso de la presente.                               ")
   ?
   ? nNegrita("                                              Importante: le informamos  que")
   ?
   ? nNegrita('     sus datos se encuentran incorporados al Sistema de Morosos "SEVEN".     ')
   ?
   ?
   ?
   ? nNegrita("                                                     ABOGADO                ")
case AllTrim(tipoop)=="T"
   if gar>0
      ? nNegrita("     Sr/a. garante de tarjeta de referencia:")
   else
      ? nNegrita("     Sr/a. titular de tarjeta de referencia:")
   endif
   ?
   ? nNegrita("                                       Se le comunica a Ud. que se encuentra")
   ?
   ? nNegrita("     adeudado su saldo de tarjeta FACIL CARD de Referencia.                 ")
   ?
   ? nNegrita("                                              Por lo tanto se  solicita  que")
   ?
   ? nNegrita("     dentro del termino de 48 hs. de recibida la presente, concurra a  nues-")
   ?
   ? nNegrita("     tras oficinas sita en la calle Av.Olmos 20 S.S. a los efectos de  poder")
   ?
   ? nNegrita("     regularizar la deuda con sus intereses y gastos con un plan de  pago  a")
   ?
   ? nNegrita("     convenir.")
   ?
   ? nNegrita("     Bajo apercibimiento de proceder sin m s tramite a la acci¢n judicial de")
   ?
   ? nNegrita("     embargo de haberes o remate p£blico de sus bienes, con el agravante  de")
   ?
   ? nNegrita("     incrementar significativamente los gastos y honorarios  por  iniciaci¢n")
   ?
   ? nNegrita("     de juicio.                                                             ")
   ?
   ? nNegrita("                                              Si hubiese regularizado su si-")
   ?
   ? nNegrita("     tuaci¢n, haga caso omiso de la presente.                               ")
   ?
   ? nNegrita("                                              Importante: le informamos  que")
   ?
   ? nNegrita('     sus datos se encuentran incorporados al Sistema de Morosos "SEVEN".     ')
   ?
   ?
   ? nNegrita("                                                     ABOGADO                ")
otherwise
   ? nNegrita("     Sr/a. titular del cr‚dito y tarjeta de referencia:")
   ?
   ? nNegrita("                                              Se comunica a Ud. que la falta")
   ?
   ? nNegrita("     de pago de una sola de las cuotas pactadas del citado cr‚dito  autoriza")
   ?
   ? nNegrita("     la ejecuci¢n judicial de la totalidad del saldo adeudado  con  m s  los")
   ?
   ? nNegrita("     intereses punitorios y/o compensatorios  convenidos;  haciendo  caducar")
   ?
   ? nNegrita("     todos los plazos acordados y haciendo exigible el total de la deuda co-")
   ?
   ? nNegrita("     mo si fuera de plazo vencido. Y se le comunica tambi¢n que se encuentra")
   ?
   ? nNegrita("     adeudado su saldo de tarjeta FACIL CARD de Referencia.                 ")
   ?
   ? nNegrita("                                              Por lo tanto se  solicita  que")
   ?
   ? nNegrita("     dentro del termino de 48 hs. de recibida la presente, concurra a  nues-")
   ?
   ? nNegrita("     tras oficinas sita en la calle Av.Olmos 20 S.S. a los efectos de  poder")
   ?
   ? nNegrita("     regularizar la deuda con sus intereses y gastos con un plan de  pago  a")
   ?
   ? nNegrita("     convenir.")
   ?
   ? nNegrita("     Bajo apercibimiento de proceder sin m s tramite a la acci¢n judicial de")
   ?
   ? nNegrita("     embargo de haberes o remate p£blico de sus bienes, con el agravante  de")
   ?
   ? nNegrita("     incrementar significativamente los gastos y honorarios  por  iniciaci¢n")
   ?
   ? nNegrita("     de juicio.                                                             ")
   ?
   ? nNegrita("                                              Si hubiese regularizado su si-")
   ?
   ? nNegrita("     tuaci¢n, haga caso omiso de la presente.                               ")
   ?
   ? nNegrita("                                              Importante: le informamos  que")
   ?
   ? nNegrita('     sus datos se encuentran incorporados al Sistema de Morosos "SEVEN".     ')
   ?
   ?
   ? nNegrita("                                                     ABOGADO                ")
endcase
eject
if xmodo
   EndPrint()
endif
Return

Procedure pCartaJudi(tipoop,gar)
local taj:= .f.
param->(nrlock())
ncar:= param->numcarta+1
param->numcarta:= ncar
param->(dbunlock())
param->(dbcommit())
StartPrint(,1)
? nExpande("DR. ICIKSON GUSTAVO")
? nNegrita(direcc+" - "+telef)
? "---------------------------------------------------------------------------"
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
if nCar>0
   ? nNegrita(PADL("Carta Nø "+alltrim(str(nCar)),70))
endif
?
setTimes(.t.,24)
? "              DEPARTAMENTO LEGAL"
setTimes(.f.)
?
if gar>0
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"JUDI"  ,mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A ESTUDIO JURIDICO")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(gar,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"JUDI"  ,"",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A ESTUDIO JURIDICO")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(tarjetas->titular)+' '+Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.)))
   endif
else
   if "C"$tipoop
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"JUDI"  ,mae_cred->codop,mae_cred->nrocred,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A ESTUDIO JURIDICO")
       if "T"$tipoop
           ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       endif
   else
       ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
       ? "DOMICILIO:",mae_cli->Domicilio
       ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "LOCALIDAD:",mae_cli->localidad
       ? "COD.POST.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"JUDI"  ,"",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A ESTUDIO JURIDICO")
   endif
endif
?
?
setTimes(.t.,32)
? "                |ULTIMO AVISO!"
setTimes(.f.)
?
?
do case
case AllTrim(tipoop)=="C"
   if gar>0
      ? nNegrita("     Sr/a. garante del cr‚dito de referencia:")
   else
      ? nNegrita("     Sr/a. titular del cr‚dito de referencia:")
   endif
   ?
   ? nNegrita("                                              El cr‚dito  de  referencia  ha")
   ?
   ? nNegrita("     sido entregado a este Estudio Jur¡dico para su cobro judicial.         ")
   ?
   ? nNegrita("                                              Recordamosle a Ud que la falta")
   ?
   ? nNegrita("     de pago de una sola de las cuotas pactadas del citado cr‚dito  autoriza")
   ?
   ? nNegrita("     la ejecuci¢n judicial de la totalidad del saldo adeudado  con  m s  los")
   ?
   ? nNegrita("     intereses punitorios y/o compensatorios  convenidos;  haciendo  caducar")
   ?
   ? nNegrita("     todos los plazos acordados y exigible el total de la deuda como si fue-")
   ?
   ? nNegrita("     ra de plazo vencido.                                                   ")
   ?
   ? nNegrita("                                              Por lo tanto se  solicita  que")
   ?
   ? nNegrita("     dentro del termino de 48 hs. de recibida la presente, concurra a  nues-")
   ?
   ? nNegrita("     tras oficinas sita en la calle Av.Olmos 20 S.S. a los efectos de  poder")
   ?
   ? nNegrita("     regularizar la deuda con sus intereses y gastos con un plan de  pago  a")
   ?
   ? nNegrita("     convenir mas la suma de $100 en concepto de honorarios profesionales.")
   ?
   ? nNegrita("     Bajo apercibimiento de proceder sin m s tramite a la acci¢n judicial de")
   ?
   ? nNegrita("     embargo de haberes o remate p£blico de sus bienes, con el agravante  de")
   ?
   ? nNegrita("     incrementar significativamente los gastos y honorarios  por  iniciaci¢n")
   ?
   ? nNegrita("     de juicio.                                                             ")
   ?
   ? nNegrita("                                              Si hubiese regularizado su si-")
   ?
   ? nNegrita("     tuaci¢n, haga caso omiso de la presente.                               ")
   ?
   ? nNegrita("                                              Importante: le informamos  que")
   ?
   ? nNegrita('     sus datos se encuentran incorporados al Sistema de Morosos "SEVEN".     ')
   ?
   ?
   ? nNegrita("                                                     ABOGADO                ")
case AllTrim(tipoop)=="T"
   if gar>0
      ? nNegrita("     Sr/a. garante de tarjeta de referencia:")
   else
      ? nNegrita("     Sr/a. titular de tarjeta de referencia:")
   endif
   ?
   ? nNegrita("                                       La tarjeta FACIL CARD  de  referencia")
   ?
   ? nNegrita("     ha sido entregada a este Estudio Jur¡dico para su cobro judicial.      ")
   ?
   ? nNegrita("                                       Recordamosle a Ud. que  se  encuentra")
   ?
   ? nNegrita("     adeudado su saldo de tarjeta FACIL CARD de Referencia.                 ")
   ?
   ? nNegrita("                                              Por lo tanto se  solicita  que")
   ?
   ? nNegrita("     dentro del termino de 48 hs. de recibida la presente, concurra a  nues-")
   ?
   ? nNegrita("     tras oficinas sita en la calle Av.Olmos 20 S.S. a los efectos de  poder")
   ?
   ? nNegrita("     regularizar la deuda con sus intereses y gastos con un plan de  pago  a")
   ?
   ? nNegrita("     convenir mas la suma de $100 en concepto de honorarios profesionales.")
   ?
   ? nNegrita("     Bajo apercibimiento de proceder sin m s tramite a la acci¢n judicial de")
   ?
   ? nNegrita("     embargo de haberes o remate p£blico de sus bienes, con el agravante  de")
   ?
   ? nNegrita("     incrementar significativamente los gastos y honorarios  por  iniciaci¢n")
   ?
   ? nNegrita("     de juicio.                                                             ")
   ?
   ? nNegrita("                                              Si hubiese regularizado su si-")
   ?
   ? nNegrita("     tuaci¢n, haga caso omiso de la presente.                               ")
   ?
   ? nNegrita("                                              Importante: le informamos  que")
   ?
   ? nNegrita('     sus datos se encuentran incorporados al Sistema de Morosos "SEVEN".     ')
   ?
   ?
   ? nNegrita("                                                     ABOGADO                ")
otherwise
   ? nNegrita("     Sr/a. titular del cr‚dito y tarjeta de referencia:")
   ?
   ? nNegrita("                                              El cr‚dito  de  referencia  ha")
   ?
   ? nNegrita("     sido entregado a este Estudio Jur¡dico para su cobro judicial.         ")
   ?
   ? nNegrita("                                              Recordamosle a Ud que la falta")
   ?
   ? nNegrita("     de pago de una sola de las cuotas pactadas del citado cr‚dito  autoriza")
   ?
   ? nNegrita("     la ejecuci¢n judicial de la totalidad del saldo adeudado  con  m s  los")
   ?
   ? nNegrita("     intereses punitorios y/o compensatorios  convenidos;  haciendo  caducar")
   ?
   ? nNegrita("     todos los plazos acordados y haciendo exigible el total de la deuda co-")
   ?
   ? nNegrita("     mo si fuera de plazo vencido. Y se le comunica tambi¢n que se encuentra")
   ?
   ? nNegrita("     adeudado su saldo de tarjeta FACIL CARD de Referencia.                 ")
   ?
   ? nNegrita("                                              Por lo tanto se  solicita  que")
   ?
   ? nNegrita("     dentro del termino de 48 hs. de recibida la presente, concurra a  nues-")
   ?
   ? nNegrita("     tras oficinas sita en la calle Av.Olmos 20 S.S. a los efectos de  poder")
   ?
   ? nNegrita("     regularizar la deuda con sus intereses y gastos con un plan de  pago  a")
   ?
   ? nNegrita("     convenir mas la suma de $100 en concepto de honorarios profesionales.")
   ?
   ? nNegrita("     Bajo apercibimiento de proceder sin m s tramite a la acci¢n judicial de")
   ?
   ? nNegrita("     embargo de haberes o remate p£blico de sus bienes, con el agravante  de")
   ?
   ? nNegrita("     incrementar significativamente los gastos y honorarios  por  iniciaci¢n")
   ?
   ? nNegrita("     de juicio.                                                             ")
   ?
   ? nNegrita("                                              Si hubiese regularizado su si-")
   ?
   ? nNegrita("     tuaci¢n, haga caso omiso de la presente.                               ")
   ?
   ? nNegrita("                                              Importante: le informamos  que")
   ?
   ? nNegrita('     sus datos se encuentran incorporados al Sistema de Morosos "SEVEN".     ')
   ?
   ?
   ? nNegrita("                                                     ABOGADO                ")
endcase
eject
EndPrint()
Return


Function srsra()
Local rta:= " SeÃ±or/a: "
do case
case mae_cli->sexo=="F"
   rta:= " SeÃ±ora: "
case mae_cli->sexo=="M"
   rta:= " SeÃ±or: "
endcase
return rta

Procedure pCarta_TC(nCar,tipoop,cmora,tmora,gar,xdomi,auxgas,aCreditos)
local moramax:= max(cmora,tmora)
local taj:= .f.
ifnil(@auxgas,30)
xsaldo:= 0
if "T"$tipoop
   liquida->(ordSetFocus(2))
   liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
   liquida->(dbSkip(-1))
   liquida->(ordSetFocus(1))
   if liquida->Titular==tarjetas->titular
      xSaldo:=liquida->sald_act+liquida->dsald_act
      t1:= ""
      t2:= ""
      t3:= ""
      getnumlet(xSaldo,2,36,79,79," ",@t1,@t2,@t3,"")
   endif
   taj:= en_ajt(tarjetas->titular)
endif
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nNegrita(direcc+" - "+telef+"  Nø"+Str(nCar,10))
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
do case
case cmora>=3
   setTimes(.t.,24)
   ? "     DEPARTAMENTO PREJUDICIAL"
   setTimes(.f.)
case cmora==2
   setTimes(.t.,24)
   ? "     DEPARTAMENTO MOROSOS"
   setTimes(.f.)
endcase
? nNegrita("                                                  Nø"+Str(nCar,10))
if gar>0
   if "C"$tipoop
    
       ? Mae_Cli->(cmpreturn(gar,{|| srsra()+nombre},1,.f.))
       ? "",mae_cli->Domicilio
       ? "",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "",mae_cli->localidad
       ? " C.P.:",mae_cli->codpost,"                        REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nCar,mae_cli->codigo,"TCM",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   else
       ? Mae_Cli->(cmpreturn(gar,{|| srsra()+nombre},1,.f.))
       ? "",mae_cli->Domicilio
       ? "",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "",mae_cli->localidad
       ? " C.P.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"TCM","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
       ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(tarjetas->titular)+' '+Mae_Cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.)))
   endif
else
   if "C"$tipoop
       ? Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| srsra()+nombre},1,.f.))
       ? "",mae_cli->Domicilio
       ? "",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "",mae_cli->localidad
		ref:= ""
		if aCreditos<>nil
			for _c:= 1 to len(aCreditos)
				mae_cred->(dbgoto(aCreditos[_c]))
				ref+= mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
				if _c<len(aCreditos)
					ref+= "|"
				endif
			endfor
		else
			ref+= mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
		endif
       ? " C.P.:",mae_cli->codpost,"                        REF.CREDITO Nø",ref
		if aCreditos<>nil .and. len(aCreditos)>1
       		AddCarta(nCar,mae_cli->codigo,"TCM",ref,,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
		else
       		AddCarta(nCar,mae_cli->codigo,"TCM",mae_cred->codop,mae_cred->nrocred,if("T"$tipoop,tarjetas->titular,0),mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
		endif
       if "T"$tipoop
           ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       endif
   else
       ? Mae_Cli->(cmpreturn(tarjetas->titular,{|| srsra()+nombre},1,.f.))
       ? "",mae_cli->Domicilio
       ? "",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
       ? "",mae_cli->localidad
       ? " C.P.:",mae_cli->codpost
       ? "                               REF.TARJETA FACIL CARD Nø",tarjetas->ntarj
       AddCarta(nCar,mae_cli->codigo,"TCM","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
   endif
endif
?
?
setTimes(.t.,32)
? "                AVISO DE DEUDA"
setTimes(.f.)
?
?
do case
case tipoop=="C"
   if gar>0
      ? nNegrita("     Sr/a. garante del cr‚dito de referencia:")
   else
      ? nNegrita("     Sr/a. titular del cr‚dito de referencia:")
   endif
case tipoop=="T"
   if gar>0
      ? nNegrita("     Sr/a. garante de tarjeta de cr‚dito de referencia:")
   else
      ? nNegrita("     Sr/a. titular de tarjeta de cr‚dito de referencia:")
   endif
otherwise
   if gar>0
      ? nNegrita("     Sr/a. garante del cr‚dito y tarjeta de referencia:")
   else
      ? nNegrita("     Sr/a. titular del cr‚dito y tarjeta de referencia:")
   endif
endcase
?
?
? nNegrita("            Se comunica a Usted, que se encuentra pendientes de pago cuotas")
?
do case
case tipoop=="C"
   ? nNegrita("     de su credito.")
case tipoop=="T"
   ? nNegrita("     de su tarjeta de credito.")
otherwise
   ? nNegrita("     de su cr‚dito y tarjeta de credito.")
endcase
?
? nNegrita("            Ante tal situaci¢n le comunicamos que de persistir la falta  de")
?
? nNegrita("     pago se le informar  su morosidad ante el SEVEN y VERAZ, como as¡ tam-")
?
? nNegrita("     bi¢n se incorporar  dicha deuda a situaci¢n EXTRAJUDICIAL,  con  cargo")
?
? nNegrita("     de $"+str(auxgas,3)+" por gesti¢n administrativa.")
?
? nNegrita("            Por tal motivo solicitamos tenga a bien  regularizar  la  misma")
?
? nNegrita("     dentro de las 48 hs de recibida la presente.")
?
? nNegrita("            Por mayor informaci¢n solicitarla al TE 351-5551330.")
?
? nNegrita("            Si hubiese regularizado su situaci¢n, haga caso  omiso  de  la")
?
? nNegrita("     presente.")
?
? nNegrita("            Sin otro particular saludamosle muy atte..")
?
?
? nNegrita("                                                "+empresa)
eject
Return



***********************
function carta_indep()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("CARTAS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xMora:= mMora:= 0
Cod:='   '
Cre:= 0
tCarta:= "  "
nRecu(9,01,13,70)
@10,02 Say "Codigo:      Cr‚dito: "
@10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
@10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
@12,02 Say "Destino: [T]rabajo/[D]omicilio/[G]arante" Get tCarta Picture "!!" Valid tCarta$"^T ^D ^G ^GT^"
Read
if LastKey()==27
   Restore Screen From Scr
   Return
endif
if mae_cred->propio$NOPROPIO
   Error("Credito no pertenece a la firma")
   Restore Screen From Scr
   Return
endif
if tcarta$"^G ^GT^"
   if mae_Cred->codgara<>0 .and. mae_Cred->codgara<>mae_Cred->codsolic .and. mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
      if tcarta=="G "
         if mae_cli->nomandardo
            error("NO MANDAR CARTA","A ESTE CLIENTE AL DOMICILIO")
            Restore Screen From Scr
            Return
         endif
      else
         if mae_cli->nomandartr
            error("NO MANDAR CARTA","A ESTE CLIENTE AL TRABAJO")
            Restore Screen From Scr
            Return
         endif
      endi
   else
      Error("Credito no tiene garante")
      Restore Screen From Scr
      Return
   endif
else
   if mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
      if tcarta=="D "
         if mae_cli->nomandardo
            error("NO MANDAR CARTA","A ESTE CLIENTE AL DOMICILIO")
            Restore Screen From Scr
            Return
         endif
      else
         if mae_cli->nomandartr
            error("NO MANDAR CARTA","A ESTE CLIENTE AL TRABAJO")
            Restore Screen From Scr
            Return
         endif
      endi
   else
      Error("Error en base de datos de clientes")
      Restore Screen From Scr
      Return
   endif
endif
if lastkey()==27 .or. confirm("Confirma carga de cartas de mora?",{"No","Si"})!=2
   Restore Screen From Scr
   return
endif
mMora:= GetMora()
Start_TTS()
do case
case mMora==1
   xmc:= mae_oper->impCarta
case mMora==2
   xmc:= mae_oper->impCarta2
case mMora>=3
   xmc:= mae_oper->impCarta3
endcase

param->(nrlock())
ncarta:= param->numcarta+1
param->numcarta:= ncarta
param->(dbunlock())
param->(dbcommit())
Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
Cartas->(ndbAppend())
Replace Cartas->nroCred with mae_cred->nroCred
Replace Cartas->codop   with mae_cred->codop
Replace Cartas->mora    with mMora
Replace Cartas->fecha   with myDate()
Replace Cartas->UserId  with n_UserId()
Replace Cartas->numCarta with ncarta
Replace Cartas->montocarta with xmc
Cartas->(ndbunlock())
mae_cred->(nRLock())
if mae_cred->codop=="RM "
   mae_cred->(addmoviRM(codop,nrocred,0,xmc,"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
endif
Replace mae_cred->Gastos with mae_cred->Gastos+xmc
mae_cred->(ndbunlock())
End_TTS()
StartPrint(,1)
do case
   case Cartas->mora==1
      pCarta1(allTrim(tCarta),cartas->numcarta)
   case Cartas->mora==2
      pCarta2(allTrim(tCarta),cartas->mora,cartas->numcarta)
   case Cartas->mora==3
      pCarta3(allTrim(tCarta),cartas->mora,cartas->numcarta)
   OtherWise
      pCarta3(allTrim(tCarta),cartas->mora,cartas->numcarta)
endCase
EndPrint()
Restore Screen From Scr
Return


*********************
function cartas()
// cartas mora 1, 2 y 3 para prestamos personales
local cOk:=  .t.,f:= myDate(),mMora:= 0,xMora:= 0,xCod:= "   "
if !n_Login()
   Return
endif
if !Autorizado("CARTAS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xm:= " "
xCSP:= " "
xFEJ1:= ctod("")
xFEJ2:= ctod("")
xjubi:= " "
nRecu(9,9,17,50)
@ 10,10 Say "[A]ctivos/[E]xtraJudi.:" Get xM Picture "!" valid xm$"AE"
@ 11,10 Say "Cartas de mora:" Get xMora Picture "9" valid Rangos(xMora,1,3)
@ 12,10 Say "Codigo (nada -> total):" Get xCod Picture "@!" valid Empty(xCod) .or. ayucodoper(xCod)
@ 13,10 Say "Alguna vez pago algo? [S/N/T]:" Get xCSP Picture "!" valid xCSP$"SNT"
@ 14,10 Say "Fecha ExtraJudicial Desde:" Get xFEJ1 when xm=="E"
@ 15,10 Say "                    Hasta:" Get xFEJ2 when xm=="E" valid xFEJ2>=xFEJ1
@ 16,10 Say "jubilados (S/N/T)" Get xjubi Picture "!" valid xjubi$"SNT"
Read
if lastkey()==27 .or. confirm("Confirma carga de cartas de mora?",{"No","Si"})!=2
   return
endif             
idp:= addproceso("CARGO CARTAS CREDITO",;
                 if(xM=="A","ACTIVOS","EXTRAJUDICIAL")+;
		 "-MORA:"+str(xMora,1)+;
		 "-"+alltrim(xCod)+;
		 "-"+mif(xCSP,{{"S","CON ALGUN PAGO"},{"N","NUNCA PAGO"},{"T",""}})+;
		 "-"+if(!empty(xFEJ1),dtoc(xFEJ1)+" "+dtoc(xFEJ2),"")+; 
		 "-"+mif(xjubi,{{"S","JUBILADOS"},{"N","NO JUBILADOS"},{"T",""}}))
if !empty(xFEJ1)
   select caj_cred
   set filter to fecha>=xFEJ1 .and. fecha<=xFEJ2
endif
caj_cred->(dbGotop())
mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
if !empty(xcod)
   mae_Cred->(dbSeek(xcod,.f.))
   caj_cred->(dbSeek(xcod,.f.))
endif
if xm=="E"
   mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
endif
while mae_cred->(!eof() .and. if(empty(xcod),.t.,mae_Cred->codop==xCod))
   if !mae_cred->propio$NOPROPIO .and. !"^"+alltrim(mae_cred->codop)+"^"$"^NH^NP^"
      if !empty(xCod)
         ok:= mae_cred->codop==xCod
      else
         ok:= .t.
      endif
      if ok
         if xjubi<>"T"
            Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))

            if xjubi=="S"
               ok:= mae_oper->jubilado //mae_cred->codop=="V  "
            else
               ok:= !mae_oper->jubilado //mae_cred->codop<>"V  "
            endif
            if !ok
               Say(mae_cred->(codop+Str(nroCred)),maxRow(),1)
               if xm=="E"
                  caj_cred->(dbSkip())
                  mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
               else
                  mae_cred->(dbSkip())
               endif
               loop
            endif
         endif
         if Promesa(mae_Cred->codsolic)
            ok:= .f.
         endif
         if xm=="E"
            xaj:= .t.
            if !((caj_cred->abogado==0 .or. caj_cred->abogado==4 .or. caj_cred->abogado==5) .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3) .and. empty(caj_cred->fec4))
               ok:= .f.
            endif
         else
            xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
            if xaj
               ok:= .f.
            endif
         endif
      else
         Say(mae_cred->(codop+Str(nroCred)),maxRow(),1)
         if xm=="E"
            caj_cred->(dbSkip())
            mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
         else
            mae_cred->(dbSkip())
         endif
         loop
      endif
   else
      ok:= .f.
   endif
   mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
   if !empty(mae_cli->fecdef)
      ok:= .f.
   endif
   xsalcta:= 0
   if ok .and. if(xm=="A",mandoCarta(f,@mMora,xMora,@xsalcta,xCSP),jmandoCarta(f,@mMora,xMora,@xsalcta,xCSP))
      Start_TTS()
      Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
      ok:= .f.
      if empty(xcod)
         ok:= !(mae_oper->mutual .and. mae_cred->mutual!="N")
      else
         ok:= .t.
      endif
      if ok
         congasto:= .t.
         ncarta:=0
         if carblue->(cmpreturn(DTOS(myDate())+mae_cred->(STR(CODSOLIC)),,1,.f.))
            ncarta:= carblue->nrocarta
            congasto:= .f.
         endif
		 //ver si tiene carta con otro credito
		 if ncarta==0
			ncarta:= GetCartaCred(mae_cred->codsolic)
		 endif
         if ncarta==0
            param->(nrlock())
            ncarta:= param->numcarta+1
            param->numcarta:= ncarta
            param->(dbunlock())
            param->(dbcommit())
         endif
         do case
         case mMora==1
    	    xmc:= mae_oper->impCarta
    	 case mMora==2
    	    xmc:= mae_oper->impCarta2
    	 case mMora>=3
    	    xmc:= mae_oper->impCarta3
    	 endcase
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
         Cartas->(ndbAppend())
         Replace Cartas->nroCred  with mae_cred->nroCred
         Replace Cartas->codop    with mae_cred->codop
         Replace Cartas->mora     with mMora
         Replace Cartas->saldocta with xsalcta
         Replace Cartas->fecha    with myDate()
         Replace Cartas->UserId   with n_UserId()
         Replace Cartas->numCarta with ncarta
         Replace Cartas->nmds     with mae_cli->nomandardo
         Replace Cartas->nmts     with mae_cli->nomandartr
         if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic .and. mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
            Replace Cartas->nmdg     with mae_cli->nomandardo
            Replace Cartas->nmtg     with mae_cli->nomandartr
         endif
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
	 
         if congasto //xM=="A" .and. congasto //modificado el 12/03/2014
            xxcant:= 0
            if !Cartas->nmds
               xxcant:= 1
            endif
            if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic
               if !Cartas->nmdg
                  xxcant++
               endif
            endif
            if xxcant>0
               mae_cred->(nRLock())
		       if mae_cred->codop=="RM "
                  mae_cred->(addmoviRM(codop,nrocred,0,(xmc*xxcant),"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
		       endif	
               Replace mae_cred->Gastos with mae_cred->Gastos+(xmc*xxcant)
               Replace Cartas->montocarta with (xmc*xxcant)
               mae_cred->(ndbunlock())
            endif
            Cartas->(ndbunlock())
         endif
      endif
      End_TTS()
   endif
   Say(mae_cred->(codop+Str(nroCred)),maxRow(),1)
   if xm=="E"
      caj_cred->(dbSkip())
      mae_cred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
   else
      mae_cred->(dbSkip())
   endif
endDo
if !empty(xFEJ1)
   select caj_cred
   set filter to
endif
mae_cred->(ordSetFocus(1))
endproceso()
return nil

function GetCartaCred(d)
//busco si tengo otra carta de credito para este dni
local rta:= 0
local rn:= mae_cred->(recno())
local or:= mae_cred->(indexord())
local crn:= cartas->(recno())
local cor:= cartas->(indexord())
//cartas1 dtos(fecha)+codop+str(nrocred)
cartas->(dbsetorder(1))
mae_cred->(dbsetorder(1))
if mae_cred->(dbseek(d,.f.))
	while mae_cred->(!eof() .and. codsolic==d)
		if cartas->(dbseek(dtos(mydate())+mae_cred->(codop+str(nrocred)),.f.))
			rta:= cartas->numcarta
			exit
		endif
		mae_cred->(dbskip())
	enddo
endif
cartas->(dbsetorder(cor))
cartas->(dbgoto(crn))
mae_cred->(dbsetorder(or))
mae_cred->(dbgoto(rn))
Return rta

Function Promesa(x)
local rta:= .f.
promesas->(dbSetOrder(1))
promesas->(dbSeek(str(x,8),.f.))
while promesas->(!Eof() .and. codigo==x)
   if promesas->fecpago>=myDate() .and. Empty(promesas->Recibo)
      rta:= .t.
   endif
   promesas->(dbSkip())
enddo
Return rta

**********************************
Function MandoCarta(f,mm,mmm,xsalcta,xCSP)
* Determina si mando carta o no
*
* si en el mes ya tuvo carta no mando otra
local rta:= .f.,cta,saldocuot,punitaux
   cartas->(dbSetOrder(2))
   if cartas->(dbSeek(mae_cred->(LEFT(DTOS(myDate()),6)+CODOP+STR(NROCRED)),.f.))
      cartas->(dbSetOrder(1))
      //carta ya enviada
      rta:= .f.
      return rta
   endif
   cartas->(dbSetOrder(1))
   ifnil(@xCSP,"T")
   mm:= getmora()
   if if(mmm==3,mm>=3,mm==mmm)
      cta:= nPrimCuotAdeu()
      if cta==1 .and. mmm==1 .and. mae_cred->impcuota<=100
         rta := .f.
         return rta
      endif
      saldoCuot:= SaldoCuota(cta)
      punitAux:= saldocuot*Punitorios(cta,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
      if mm<=3
         rta:= saldocuot+punitAux >= param->(fieldGet(fieldPos("mincarta"+AllTrim(Str(mm)))))
      else
         rta:= saldocuot+punitAux >= 0
      endif
      xsalcta:= saldoCuot+punitAux
      if rta
         do case
         case xCSP=="S"
            rta:= RegPagos()
         case xCSP=="N"
            rta:= !RegPagos()
         case xCSP=="T"
         endcase
      endif
      if rta
         rta:= !pago_mes(myDate(),mm)
      endif
   endif
Return rta

**********************************
Function jMandoCarta(f,mm,mmm,xsalcta,xCSP)
* Determina si mando carta o no
*
* si en el mes ya tuvo carta no mando otra
local rta:= .f.,cta,saldocuot,punitaux
   cartas->(dbSetOrder(2))
   if cartas->(dbSeek(mae_cred->(LEFT(DTOS(myDate()),6)+CODOP+STR(NROCRED)),.f.))
      cartas->(dbSetOrder(1))
      //carta ya enviada
      rta:= .f.
      return rta
   endif
   cartas->(dbSetOrder(1))
   mm:= getmora()
///////////////////// aÃ±adido el 5/03/15 pedido por matilde
               //veo si esta en mora con la moratoria
		nMora:= mm
               mvto:= ctod("")
               mfec:= moracred->fecha
               msaldoven:= 0
               mctavenc:= 0
               moramora:= 0
               rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.t.)
               if rtamorato[1] .and. rtaMorato[7]=="C"
                  //esta en moratoria
                  For i:= 1 to len(rtaMorato[12])
                     if rtaMorato[12,i,2]<myDate() .and. rtaMorato[12,i,3]>0
                        if empty(mvto)
                           mvto:= rtaMorato[12,i,2]
                        endif
                        msaldoven+= rtaMorato[12,i,1]
                        mctavenc++
                     endif
                  EndFor
               endif
               if !empty(mvto)
                  //tiene una moratoria atrazada
                  moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
                  if day(mvto)<day(myDate())
                     moramora++
                  endif
               endif
               if rtamorato[1] .and. rtaMorato[7]=="C"
                  nMora:= min(nMora,moramora)
               endif
		mm:= nMora
               //fin de mora de moratoria
/////////////////////
   if (mmm<3 .and.  mm==mmm) .or. (mmm==3 .and. mm>=mmm)
      cta:= nPrimCuotAdeu()
      saldoCuot:= SaldoCuota(cta)
      punitAux:= saldocuot*Punitorios(cta,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
      rta:= saldocuot+punitAux>=1 //param->(fieldGet(fieldPos("mincarta"+AllTrim(Str(mm)))))
      xsalcta:= saldoCuot+punitAux
      if rta
         do case
         case xCSP=="S"
            rta:= RegPagos()
         case xCSP=="N"
            rta:= !RegPagos()
         case xCSP=="T"
         endcase
      endif
      if rta
         rta:= !pago_mes(myDate(),mm)
      endif
   endif
Return rta

**********************************
Function MMandoCarta(f,mm,mmm,xsalcta,xCSP)
* Determina si mando carta o no
*
* si en el mes ya tuvo carta no mando otra
local rta:= .f.,cta,saldocuot,punitaux
   cartas->(dbSetOrder(2))
   if cartas->(dbSeek(mae_cred->(LEFT(DTOS(myDate()),6)+CODOP+STR(NROCRED)),.f.))
      cartas->(dbSetOrder(1))
      //carta ya enviada
      rta:= .f.
      return rta
   endif
   cartas->(dbSetOrder(1))
   ifnil(@xCSP,"T")
   mm:= getmora()
   if if(mmm==3,mm>=3,mm==mmm)
      rta:= .t.
      cta:= nPrimCuotAdeu()
      saldoCuot:= SaldoCuota(cta)
      punitAux:= saldocuot*Punitorios(cta,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
      xsalcta:= saldoCuot+punitAux
      if rta
         do case
         case xCSP=="S"
            rta:= RegPagos()
         case xCSP=="N"
            rta:= !RegPagos()
         case xCSP=="T"
         endcase
      endif
   endif
Return rta


Function Pago_Mes(fecdia,mm)
local rta:= .f.
limfec:= fecdia-31 //fstday(fstday(fecdia)-1)+10 //dia 11 del mes anterior 13/9/2000
cta_cte->(ordSetFocus(1))
if cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED,10)),.f.))
   while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      if cta_cte->codint==2 .and. cta_cte->fecmov>=limfec
         rta:= .t.
         exit
      endif
      cta_cte->(dbSkip())
   enddo
endif
if !rta
   if mm<3
      //si es mora 3 no interesa si pago la tarjeta
      //ver si pago la tarjeta
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(mae_cred->codsolic,8)+dtos(limfec),.t.))
      While cta_tarj->(!Eof() .and. cta_tarj->titular == mae_cred->codsolic)
        if cta_tarj->codint == 2
           rta:= .t.
           exit
        endif
        cta_tarj->(dbSkip())
      Enddo
   endif
endif
return rta

Function RegPagos()
local rta:= .f.
cta_cte->(ordSetFocus(1))
if cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED,10)),.f.))
   while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      if cta_cte->codint==2
         rta:= .t.
         exit
      endif
      cta_cte->(dbSkip())
   enddo
endif
return rta


function Cartas_II()
local f:= myDate(),scr:= SaveScreen(),nMora:= 0
if !n_Login()
   Return
endif
if !Autorizado("CARTAS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   xm:= " "
   xncd:= xnch:= 0
   nRecu(10,10,16,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   @ 12,11 Say "Mora: (0 -> total)" Color nGetColor(6) Get nMora Picture "9" valid nMora>=0
   @ 13,10 Say "[A]ctivos/[E]xtraJudi.:" Get xM Picture "!" valid xm$"AE"
   @ 14,10 Say "Numero de Carta Desde:" Get xNCD Picture "9999999999" valid xNCD>=0
   @ 15,10 Say "                Hasta:" Get xNCH Picture "9999999999" valid xNCH>=0
   Read
   if lastkey()==27
      exit
   endif
   StartPrint(,1)
   Select Cartas
   Cartas->(ordSetFocus(1))
   Cartas->(cmpReturn(dtos(f),,1,.f.))
   tmpntx:= getnomdbfaux("car",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on numcarta to (tmpntx) while dtos(fecha)==&auxi.
   While Cartas->(!Eof() .and. fecha==f)
      xok:= .t.
      if xncd>0
         xok:= cartas->numcarta>=xncd
      endif
      if xok
         if xnch>0
            xok:= cartas->numcarta<=xnch
         endif
      endif
      if xok
         mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
         xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
         ok:= .f.
         if xm=="E"
            if xaj
               ok:= .t.
            endif
         else
            if !xaj
               ok:= .t.
            endif
         endif
         if ok
            do case
               case mae_cred->codop$"^G  ^G2 ^"
                  if !cartas->nmds
                     pCartaM(,cartas->numcarta)
                  endif
               case Cartas->mora==1 .and. (nMora==1 .or. nMora==0)
                  if !cartas->nmds
                     pCarta1(,cartas->numcarta)
                  endif
                  if mae_cred->Codgara>0
                     if !cartas->nmdg
                        pCarta1("G",cartas->numcarta)
                     endif
                  endif
               case Cartas->mora==2 .and. (nMora==2 .or. nMora==0)
                  if !cartas->nmds
                     pCarta2(,cartas->mora,cartas->numcarta)
                  endif
                  if mae_cred->Codgara>0
                     if !cartas->nmdg
                        pCarta2("G",cartas->mora,cartas->numcarta)
                     endif
                  endif
               case Cartas->mora==3 .and. (nMora==3 .or. nMora==0)
                  if !cartas->nmds
                     pCarta3(,cartas->mora,cartas->numcarta)
                  endif
                  if mae_cred->Codgara>0
                     if !cartas->nmdg
                        pCarta3("G",cartas->mora,cartas->numcarta)
                     endif
                  endif
               case Cartas->mora==nMora .or. nMora==0
                  if !cartas->nmds
                     pCarta3(,cartas->mora,cartas->numcarta)
                  endif
                  if mae_cred->Codgara>0
                     if !cartas->nmdg
                        pCarta3("G",cartas->mora,cartas->numcarta)
                     endif
                  endif
            endCase
         endif
      endif
      Cartas->(dbSkip())
   EndDo
   EndPrint()
   Cartas->(nuse())
   fErase(tmpntx)
enddo
Restore Screen From Scr
Return

function BorroCartas_II()
local f:= myDate(),scr:= SaveScreen()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma anulaci¢n de cartas de mora 1,2 y 3?",{"No","Si"})!=2
   return
endif
while .t.
   xm:= "A"
   nRecu(10,10,13,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   @ 15,14 Say "ANULA CARTAS DE MORA DE CREDITOS" Color nGetColor(6)
   Read
   if lastkey()==27
      exit
   endif
   idp:= addproceso("ANULA CARTAS MORA CR","FECHA DE EMISION DE CARTAS "+dtoc(f))
   Cartas->(ordSetFocus(1))
   Cartas->(cmpReturn(dtos(f),,1,.f.))
   While Cartas->(!Eof() .and. fecha==f)
      mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
      if .t. //pago_mes(myDate(),getmora())
         xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
	 /*
         ok:= .f.
         if !xaj
            ok:= .t.
         endif
	 */
	 ok:= .t.
         if ok
            Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
            xxcant:= 0
            if !Cartas->nmds
               xxcant:= 1
            endif
            if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic
               if !Cartas->nmdg
                  xxcant++
               endif
            endif
            if mae_cred->Gastos>=cartas->montocarta
               Start_TTS()
               mae_Cred->(nRLock())
               if mae_cred->codop=="RM "
	          mae_cred->(addmoviRM(codop,nrocred,(cartas->montocarta),0,"ANULA GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
	       endif	
               Replace mae_cred->Gastos with mae_cred->Gastos-cartas->montocarta
               mae_cred->(ndbunlock())
               mae_cred->(dbCommit())
               cartas->(nRLock())
               cartas->(dbDelete())
               cartas->(ndbunlock())
               cartas->(dbCommit())
               End_TTS()
            endif
         endif
      endif
      Cartas->(dbSkip())
      work()
   EndDo
   endproceso()
enddo
Restore Screen From Scr
Return

function BorroIndCartas()
local f:= myDate(),scr:= SaveScreen()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   xNro:= 0
   xCod:= "   "
   xm:= " "
   nRecu(10,10,13,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   @ 12,11 Say "[A]ctivos/[E]xtraJudi.:" Get xM Picture "!" valid xm$"AE"
   @ 13,11 Say "Credito:" Get xCod Picture "@!" valid !Empty(xCod)
   @ 13,40 Get xNro Picture "9999999999" valid !Empty(xNro)
   Read
   if lastkey()==27
      exit
   endif
   idp:= addproceso("ANULA CARTA INDIV.CR","FECHA DE EMISION DE CARTAS "+dtoc(f)+" CREDITO:"+xcod+str(xnro))
   Cartas->(ordSetFocus(1))
   Cartas->(cmpReturn(dtos(f)+xcod+STR(xnro,10),,1,.f.))
   While Cartas->(!Eof() .and. fecha==f .and. xcod == codop .and. xnro == nrocred)
      mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
      xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
      ok:= .f.
      if xm=="E"
         if xaj
            ok:= .t.
         endif
      else
         if !xaj
            ok:= .t.
         endif
      endif
      if ok
         Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
         if mae_cred->Gastos>=cartas->montocarta //xm=="E" .or. (xm=="A" .and. mae_cred->Gastos>=mae_oper->impCarta) //cambiado el 12/03/2014
            Start_TTS()
            //if xm=="A" //cambiado el 12/03/2014
               mae_Cred->(nRLock())
               if mae_cred->codop=="RM "
	          mae_cred->(addmoviRM(codop,nrocred,cartas->montocarta,0,"ANULA GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
	       endif	
               Replace mae_cred->Gastos with mae_cred->Gastos-cartas->montocarta
               mae_cred->(ndbunlock())
               mae_cred->(dbCommit())
            //endif
            cartas->(nRLock())
            cartas->(dbDelete())
            cartas->(ndbunlock())
            cartas->(dbCommit())
            End_TTS()
         endif
      endif
      Cartas->(dbSkip())
      work()
   EndDo
   endproceso()
enddo
Restore Screen From Scr
Return


function BorroBCartas_II()
local f:= myDate(),scr:= SaveScreen()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma anulaci¢n de cartas de Facil Card?",{"No","Si"})!=2
   return
endif
while .t.
   nRecu(10,10,12,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   @ 14,14 Say "ANULA CARTAS DE MORA DE Facil CARD" Color nGetColor(6)
   Read
   if lastkey()==27
      exit
   endif
   idp:= addproceso("ANULA CARTAS MORA FC","FECHA DE EMISION DE CARTAS "+dtoc(f))
   CarBlue->(ordSetFocus(1))
   CarBlue->(cmpReturn(dtos(f),,1,.f.))
   While CarBlue->(!Eof() .and. fecha==f)
      liquida->(ordSetFocus(2))
      liquida->(cmpReturn(str(CarBlue->titular+1,8),,2,.t.))
      liquida->(dbSkip(-1))
      if liquida->(!bof() .and. titular==CarBlue->titular .and. liquida->Cartas>liquida->CarCancel)
         Start_TTS()
         liquida->(nRLock())
         replace liquida->Cartas with liquida->Cartas-(liquida->Cartas-liquida->CarCancel)
         liquida->(ndbunlock())
         liquida->(dbCommit())
         cta_Tarj->(cmpReturn(carblue->(str(titular)+dtos(fecha)),,1,.f.))
         cta_tarj->(ordSetFocus(1))
         While cta_tarj->(!Eof() .and. cta_tarj->titular==carBlue->titular)
            if cta_tarj->codint==8
               // borra carta
               cta_Tarj->(nRLock())
               cta_Tarj->(dbDelete())
               cta_Tarj->(ndbunlock())
               cta_Tarj->(dbCommit())
            endif
            cta_tarj->(dbSkip())
         enddo
         imputarj->(cmpReturn(carblue->(str(titular)+dtos(fecha)),,1,.f.))
         imputarj->(ordSetFocus(1))
         While imputarj->(!Eof() .and. imputarj->titular==carBlue->titular)
            if imputarj->codint==8
               // borra carta
               impuTarj->(nRLock())
               impuTarj->(dbDelete())
               impuTarj->(ndbunlock())
               impuTarj->(dbCommit())
            endif
            imputarj->(dbSkip())
         enddo
         carBlue->(nRLock())
         carBlue->(dbDelete())
         carBlue->(ndbunlock())
         carBlue->(dbCommit())
         End_TTS()
      Endif
      liquida->(ordSetFocus(1))
      CarBlue->(dbSkip())
      work()
   EndDo
   endproceso()
enddo
Restore Screen From Scr
Return

function ListoCarCT()
local f:= myDate(),scr:= SaveScreen()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma listado de cartas de Creditos?",{"No","Si"})!=2
   return
endif
while .t.
   h:= 1
   nRecu(10,10,12,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   Read
   if lastkey()==27
      exit
   endif
   Select carseven
   dbsetorder(3)
   car1:= 0
   car2:= 0
   Select carblue
   Carblue->(ordSetFocus(1))
   Carblue->(cmpReturn(dtos(f),,1,.f.))
   btmpntx:= getnomdbfaux("blu",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on nrocarta to (btmpntx) while dtos(fecha)==&auxi.
   if !Eof()
      dbGoBottom()
      car2:= nrocarta
      dbGoTop()
      car1:= nrocarta
   endif
   Select cartas
   Cartas->(ordSetFocus(1))
   Cartas->(cmpReturn(dtos(f),,1,.f.))
   tmpntx:= getnomdbfaux("car",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on numcarta to (tmpntx) while dtos(fecha)==&auxi.
   if !Eof()
      dbGoBottom()
      if car2<numcarta
         car2:= numcarta
      endif
      dbGotop()
      if car1>numcarta .or. car1==0
         car1:= numcarta
      endif
   endif
   StartPrn(,1)
   for nCar:= car1 to car2
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Listado de cartas de mora de Creditos y Tarjetas  Hoja Nø",Str(h++,3)
         ? "*1 - CARTA NO ENVIADA AL SOLICITANTE"
         ? "*2 - CARTA NO ENVIADA AL GARANTE"
         ? "Nø CARTA   CREDITO     MORA SALDO AL DIA *1 *2   DNI      CLIENTE"
         ?
      endif
      if Cartas->(dbSeek(nCar,.f.))
         SetComp(.t.)
         ? Cartas->numcarta,PadR(alltrim(Cartas->codop)+"/"+alltrim(str(Cartas->nrocred)),10),Cartas->Mora,Cartas->SaldoCta
         mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
         if Cartas->nmds
            ?? " S"
         else
            ?? "  "
         endif
         if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic
            if Cartas->nmdg
               ?? " G"
            else
               ?? "  "
            endif
         else
            ?? "  "
         endif
         ?? "",mae_cli->codigo,mae_cli->nombre,""
         if cta_cte->(dbSeek(Cartas->(codop+str(nrocred)),.t.))
            ultpag:= ctod('')
            while cta_cte->(!eof()) .and. cta_cte->codop==cartas->codop .and. cta_cte->nrocred==cartas->nrocred
               if cta_cte->codint==2
                  if ultpag<cta_cte->fecalt
                     ultpag:= cta_cte->fecalt
                  endif
               endif
               cta_cte->(dbSkip())
            EndDo
            if ultpag>=f
               ?? " PAGO HOY"
            endif
         endif
         moracred->(cmpreturn(Cartas->(codop+Str(nroCred))+DTOS(myDate()),,1,.t.))
         if moracred->(codop+Str(nroCred))==Cartas->(codop+Str(nroCred))
            ? "   ^---- en moratoria"
         endif
         SetComp(.f.)
      endif
      if CarBlue->(dbSeek(nCar,.f.))
         SetComp(.t.)
         ? CarBlue->nrocarta,str(CarBlue->TITULAR,10),CarBlue->Mora,Space(10)
         if CarBlue->nmds
            ?? " S"
         else
            ?? "  "
         endif
         if CarBlue->nmdg
            ?? " G"
         else
            ?? "  "
         endif
         mae_cli->(cmpreturn(carblue->titular,,1,.f.))
         ?? "",mae_cli->codigo,mae_cli->nombre,""
         if cta_tarj->(dbSeek(Carblue->(str(titular)),.t.))
            ultpag:= ctod('')
            while cta_tarj->(!eof()) .and. cta_tarj->titular==carblue->titular
               if cta_tarj->codint==2
                  if ultpag<cta_tarj->fecalt
                     ultpag:= cta_tarj->fecalt
                  endif
               endif
               cta_tarj->(dbSkip())
            EndDo
            if ultpag>=f
               ?? " PAGO HOY"
            endif
         endif
         moratarj->(cmpreturn(CarBlue->(str(titular))+DTOS(myDate()),,1,.t.))
         if moratarj->(str(titular))==CarBlue->(str(titular))
            ? "   ^---- en moratoria"
         endif
         SetComp(.f.)
      endif
      if carseven->(dbSeek(str(ncar,10),.f.))
         ? "   ^---- notificacion seven "
         while carseven->(!Eof() .and. numcarta==ncar)
            ?? carseven->modo+"- "
            carseven->(dbskip())
         EndDo
      endif
   EndFor
   Cartas->(nuse())
   ferase(tmpntx)
   CarBlue->(nuse())
   ferase(btmpntx)
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

function ListoCartas()
local f:= myDate(),scr:= SaveScreen()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma listado de cartas de Creditos?",{"No","Si"})!=2
   return
endif
while .t.
   h:= 1
   nRecu(10,10,12,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   Read
   if lastkey()==27
      exit
   endif
   Select cartas
   Cartas->(ordSetFocus(1))
   Cartas->(cmpReturn(dtos(f),,1,.f.))
   tmpntx:= getnomdbfaux("car",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on numcarta to (tmpntx) while dtos(fecha)==&auxi.
   StartPrn(,1)
   While Cartas->(!Eof() .and. fecha==f)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Listado de cartas de mora de Creditos  Hoja Nø",Str(h++,3)
         ? "*1 - CARTA NO ENVIADA AL SOLICITANTE"
         ? "*2 - CARTA NO ENVIADA AL GARANTE"
         ? "Nø CARTA   CREDITO     MORA SALDO AL DIA *1 *2   CLIENTE"
         ?
      endif
      SetComp(.t.)
      ? Cartas->numcarta,Cartas->codop,Cartas->nrocred,Cartas->Mora,Cartas->SaldoCta
      mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
      mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
      if Cartas->nmds
         ?? " S"
      else
         ?? "  "
      endif
      if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic
         if Cartas->nmdg
            ?? " G"
         else
            ?? "  "
         endif
      endif
      ?? "",mae_cli->nombre,""
      if cta_cte->(dbSeek(Cartas->(codop+str(nrocred)),.t.))
         ultpag:= ctod('')
         while cta_cte->(!eof()) .and. cta_cte->codop==cartas->codop .and. cta_cte->nrocred==cartas->nrocred
            if cta_cte->codint==2
               if ultpag<cta_cte->fecalt
                  ultpag:= cta_cte->fecalt
               endif
            endif
            cta_cte->(dbSkip())
         EndDo
         if ultpag>=f
            ?? " PAGO HOY"
         endif
      endif
      SetComp(.f.)
      Cartas->(dbSkip())
   EndDo
   Cartas->(nuse())
   ferase(tmpntx)
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

function ListoBCartas()
local f:= myDate(),scr:= SaveScreen()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma listado de cartas de Facil Card?",{"No","Si"})!=2
   return
endif
while .t.
   h:= 1
   nRecu(10,10,12,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   Read
   if lastkey()==27
      exit
   endif
   Select carblue
   CarBlue->(ordSetFocus(1))
   CarBlue->(cmpReturn(dtos(f),,1,.f.))
   tmpntx:= getnomdbfaux("car",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on nrocarta to (tmpntx) while dtos(fecha)==&auxi.
   StartPrn(,1)
   While CarBlue->(!Eof() .and. fecha==f)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Listado de cartas de mora de Facil Card  Hoja Nø",Str(h++,3)
         ? "*1 - CARTA NO ENVIADA AL SOLICITANTE"
         ? "*2 - CARTA NO ENVIADA AL GARANTE"
         ? "DNI     CLIENTE                           MORA CARTA *1 *2"
         ?
      endif
      ? CarBlue->TITULAR,Mae_Cli->(cmpreturn(CarBlue->TITULAR,{|| nombre},1,.f.)),CarBlue->Mora,CarBlue->nrocarta
      if CarBlue->nmds
         ?? " S"
      else
         ?? "  "
      endif
      if CarBlue->nmdg
         ?? " G"
      else
         ?? "  "
      endif
      if cta_tarj->(dbSeek(Carblue->(str(titular)),.t.))
         ultpag:= ctod('')
         while cta_tarj->(!eof()) .and. cta_tarj->titular==carblue->titular
            if cta_tarj->codint==2
               if ultpag<cta_tarj->fecalt
                  ultpag:= cta_tarj->fecalt
               endif
            endif
            cta_tarj->(dbSkip())
         EndDo
         if ultpag>=f
            ?? " PAGO HOY"
         endif
      endif
      CarBlue->(dbSkip())
   EndDo
   CarBlue->(nuse())
   fErase(tmpntx)
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

function pCartaM(tCarta,nc)
ifnil(@tCarta,"D")
pca:= PrimCuotAdeu()
r1:= ""
r2:= ""
r3:= ""
x1:= ""
x2:= ""
x3:= ""
getnumlet(pca,2,20,20,20," ",@r1,@r2,@r3,"")
getnumlet(mae_cred->impcuota,2,70,70,70," ",@x1,@x2,@x3,"")
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
?
? nComprime("Nø"+Str(nc,10))
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
do case
   case tCarta=="D"
      ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
      ? "DOMICILIO:",mae_cli->Domicilio
      ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
      ? "                     *** MUTUAL DEL SERVICIO PENITENCIARIO DE CORDOBA ***"
   case tCarta=="T"
      ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
      ? "DOMICILIO:",mae_cli->Domicilio
      ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
      ?
   case tCarta=="G"
      ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.))
      ? "DOMICILIO:",mae_cli->Domicilio
      ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
      ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   case tCarta=="GT"
      ? "SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.)),"  ULTIMO AVISO ANTES DE "
      if mae_Cred->empregar!=0
         empresas->(cmpReturn(mae_cred->empregar,,1,.f.))
         ? "   EMPRESA..:",empresas->nombre
         ? "   DOMICILIO:",empresas->domicilio
         ? "   BARRIO...:",Barrios(empresas->barrio)
         ? "   COD.POST.:",empresas->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         ? "                          ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
         ? "   LOCALIDAD:",empresas->localidad
      else
         ? "EMPRESA..:",mae_cli->TRAB
         ? "DIRECCION:",mae_cli->DIRT
         ? "COD.POST.:",mae_cli->CODT,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         ? "                          ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
      endif
endcase
?
?
?
?
? nNegrita("El motivo de la presente es hacerle conocer, que nos esta adeudando a la fecha")
?
? nNegrita("la Cuota Nø "+Str(pca,2)+" ("+AllTrim(r1)+"), por un importe de $ "+str(mae_cred->impcuota))
?
? nNegrita("("+allTrim(x1))
if !empty(x2)
   ?
   ? nNegrita(allTrim(x2))
   if !empty(x3)
      ?
      ? nNegrita(allTrim(x3))
   endif
endif
?? nNegrita(")")
?
? nNegrita("mas los correspondientes gastos por recargos de punitorios.")
?
? nNegrita("Ante lo expuesto solicitamos que en el t‚rmino de 48 hs. de recibida la")
?
? nNegrita("presente, pase por nuestra oficina a los efectos de regularizar su situaci¢n.")
?
? nNegrita("Le recordamos que esta empresa se encuentra adherida al Servicio Informativo")
?
? nNegrita("de Morosos del SEVEN.")
?
?
?
?
?
? nNegrita("                           Sin otro particular Saluda muy atte.")
Eject
return nil

function pCarta1(tCarta,nc)
ifnil(@tCarta,"D")
pca:= PrimCuotAdeu()
r1:= ""
r2:= ""
r3:= ""
x1:= ""
x2:= ""
x3:= ""
getnumlet(pca,2,20,20,20," ",@r1,@r2,@r3,"")
getnumlet(mae_cred->impcuota,2,70,70,70," ",@x1,@x2,@x3,"")
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
?
? nComprime("Nø"+Str(nc,10))
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
do case
   case tCarta=="D"
      ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
      ? "DOMICILIO:",mae_cli->Domicilio
      ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nc,mae_cli->codigo,"MORA1",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
      ?
   case tCarta=="T"
      ? "SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)),"  ULTIMO AVISO ANTES DE "
      if mae_Cred->emprecod!=0
         empresas->(cmpReturn(mae_cred->emprecod,,1,.f.))
         ? "   EMPRESA..:",empresas->nombre
         ? "   DOMICILIO:",empresas->domicilio
         ? "   BARRIO...:",Barrios(empresas->barrio)
         ? "   COD.POST.:",empresas->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         ? "   LOCALIDAD:",empresas->localidad
         AddCarta(nc,mae_cli->codigo,"MORA1",mae_cred->codop,mae_cred->nrocred,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"LEGAL","CARTA DE MORA AL TRABAJO")
      else
         ? "EMPRESA..:",mae_cli->TRAB
         ? "DIRECCION:",mae_cli->DIRT
         ?
         ? "COD.POST.:",mae_cli->CODT,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA1",mae_cred->codop,mae_cred->nrocred,0,mae_cli->DIRT,0,mae_cli->codt,"",mae_cli->TRAB,0,"LEGAL","CARTA DE MORA AL TRABAJO")
      endif
   case tCarta=="G"
      ? "SE¥OR/A..:",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.))
      ? "DOMICILIO:",mae_cli->Domicilio
      ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
       AddCarta(nc,mae_cli->codigo,"MORA1",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
      ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   case tCarta=="GT"
      ? "SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.)),"  ULTIMO AVISO ANTES DE "
      if mae_Cred->empregar!=0
         empresas->(cmpReturn(mae_cred->empregar,,1,.f.))
         ? "   EMPRESA..:",empresas->nombre
         ? "   DOMICILIO:",empresas->domicilio
         ? "   BARRIO...:",Barrios(empresas->barrio)
         ? "   COD.POST.:",empresas->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA1",mae_cred->codop,mae_cred->nrocred,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"LEGAL","CARTA DE MORA AL TRABAJO")
         ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
         ? "   LOCALIDAD:",empresas->localidad
      else
         ? "EMPRESA..:",mae_cli->TRAB
         ? "DIRECCION:",mae_cli->DIRT
         ?
         ? "COD.POST.:",mae_cli->CODT,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA1",mae_cred->codop,mae_cred->nrocred,0,mae_cli->DIRT,0,mae_cli->codt,"",mae_cli->TRAB,0,"LEGAL","CARTA DE MORA AL TRABAJO")
         ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
      endif
endcase
if mae_cred->PROPIO==' '
   //credito de facil nuevo
   ?
   ?
   ?
   ?
   ? nNegrita("El motivo de la presente es hacerle conocer, que nos esta adeudando a la fecha")
   ?
   ? nNegrita("la Cuota Nø "+Str(pca,2)+" ("+AllTrim(r1)+"), por un importe de $ "+str(mae_cred->impcuota))
   ?
   ? nNegrita("("+allTrim(x1))
   if !empty(x2)
      ?
      ? nNegrita(allTrim(x2))
      if !empty(x3)
         ?
         ? nNegrita(allTrim(x3))
      endif
   endif
   ?? nNegrita(")")
   ?
   ? nNegrita("mas los correspondientes gastos por recargos de punitorios.")
   ?
   ? nNegrita("Ante lo expuesto solicitamos que en el t‚rmino de 48 hs. de recibida la")
   ?
   ? nNegrita("presente, pase por nuestra oficina a los efectos de regularizar su situaci¢n.")
   ?
   ? nNegrita("Le recordamos que esta empresa se encuentra adherida al Servicio Informativo")
   ?
   ? nNegrita("de Morosos del SEVEN.")
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                           Sin otro particular Saluda muy atte.")
Else
   ?
   ?
   ?
   ?
   ? nNegrita("Nos Permitimos molestarlo a fin de informarle que por reorganizaci¢n de empresa")
   ?
   ? nNegrita("su cr‚dito de FAMA S.R.L. designado en referencia ha sido transferido a la fir-")
   ?
   ? nNegrita("ma FACIL S.A., por lo tanto le informamos, que nos esta adeudando a la fecha la")
   ?
   ? nNegrita("la suma de $ "+str(mae_cred->impcuota))
   ? nNegrita("("+allTrim(x1))
   if !empty(x2)
      ?
      ? nNegrita(allTrim(x2))
      if !empty(x3)
         ?
         ? nNegrita(allTrim(x3))
      endif
   endif
   ?? nNegrita(")")
   ?
   ? nNegrita("mas los correspondientes gastos por recargos de punitorios.")
   ?
   ? nNegrita("Ante lo expuesto solicitamos que en el t‚rmino de 48 hs. de recibida la")
   ?
   ? nNegrita("presente, pase por nuestra oficina a los efectos de regularizar su situaci¢n.")
   ?
   ? nNegrita("Le recordamos que esta empresa se encuentra adherida al Servicio Informativo")
   ?
   ? nNegrita("de Morosos del SEVEN.")
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                           SIN OTRO PARTICULAR SALUDOLE.")
   ?
   ?
   ? nNegrita("                                 MATILDE BEJAR.")
   ? nNegrita("                                   Directora.")
endif
Eject
return nil

***********************
function pCarta2(tCarta,xmora,nc)
local xpor:= 0
ifnil(@tCarta,"D")
if mae_cred->cuotadeu>=xmora
   xpor:= xmora
else
   xpor:= mae_cred->cuotadeu
endif
x1:= ""
x2:= ""
x3:= ""
getnumlet(mae_cred->impcuota*xpor,2,28,65,65," ",@x1,@x2,@x3,"")
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
?
? nComprime("Nø"+Str(nc,10))
? "                                                        DEPARTAMENTO LEGAL"
do case
   case tCarta=="D"
      ? "SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.)),"  ULTIMO AVISO ANTES DE "
      ? "DOMICILIO:",mae_cli->Domicilio,"     JUICIO Y EMBARGO"
      ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
      AddCarta(nc,mae_cli->codigo,"MORA2",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
      ?
   case tCarta=="T"
      ? "SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.)),"  ULTIMO AVISO ANTES DE "
      if mae_Cred->emprecod!=0
         empresas->(cmpReturn(mae_cred->emprecod,,1,.f.))
         ? "   EMPRESA..:",empresas->nombre,"     JUICIO Y EMBARGO"
         ? "   DOMICILIO:",empresas->domicilio
         ? "   BARRIO...:",Barrios(empresas->barrio)
         ? "   CODPOST..:",empresas->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         ? "   LOCALIDAD:",empresas->localidad
         AddCarta(nc,mae_cli->codigo,"MORA2",mae_cred->codop,mae_cred->nrocred,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"LEGAL","CARTA DE MORA AL TRABAJO")
         ?
      else
         ? "EMPRESA..:",mae_cli->TRAB,"                 JUICIO Y EMBARGO"
         ? "DIRECCION:",mae_cli->DIRT
         ? "COD.POST.:",mae_cli->CODT,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA2",mae_cred->codop,mae_cred->nrocred,0,mae_cli->DIRT,0,mae_cli->codt,"",mae_cli->TRAB,0,"LEGAL","CARTA DE MORA AL TRABAJO")
         ?
      endif
   case tCarta=="G"
      ? "SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.)),"  ULTIMO AVISO ANTES DE "
      ? "DOMICILIO:",mae_cli->Domicilio,"     JUICIO Y EMBARGO"
      ? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "COD.POST.:",mae_cli->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
      AddCarta(nc,mae_cli->codigo,"MORA2",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
      ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   case tCarta=="GT"
      ? "SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.)),"  ULTIMO AVISO ANTES DE "
      if mae_Cred->empregar!=0
         empresas->(cmpReturn(mae_cred->empregar,,1,.f.))
         ? "   EMPRESA..:",empresas->nombre,"     JUICIO Y EMBARGO"
         ? "   DOMICILIO:",empresas->domicilio
         ? "   BARRIO...:",Barrios(empresas->barrio)
         ? "   CODPOST..:",empresas->codpost,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA2",mae_cred->codop,mae_cred->nrocred,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"LEGAL","CARTA DE MORA AL TRABAJO")
         ? "                          ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
         ? "   LOCALIDAD:",empresas->localidad
      else
         ? "EMPRESA..:",mae_cli->TRAB,"                 JUICIO Y EMBARGO"
         ? "DIRECCION:",mae_cli->DIRT
         ? "COD.POST.:",mae_cli->CODT,"                             REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA2",mae_cred->codop,mae_cred->nrocred,0,mae_cli->DIRT,0,mae_cli->codt,"",mae_cli->TRAB,0,"LEGAL","CARTA DE MORA AL TRABAJO")
         ? "                          ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
      endif
endcase
if MAE_CRED->PROPIO==' '
   ? nExpande("                           INCORPORACION AL SEVEN")
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("De nuestra consideraci¢n:")
   ?
   ? nNegrita("                            Emplazamsole t‚rmino de 24 horas de recibida")
   ?
   ? nNegrita("la presente a abonar la suma de $ "+str(mae_cred->impcuota*xpor)+" ("+allTrim(x1))
   if !empty(x2)
      ?
      ? nNegrita(AllTrim(x2))
      if !empty(x3)
         ?
         ? nNegrita(AllTrim(x3))
      endif
   endif
   ?? nNegrita(")")
   ?
   ? nNegrita("m s los correspondientes gastos por interes, recargos y actualizaciones")
   ?
   ? nNegrita("por el Cr‚dito Obtenido Nø "+mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"; bajo apercibimiento de iniciar sin mas")
   ?
   ? nNegrita("tr mites la acci¢n judicial. Le comunicamos que su deuda sera informada")
   ?
   ? nNegrita("en la Base de Datos de Deudores de Seven S.R.L. (en caso de regularizar-")
   ?
   ? nNegrita("la solicite el correspondiente certificado).")
   ?
   ?
   ? nNegrita("  CORDOBA, "+upper(strFec))
Else
   ?
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("De nuestra consideraci¢n:")
   ?
   ? nNegrita("                            Le informamos que  por  reorganizaci¢n de la")
   ?
   ? nNegrita("empresa  FAMA S.R.L., ha  cedido su cr‚dito de  referencia  a  la  firma")
   ?
   ? nNegrita("FACIL S.A., por lo tanto le solicitamos que dentro de las 24 horas regu-")
   ?
   ? nNegrita("larice su situacion, y pase a abonar la suma de $ "+str(mae_cred->impcuota*xpor)+" ("+allTrim(x1))
   if !empty(x2)
      ?
      ? nNegrita(AllTrim(x2))
      if !empty(x3)
         ?
         ? nNegrita(AllTrim(x3))
      endif
   endif
   ?? nNegrita(")")
   ?
   ? nNegrita("m s los correspondientes gastos por interes, recargos y actualizaciones.")
   ?
   ? nNegrita("Caso contrario nos veremos obligados a  iniciar  sin  mas  tr mites  las")
   ?
   ? nNegrita("acciones judiciales correspondientes.")
   ?
   ?
   ? nNegrita("  CORDOBA, "+upper(strFec))
   ?
   ?
   ?
   ? nNegrita("                                 MATILDE BEJAR.")
   ? nNegrita("                                   Directora.")
Endif
Eject
return nil

***********************
function pCarta3(tCarta,xmora,nc)
local xpor:= 0
ifnil(@tCarta,"D")
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef+"                                                                      Nø"+Str(nc,10))
?
setTimes(.t.,24)
? "     DEPARTAMENTO PREJUDICIAL"
setTimes(.f.)
?
? nNegrita("     C¢rdoba, "+upper(strFec))
?
do case
   case tCarta=="D"
      ? "     SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
      ? "     DOMICILIO:",mae_cli->Domicilio
      ? "     BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "     LOCALIDAD:",mae_cli->localidad
      ? "     COD.POST.:",mae_cli->codpost,"                        REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
      AddCarta(nc,mae_cli->codigo,"MORA3",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
      ?
   case tCarta=="T"
      ? "     SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| nombre},1,.f.))
      if mae_Cred->emprecod!=0
         empresas->(cmpReturn(mae_cred->emprecod,,1,.f.))
         ? "     EMPRESA..:",empresas->nombre
         ? "     DOMICILIO:",empresas->domicilio
         ? "     BARRIO...:",Barrios(empresas->barrio)
         ? "     CODPOST..:",empresas->codpost,"                        REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         ? "     LOCALIDAD:",empresas->localidad
         AddCarta(nc,mae_cli->codigo,"MORA3",mae_cred->codop,mae_cred->nrocred,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"LEGAL","CARTA DE MORA AL TRABAJO")
         ?
      else
         ? "     EMPRESA..:",mae_cli->TRAB
         ? "     DIRECCION:",mae_cli->DIRT
         ? "     COD.POST.:",mae_cli->CODT,"                        REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA3",mae_cred->codop,mae_cred->nrocred,0,mae_cli->DIRT,0,mae_cli->codt,"",mae_cli->TRAB,0,"LEGAL","CARTA DE MORA AL TRABAJO")
         ?
      endif
   case tCarta=="G"
      ? "     SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.))
      ? "     DOMICILIO:",mae_cli->Domicilio
      ? "     BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "     LOCALIDAD:",mae_cli->localidad
      ? "     COD.POST.:",mae_cli->codpost,"                        REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
      AddCarta(nc,mae_cli->codigo,"MORA3",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
      ? "                             ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
   case tCarta=="GT"
      ? "     SE¥OR/A:  ",Mae_Cli->(cmpreturn(Mae_cred->codGara,{|| nombre},1,.f.))
      if mae_Cred->empregar!=0
         empresas->(cmpReturn(mae_cred->empregar,,1,.f.))
         ? "     EMPRESA..:",empresas->nombre
         ? "     DOMICILIO:",empresas->domicilio
         ? "     BARRIO...:",Barrios(empresas->barrio)
         ? "     LOCALIDAD:",empresas->localidad
         ? "     CODPOST..:",empresas->codpost,"                        REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA3",mae_cred->codop,mae_cred->nrocred,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"LEGAL","CARTA DE MORA AL TRABAJO")
         ? "                          ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
      else
         ? "     EMPRESA..:",mae_cli->TRAB
         ? "     DIRECCION:",mae_cli->DIRT
         ? "     COD.POST.:",mae_cli->CODT,"                        REF.CREDITO Nø",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
         AddCarta(nc,mae_cli->codigo,"MORA3",mae_cred->codop,mae_cred->nrocred,0,mae_cli->DIRT,0,mae_cli->codt,"",mae_cli->TRAB,0,"LEGAL","CARTA DE MORA AL TRABAJO")
         ? "                          ",nComprime(" QUE ES GARANTIA DE "+Str(Mae_Cred->CodSolic)+' '+Mae_Cli->(cmpreturn(Mae_cred->codSolic,{|| nombre},1,.f.)))
      endif
endcase
if MAE_CRED->PROPIO==' '
   ?
   setTimes(.t.,32)
   ? "                !ULTIMO AVISO!"
   setTimes(.f.)
   ?
   ?
   if "G"$tCarta
      ? nNegrita("     Sr/a. garante del cr‚dito de referencia:")
   else
      ? nNegrita("     Sr/a. titular del cr‚dito de referencia:")
   endif
   ?
   ? nNegrita("                                              Se comunica a Ud. que la falta")
   ?
   ? nNegrita("     de pago de una sola de las cuotas pactadas del citado cr‚dito  autoriza")
   ?
   ? nNegrita("     la ejecuci¢n judicial de la totalidad del saldo adeudado  con  m s  los")
   ?
   ? nNegrita("     intereses punitorios y/o compensatorios  convenidos;  haciendo  caducar")
   ?
   ? nNegrita("     todos los plazos acordados y haciendo exigible el total de la deuda co-")
   ?
   ? nNegrita("     mo si fuera de plazo vencido.                                          ")
   ?
   ? nNegrita("                                              Por lo tanto  lo  intimamos  a")
   ?
   ? nNegrita("     que en el termino de 48 hs. de recibida la presente cancele la  totali-")
   ?
   ? nNegrita("     dad o parte de lo adeudado, en nuestras oficinas,  bajo  apercibimiento")
   ?
   ? nNegrita("     de iniciar los tr mites judiciales; proceder al embargo  de  haberes  o")
   ?
   ? nNegrita("     remate de bienes oportunamente.                                        ")
   ?
   ? nNegrita("                                              Si hubiese regularizado su si-")
   ?
   ? nNegrita("     tuaci¢n, haga caso omiso de la presente.                               ")
   ?
   ?
   ?
   ? nNegrita("                                                       FACIL S.A.           ")
Else
   ?
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("De nuestra consideraci¢n:")
   ?
   ? nNegrita("                            Le informamos que  por  reorganizaci¢n de la")
   ?
   ? nNegrita("empresa  FAMA S.R.L., ha  cedido su cr‚dito de  referencia  a  la  firma")
   ?
   ? nNegrita("FACIL S.A., por lo tanto le solicitamos que dentro de las 24 horas regu-")
   ?
   ? nNegrita("larice su situacion, y pase a abonar la suma de $ "+str(mae_cred->impcuota*xpor)+" ("+allTrim(x1))
   if !empty(x2)
      ?
      ? nNegrita(AllTrim(x2))
      if !empty(x3)
         ?
         ? nNegrita(AllTrim(x3))
      endif
   endif
   ?? nNegrita(")")
   ?
   ? nNegrita("m s los correspondientes gastos por interes, recargos y actualizaciones.")
   ?
   ? nNegrita("Caso contrario nos veremos obligados a  iniciar  sin  mas  tr mites  las")
   ?
   ? nNegrita("acciones judiciales correspondientes.")
   ?
   ?
   ? nNegrita("  CORDOBA, "+upper(strFec))
   ?
   ?
   ?
   ? nNegrita("                                 MATILDE BEJAR.")
   ? nNegrita("                                   Directora.")
Endif
Eject
return nil




*********************
Function IndCartasBlue()
local scr:= saveScreen(),xDNI:= 0,Tarj:= Space(19)
if !n_Login()
   Return
endif
if !Autorizado("CARTAS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   dt:= " "
   sg:= " "
   nRecu(10,10,20,70)
   @ 11,11 Say "DNI:" Get xDNI Picture "99999999" Valid {|| xx:= ayuTarj(@xDNI,@Tarj,.t.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
   @ 12,11 Say "[D]omc./[T]rabajo:" Get dt Valid dt$"DT" Picture "!"
   @ 13,11 Say "[S]olic./[G]arante:" Get sg Valid sg$"SG" Picture "!"
   Read
   if lastkey()==27
      exit
   endif
   if !en_ajt(xdni,,tarjetas->ntarj)
      if tarjetas->(cmpReturn(xDNI,,1,.f.))
         if sg=="S"
            mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
            if dt=="D"
               if mae_cli->nomandardo
                  Error("NO MANDAR CARTA AL DOMICILIO")
                  Loop
               endif
            else
               if mae_cli->nomandartr
                  Error("NO MANDAR CARTA AL TRABAJO")
                  Loop
               endif
            endif
         else
            if tarjetas->garante<>0
               mae_cli->(cmpreturn(tarjetas->garante,,1,.f.))
               if dt=="D"
                  if mae_cli->nomandardo
                     Error("NO MANDAR CARTA AL DOMICILIO")
                     Loop
                  endif
               else
                  if mae_cli->nomandartr
                     Error("NO MANDAR CARTA AL TRABAJO")
                     Loop
                  endif
               endif
            else
               error("tarjeta sin garante")
               Loop
            endif
         endif
         cartas_blue(xDNI,sg,dt)
         if sg=="S"
            mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
         else
            mae_cli->(cmpreturn(tarjetas->garante,,1,.f.))
         endif
         if dt=="T"
            if mae_cli->emprecod==0
               Modi_Cli(@xdni,"DATOS DEL CLIENTE")
            endif
         endif
         StartPrint(,1)
         if sg=="S"
            pCarta2B("S"+dt,carblue->nrocarta)
         else
            pCarta2B("G"+dt,carblue->nrocarta)
         endif
         EndPrint()
      endif
   endif
EndDo
Restore Screen From Scr
Return Nil



*********************
function cartas_blue(x,sg,dt)
// cartas para facil card
local mMora:= 0,xMora:= xMora2:= 0
local f:= myDate()
local xTSP:= "T"
if x==nil
   if !n_Login()
      Return
   endif
   if !Autorizado("CARTAS")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   nRecu(4,4,11,70)
   xMora:= 1
   xTSP:= " "
   xtipo:= " "
   xFEJ1:= ctod("")
   xFEJ2:= ctod("")
   @ 5,5 Say "Mora desde:" Get xMora Picture "999"  valid xmora>=1
   @ 6,5 Say "Mora hasta:" Get xMora2 Picture "999" valid xmora2>=xmora
   @ 7,6 Say "Alguna ves pago algo? [S/N/T]" Get xTSP Picture "!" valid xTSP$"SNT"
   @ 8,6 Say "[A]ctivo/[E]xtrajud.:" Get xTipo Picture "!" valid xTipo$"AE"
   @ 9,10 Say "Fecha ExtraJudicial Desde:" Get xFEJ1 when xtipo=="E"
   @10,10 Say "                    Hasta:" Get xFEJ2 when xtipo=="E" valid xFEJ2>=xFEJ1
   Read
   if lastkey()==27
      return
   endif
   if confirm("Confirma carga de cartas de mora de Facil Card?",{"No","Si"})!=2
      return
   endif
   idp:= addproceso("CARGO CARTAS TARJETA",;
                 if(xTipo=="A","ACTIVOS","EXTRAJUDICIAL")+;
		 "-MORA:"+str(xMora,3)+"-"+str(xMora2,3)+;
		 "-"+mif(xTSP,{{"S","CON ALGUN PAGO"},{"N","NUNCA PAGO"},{"T",""}})+;
		 "-"+if(!empty(xFEJ1),dtoc(xFEJ1)+" "+dtoc(xFEJ2),""))

   tarjetas->(ordSetFocus(1))
   tarjetas->(dbGoTop())
else
   if !tarjetas->(cmpReturn(x,,1,.f.))
      Error("Tarjeta no existe")
      Return
   elseif !tarjetas->(cmpReturn(tarjetas->titular,,1,.f.))
      Error("Tarjeta sin titular")
      Return
   endif
endif
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif
while tarjetas->(!eof())
   if x!=nil .or. BMandoCarta(tarjetas->titular,@mMora,f,xMora,dCierreAct,dCierreNext,xMora2,xTSP,xTipo)
      if x!=nil
         mMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct)
         xMora:= mMora
      endif
      if mMora>=xMora .and. mmora>0
         Start_TTS()
         //utilizar numerador de cartas de credito
         //y si hay una carta enviada en credito tomar el mismo numero de carta
         //ver todos los creditos y buscar la carta correspondiente
         congasto:= .t.
         ncarta:=0
         mae_Cred->(cmpReturn(tarjetas->titular,,1,.f.))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==tarjetas->titular
            if cartas->(cmpreturn(DTOS(myDate())+mae_cred->(CODOP+STR(NROCRED)),,1,.f.))
               ncarta:= cartas->numcarta
               congasto:= .f.
            endif
            mae_Cred->(dbSkip())
         EndDo
         mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
	 if empty(mae_cli->fecdef)
          if ncarta==0
            param->(nrlock())
            ncarta:= param->numcarta+1
            param->numcarta:= ncarta
            param->(dbunlock())
            param->(dbcommit())
          endif
          //nrocar:= ActRecurso(36)
          CarBlue->(ndbAppend())
          Replace CarBlue->titular with tarjetas->titular
          Replace CarBlue->mora    with mMora
          Replace CarBlue->fecha   with f
          Replace CarBlue->nrocarta with ncarta
          Replace CarBlue->UserId  with n_UserId()
          if x==nil
            Replace CarBlue->nmds     with mae_cli->nomandardo
            Replace CarBlue->nmts     with mae_cli->nomandartr
            if tarjetas->garante<>0 .and. mae_cli->(cmpreturn(tarjetas->garante,,1,.f.))
               Replace CarBlue->nmdg     with mae_cli->nomandardo
               Replace CarBlue->nmtg     with mae_cli->nomandartr
            endif
          endif
          if x<>nil
            ccart:= 1
          else
            ccart:= 0
            if !CarBlue->nmds
               ccart:= 1
            endif
            if tarjetas->garante<>0 .and. !Cartas->nmdg
               ccart++
            endif
          endif
	  do case
	  case mMora==1
    	      carblue->montocarta:= Param->CartaTarj1*ccart
	  case mMora==2
    	      carblue->montocarta:= Param->CartaTarj2*ccart
	  otherwise
    	      carblue->montocarta:= Param->CartaTarj3*ccart
	  endcase
	  xmontocarta:= carblue->montocarta
          CarBlue->(ndbunlock())
          CarBlue->(dbCommit())
          liquida->(ordSetFocus(2))
          liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
          liquida->(dbSkip(-1))
          if congasto
            if liquida->(!bof() .and. titular==tarjetas->titular)
               liquida->(nRLock())
               replace liquida->Cartas with liquida->Cartas+ccart
	       replace liquida->montocarta with xmontocarta
               liquida->(ndbunlock())
               liquida->(dbCommit())
               if ccart>0
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->USERID  with n_UserId()
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 8
                  replace cta_Tarj->DEBE    with xmontocarta
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with Liquida->nroLiq
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 8
                  imputarj->fecha:= myDate()
                  imputarj->Liq:= liquida->nroliq
                  imputarj->venc:= myDate()
                  imputarj->gastos:= xmontocarta
                  dbUnLockAll()
                  dbCommitall()
               endif
            Endif
          EndIf
          liquida->(ordSetFocus(1))
          End_TTS()
	 endif
      endif
   endif
   if x!=nil
      exit
   endif
   tarjetas->(dbSkip())
   work()
endDo
tarjetas->(ordSetFocus(1))
if x==nil
   endproceso()
endif
return nil

**********************************
Function BMandoCarta(titu,mm,f,mmm,dCierreAct,dCierreNext,mmm2,xTSP,xtipo)
* Determina si mando carta o no a Blue Card
*
local rta:= .f.
ifnil(@mmm2,999999999)
ifnil(@xTSP,"T")
carblue->(dbSetOrder(2))
if carblue->(dbSeek(LEFT(DTOS(myDate()),6)+Str(titu,8),.f.))
   carblue->(dbSetOrder(1))
   //carta ya enviada
   rta:= .f.
   return rta
endif
carblue->(dbSetOrder(1))
if en_ajt(titu,,tarjetas->ntarj)
   // si esta en acc. jud no mando carta
   if xtipo=="E"
      if !str(caj_tarj->abogado,1)$"045"
         return .f.
      else
         if !empty(xFEJ1)
            if !(caj_tarj->fecha>=xFEJ1 .and. caj_tarj->fecha<=xFEJ2)
                return .f.
            endif
         endif
      endif
   else
      return .f.
   endif
else
   if xtipo=="E"
      return .f.
   endif
endif
if Promesa(titu)
   return .f.
endif
if !CarBlue->(cmpReturn(dtos(f)+str(tarjetas->titular),,1,.f.))
   mm:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct)
/////////////////// agregado el 05/03/2015 pedido por matilde
                  //moratoria de tarjeta
		    nmora:= mm
                  mvto:= ctod("")
                  mfec:= moracred->fecha
                  msaldoven:= 0
                  mctavenc:= 0
                  moramora:= 0
                  rtaMorato:= enMoratoria(,,tarjetas->titular,.t.)
                  if rtamorato[2] .and. rtaMorato[8]=="C"
                     //esta en moratoria
                     For i:= 1 to len(rtaMorato[14])
                        if rtaMorato[14,i,2]<myDate() .and. rtaMorato[14,i,3]>0
                           if empty(mvto)
                              mvto:= rtaMorato[14,i,2]
                           endif
                           msaldoven+= rtaMorato[14,i,1]
                           mctavenc++
                        endif
                     EndFor
                  endif
                  if !empty(mvto)
                     //tiene una moratoria atrazada
                     moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
                     if day(mvto)<day(myDate())
                        moramora++
                     endif
                  endif
                  if rtamorato[2] .and. rtaMorato[8]=="C"
                     nMora:= min(nMora,moramora)
                  endif
		  mm:= nMora
                  //fin moratoria de tarjeta

///////////////////
   if mm>=mmm .and. mm<=mmm2
      rta:= .t.
   endif
   if rta
      do case
      case xTSP=="S"
         rta:= TRegPagos()
      case xTSP=="N"
         rta:= !TRegPagos()
      case xTSP=="T"
      endcase
   endif
endif
Return rta

Function tRegPagos()
Local rta:= .f.
cta_tarj->(dbSeek(str(tarjetas->titular,8),.f.))
While cta_tarj->(!Eof() .and. cta_tarj->titular == tarjetas->titular)
  if cta_tarj->codint == 2
     rta:= .t.
     exit
  endif
  cta_tarj->(dbSkip())
Enddo
Return rta



**********************
function CartasBlue_II()
local f:= myDate(),scr:= SaveScreen()
while .t.
   xMora:= 0
   xMora2:= 0
   nRecu(10,10,14,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   @ 12,11 Say "Mora Desde:" Color nGetColor(6) Get xMora Valid xMora>0
   @ 13,11 Say "     Hasta:" Color nGetColor(6) Get xMora2 Valid xMora2>=xMora
   Read
   if lastkey()==27
      exit
   endif
   StartPrint(,1)
   Select CarBlue
   CarBlue->(ordSetFocus(1))
   CarBlue->(cmpReturn(dtos(f),,1,.f.))
   tmpntx:= getnomdbfaux("car",".NTX")
   auxi:= "'"+dtos(f)+"'"
   index on nrocarta to (tmpntx) while dtos(fecha)==&auxi.
   While CarBlue->(!Eof() .and. fecha==f)
      if CarBlue->Mora>=xMora .and. CarBlue->Mora<=xMora2
         tarjetas->(cmpReturn(CarBlue->titular,,1,.f.))
         if !carblue->nmds
            pCarta2B("SD",carblue->nrocarta)
         endif
         if tarjetas->garante>0
            if !carblue->nmdg
               pCarta2B("GD",carblue->nrocarta)
            endif
         endif
      EndIf
      CarBlue->(dbSkip())
   EndDo
   EndPrint()
   CarBlue->(nuse())
   fErase(tmpntx)
enddo
Restore Screen From Scr
Return

**************
function pCarta2B(tipoc,numcar)
local xSaldo:= 0
ifnil(tipoc,"SD")
/* OTROS TIPOS-> ST - SOL TRABAJO
   OTROS TIPOS-> GD - GAR DOMIC
   OTROS TIPOS-> GT - GAR TRABAJO */
liquida->(ordSetFocus(2))
liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
liquida->(dbSkip(-1))
liquida->(ordSetFocus(1))
if liquida->Titular==tarjetas->titular
   xSaldo:=liquida->(sald_act+dsald_act)
   r1:= ""
   r2:= ""
   r3:= ""
   getnumlet(xSaldo,2,36,79,79," ",@r1,@r2,@r3,"")
   if numcar==nil
      param->(nrlock())
      numcar:= param->numcarta+1
      param->numcarta:= numcar
      param->(dbunlock())
      param->(dbcommit())
   endif
   ? "                   CARTA Nø",Str(numcar,12)
   ?
   ? nExpande(nItalico("  Facil    "))
   ? nExpande(nItalico("    Card  ")),Space(25),nExpande(nItalico(empresa))
   ? "---------------------------------------------------------------------------"
   ? nComprime(direcc+" - "+telef)
   ?
   ?
   ?
   xxxdni:= Tarjetas->Titular
   Do Case
      Case left(tipoc,1)=="S"
         xxxdni:= Tarjetas->Titular
      Case left(tipoc,1)=="G"
         xxxdni:= Tarjetas->Garante
   EndCase
   ? "SE¥OR:",Mae_Cli->(cmpreturn(xxxdni,{|| nombre},1,.f.)),"  SE SOLICITA REGULARIZACION"
   ?
   Do Case
      Case right(tipoc,1)=="D"
         ? "      ",mae_cli->Domicilio,"      DE SU DEUDA "+nNegrita("Facil CARD")
         ? "       BARRIO:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
         ? "       CODIGO POSTAL:",AllTrim(Str(mae_cli->codpost))
         ? "       LOCALIDAD:",mae_cli->localidad
         AddCarta(numcar,mae_cli->codigo,"MTAR","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE MORA")
         ?
      Case right(tipoc,1)=="T"
         empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
         ? "      ",empresas->Domicilio,"      DE SU DEUDA "+nNegrita("Facil CARD")
         ? "       BARRIO:",barrios->(cmpReturn(empresas->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
         ? "       CODIGO POSTAL:",AllTrim(Str(empresas->codpost))
         ? "       LOCALIDAD:",empresas->localidad
         AddCarta(numcar,mae_cli->codigo,"MTAR","",0,tarjetas->titular,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"LEGAL","CARTA DE MORA AL TRABAJO")
         ?
   endCase
   ?
   ?
   ?
   ?
   ? "REF:   tarjeta Facil CARD  Nø",tarjetas->ntarj
   ?
   ? "       SALDO DE SU DEUDA   $",Transform(xSaldo,"@E 9,999,999.99"),"("+r1
   if !empty(r2)
      ?
      ? allTrim(r2)
      if !empty(r3)
         ?
         ? allTrim(r3)
      endif
   endif
   ?? ")"
   ?
   ? " al "+dtoc(liquida->FecVenc)+" mas los correspondientes gastos por recargos de punitorios."
   ?
   ?
   ? "  De acuerdo a nuestros registros, figura impago su saldo de referencia por la"
   ?
   ? "Tarjeta de Cr‚dito Facil CARD; es por ello que nos permitimos molestarlo a los"
   ?
   ? "efectos de que en la brevedad, pase por nuestras oficinas a abonarlo ya que en"
   ?
   ? "caso contrario nos veremos obligados a trabar la misma mediante bolet¡n pro-"
   ?
   ? "tectivo, y la posterior comunicaci¢n de su situaci¢n al Servicio Informativo"
   ?
   ? "de morosos (SEVEN)."
   ?
   ? "  Le recordamos que en caso de no poder cancelar esta suma, le ofrecemos nues-"
   ?
   ? "tro sistema de cr‚dito para cancelaci¢n de saldos de Tarjetas, con garant¡a"
   ?
   ?
   ?
   ? "  Sin otro particular salud mosle muy atte.."
   ?
   ?
   ?
   ? nNegrita("  CORDOBA, "+upper(strFec))
   ?
   ?
   ?
   ? nNegrita("                                                "+empresa)
   Eject
endif
return nil



*******************************
Function cCM_CT(cod,Cre,titu,garcred,gartarj,modo,saldocr,saldotr,xfecc,xfect,aMC) //amc parametro para varios creditos
local xNomb,xmoneda:= "$"
mae_cli->(cmpReturn(titu,,1,.f.))
tituNombre:= mae_cli->nombre
do case
   case garcred==gartarj .and. garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case gartarj>0
      mae_cli->(cmpReturn(gartarj,,1,.f.))
endcase
xfecven:= ctod('')
if xfecc==xfect
   xfecven:= dtoc(xfecc)
else
   if (!empty(xfecc) .and. !empty(xfect))
      xfecven:= dtoc(xfect)+"-"+dtoc(xfecc)
   else
      if empty(xfecc)
         xfecven:= dtoc(xfect)
      else
         xfecven:= dtoc(xfecc)
      endif
   endif
endif
param->(nrlock())
ncarta:= param->numcarta+1
param->numcarta:= ncarta
param->(dbunlock())
param->(dbcommit())
Startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nExpande(direcc+" - "+telef+"    Carta Nø "+alltrim(str(ncarta)))
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
? "                               Ref.: PLAN DE REFINANCIACION DE DEUDA"
? "                                          CON QUITA DE INTERESES    "
? "SE¥Or/a:",mae_cli->nombre,if(garcred+gartarj>0,"  GARANTIA DE "+titunombre,"")
? "        ",mae_cli->domicilio
? "        ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
? "        ",mae_cli->localidad
? "        ",mae_cli->codpost

if aMC==nil

	do case
	case modo$"A"
	   AddCarta(ncarta,mae_cli->codigo,"REF",cod,cre,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","REFINANCIACION")
	case modo$"C"
	   AddCarta(ncarta,mae_cli->codigo,"REF",cod,cre,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","REFINANCIACION")
	case modo$"T"
	   AddCarta(ncarta,mae_cli->codigo,"REF","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","REFINANCIACION")
	otherwise
	   AddCarta(ncarta,mae_cli->codigo,"REF","",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","REFINANCIACION")
	endcase

else
	
	nMontoCr:= 0
	cDeuda:= 0
	sCred:= ""
	for cc:= 1 to len(aMC)
		if garcred>0 .and. garcred<>titu
			//es carta al garante
			xxxok:= aMC[cc,3]==titu .and. aMC[cc,4]==garcred
		else
			//es al titular
			xxxok:= aMC[cc,3]==titu
		endif
		if xxxok
			sCred+= alltrim(aMC[cc,1])+"-"+alltrim(str(aMC[cc,2]))
			cDeuda+= aMC[cc,5]
			nMontoCr+= aMC[cc,7]
			if cc<len(aMC)
				sCred+= "|"
			endif
		endif
	endfor

	AddCarta(ncarta,mae_cli->codigo,"REF",sCred,,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","REFINANCIACION")

endif
?
?
? "DE NUESTRA CONSIDERACION:"
? "                         Ponemos a  su  dispociciÃ³n, la  posibilidad"
? "de cancelar su deuda, beneficiÃ¡ndose de lo siguiente:"
?
? "                          A* CondonaciÃ³n de InterÃ©s, Recargos y Puni-"
? "                             torios a la fecha."
?
? "                          B* Evitar gastos judiciales, Embargos de"
? "                             sueldos y liberaci¢n en el seven"
?
? "Como verÃ¡ es una oportunidad, que si la acepta en los distintos planes"
? "detallados al pie, podrÃ¡ beneficiarse con un importante descuento. Para"
? "ello deberÃ¡ abonar antes del dÃ­a "+xfecven+" el o los importes detallados."
?
? "DETALLE DE LA DEUDA ORIGINAL"
?
xplana:= .t.
xplanb:= .f.
xMoneda:= "$"
/*
mae_oper->(cmpreturn(cod,,1,.f.))
if mae_oper->moneda==2
   //dolar
   xmoneda:= "U$S"
   xplanb:= .f.
else
   xmoneda:= "$"
endif
if mae_oper->moneda==3
   xmoneda:= "!"
   xplanb:= .f.
endif
IF cod$"^J  ^L  ^L2 ^"
   xplanb:= .f.
endif
*/

if aMC==nil
	if modo$"AC"
	   ? "            CREDITO Nø "+cod+"-"+str(cre,10)+"      DEUDA A LA FECHA",xmoneda,Str(saldocr,10,2)
	   ?
	endif
	if modo$"AT"
	   ? "            TARJETA FACIL CARD             DEUDA A LA FECHA $",Str(saldotr,10,2)
	   ? "       ",tarjetas->ntarj
	endif
else
	? "   CREDITOS: "+scred+" DEUDA A LA FECHA $",alltrim(Str(cDeuda,15,2))
endif
? "-------------------------------------------------------------------------"
? "PLANES OFRECIDOS EN MORATORIA"
?
if aMC==nil
   do case
   case modo=="A"
       ? '                                CREDITO        TARJETA'
       ? 'PLAN "A" CONTADO EFECTIVO    '+xmoneda+' '+str(moracred->montoCR)+'   $ '+str(moratarj->montoTAR)
       if moracred->montocr>=300 .or. moratarj->montotar>=300
          ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
       else
          ? 'PLAN "C" ANTICIPO Y 2 CUOTAS IGUALES CON MINIMO INTERES'
       endif
   case modo=="T"
       ? '                                TARJETA'
       ? 'PLAN "A" CONTADO EFECTIVO    $ '+str(moratarj->montoTAR)
       if moratarj->montotar>=300
          ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
       else
          ? 'PLAN "C" ANTICIPO Y 2 CUOTAS IGUALES CON MINIMO INTERES'
       endif
   case modo=="C"
       ? '                                CREDITO'
       ? 'PLAN "A" CONTADO EFECTIVO    '+xmoneda+' '+str(moracred->montoCR)
       if moracred->montocr>=300
          ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
       else
          ? 'PLAN "C" ANTICIPO Y 2 CUOTAS IGUALES CON MINIMO INTERES'
       endif
   endcase
else
   ? '                                CREDITO'
   ? 'PLAN "A" CONTADO EFECTIVO    '+xmoneda+' '+str(nMontoCR)
   ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
endif
?
? "Solicite informaciÃ³n en nuestro local de "+direcc+".-"
? "o al "+telef
?
? "Es nuestro deber informarle que ante su negativa nos veremos obligados a"
? "iniciar sin mÃ¡s trÃ¡mites el juicio detallado en su deuda ORIGINAL, sin"
? "descuentos."
?
? "               A la espera de su visita saludamosle con la mayor estima."
?
?
?
?
? "                                                ------------------"
? "                                                  "+empresa
Eject
EndPrint()
cCM_CT_Emp(cod,Cre,titu,garcred,gartarj,modo,saldocr,saldotr,xfecc,xfect,aMC)
Return nil

*******************************
Function cCM_CT_Emp(cod,Cre,titu,garcred,gartarj,modo,saldocr,saldotr,xfecc,xfect,aMC)
local xNomb,xmoneda:= "$"
mae_cli->(cmpReturn(titu,,1,.f.))
tituNombre:= mae_cli->nombre
do case
   case garcred==gartarj .and. garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case gartarj>0
      mae_cli->(cmpReturn(gartarj,,1,.f.))
endcase
xfecven:= ctod('')
if xfecc==xfect
   xfecven:= dtoc(xfecc)
else
   if (!empty(xfecc) .and. !empty(xfect))
      xfecven:= dtoc(min(xfect,xfecc))
   else
      if empty(xfecc)
         xfecven:= dtoc(xfect)
      else
         xfecven:= dtoc(xfecc)
      endif
   endif
endif
xjub:= .f.
if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
   if empresas->rubro == 3
      //es un jubilado o un rubro donde no se envia al trabajo
      xjub:= .t.
      return nil
   endif
endif
param->(nrlock())
ncarta:= param->numcarta+1
param->numcarta:= ncarta
param->(dbunlock())
param->(dbcommit())
Startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "---------------------------------------------------------------------------"
? nExpande(direcc+" - "+telef+"    Carta Nø "+alltrim(str(ncarta)))
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      ? "SE¥Or: ",empresas->nombre
      ? "     DOMICILIO:",empresas->Domicilio
      ? "     BARRIO...:",barrios->(cmpReturn(empresas->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
      ? "     LOCALIDAD:",empresas->localidad
      ? "     COD.POST.:",empresas->codpost

	if aMC==nil

      do case
      case modo$"A"
         AddCarta(ncarta,mae_cli->codigo,"MORA EMP",cod,cre,tarjetas->titular,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
      case modo$"C"
         AddCarta(ncarta,mae_cli->codigo,"MORA EMP",cod,cre,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
      case modo$"T"
         AddCarta(ncarta,mae_cli->codigo,"MORA EMP","",0,tarjetas->titular,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
      otherwise
         AddCarta(ncarta,mae_cli->codigo,"MORA EMP","",0,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")
      endcase

	else
	
		nMontoCr:= 0
		cDeuda:= 0
		sCred:= ""
		for cc:= 1 to len(aMC)
			if garcred>0 .and. garcred<>titu
				//es carta al garante
				xxxok:= aMC[cc,3]==titu .and. aMC[cc,4]==garcred
			else
				//es al titular
				xxxok:= aMC[cc,3]==titu
			endif
			if xxxok
				sCred+= alltrim(aMC[cc,1])+"-"+alltrim(str(aMC[cc,2]))
				cDeuda+= aMC[cc,5]
				nMontoCr+= aMC[cc,7]
				if cc<len(aMC)
					sCred+= "|"
				endif
			endif
		endfor

		AddCarta(ncarta,mae_cli->codigo,"MORA EMP",sCred,,0,empresas->domicilio,empresas->barrio,empresas->codpost,empresas->localidad,empresas->nombre,empresas->codigo,"DEPARTAMENTO PREJUDICIAL","CARTA AL JEFE DE PERSONAL")

	endif

endif

?
? "ENTREGAR A:",mae_cli->nombre,if(garcred+gartarj>0,"  GARANTIA DE "+titunombre,"")
?
?

? 'La presente ha sido enviada, doblada y abrochada a fin de mantener'
? 'la confidencialidad de su contenido, siendo Ud. el £nico autoriza-'
? 'do para abrirla.'
? ''
? 'DE NUESTRA CONSIDERACION:'
? 'Sr.a:'
? ''
? 'Le enviamos la presente notificaci¢n a su domicilio laboral, aten-'
? 'to de no haber recibido respuesta en las anteriores misivas que le'
? 'enviaramos a su domicilio particular.'
? 'Por la presente le informamos, que el saldo que mantiene con FACIL'
? 'SA nos ha sido asignado para su cobro. A la fecha el mismo ascien-'
if aMC==nil
	? 'de a: '+alltrim(str(saldocr+saldotr,10,2))
else
	? 'de a: '+alltrim(str(cDeuda,15,2))
endif
? ''
? 'Teniendo en cuenta que Ud. se encuentra empleado en: '+alltrim(empresas->nombre)
? 'lo hemos seleccionado para ser inclu¡do en nuestro  "Plan de Mora-'
? 'toria".'
? ''
? '                   ¨COMO ES ESTO?'
? ''
? 'Hasta el '+xfecven+' Ud. se har  beneficiario de un descuento sobre'
? 'el total de su deuda. Podr  dirigirse a cualquiera de nuestras su-'
? 'cursales y CANCELARLA EN:'
? ''
xmm:= 0
if aMC==nil
	do case
	case modo=="A"
       xmm:= moracred->montoCR+moratarj->montoTAR
	case modo=="T"
       xmm:= moratarj->montoTAR
	case modo=="C"
       xmm:= moracred->montoCR
	endcase
else
	   xmm:= nMontoCr
endif
? '               UN PAGO DE $ '+alltrim(str(xmm,10,2))
? '                         O'
? '              PLAN DE PAGO EN CUOTAS'
? ''
? '   REF: '
if aMC==nil
	if !empty(cod)
	   ?? alltrim(cod)+"-"+alltrim(str(cre))
	endif
	if modo$"AT" .and. titu<>0
	   ?? " Tarjeta: "+tarjetas->(cmpReturn(titu,{|| ntarj},1,.f.,.t.))
	endif
else
	?? sCred
endif
?
? 'Si tiene alguna duda respecto de ‚ste beneficio podr   comunicarse'
? 'con nuestro Centro de Atenci¢n Telef¢nica 351-5551330.'
? __horario1
? __horario2
? ''
? 'NOTA: SU DEUDA SE ENCUENTRA ACTUALMENTE EN ESTADO PREJUDICIAL.  SI'
? 'AL '+xfecven+', NO RECIBIMOS RESPUESTA ALGUNA DE SU PARTE,  LO  EN-'
? 'TENDEREMOS COMO UNA NEGATIVA AL PAGO, Y SU DEUDA  SERA  SUCEPTIBLE'
? 'DE SER TRAMITADA POR LA VIA JUDICIAL.'
? ''
? 'Casa Central: Av. Olmos 20 - 2do SS.'
? ''
? '                                                  '+empresa
Eject
EndPrint()
Return nil


Procedure MandoCarMora()
local xcarta:= 0
caj_cred->(dbsetorder(1))
caj_cred->(dbGoTop())
while caj_cred->(!eof())
   if caj_cred->propio$"S " .and. str(caj_cred->abogado,1)$"04" .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3)
      mae_oper->(cmpreturn(caj_cred->codop,,1,.f.))
      if mae_oper->moneda<>2
         mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         if mae_cred->((cuotadeu*impcuota)+gastos) > 0
            //veo si no tiene plan cargado
            moracred->(cmpReturn(caj_cred->(codop+str(nrocred))+dtos(myDate()),,1,.t.))
            conmoratoria:= moracred->(codop+str(nrocred))==caj_cred->(codop+str(nrocred)) .and. moracred->fecven>=myDate()
            if !conmoratoria
               if xcarta>30
                  error("inserte 30 hojas mas")
                  xcarta:= 0
               endif
               cCartaMoraNue(caj_cred->codop,caj_cred->nrocred,mae_cred->codsolic,0,0,"C")
               xcarta++
               if mae_cred->codgara>0
                  cCartaMoraNue(caj_cred->codop,caj_cred->nrocred,mae_cred->codsolic,mae_cred->codgara,0,"C")
                  xcarta++
               endif
            endif
         endif
      endif
   endif
   caj_cred->(dbskip())
   work()
enddo
Return


Procedure Carta2Incob()
Local aCartas:= {}
xfec1:= xfec2:= myDate()
nrecu(5,5,10,70,"CARTAS A INCOBRABLES")
@ 8,6 Say "Pase desde:" Get xFec1 valid !empty(xFec1)
@ 9,6 Say "     hasta:" Get xFec2 valid xFec2>=xFec1
read
if lastkey()<>27 .and. confirm("Confirma emision de Cartas",{"Si","No"})==1
   Select Caj_Cred
   dbGoTop()
   While !Eof()
      if propio$"S " .and. fec3>=xfec1 .and. fec3<=xfec2 .and. empty(cancela) .and. fec3>fec2
         mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         sm:= .f.
         xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  sm:= .t.
                  exit
               endif
               infabog->(dbSkip())
            enddo
         endif
         if sm
            //calculo deuda credito
            xcuo:= mae_cred->CuotAdeu
            sc:= Round(SaldoCuota(mae_cred->cuotas-xcuo+1),2)
            mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
            //punitAux:= Punitorios(mae_cred->cuotas-xcuo+1,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
            //sc:= sc*(1+punitaux)
            if sc>mae_Cred->impcuota
               xdeuda:= mae_cred->impcuota*xcuo
            else
               xcuo--
               xdeuda:= (mae_cred->impcuota*xcuo)+sc
            endif
	    if xdeuda>=50 .and. xdeuda<=2000
	       _vto:= vencimcuot(mae_cred->cuotas-xcuo+1)
	       do case
	       case year(_vto)>=2014
	          xdeuda:= xdeuda*1.20
	       case year(_vto)>=2012 .and. year(_vto)<=2013
	          xdeuda:= xdeuda*1.40
	       case year(_vto)>=2010 .and. year(_vto)<=2011
	          xdeuda:= xdeuda*1.60
	       case year(_vto)<=2009
	          xdeuda:= xdeuda*1.80
	       endcase	
               aAdd(aCartas,{recno(),mae_cred->codsolic,mae_cred->codgara,0,0,0,xdeuda,0})
	    else
	       //? mae_cred->codop,mae_cred->nrocred,xdeuda
	    endif
         endif
      endif
      work()
      dbSkip()
   EndDo
   Select Caj_Tarj
   dbGoTop()
   While !Eof()
      if propio$"S " .and. fec3>=xfec1 .and. fec3<=xfec2 .and. empty(cancela) .and. fec3>fec2
         tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
         sm:= .f.
         xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            sm:= .f.
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  sm:= .t.
                  exit
               endif
               infabog->(dbSkip())
            enddo
         endif
         if sm
            //calculo deuda tarjeta
            //si hay pagos en aj_tarj
            aDatos:= {}
            Saldo_AJT(caj_tarj->titular,caj_tarj->ntarj,@aDatos)
            //? caj_tarj->titular,str(auxsaldo,10,2),str(aDatos[12],10,2)
            //
	    auxsaldo:= aDatos[12]+aDatos[10]+aDatos[13]
	    do case
	    case year(aDatos[11])>=2014
		auxsaldo:= auxsaldo*1.20
	    case year(aDatos[11])>=2012 .and. year(_vto)<=2013
		auxsaldo:= auxsaldo*1.40
	    case year(aDatos[11])>=2010 .and. year(_vto)<=2011
		auxsaldo:= auxsaldo*1.60
	    case year(aDatos[11])<=2009
		auxsaldo:= auxsaldo*1.80
	    endcase	
	    auxsaldo-= aDatos[4]
	    if auxsaldo>10 .and. auxsaldo>aDatos[1]
	       auxsaldo:= round(aDatos[1]-(aDatos[1]*.05),2)
               xpos:= ascan(aCartas,{|x| x[2]==titular})
               if xpos==0
                  aAdd(aCartas,{0,,,recno(),titular,tarjetas->garante,0,auxsaldo})
               else
                  aCartas[xpos,4]:= recno()
                  aCartas[xpos,5]:= titular
                  aCartas[xpos,6]:= tarjetas->garante
                  aCartas[xpos,8]:= auxsaldo
               endif
	    endif
         endif
      endif
      work()
      dbSkip()
   EndDo
   Contcar:= 0
   For xpos:= 1 to len(aCartas)
      tipocar:= ""
      cgar:= 0
      tgar:= 0
      if aCartas[xpos,1]<>0
         caj_cred->(dbGoto(aCartas[xpos,1]))
         mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         tipocar+= "C"
         cgar:= mae_cred->codgara
      endif
      if aCartas[xpos,4]<>0
         caj_tarj->(dbGoto(aCartas[xpos,4]))
         tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
         tipocar+= "T"
         tgar:= tarjetas->garante
      endif
      Contcar++
      ncar:= pCarta2Incob(tipocar,0,aCartas[xpos,7]+aCartas[xpos,8])
      if aCartas[xpos,1]<>0
         carinco->(ndbAppend())
         carinco->codop:= mae_cred->codop
         carinco->nrocred:= mae_cred->nrocred
         carinco->deuda:= aCartas[xpos,7]
         carinco->numcar:= ncar
         carinco->fecha:= myDate()
      endif
      if aCartas[xpos,4]<>0
         //buscar y arreglar la deuda
	 if carinco->(dbseek(str(tarjetas->titular),.f.,.t.))
	    carinco->(nrlock())
            carinco->deuda:= aCartas[xpos,8]
            carinco->numcar:= ncar
            carinco->fecha:= myDate()
	 else
            carinco->(ndbAppend())
            carinco->titular:= tarjetas->titular
            carinco->deuda:= aCartas[xpos,8]
            carinco->numcar:= ncar
            carinco->fecha:= myDate()
         endif	
      endif
      if cgar>0
         Contcar++
         pCarta2Incob("C",cgar,aCartas[xpos,7])
      endif
      if tgar>0
         Contcar++
         pCarta2Incob("T",tgar,aCartas[xpos,8])
      endif
      if contcar>30
         Error("treinta mas")
         contcar:= 0
      endif
   EndFor
endif
Return

Procedure CartaIncob()
Local aCartas:= {}
xfec1:= xfec2:= myDate()
nrecu(5,5,10,70,"CARTAS A INCOBRABLES")
@ 8,6 Say "Pase desde:" Get xFec1 valid !empty(xFec1)
@ 9,6 Say "     hasta:" Get xFec2 valid xFec2>=xFec1
read
if lastkey()<>27 .and. confirm("Confirma emision de Cartas",{"Si","No"})==1
   Select Caj_Cred
   dbGoTop()
   While !Eof()
      if propio$"S " .and. fec3>=xfec1 .and. fec3<=xfec2 .and. empty(cancela)
         mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         nosm:= .t.
         xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  nosm:= .f.
                  exit
               endif
               infabog->(dbSkip())
            enddo
         endif
         if nosm
            aAdd(aCartas,{recno(),mae_cred->codsolic,mae_cred->codgara,0,0,0})
         endif
      endif
      work()
      dbSkip()
   EndDo
   Select Caj_Tarj
   dbGoTop()
   While !Eof()
      if propio$"S " .and. abogado==6 .and. fec3>=xfec1 .and. fec3<=xfec2 .and. empty(cancela)
         tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
         nosm:= .t.
         xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            sm:= .f.
	    pi:= .f.
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  sm:= .t.
               endif
               if "POR INFO"$upper(infabog->(obs1+obs2+obs3))
                  pi:= .t.
               endif
               infabog->(dbSkip())
            enddo
         endif
         if sm .and. !pi
            xpos:= ascan(aCartas,{|x| x[2]==titular})
            if xpos==0
               aAdd(aCartas,{0,,,recno(),titular,tarjetas->garante})
            else
               aCartas[xpos,4]:= recno()
               aCartas[xpos,5]:= titular
               aCartas[xpos,6]:= tarjetas->garante
            endif
         endif
      endif
      work()
      dbSkip()
   EndDo
   For xpos:= 1 to len(aCartas)
      tipocar:= ""
      cgar:= 0
      tgar:= 0
      if aCartas[xpos,1]<>0
         caj_cred->(dbGoto(aCartas[xpos,1]))
         mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         tipocar+= "C"
         cgar:= mae_cred->codgara
      endif
      if aCartas[xpos,4]<>0
         caj_tarj->(dbGoto(aCartas[xpos,4]))
         tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
         tipocar+= "T"
         tgar:= tarjetas->garante
      endif
      pCartaIncob(tipocar,0)
      if cgar>0
         pCartaIncob("C",cgar)
      endif
      if tgar>0
         pCartaIncob("T",tgar)
      endif
   EndFor
   eject
   endprn()
endif
Return

Procedure CEJ()
Local aCartas:= {}
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xFecha:= date()
nRecu(5,5,10,70,"Impresion de Cartas de Pase a Extrajudicial")
@ 8,6 Say "Fecha de pase a ExtraJudicial" Get xFecha
Read
if lastkey()<>13
	Return
endif
Select Caj_Cred
dbGoTop()
While !Eof()
	if propio$"S " .and. str(abogado,1)$"04" .and. fecha==xfecha
		mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
		xpos:= ascan(aCartas,{|x| x[1]==mae_cred->codsolic})
		if xpos==0
			aAdd(aCartas,{mae_cred->codsolic,{recno(),"C","S"},"Ref:"+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))),"",{}})
		else
			aAdd(aCartas[xpos,2],{recno(),"C","S"})
			aCartas[xpos,3]+= ","+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
		endif
		if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic
			xpos:= ascan(aCartas,{|x| x[1]==mae_cred->codgara})
			if xpos==0
				aAdd(aCartas,{mae_cred->codgara,{recno(),"C","G"},"Ref:Gar."+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))),"",{}})
				xpos:= len(aCartas)
			else
				aAdd(aCartas[xpos,2],{recno(),"C","G"})
				aCartas[xpos,3]+= ",Gar."+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
			endif
			xposgar:= ascan(aCartas[xpos,5],{|x| x==mae_cred->codsolic})
			if xposgar==0
				mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
				aCartas[xpos,4]+= alltrim(mae_cli->nombre)+"/"
				aAdd(aCartas[xpos,5],mae_cred->codsolic)
			endif
		endif
	endif
	dbSkip()
EndDo
Select Caj_Tarj
dbGoTop()
While !Eof()
	if propio$"S " .and. str(abogado,1)$"04" .and. fecha==xfecha
		tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
		xpos:= ascan(aCartas,{|x| x[1]==titular})
		if xpos==0
			aAdd(aCartas,{titular,{recno(),"T","S"},"Ref:"+alltrim(tarjetas->ntarj),"",{}})
		else
			aAdd(aCartas[xpos,2],{recno(),"T","S"})
			aCartas[xpos,3]+= ","+alltrim(tarjetas->ntarj)
		endif
		if tarjetas->garante<>0 .and. tarjetas->garante<>tarjetas->titular
			xpos:= ascan(aCartas,{|x| x[1]==garante})
			if xpos==0
				aAdd(aCartas,{garante,{recno(),"T","G"},"Ref:Gar."+alltrim(tarjetas->ntarj),"",{}})
			else
				aAdd(aCartas[xpos,2],{recno(),"T","G"})
				aCartas[xpos,3]+= ",Gar."+alltrim(tarjetas->ntarj)
			endif
			xposgar:= ascan(aCartas[xpos,5],{|x| x==tarjetas->titular})
			if xposgar==0
				mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
				aCartas[xpos,4]+= alltrim(mae_cli->nombre)+"/"
				aAdd(aCartas[xpos,5],tarjetas->titular)
			endif
		endif
	endif
	dbSkip()
EndDo
_cartas:= 0
For xpos:= 1 to len(aCartas)
	xdni:= aCartas[xpos,1]
	xRef:= aCartas[xpos,3]
	if mae_cli->(cmpreturn(xdni,,1,.f.))
		pCartaExJudNueva(xdni,xref,aCartas[xpos,4],aCartas[xpos,5])
		_cartas++
	endif
EndFor
Error("Cartas Impresas",str(_cartas))
Return

Procedure pCartaExJudNueva(xdni,xref,xgarantede,aTitulares) //17/08/2018
local taj:= .f.
local auxgas:= 0
param->(nrlock())
ncar:= param->numcarta+1
param->numcarta:= ncar
param->(dbunlock())
param->(dbcommit())
/////////////////////
StartPrint(,1)
? nExpande("DR. ICIKSON GUSTAVO")
? nNegrita(direcc+" - "+telef)
? "---------------------------------------------------------------------------"
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
? nNegrita(PADL("Carta Nø "+alltrim(str(nCar)),70))
?
setTimes(.t.,24)
? "              DEPARTAMENTO LEGAL"
setTimes(.f.)
?
? "SE¥OR/A..:",Mae_Cli->(cmpreturn(xdni,{|| nombre},1,.f.))
? "DOMICILIO:",mae_cli->Domicilio
? "BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))
? "LOCALIDAD:",mae_cli->localidad
? "COD.POST.:",mae_cli->codpost,"    ",xref

AddCarta(nCar,xdni,"LEGAL",xref,,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA PASE A EXTRAJUDICIAL")

if !empty(xgarantede)
	? "                ",nComprime(" QUE ES GARANTIA DE "+xgarantede)
endif

?
?
setTimes(.t.,32)
? "               !ULTIMO AVISO!"
setTimes(.f.)
?
?
?
?
   ? nNegrita("     Sr/a. titular o garante de los cr‚ditos y tarjeta de referencia:")
   ?
   ?
   ? nNegrita("                                              Se comunica a Ud., que el cr‚-")
   ?
   ? nNegrita("     dito y tarjeta de referancia han sido incorporados para  su  cobro  via")
   ?
   ? nNegrita("     EXTRAJUDICIAL, por mora en el pago de los mismos.                      ")
   ?
   ? nNegrita("     A tales efectos es nuestra obligaci¢n comunicarle que sus datos  perso-")
   ?
   ? nNegrita("     nales han sido informados al servicio de datos de MOROSOS  SEVEN,  como")
   ?
   ? nNegrita("     asi tambien se han incorporado cargos a su deuda por  gesti¢n  adminis-")
   ?
   ? nNegrita("     trativa.")
   ?
   ? nNegrita("                                              Por lo mencionado  es  que  le")
   ?
   ? nNegrita("     solicitamos dentro de las 48 horas se apersone por nuestras oficinas en")
   ?
   ? nNegrita("     el horario comercial a los fines de regularizar su situacion, a los  e-")
   ?
   ? nNegrita("     fectos de evitar mayores cargos por costas judiciales y embargos  sobre")
   ?
   ? nNegrita("     sus haberes o remate de bienes oportunamente.                          ")
   ?
   ? nNegrita("                                              Importante: Si al  momento  de")
   ?
   ? nNegrita("     la recepci¢n hubiese regularizado su situaci¢n haga  caso  omiso  a  la")
   ?
   ? nNegrita("     presente nota.                                                         ")
   ?
   ?
   ?
   ?
   ? nNegrita("                                              Dr. ICIKSON GUSTAVO")
   ? nNegrita("                                                     ABOGADO           ")
eject
EndPrint()
Return
