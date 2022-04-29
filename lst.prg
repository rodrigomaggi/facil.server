#include "print.ch"
#include "inkey.ch"


Procedure MailsCobranzas(xfec)
Local xtope:= ctod("")
Local xsexo
local mdni
local xseven
local cantseven
local xmodo:= " "
if xfec<>nil
   xtope:= xfec
else
   nRecu(5,5,10,70)
   @ 6,6 Say "Cobranzas del dia:" Get xtope valid !empty(xtope)
   read
   if lastkey()==27
      return
   endif
   if confirm("Confirma envio de Mails?",{"Si","No"})<>1
      Return
   else
      mendesde("Procesando mails")
   endif
endif
aReciboAbog:= {}
aFiscal:= {}
rec_fac->(dbseek(dtos(xtope),.f.))
while rec_fac->(!eof() .and. fecha==xtope)
   if str(rec_fac->abogado,1)$"045"
      xcod:= rec_fac->codop
   	xcre:= rec_fac->nrocred
	   if  !empty(rec_fac->fiscal) .and. file("/srv/sistema/fe/"+rec_fac->fiscal+".pdf")
		   xpos:= aScan(aFiscal,rec_fac->fiscal)
		   if xpos==0
			   aAdd(aFiscal,rec_fac->fiscal)
				mae_cred->(dbSetOrder(3))
				if mae_cred->(dbseek(xcod+str(xcre,10),.f.))
					xdni := mae_cred->codsolic
					mae_cli->(cmpreturn(xdni,,1,.f.))
					xxxok:= .t. 
					if !("@"$mae_cli->email .and. "."$mae_cli->email)
						xxxok:= .f.
					endif
				else
					xxxok:= .f.
				endif
				if xxxok
					AddMail(mae_cli->codigo,"FAC.ELEC",,,xdni,alltrim(mae_cli->email),'/var/www/phpmailer/pagorealizado.html',.t.)
				endif
         endif
		endif
   else
      xpos:= aScan(aReciboAbog,rec_fac->recibo)
      if xpos==0
         aAdd(aReciboAbog,rec_fac->recibo)
         if abogado->(cmpreturn(rec_fac->abogado,,1,.f.)) .and. !empty(abogado->mail)
            if  file("/srv/sistema/fe/"+alltrim(rec_fac->recibo)+".pdf")
		   	   AddMail(,"FAC.ELEC",,,,,'/var/www/phpmailer/pagorealizado.html',.t.,rec_fac->abogado)
		      endif
         endif
      endif
   endif
	rec_fac->(dbskip())
enddo
if xfec==nil
   menhasta()
endif
Return




Procedure MailTarjNoOpera()
ctrlcart->(dbseek(dtos(mydate()),.f.))
while ctrlcart->(!eof() .and. fecha==mydate())
   if ctrlcart->tipocart=="CLIENTES"
      mae_cli->(dbseek(ctrlcart->dni,.f.))
      if "@"$mae_cli->email .and. "."$mae_cli->email
      //envio mail
      
       lf:= chr(10)
       datos:= "<?php"+lf
       datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
       datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
       datos+= "$email  = '"+alltrim(mae_cli->email)+"';"+lf
       //datos+= "$email  = '"+"rodrigomaggi@gmail.com"+"';"+lf
       datos+= "$tema   = 'Facil Card';"+lf

       datos+= "$body = file_get_contents('/var/www/phpmailer/nousatarjeta.html', dirname(__FILE__));"+lf
       //datos+= "$body = eregi_replace('[\]','',$body);"+lf

       datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
       datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
       datos+= "$body = str_replace('%email%',$email,$body);"+lf
       datos+= "?>"
       memowrit('/datos/sistema/datos.php',datos)
	    
       __run('php -f /var/www/phpmailer/enviar.php')
      
      //fin envio mail      
      endif
   endif
   ctrlcart->(dbskip())
enddo

Return

Procedure lstCtrlTarjBsDias()
nlista:= 31
__empresa:= "BUENOS DIAS"
Startprn(,1)
listas->(cmpreturn(nlista,,1,.f.))
? str(nlista,5)+"-"+listas->descrip
liscli->(dbsetorder(2))
sol_tarj->(dbgotop())
while sol_tarj->(!eof())
   if sol_tarj->codint==2 .and. val(left(sol_tarj->obs,5))==nlista .and. sol_tarj->userid=="POR LIST" .and. sol_tarj->nsolic==-1
      setcomp(.t.)
      liscli->(dbSeek(str(nlista,5)+str(sol_Tarj->titular,8),.t.))
      ? sol_tarj->nsolic,sol_tarj->ntarj,liscli->nombre
      xsolic:= sol_tarj->nsolic
      xtarj:= sol_tarj->ntarj
      xvenc:= sol_tarj->venc
      xrecibo:= 0
      xstatus:= ""
      //if sol_tarj->nsolic>0
         while sol_tarj->(!eof() .and. nsolic==xsolic .and. ntarj==xtarj .and. venc==xvenc)
            if sol_tarj->codint==3
               xstatus+= "REC.PLAST.-"
            endif
            if sol_tarj->codint==4
               xstatus+= "ENVIO-"
            endif
            if sol_tarj->codint==5
               xstatus+= "REC.ENVIO-"
            endif
            if sol_tarj->codint==6
               xstatus+= "ENVIO DEV.-"
            endif
            if sol_tarj->codint==7
               xstatus+= "ACTIV.-"
            endif
            if sol_tarj->codint==8
               xstatus+= "EXTRAV.-"
            endif
            if sol_tarj->codint==9
               xstatus+= "RENOV.-"
            endif
            if sol_tarj->codint==11
               xstatus+= "DESTRUC.-"
            endif
            if !empty(sol_tarj->recibo)
               xrecibo:= sol_tarj->recibo
            endif
            sol_tarj->(dbskip())
         enddo
         ?? "",xrecibo,xstatus
      //endif
      if tarjetas->(cmpreturn(xtarj,,3,.f.))
         ?? " ACTIVADA"
      endif
      /*
      if xrecibo>0
         enviost->(dbsetorder(2))
         if enviost->(dbseek(str(xrecibo,10),.f.))
            while enviost->(!eof() .and. recibo_id==xrecibo)
               ? "    ",enviost->tira,enviost->fecha,enviost->entsal,enviost->fecdev,alltrim(enviost->obs)
               enviost->(dbskip())
            enddo
         endif
      endif
      */
      setcomp(.f.)
      /*
      AddCarta(0,sol_tarj->titular,str(nlista,2),"",0,sol_tarj->titular,"",0,5000,"",__empresa,,"ATENCION A CLIENTES",str(nlista,2))
      clientes->(nrlock())
      clientes->nombre    := liscli->nombre
      clientes->codigo    := sol_tarj->titular
      */

   endif
   work()
   sol_tarj->(dbskip())
enddo
eject
endprn()
Return

Procedure lstTarjSinVarLimite()
startprn(,1)
Tarjetas->(dbgotop())
while Tarjetas->(!eof())
   xok:= .f.
   if Tarjetas->dni == tarjetas->titular
      if !en_ajt(tarjetas->titular)
         if cupones->(dbseek(str(tarjetas->titular),.f.,.t.))
	    if year(cupones->fecalt)>=2005
	       if limcre->(dbseek(str(tarjetas->titular),.f.,.t.))
	          if year(limcre->fecha)<2006
		     xok:= .t.
		  endif
	       endif
	    endif
	 endif
      endif
   endif
   if xok
      ? tarjetas->titular,tarjetas->ntarj,tarjetas->venc
   endif
   Tarjetas->(dbskip())
enddo
eject()
endprn()
Return

Procedure lstCTIncSPag()
h:= 1
select caj_cred
dbGoTop()
while !eof()
   if propio$"S " .and. !empty(fec3) .and. empty(cancela)
      mae_oper->(cmpreturn(caj_cred->codop,,1,.f.))
      mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
      xSaldo:= 0
      xPagos:= 0
      while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
         if cta_cte->fecalt<=fec3
            xSaldo+= cta_cte->(Debe-Haber)
	 else
	    if cta_cte->codint==2
               xPagos+= cta_cte->(haber-debe)
	    endif
	 endif
         cta_cte->(dbSkip())
      enddo

      xdni:= mae_cred->codsolic
      if xsaldo>=600 .and. xPagos==0
         if h==1 .or. prow()>60
	    if h>1
	       eject
	    endif
	    ? "Listado de Incobrables con Saldo de Cuenta Corriente mayor que 600"
	    ? "sin pagos en Incobrables.",myDate(),"Hoja",str(h++,3)
	    ? "CREDITO        DNI     ABOG. INCOB.      SALDO"
	 endif
         ? mae_cred->codop,mae_cred->nrocred,str(xdni,8),abogado,fec3,str(xSaldo,10,2)
      endif 	
   endif
   dbSkip()
enddo
eject
h:= 1
Select Caj_Tarj
dbGoTop()
While !Eof()
   if !empty(fec3) .and. empty(cancela)
      if deuda>=600
         //buscar pagos
	 totpagos:= 0
         aj_tarj->(dbSetOrder(1))
         aj_Tarj->(dbSeek(str(caj_tarj->titular,8)+dtos(caj_tarj->fec3),.t.))
         while aj_Tarj->(!Eof() .and. titular==caj_tarj->titular)
            if !Empty(aj_tarj->Recibo)
               if aj_Tarj->codint==2
                  totpagos+= aj_tarj->haber
               endif
            endif
            aj_tarj->(dbSkip())
         enddo
	
	 if totpagos==0
            if h==1 .or. prow()>60
               if h>1
	          eject
	       endif
	       ? "Listado de Incobrables con Saldo de Cuenta Corriente mayor que 600"
	       ? "sin pagos en Incobrables.",myDate(),"Hoja",str(h++,3)
	       ? "TITULAR ABOG. INCOB.      SALDO"
	    endif 	
            ? titular,abogado,fec3,deuda
	 endif
      endif	
   endif
   dbskip()
Enddo
Return

Procedure LstCredNoOper()
Local xtope:= ctod("")
Local xsexo
local mdni
local xseven
local cantseven
local xmodo:= " "
nRecu(5,5,10,70)
@ 6,6 Say "Creditos que no operan desde:" Get xtope valid !empty(xtope)
@ 7,6 Say "[P]rocesador de Textos/[M]ail" Get xModo Picture "!" valid xModo$"PM"
read
if lastkey()==27
   return
endif
if xModo=="M"
   if confirm("Confirma envio de Mails?",{"Si","No"})<>1
      Return
   else
      mendesde("Procesando mails")
   endif
else
   if confirm("Confirma confeccion de Cartas?",{"Si","No"})<>1
      Return
   else
      mendesde("Procesando cartas")
   endif
endif
select mae_cred
mae_cred->(dbSetOrder(1))
set filter to propio$"S "
mae_cred->(dbgotop())
while mae_cred->(!eof())
   xdni := mae_cred->codsolic
   mae_cli->(cmpreturn(xdni,,1,.f.))
   xxxok:= .t.
   if xmodo=="M"
      //por mail
      if !("@"$mae_cli->email .and. "."$mae_cli->email)
         xxxok:= .f.
      endif
   else
      if mae_cli->nomandardo
         xxxok:= .f.
      endif
   endif
   if tarjetas->(cmpreturn(xdni,,1,.f.))
      xxxok:= .f.
   endif
   if clubpref->(cmpreturn(xdni,,1,.f.))
      if !empty(clubpref->facti)
         xxxok:= .f.
      endif
   endif
   if defunc->(dbseek(xdni,.f.))
      //fallecido
      xxxok:= .f.
   endif
   if xxxok
      xcredmal:= .f.
      while mae_cred->(!eof() .and. codsolic==xdni)
         if mae_cred->cuotadeu>0
	    xcredmal:= .t.
	    exit
	 else
	    //legales
	    if en_ajc(mae_cred->codop,mae_cred->nrocred)
	       xcredmal:= .t.
	       exit
	    else
	       //ver ultimo movimiento en la cuenta corriente
	       if ultpago(mae_cred->cuotas) > xtope
	          xcredmal:= .t.
		  exit
	       endif
	    endif
	 endif
         mae_cred->(dbskip())
      enddo
      if !xcredmal
         //veo seven
         mDni:= rdni(xdni,@xsexo)
         xseven:= .f.
         cantseven:= iSeven(val(mdni),xsexo,,.t.)
         if cantseven[1]<0
            xseven:= .t.
         else
            if cantseven[1]+cantseven[2]>0
               xseven:= .t.
            endif
         endif
         if !xseven
  	    if xmodo=="M"
	       AddMail(mae_cli->codigo,"CREDITOS CAIDOS","",0,xdni,mae_cli->email,'/var/www/phpmailer/nousacredito.html')
	    else   
	       AddCarta(0,mae_cli->codigo,"CREDITOS CAIDOS","",0,xdni,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","CREDITOS CAIDOS")
	    endif   
         endif
      endif
      mae_cred->(dbseek(xdni+1,.t.))
   else
      mae_cred->(dbseek(xdni+1,.t.))
   endif
EndDo
set filter to
menhasta()
Return



Procedure LstTarjNoOper()
Local xtope:= ctod("")
Local xsexo
local mdni
local xseven
local cantseven
local rr
local xmodo:= " "
nRecu(5,5,10,70)
@ 6,6 Say "Tarjetas que no operan desde:" Get xtope valid !empty(xtope)
@ 7,6 Say "[P]rocesador de Textos/[M]ail" Get xModo Picture "!" valid xModo$"PM"
read
if lastkey()==27
   return
endif
if xModo=="M"
   if confirm("Confirma envio de Mails?",{"Si","No"})<>1
      Return
   else
      mendesde("Procesando mails")
   endif
else
   if confirm("Confirma confeccion de Cartas?",{"Si","No"})<>1
      Return
   else
      mendesde("Procesando cartas")
   endif
endif
cantcartas:= 0
problema:= {0,0,0,0,0,0,0,0}
xxcol:= 1
//use cartas/cc.dbf index cartas/cc.ntx new
ctrlcart->(dbsetorder(3))
tarjetas->(dbgotop())
while tarjetas->(!eof())
   //ver si no le mande antes una carta
   //if !cc->(dbSeek(tarjetas->dni,.f.))
   rr:= tarjetas->(recno())
   lfallecido:= .f.
   if defunc->(dbseek(tarjetas->titular,.f.))
      //fallecido
      lfallecido:= .t.
   endif
   xsigo:= .f.   
   if tarjetas->dni==tarjetas->titular .and. !lfallecido
      if xmodo=="M"
         //por mail
         mae_cli->(dbseek(tarjetas->titular,.f.))
         if "@"$mae_cli->email .and. "."$mae_cli->email
	    xsigo:= .t.
	 endif
      else
         xsigo:= .t.
      endif
   endif
   if xsigo
      if xmodo=="P"
         //POR PROCESADOR
         ctrlcart->(dbsetorder(3))
         if ctrlcart->(dbseek(str(Tarjetas->titular)+"CLIENTES",.F.))
            xxok:= .t.
            while ctrlcart->(!eof() .and. dni==tarjetas->titular .and. tipocart=="CLIENTES")
               if ctrlcart->fecha>=mydate()-500
      	          //si hace menos de 500 dias ya le mande una carta del tipo CLIENTES
	          //no le mando nada
	          xxok:= .f.
	          exit
     	       endif
	       ctrlcart->(dbskip())
            enddo
         else
            xxok:= .t.
         endif
      else
         //POR MAIL
         if ctrlcart->(dbseek(str(Tarjetas->titular)+"CLIENTES",.F.))
            xxok:= .t.
            while ctrlcart->(!eof() .and. dni==tarjetas->titular .and. tipocart=="CLIENTES")
               if ctrlcart->fecha>=mydate()-90
      	          //si hace menos de 90 dias ya le mande una carta del tipo CLIENTES
	          //no le mando nada
	          xxok:= .f.
	          exit
     	       endif
	       ctrlcart->(dbskip())
            enddo
         else
            xxok:= .t.
         endif
         
      endif
      if xxok
         //primero veo accion judicial
         if !en_Ajt(Tarjetas->Titular,,Tarjetas->nTarj)
            //veo si opera
            cta_Tarj->(dbseek(str(tarjetas->titular)+dtos(xtope),.t.))
            if cta_tarj->titular<>tarjetas->titular
   	       //veo que tenga saldo <= 0 para ver que no sea un moroso
	       xsaldot:= 0
               cta_Tarj->(dbseek(str(tarjetas->titular),.t.))
	       while cta_tarj->(!eof() .and. titular==tarjetas->titular)
	          xsaldot+= cta_tarj->(debe-haber)
	          cta_tarj->(dbskip())
	       enddo
	       if xsaldot<1
	          //no es moroso
	          //ahora ver creditos morosos o legales
                  xcrok:= .t.
                  mae_Cred->(cmpreturn(tarjetas->titular,,1,.f.))
                  while mae_Cred->(!eof() .and. CODSOLIC==tarjetas->titular)
                     if mae_cred->propio$"S "
                        if mae_cred->cuotadeu>0
	                   xcrok:= .f.
	                   exit
	                else
	                   //legales
	                   if en_ajc(mae_cred->codop,mae_cred->nrocred)
	                      xcrok:= .f.
	                      exit
	                   else
	                      //ver ultimo movimiento en la cuenta corriente
	                      if ultpago(mae_cred->cuotas) > xtope
	                         xcrok:= .f.
	                         exit
	                      endif
	                   endif
	                endif
                     endif
                     mae_cred->(dbskip())
                  enddo
	          if xcrok
                     mae_cred->(dbsetorder(2))
                     mae_Cred->(cmpreturn(tarjetas->titular,,2,.f.))
                     while mae_Cred->(!eof() .and. CODGARA==tarjetas->titular)
                        if mae_cred->propio$"S "
                           if mae_cred->cuotadeu>0
	                      xcrok:= .f.
	                      exit
	                   else
	                      //legales
	                      if en_ajc(mae_cred->codop,mae_cred->nrocred)
	                         xcrok:= .f.
	                         exit
	                      else
	                         //ver ultimo movimiento en la cuenta corriente
	                         if ultpago(mae_cred->cuotas) > xtope
	                            xcrok:= .f.
	                            exit
	                         endif
	                      endif
	                   endif
                        endif
                        mae_cred->(dbskip())
                     enddo
                     mae_cred->(dbSetorder(1))
	          endif
	          if xcrok
                     //veo seven
                     mDni:= rdni(tarjetas->dni,@xsexo)
                     xseven:= .f.
                     cantseven:= iSeven(val(mdni),xsexo,,.t.)
                     if cantseven[1]<0
                        xseven:= .t.
                     else
                        if cantseven[1]+cantseven[2]>0
                           xseven:= .t.
                        endif
                     endif
                     if !xseven
                        mae_cli->(cmpreturn(tarjetas->dni,,1,.f.))
			if xmodo=="M"
			   AddMail(mae_cli->codigo,"CLIENTES CAIDOS","",0,tarjetas->dni,mae_cli->email,'/var/www/phpmailer/nousatarjeta.html')
			else
                           if tarjetas->resumen .and. !mae_cli->nomandardo
   		              cantcartas++
                              if tarjetas->endomi
                                 AddCarta(0,mae_cli->codigo,"CLIENTES CAIDOS","",0,tarjetas->dni,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","CLIENTES CAIDOS")
                              else
                                 AddCarta(0,mae_cli->codigo,"CLIENTES CAIDOS","",0,tarjetas->dni,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","CLIENTES CAIDOS")
                              endif
                           endif
			endif
                     endif
                  endif
               endif
	    endif
         endif
      endif
   endif
   tarjetas->(dbsetorder(1))
   tarjetas->(dbgoto(rr))
   tarjetas->(dbskip())
enddo
menhasta()
Return

Procedure prnreng(t,mot)
if xxcol>6
   xxcol:= 1
endif
if xxcol==1
   if prow()>60
      eject()
   endif
   ?
endif
?? str(t,8),padr(mot,10),""
xxcol++
return


Procedure LstSellados()
local scr:= saveScreen()
local xtot:= 0
local xcant:= 0
xfec1:= xfec2:= mydate()
while dow(xfec2)<>1
   xfec2--
enddo
xfec1:= xfec2-6
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Desde:" get xfec1
   @ 7,6 Say "Hasta:" get xfec2 valid xfec2>=xfec1
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   xcant:= 0
   xtot:= 0
   aLin:= {}
   mae_cred->(dbSetOrder(4))
   mae_cred->(dbSeek(dtos(xfec1),.t.))
   while mae_cred->(!eof() .and. fecalta<=xfec2)
      if mae_cred->exento<>"S"
         xsellado:= round(mae_cred->(impcuota*cuotas*0.010),2) //
         xx:= val(right(str(xsellado,10,2),1))
         if xx>5
            xsellado:= round(xsellado+(.10-(xx/100)),2)
         else
            //if xx==5
            //   xsellado:= round(xsellado,2)
            //else
               xsellado:= round(xsellado-(xx/100),2)
            //endif
         endif
         aAdd(aLin,{mae_cred->(recno()),xsellado})
         //? mae_cred->fecalta,mae_cred->codop,mae_cred->nrocred,str(mae_cred->(impcuota*cuotas),10,2),str(xsellado,10,2)
      endif
      mae_cred->(dbskip())
   enddo
   h:= 1
   aLin:= aSort(aLin,,,{|x,y| str(x[2],10,2)+str(x[1],7)<str(y[2],10,2)+str(y[1],7) })
   for i:= 1 to len(aLin)
      if h==1 .or. prow()>60
         if h>1
	    eject
	 endif
	 ? "Listado de Sellados de Pagare  ",mydate(),"  Hoja",str(h++,3)
	 ? "Periodo:",xfec1,xfec2
	 ? "---------------------------------------------"
	 ? "  Fecha  Cod Credito    Monto Doc.    Sellado"
	 ? "---------------------------------------------"
      endif
      mae_cred->(dbGoto(aLin[i,1]))
      xsellado:= aLin[i,2]
      ? mae_cred->fecalta,mae_cred->codop,mae_cred->nrocred,str(mae_cred->(impcuota*cuotas),10,2),str(xsellado,10,2)
      xcant++
      xtot+= round(xsellado,2)
   endfor
   ?
   ? "Total de Sellados:",str(xtot,10,2)
   ? " Total de Pagares:",str(xcant,10,0)
   eject
   endprn()

Enddo
restore Screen from scr
Return

Procedure LstEJBT()
/*
listado de clientes en extrajudicial de creditos que han cancelado
y que tienen tarjeta o pedido de tarjeta
*/
Startprn(,1)
select caj_cred
dbGoTop()
while !eof()
   if str(abogado,1)$"045" .and. !empty(cancela)
      mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
      xdni:= mae_cred->codsolic
      xok:= 0
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         xok:= 1
      else
         sol_tarj->(dbSetOrder(3))
         if sol_tarj->(dbSeek(xdni,.f.))
            while sol_tarj->(!Eof() .and. titular==xdni)
               if sol_tarj->nproceso==0 .and. (sol_tarj->codint==1 .or. sol_tarj->codint==10)
                  xok:= 2
                  exit
               endif
               sol_tarj->(dbskip())
            enddo
         endif
      endif
      if xok>1
         ? xdni,codop,nrocred,"Solicitante",if(xok==1,"Tarjeta Activa","Tarjeta Pedida")
      endif
      xdni:= mae_cred->codgara
      xok:= 0
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         xok:= 1
      else
         sol_tarj->(dbSetOrder(3))
         if sol_tarj->(dbSeek(xdni,.f.))
            while sol_tarj->(!Eof() .and. titular==xdni)
               if sol_tarj->nproceso==0 .and. (sol_tarj->codint==1 .or. sol_tarj->codint==10)
                  xok:= 2
                  exit
               endif
               sol_tarj->(dbskip())
            enddo
         endif
      endif
      if xok>1
         ? xdni,codop,nrocred,"Garante",if(xok==1,"Tarjeta Activa","Tarjeta Pedida")
      endif
   endif
   dbSkip()
enddo
eject
endprn()
Return

Procedure LstTarjSCF()
//tarjetas sin compras futuras
local ca:= select()
local xok
local dfeccierre
local dfecvencim
local dtasaint:= param->tasa_tar/30
local dmes,dano,dMesAnt,dAnoAnt,xmes,xano,xPer
local scr:= saveScreen()
local xcanti:= 0
local xIntCob:=0,xOtrosGastos:= 0,xAjuste:= 0
local xxop,xxtp,xbl
local h:= 1
local xdni1:= 0
local xdni2:= 99999999

xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
nRecu(4,4,9,35)
@ 5,5 Say "Mes:" Get xPer[2] Picture "99"
@ 6,5 Say "Ano:" Get xPer[1] Picture "9999"
read
dmes:= xPer[2]
dano:= xPer[1]
cierres->(cmpreturn(str(dano,4)+str(dmes,2),,1,.f.))
xmes:= dmes
xano:= dano

if Confirm("Confirma Operación:",{"Si","No"})==1
   Startprn(,1)
   dfeccierre:= cierres->feccierre
   dfecvencim:= cierres->fecvenc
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
   boletin->(dbsetorder(1))
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   lr:= Tarjetas->(LastRec())
   cr:= 0
   While Tarjetas->(!Eof())
      cr++
      xleg:= " "
      xAbo:= 0
      if Tarjetas->DNI==Tarjetas->TITULAR
         xok:= .t.
         if en_Ajt(Tarjetas->Titular,,Tarjetas->nTarj)
            xok:= .f.
         endif
         if xok
            //ver boletin
            xok := !boletin->(dbseek(tarjetas->ntarj,.f.))
         endif
         if xok
            //no tener creditos en legales
            mae_cred->(dbsetorder(1))
            mae_Cred->(cmpreturn(tarjetas->titular,,1,.f.))
            while mae_Cred->(!eof() .and. CODSOLIC==tarjetas->titular)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  xok:= .f.
                  exit
                  // si esta o estuvo en legales no sale
               endif
               mae_cred->(dbskip())
            enddo
         endif
         if xok
            mae_cred->(dbsetorder(2))
            mae_Cred->(cmpreturn(tarjetas->titular,,2,.f.))
            while mae_Cred->(!eof() .and. CODGARA==tarjetas->titular)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  xok:= .f.
                  exit
                  // si esta o estuvo en legales no sale
               endif
               mae_cred->(dbskip())
            enddo
         endif
         if xok
            xCompras:= FComprasTar(Tarjetas->Titular,dmes,dano)
            xok := xCompras==0
         endif
         if xok
            //ver seven
            xok:= !verseven(tarjetas->titular)
         endif
            //
         if xOk
            //titLstTarj(@h,xxop,dmes,dano)
            mae_cli->(cmpreturn(tarjetas->dni,,1,.f.))
            ? tarjetas->dni,tarjetas->ntarj,mae_cli->nombre
            /*
            param->(nrlock())
            ncar:= param->numcarta+1
            param->numcarta:= ncar
            param->(dbunlock())
            param->(dbcommit())
            if tarjetas->endomi
               AddCarta(nCar,mae_cli->codigo,"PROMO ZE","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","PROMO ZE")
            else
               AddCarta(ncar,mae_cli->codigo,"PROMO ZE","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","PROMO ZE")
            endif
            */
            xcanti++
         Endif
      EndIf
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   ? "Total de Tarjetas:",str(xcanti,10)
   eject
   endprn()
endif

restore Screen From Scr
Return nil


Procedure LstTarjetas()
local ca:= select()
local xok
local dfeccierre
local dfecvencim
local dtasaint:= 0
local dmes,dano,dMesAnt,dAnoAnt,xmes,xano,xPer
local scr:= saveScreen()
local xIntCob:=0,xOtrosGastos:= 0,xAjuste:= 0
local xxop,xxtp,xbl
local h:= 1
local xdni1:= 0
local xdni2:= 99999999

xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
xxxttt:= 0
nRecu(4,4,9,35)
@ 5,5 Say "Mes:" Get xPer[2] Picture "99"
@ 6,5 Say "Ano:" Get xPer[1] Picture "9999"
@ 7,7 say "titular" Get xxxttt Picture "99999999"
read
dmes:= xPer[2]
dano:= xPer[1]
cierres->(cmpreturn(str(dano,4)+str(dmes,2),,1,.f.))
xmes:= dmes
xano:= dano

xxop:= confirm("Seleccione:",{"Tarjetas Sin Saldo","Tarjetas Con Saldo"})
if xxop==0
   restore Screen From Scr
   return
endif
if xxop==1
   xbl:= {|| Round(hSaldoActual+hDSaldoActual,2)<0.05}
else
   xbl:= {|| Round(hSaldoActual+hDSaldoActual,2)>=0.05}
endif
xxtp:= confirm("Seleccione:",{"Listado","Sobre"})
if xxtp==0
   restore Screen From Scr
   return
endif
if xxtp==2
   @ 7,5 Say "DNI Desde:" Get xdni1 Picture "99999999"
   @ 8,5 Say "    Hasta:" Get xdni2 Picture "99999999" valid xdni2 >= xdni1
   read
   if lastkey()==27
      restore Screen From Scr
      return
   endif
endif
if Confirm("Confirma Operación:",{"Si","No"})==1
   if xxtp==1
      Startprn(,1)
   endif
   
   dtasaint:= cierres->tem/30 //param->tasa_tar/30
   
   dfeccierre:= cierres->feccierre
   dfecvencim:= cierres->fecvenc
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
      xleg:= " "
      xAbo:= 0
      if Tarjetas->DNI==Tarjetas->TITULAR
         xok:= .t.
         if en_Ajt(Tarjetas->Titular,,Tarjetas->nTarj)
            xok:= .f.
         endif
         if xok
            if xxtp==2
               xok:= tarjetas->titular>=xdni1 .and. tarjetas->titular<=xdni2
            endif
         endif
         if xok
            liquida->(cmpreturn(str(Tarjetas->titular)+str(xano,4)+str(xmes,2),,2,.f.))
            xPagosAnt:= 0
            xDPagosAnt:= 0
            if liquida->Titular==tarjetas->titular
               xSald_Ant:= liquida->SALD_ACT
               xDSald_Ant:= liquida->DSALD_ACT
	       pap:= liquida->punacup
	       pad:= liquida->punacud
	       _pm:= liquida->pagomin
	       _tasaant:= liquida->tasaint
            else
               xSald_Ant:= 0
               xDSald_Ant:= 0
	       pap:= 0
	       pad:= 0
	       _pm:= nil
	       _tasaant:= nil
            endif
            xDCompras:= 0
            xCompras:= ComprasTar(Tarjetas->Titular,dmes,dano,@xDCompras)
            xCompras-= xDCompras
            xIntCobF:= 0
            xIntCobP:= 0
            xDintCob:= 0
            xOtrosGastos:= 0
	    xDOtrosGastos:= 0
            xDescuTarj:= 0
	    xDDescuTarj:= 0
            xAjuste:= 0
	    xDAjuste:= 0
	    xIntCobPD:= 0
	    xIntCobFD:= 0
	    xIntCobPP:= 0
	    xIntCobFP:= 0
	    totb3:= 0
	    
	    if tarjetas->titular==xxxttt
	       error(dtoc(xCierreant),dtoc(dFecCierre),dtoc(xVencAnt))
	       error(dtoc(dfecvencim),str(dtasaint))
	       error(str(pap))
	    endif
            rInt:= InteresTar(Tarjetas->Titular,xCierreAnt,dFecCierre,xVencAnt,dfecvencim,dtasaint,@xPagosAnt,xSald_Ant,@xintCobF,@xIntCobP,@xOtrosGastos,@xDescuTarj,@xAjuste,@xDPagosAnt,xDSald_Ant,@xintCobFD,@xIntCobPD,@totb3,@xDDescuTarj,@xDOtrosGastos,@xDajuste,pap,pad,_pm,_tasaant)
            xInteresesF:= rInt[1,1]
            xDInteresesF:= rInt[2,1]
            xInteresesP:= max(rInt[1,2],0)
            xDInteresesP:= max(rInt[2,2],0)
	    if tarjetas->titular==xxxttt
	       error(str(xInteresesF),str(xInteresesP))
	    endif
///            xIntereses:= rInt[1]
///            xDIntereses:= rInt[2]
            tDebitos:= 0
            if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
               While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
                  tDebitos+= debitos->importe
                  debitos->(dbSkip())
               EndDo
            endif
            xCompras:= Round(xCompras+tDebitos,2)
            hExceso:=0
            if (xCompras+xDCompras)-tarjetas->limcom>0
               hExceso:= round(((xCompras+xDCompras)-tarjetas->limcom)*param->Exceso,2)
            endif
            hSellados:= max(Round((xCompras+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos)*param->sellado,2),0)
            hDSellados:= max(Round((xDCompras+xDInteresesF+xDInteresesP+xIntCobFD+xIntCobPD+xDOtrosGastos)*param->sellado,2),0)
	    
	    /* 
            hSellados:= Round((xCompras+xInteresesP+xInteresesF+xIntCob+hExceso+xOtrosGastos)*param->sellado,2)
            hDSellados:= Round((xDCompras+xDInteresesP+xDInteresesF+xDIntCob)*param->sellado,2)
	    */

            hSaldoActual:= Round(xSald_ant-xPagosAnt+xCompras+hSellados+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos+xAjuste-xDescuTarj,2)
            hDSaldoActual:= Round(xDSald_ant-xDPagosAnt+xDCompras+hDSellados+xDInteresesF+xDInteresesP+xIntCobFD+xIntCobPD+xDOtrosGastos+xDAjuste-xDDescuTarj,2)

	    if tarjetas->titular==xxxttt

            Error("Saldo Ant:"+str(xSald_ant,10,2))
	    Error("Pagos Ant:"+str(xPagosAnt,10,2))
	          Error("Compras:"+str(xCompras,10,2))
		  Error("Sellados:"+str(hSellados,10,2))
		  Error("InteresesF:"+str(xInteresesF,10,2))
		  Error("InteresesP:"+str(xInteresesP,10,2))
		  Error("IntCobF:"+str(xIntCobF,10,2))
		  Error("IntCobP:"+str(xIntCobP,10,2))
		  Error("Exceso:"+str(hExceso,10,2))
		  Error("Gastos:"+str(xOtrosGastos,10,2))
		  Error("Ajuste:"+str(xAjuste,10,2))
		  Error("Descuentos:"+str(xDescuTarj,10,2))
		  Error("saldo actual:"+str(hSaldoActual,10,2))
	   endif

            /*
            hSaldoActual:= Round(xSald_ant-xPagosAnt+xCompras+hSellados+xIntereses+xIntCob+hExceso+xOtrosGastos+xAjuste,2)
            hDSaldoActual:= Round(xDSald_ant-xDPagosAnt+xDCompras+hDSellados+xDIntereses+xDIntCob,2)
	    */
            if eval(xbl)
               if xxtp==1
                  titLstTarj(@h,xxop,dmes,dano)
                  mae_cli->(cmpreturn(tarjetas->dni,,1,.f.))
                  setComp(.t.)
                  ? tarjetas->dni,tarjetas->ntarj,mae_cli->nombre,hSaldoActual,hDSaldoActual
                  setComp(.f.)
               else
                  mae_cli->(cmpreturn(tarjetas->dni,,1,.f.))
                  startprint(,1)
                  SetOrientation(1)
                  marg:= space(66)
                  ?
                  ?
                  ? marg+nNegrita("Señores:")
                  ? marg+nNegrita(mae_cli->nombre)
                  ?
                  ? marg+mae_cli->domicilio
                  if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
                  ? marg+"Barrio",barrios->descrip
                  endif
                  ? marg+"("+alltrim(str(mae_cli->codpost))+")",mae_cli->localidad
                  SetOrientation(0)
                  endprint()
                  sobres->(ndbAppend())
                  sobres->dni:= tarjetas->dni
                  sobres->fecha:= mydate()
                  sobres->hora:= time()
                  sobres->tiposobre:= 2
                  sobres->codsob:= 2
               endif
            EndIf
         Endif
      EndIf
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   if xxtp==1
      eject
      endprn()
   endif
endif

restore Screen From Scr
Return nil

Function titLstTarj(h,x,xmes,xano)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? empresa,"                      Hoja nº:",str(h++,3)
   if x==1
      ? "Listado de Tarjetas Sin Saldo    Periodo:",str(xmes,2)+"/"+str(xano,4)
   else
      ? "Listado de Tarjetas Con Saldo    Periodo:",str(xmes,2)+"/"+str(xano,4)
   endif
   ?
   SetComp(.t.)
   ? "------------------------------------------------------------------------------------------"
   ? "     DNI TARJETA             NOMBRE                                                  SALDO"
   ? "------------------------------------------------------------------------------------------"
   // 12345678 1234567890123456789 12345678901234567890123456789012345678901234567890 1234567890
   SetComp(.f.)
endif
return

Procedure LstListas()
local scr:= saveScreen()
local h:= 1
local xdni1:= 0
local xdni2:= 99999999
xfecha1:= mydate()
xfecha2:= mydate()


xxtp:= confirm("Seleccione:",{"Listado","Carta","Etiqueta","Sobre Comun","Procesador","Borettini"})
if xxtp==0
   restore Screen From Scr
   return
endif
xLista:= 0
nRecu(5,4,11,35)
@ 6,5 Say "Lista Nº:" Get xLista Picture "99999"
@ 7,5 Say "Fecha desde:" Get xfecha1
@ 8,5 Say "      hasta:" Get xfecha2
if xxtp>=2
   @ 9,5 Say "DNI Desde:" Get xdni1 Picture "99999999"
   @10,5 Say "    Hasta:" Get xdni2 Picture "99999999" valid xdni2 >= xdni1
   read
   if lastkey()==27
      restore Screen From Scr
      return
   endif
else
   read
   if lastkey()==27
      restore Screen From Scr
      return
   endif
endif
if Confirm("Confirma Operación:",{"Si","No"})==1
   aCli:= {}
   if xxtp==1
      Startprn(,1)
   endif
   if xxtp==5
      nuse("cartas/clientes.dbf",{},.t.,.t.)
   endif
   if xxtp==6
      numproc:= ActRecurso(40)
      ii:= 1
   endif
   listas->(cmpreturn(xlista,,1,.f.))
   select liscli
   set filter to fecha>=xfecha1 .and. fecha<=xfecha2
   dbgotop()
   liscli->(dbSetOrder(2))
   liscli->(dbSeek(str(xlista,5)+str(xdni1,8),.t.))
   while liscli->(!Eof() .and. lista==xlista .and. dni<=xdni2)
      //control seven creditos etc.
      if xxtp==6 .or. clientenuevo(liscli->dni) //clienteok(liscli->dni)
         do case
         case xxtp==1
            titListas(@h,xlista)
            setComp(.t.)
            ? liscli->dni,liscli->nombre,liscli->domicilio
            setComp(.f.)
         case xxtp==2
            startprint(,1)
            select mae_cli
            marg:= space(10)
            ?
            ?
            ?
            ?
            ?
            ? marg+nNegrita("Sr/a: "+liscli->nombre)
            ? marg+nNegrita(liscli->domicilio)
            if barrios->(cmpreturn(liscli->barrio,,1,.f.))
            ? marg+nNegrita(barrios->descrip)
            endif
            ? marg+nNegrita("("+alltrim(str(liscli->cpostal))+") "+liscli->localidad)
            eject
            endprint()
         case xxtp==4
            startprint(,1)
            SetOrientation(1)
            marg:= space(66)
            ?
            ?
            ? marg+nNegrita("Señor/a:")
            ? marg+nNegrita(liscli->nombre)
            ?
            ? marg+liscli->domicilio
            if barrios->(cmpreturn(liscli->barrio,,1,.f.))
            ? marg+"Barrio",barrios->descrip
            endif
            ? marg+"("+alltrim(str(liscli->cpostal))+")",liscli->localidad
            ?
            ?
            ?
            ?
            ?
            ?
            ?
            ?
            ?
            ? marg+space(30),liscli->lista
            SetOrientation(0)
            endprint()
            sobres->(ndbAppend())
            sobres->dni:= liscli->dni
            sobres->fecha:= mydate()
            sobres->hora:= time()
            sobres->tiposobre:= 2
            sobres->codsob:= 5
            sobres->lista:= xlista
         case xxtp==3
            aAdd(aCli,liscli->(recno()))
         case xxtp==5
            if mae_cli->(dbSeek(liscli->dni,.f.))
               clientes->(ndbAppend())
               clientes->nombre    := mae_cli->nombre
               clientes->codigo    := mae_cli->codigo
               clientes->apecas    := mae_cli->apecas
               clientes->estciv    := mae_cli->estciv
               clientes->sexo      := mae_cli->sexo
               clientes->fecnac    := mae_cli->fecnac
               clientes->tipodoc   := mae_cli->tipodoc
               clientes->domicilio := mae_cli->domicilio
               clientes->barrio    := mae_cli->barrio
               barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
               clientes->nombarrio := barrios->descrip
               clientes->codpost   := alltrim(str(mae_cli->codpost))
               clientes->telefono  := mae_cli->telefono
               clientes->localidad := mae_cli->localidad
               clientes->email     := mae_cli->email
	       clientes->motivo    := str(xlista,5)+"-"+listas->descrip
	       clientes->fecha     := myDate()
            else
               clientes->(ndbAppend())
               clientes->codigo    := liscli->dni
               clientes->nombre    := liscli->nombre
               clientes->domicilio := liscli->domicilio
               clientes->barrio    := liscli->barrio
               barrios->(cmpreturn(liscli->barrio,,1,.f.))
               clientes->nombarrio := barrios->descrip
               clientes->codpost   := alltrim(str(liscli->cpostal))
               clientes->telefono  := liscli->telefono
               clientes->localidad := liscli->localidad
	       clientes->motivo    := str(xlista,5)+"-"+listas->descrip
	       clientes->fecha     := myDate()
            endif
	 case xxtp==6
	    //pedidos a borettini
	    //1) ir armando el tarjetas.txt
	    //2) cargar el mae_cli...
	    //3) armar la solicitud de tarjeta con -1
	    //4) hacer el pedido a borettini con -1
	    if liscli->dni>0
    	       _venc:= lstday(fstday(myDate())+370+370)
               sol_tarj->(ndbAppend())
               sol_tarj->nproceso := numproc
               sol_tarj->nsolic:= -1
               sol_tarj->titular:= liscli->dni
               sol_tarj->fecha:= myDate()
               sol_tarj->codint:= 1
               sol_tarj->ntarj:= "10-00-"+strzero(liscli->dni,8)+"-01"
               sol_tarj->venc:= lstday(_venc)
               sol_tarj->userid:= "POR LISTA"
               sol_tarj->(ndbAppend())
               sol_tarj->nproceso := numproc
               sol_tarj->nsolic:= -1
               sol_tarj->titular:= liscli->dni
               sol_tarj->fecha:= myDate()
               sol_tarj->codint:= 2
               sol_tarj->ntarj:= "10-00-"+strzero(liscli->dni,8)+"-01"
               sol_tarj->venc:= lstday(_venc)
               sol_tarj->userid:= "POR LISTA"
	       sol_tarj->obs:= str(xlista,5)+"-"+listas->descrip
               plastico->(ndbAppend())
               replace plastico->nproceso with numproc
               replace plastico->fecha   with myDate()
               replace plastico->norden  with ii
               replace plastico->titular with liscli->dni
               replace plastico->nombre  with liscli->nombre
               replace plastico->tarjeta with "10 00 "+strzero(liscli->dni,8)+" 01"
               replace plastico->vto     with lstday(_venc)
               replace plastico->status  with "N"
	       //agregar al archivo de promociones...
	       cupprom->(ndbappend())
	       cupprom->dni:= liscli->dni
	       cupprom->tarjeta:= "10-00-"+strzero(liscli->dni,8)+"-01"
	       ii++
	    endif
         endcase
      endif
      say(liscli->dni,24,01)
      liscli->(dbSkip())
   EndDo
   dbcommitall()
   dbunlockall()
   select liscli
   set filter to
   if xxtp==6
      Error("Procesar disco numero:"+str(numproc,10))
   endif
   if xxtp==1
      eject
      endprn()
   endif
   if xxtp==3
      xcol:= 1
      xFila:= 1
      aHoja:= {}
      For i:= 1 to len(acli)
         liscli->(dbGoto(aCli[i]))
         sobres->(ndbAppend())
         sobres->dni:= liscli->dni
         sobres->fecha:= mydate()
         sobres->hora:= time()
         sobres->tiposobre:= 3
         sobres->codsob:= 5
         sobres->lista:= xlista
         if xcol>3
            xcol:= 1
            xFila++
         endif
         if xFila>8
            Error("INSERTE ETIQUETAS EN XEROX")
            startprint(pchorrotinta,1)
            xFila:= 1
            For j:= 1 to min(len(aHoja),63)
               if right(str((j+5)/8,10,2),2)=="00"
                  setComp(.t.)
                  SetNegrita(.t.)
               endif
               for co:= 1 to 3
                  ?? aHoja[j,co]," "
               endfor
               ?
               if j==40
                  ?
               endif
               if right(str((j+5)/8,10,2),2)=="00"
                  SetNegrita(.f.)
                  setComp(.f.)
               endif
            EndFor
            endPrint()
            aHoja:= {}
         endif
         if xCol==1
            aAdd(aHoja,{"","",""})
            xPos:= len(aHoja)
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
         endif
         xStr:= padr(liscli->nombre,25)
         aHoja[xpos,xCol]:= xstr
         xStr:= padr(liscli->domicilio,53)
         aHoja[xpos+2,xCol]:= xstr
         if barrios->(cmpreturn(liscli->barrio,,1,.f.))
            xStr:= padr(barrios->descrip,25)
            aHoja[xpos+3,xCol]:= xstr
            xStr:= padr("("+alltrim(str(liscli->cpostal))+") "+liscli->localidad,25)
            aHoja[xpos+4,xcol]:= xstr
         else
            xStr:= padr("("+alltrim(str(liscli->cpostal))+") "+liscli->localidad,25)
            aHoja[xpos+3,xcol]:= xstr
         endif
         xCol++
      endFor
      if len(aHoja)>=1
         Error("INSERTE ETIQUETAS EN HP 640")
         startprint(pchorrotinta,1)
         For j:= 1 to min(len(aHoja),63)
            if right(str((j+5)/8,10,2),2)=="00"
               setComp(.t.)
               SetNegrita(.t.)
            endif
            for co:= 1 to 3
               ?? aHoja[j,co]," "
            endfor
            ?
            if j==40
               ?
            endif
            if right(str((j+5)/8,10,2),2)=="00"
               SetNegrita(.f.)
               setComp(.f.)
            endif
         EndFor
         EndPrint()
      Endif
   endif
endif
restore Screen From Scr
Return nil

Function titListas(h,xlista)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? empresa,"                      Hoja nº:",str(h++,3)
   ? "Listas de Clientes ",str(xlista,5),"   Fecha desde:",xfecha1,xfecha2
   ?
   SetComp(.t.)
   ? "------------------------------------------------------------------------------------------"
   ? "     DNI NOMBRE                 DOMICILIO"
   ? "------------------------------------------------------------------------------------------"
   SetComp(.f.)
endif
return

Procedure MuniLstListas()
local scr:= saveScreen()
local h:= 1
local xdni1:= 0
local xdni2:= 99999999
xfecha1:= mydate()
xfecha2:= mydate()


if Confirm("Confirma Operación:",{"Si","No"})==1
   nuse("cartas/cli2.dbf",{},.t.,.t.)
   select muni
   dbgotop()
   //dbSeek(8410146,.f.)
   //dbskip()
   while muni->(!Eof())
      //control seven creditos etc.
      if clienteok(muni->documento)
         if mae_cli->(dbSeek(muni->documento,.f.))
            cli2->(ndbAppend())
            cli2->nombre    := mae_cli->nombre
            cli2->codigo    := mae_cli->codigo
            cli2->apecas    := mae_cli->apecas
            cli2->estciv    := mae_cli->estciv
            cli2->sexo      := mae_cli->sexo
            cli2->fecnac    := mae_cli->fecnac
            cli2->tipodoc   := mae_cli->tipodoc
            cli2->domicilio := mae_cli->domicilio
            cli2->barrio    := mae_cli->barrio
            barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
            cli2->nombarrio := barrios->descrip
            cli2->codpost   := alltrim(str(mae_cli->codpost))
            cli2->telefono  := mae_cli->telefono
            cli2->localidad := mae_cli->localidad
            cli2->email     := mae_cli->email
         else
            cli2->(ndbAppend())
            cli2->codigo    := muni->documento
            cli2->nombre    := muni->nombres
            cli2->domicilio := muni->(alltrim(alltrim(calle)+" "+alltrim(nro)+" "+alltrim(piso)+" "+alltrim(dpto)))
            cli2->nombarrio := muni->barrio
            cli2->localidad := muni->locali
         endif
      endif
      muni->(dbSkip())
   EndDo
   dbunlockall()
   dbcommitall()
endif
restore Screen From Scr
Return nil

Function clientenuevo(xdni)
local xsexo
local cantseven
local mdni
local ok:= .f.
select mae_cli
if mae_cli->(dbSeek(xdni,.f.))
   //ver si tiene tarjeta
   xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
   xtarjg:= tarjetas->(cmpreturn(xdni,,4,.f.))
   btarjs:= btarjeta->(cmpreturn(xdni,,1,.f.))
   btarjg:= btarjeta->(cmpreturn(xdni,,4,.f.))
   //ver si tiene credito solic
   xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
   //ver si tiene credito garante
   xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
   if xtarjs .or. xtarjg .or. btarjs .or. btarjg .or. xcres .or. xcreg
      ok:= .f.
   else
      //no opero con nada
      //ver seven
      mDni:= rdni(xDni,@xsexo)

      xseven:= .f.
      cantseven:= iSeven(val(mdni),xsexo,,.t.)
      if cantseven[1]<0
         xseven:= .t.
      else
         if cantseven[1]+cantseven[2]>0
            xseven:= .t.
         endif
      endif
      ok:= !xseven
   endif
else
   //no es cliente
   //ver seven
   mDni:= rdni(xDni,@xsexo)

   xseven:= .f.
   cantseven:= iSeven(val(mdni),xsexo,,.t.)
   if cantseven[1]<0
      xseven:= .t.
   else
      if cantseven[1]+cantseven[2]>0
         xseven:= .t.
      endif
   endif
   ok:= !xseven
endif
Return ok


Function clienteok(xdni)
local ok
local xsexo
local cantseven
local mdni
select mae_cli
if mae_cli->(dbSeek(xdni,.f.))
   //ver si tiene tarjeta
   xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
   xtarjg:= tarjetas->(cmpreturn(xdni,,4,.f.))
   btarjs:= btarjeta->(cmpreturn(xdni,,1,.f.))
   btarjg:= btarjeta->(cmpreturn(xdni,,4,.f.))
   //ver si tiene credito solic
   xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
   //ver si tiene credito garante
   xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
   ok:= .f.
   while .t.
      if xtarjs .or. xtarjg
         //el cliente no tiene que tener tarjeta
         exit
      endif
      //tener tarjeta solic o garante o credito solic o garante
      operotcs:= .f.
      operotcg:= .f.
      boperotcs:= .f.
      boperotcg:= .f.
      operocrs:= .f.
      operocrg:= .f.
      if xcres .or. xcreg .or. btarjs .or. btarjg
         //ver seven
         //xseven := moroso->(cmpreturn(rdni(xdni),,1,.f.))
         mDni:= rdni(xDni,@xsexo)

         xseven:= .f.
         cantseven:= iSeven(val(mdni),xsexo,,.t.)
         if cantseven[1]<0
            xseven:= .t.
         else
            if cantseven[1]+cantseven[2]>0
               xseven:= .t.
            endif
         endif
	 ok:= !xseven
         //no seven
         if xseven
            exit
         endif
         if xcres
            xsen:= .f.
            mae_Cred->(cmpreturn(xdni,,1,.f.))
            operocrs:= .t.
            while mae_Cred->(!eof() .and. CODSOLIC==xdni)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  xsen:= .t.
                  exit
                  // si esta o estuvo en legales no sale
               endif
               if mae_cred->propio$"S "
                  if mae_cred->cuotAdeu > 0
                     xsen:= .t.
                     exit
                     //si tiene credito activo no sale
                  endif
                  //ojo ver acta
               endif
               mae_cred->(dbskip())
            enddo
            if xsen
               exit
            endif
         endif
         if xcreg
            xsen:= .f.
            mae_Cred->(cmpreturn(xdni,,2,.f.))
            operocrg:= .t.
            while mae_Cred->(!eof() .and. CODGARA==xdni)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  xsen:= .t.
                  exit
               endif
               if mae_cred->propio$"S "
                  if mae_cred->cuotAdeu > 0
                     xsen:= .t.
                     exit
                     //si tiene credito activo no sale
                  endif
                  //ojo ver acta
               endif
               mae_cred->(dbskip())
            enddo
            if xsen
               exit
            endif
         endif
         //blue card
         if btarjs
            //tarjeta solicitante
            //ver si opero es decir si tuvo algun pago
            //si no tuvo ningun pago tiene que tener por lo menos un credito
            //solic o garante ok
            btarjleg:= .f.
            if btarjeta->(cmpreturn(xdni,,1,.f.))
               btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
               if btarjleg
                  //tarjeta en legales
                  exit
               endif
            endif
         endif
         if btarjg
            //tarjeta garante
            //ver si opero es decir si tuvo algun pago
            //si no tuvo ningun pago tiene que tener por lo menos un credito
            //solic o garante ok
            btarjleg:= .f.
            if btarjeta->(cmpreturn(xdni,,4,.f.))
                btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                if btarjleg
                   exit
                endif
            endif
         endif
         ok:= .t.
      else
         //no opero con nada
         //ver seven
         //xseven := moroso->(cmpreturn(rdni(xdni),,1,.f.))
         mDni:= rdni(xDni,@xsexo)

         xseven:= .f.
         cantseven:= iSeven(val(mdni),xsexo,,.t.)
         if cantseven[1]<0
            xseven:= .t.
         else
            if cantseven[1]+cantseven[2]>0
               xseven:= .t.
            endif
         endif
         ok:= !xseven
      endif
      exit
   enddo
else
   //no es cliente
   //ver seven
   //ver seven
   operotcs:= .f.
   operotcg:= .f.
   boperotcs:= .f.
   boperotcg:= .f.
   operocrs:= .f.
   operocrg:= .f.
   //xseven := moroso->(cmpreturn(rdni(xdni),,1,.f.))
   mDni:= rdni(xDni,@xsexo)

   xseven:= .f.
   cantseven:= iSeven(val(mdni),xsexo,,.t.)
   if cantseven[1]<0
      xseven:= .t.
   else
      if cantseven[1]+cantseven[2]>0
         xseven:= .t.
      endif
   endif
   ok:= !xseven
endif
Return ok
