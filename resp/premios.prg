#include "print.ch"
#include "inkey.ch"

Procedure testpremio()
local xdni:= 0
local tdni:= {}
select cupones
dbsetorder(0)
dbgobottom()
while !bof() .and. diacorte==ctod("21/08/2010")
   if ascan(tdni,cupones->titular)==0
      aAdd(tdni,cupones->titular)
   endif
   dbskip(-1)
enddo
for j:= 1 to len(tdni)
   getpremiocupon(tdni[j],ctod("21/08/2010"))
endfor
/*
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Dni" Get xdni Picture "99999999"
   read
   if lastkey()==27
      exit
   endif
   error(str(GetPremioCupon(xdni,ctod("21/08/2010"))))
enddo
*/
return

Procedure GetPremioCupon(xtitular,fdiacorte)
local aCupones:= {}
local pCupones:= {}
local c
local ca:= select()
local rta:= 0
local aux
local recpromopre:= 0
select promo
dbgotop()
while !eof()
   if habilitado .and. desde<=mydate() .and. mydate()<=hasta
      cuppromo:= {}
      promopre->(dbsetorder(1))
      promopre->(dbseek(str(promo->id),.f.))
      while promopre->(!eof() .and. promo_id==promo->id)
         if premios->(cmpreturn(promopre->premio_id,,1,.f.))
            //registrar el premio
	    if premios->tipo=="PC "
               cupones->(dbsetorder(1)) 
               cupones->(dbseek(str(xtitular,8)+dtos(fdiacorte),.f.,.t.)) //buscar el anterior
               while cupones->(!bof() .and. titular==xtitular .and. diacorte==fdiacorte) // .and. diacorte==fdiacorte)
	          if empty(cupones->premioid) 
		     pppok:= .t.
		     if !empty(premios->comercios) 
		        if !(","+alltrim(str(cupones->comercio))+","$","+strtran(alltrim(premios->comercios)," ","")+",")
  		           pppok:= .f.
			endif   
		     endif
		     if !empty(premios->comexc) 
		        if (","+alltrim(str(cupones->comercio))+","$","+strtran(alltrim(premios->comexc)," ","")+",")
		           pppok:= .f.
			endif   
		     endif
		     if pppok
    	                aAdd(cuppromo,cupones->(recno()))
	             endif
                  endif
		  cupones->(dbskip(-1))
	       enddo	       
	       recpromopre:= promopre->(recno())
	       exit 
	       //solo un cupon de proxima compra
	    endif
         endif
         promopre->(dbskip())
      enddo
      for cp:= 1 to len(cuppromo)
         cupones->(dbgoto(cuppromo[cp]))
	 if cupones->premioid==0
  	    feccup:= fstday(cupones->fecmov)
            aCupones:= {}
            regla:= ""
            select promodet
            promodet->(dbsetorder(1))
            promodet->(dbseek(str(promo->id),.f.))
            while promodet->(!eof() .and. promo_id==promo->id)
               regla+= strtran(strtran(upper(alltrim(Y_O_I)),"Y",".AND."),"O",".OR.")
   	       xreglaok:= .f.
	       do Case
               Case promodet->Tipo=="C  " .and. !empty(xtitular) //cupon 
   	          pCupones:= {}
	          xreglaok:= .f.
	          xcantcupok:= 0
                  cupones->(dbsetorder(1)) 
                  cupones->(dbgoto(cuppromo[cp]))
	          cupones->(dbskip(-1))
                  while cupones->(!bof() .and. titular==xtitular .and. diacorte>=fdiacorte-60) 
	             if fstday(cupones->fecmov)==feccup .and. empty(cupones->premioid)
	                auxreglaok:= .t.
	                if !(cupones->cuotas>=cant_desde .and. if(round(cant_hasta,2)==0,.t.,cupones->cuotas<=cant_hasta))
                           auxreglaok:= .f.
	                endif
	                if !(cupones->total>=mon_desde .and. if(round(mon_hasta,2)==0,.t.,cupones->total<=mon_hasta))
	                   auxreglaok:= .f.
	                endif
	                if !empty(com_inc)
	                   if !(","+alltrim(str(cupones->comercio))+","$","+strtran(alltrim(com_inc)," ","")+",")
  	                      auxreglaok:= .f.
	                   endif
	                endif
	                if !empty(com_exc)
	                   if (","+alltrim(str(cupones->comercio))+","$","+strtran(alltrim(com_exc)," ","")+",")
  	                      auxreglaok:= .f.
	                   endif
	                endif
	   	        if auxreglaok
	   	           aAdd(pCupones,cupones->(recno()))
	   	           xcantcupok++
		   	   xreglaok:= .t.
		        endif
	             endif  
	             cupones->(dbskip(-1))
	          enddo
 	          if xreglaok .and. xcantcupok<promodet->cantcup
	             //no hay cupones suficientes
	             xreglaok:= .f.
	          endif	       
 	          if xreglaok
                     cupones->(dbgoto(cuppromo[cp]))
	             aAdd(aCupones,{cupones->nrocupon,cupones->(recno()),promodet->Tipo})
                     for c:= 1 to len(pcupones)
	                cupones->(dbgoto(pCupones[c]))
	                aAdd(aCupones,{cupones->nrocupon,cupones->(recno()),promodet->Tipo})
		     endfor
	          else
	   	     pcupones:= {}
                  endif
               endCase
               regla+= if(xreglaok,".t.",".f.")
               regla+= strtran(strtran(upper(alltrim(Y_O_D)),"Y",".AND."),"O",".OR.")
               promodet->(dbskip())
            enddo
            xregla := &regla.
            if !xregla
	       cuppromo[cp]:= 0
	       aCupones:= {}
	    else
	       //este cupon que se controlo cumple con las reglas de
	       //la promocion
               cupones->(dbgoto(cuppromo[cp]))
               promopre->(dbgoto(recpromopre))
               if premios->(cmpreturn(promopre->premio_id,,1,.f.))
	          //registrar el premio
     	          xid:= actRecurso(74)
	          premio->(ndbappend())
	          premio->id:= xid
	          premio->fecha:= mydate()
	          premio->hora:= time()
	          scupones:= ""
	          for c:= 1 to len(aCupones)
	             scupones+= "^"+alltrim(aCupones[c,3])+"|"+alltrim(str(aCupones[c,1],10,0))
	   	     cupones->(dbgoto(aCupones[c,2]))
		     cupones->(nrlock())
		     cupones->premioid:= xid
	          endfor
	          if !empty(scupones)
	             scupones+= "^"
   	             premio->cupones:= scupones
	          endif
	          premio->titular:= xtitular
	          premio->premio_id:= premios->id
	          premio->detalle:= premios->detalle
	          premio->tipo:= premios->tipo
	          premio->importe:= premios->importe
	          premio->porcentaje:= premios->porcentaje
	          premio->premio:= premios->premio
	          premio->formapago:= premios->formapago
	          premio->xx:= premios->xx
	          premio->comercios:= premios->comercios
	          premio->comexc:= premios->comexc
		  rta+= premios->importe
               endif
            endif
         endif	    
      endfor
   endif    
   select promo
   dbskip()
enddo
select (ca)
Return rta



Procedure xxxGetPremioCupon(xdni)
local xtitular:= 0
local aCupones:= {}
local aCreditos:= {}
local aRecibos:= {}
xtitular:= val(tarjetas->(cmpreturn(xdni,{|| titular},1,.f.,.t.)))
//no participan de promociones ni extrajud ni legales...
select promo
dbgotop()
while !eof()
   if habilitado .and. desde<=mydate() .and. mydate()<=hasta
      aCupones:= {}
      aCreditos:= {}
      aRecibos:= {}
      regla:= ""
      select promodet
      promodet->(dbsetorder(1))
      promodet->(dbseek(str(promo->id),.f.))
      while promodet->(!eof() .and. promo_id==promo->id)
         regla+= strtran(strtran(upper(alltrim(Y_O_I)),"Y",".AND."),"O",".OR.")
	 xreglaok:= .f.
	 do Case
         Case promodet->Tipo=="C  " .and. !empty(xtitular) //cupon 
	    //buscar un cupon con fecha de hoy
	    //de cuotas
	    //CANT_DESDE CANT_HASTA
    	    //MON_HASTA MON_DESDE
	    //aca tengo que controlar si tengo un cupon para el xdni
	    //y ver si cumple con las reglas
	    //y no fue usado en otra promo
	    xreglaok:= .f.
	    cupones->(dbsetorder(1)) 
	    cupones->(dbseek(str(xtitular,8),.f.))
	    while cupones->(!eof() .and. titular==xtitular)
	       if cupones->fecalt==mydate() //.and. empty(cupones->premioid)
	          auxreglaok:= .t.
	          if !(cupones->cuotas>=cant_desde .and. if(round(cant_hasta,2)==0,.t.,cupones->cuotas<=cant_hasta))
                     auxreglaok:= .f.
	          endif
	          if !(cupones->total>=mon_desde .and. if(round(mon_hasta,2)==0,.t.,cupones->total<=mon_hasta))
	             auxreglaok:= .f.
	          endif
	          if !empty(com_inc)
	             if !(","+alltrim(str(cupones->comercio))+","$","+strtran(alltrim(com_inc)," ","")+",")
  	                auxreglaok:= .f.
	             endif
	          endif
	          if !empty(com_exc)
	             if (","+alltrim(str(cupones->comercio))+","$","+strtran(alltrim(com_exc)," ","")+",")
  	                auxreglaok:= .f.
	             endif
	          endif
		  if auxreglaok
		     aAdd(aCupones,{cupones->nrocupon,cupones->(recno()),promodet->Tipo})
		     xreglaok:= .t.
		  endif
	       endif  
	       cupones->(dbskip())
	    enddo
	 Case promodet->Tipo=="P  " //prestamo
	    //buscar un credito con fecha de hoy
	    //de cuotas
	    //CANT_DESDE CANT_HASTA
    	    //MON_HASTA MON_DESDE
            //PLAN_INC PLAN_EXC
	    xreglaok:= .f.
	    mae_cred->(dbsetorder(4))
	    mae_cred->(dbseek(dtos(mydate()),.f.))
	    while mae_cred->(!eof() .and. fecalta==mydate())
               if mae_cred->codsolic==xdni .or. mae_cred->codgara==xdni //.and. empty(mae_cred->premioid)
	          auxxreglaok:= .t.
  	          if !(mae_cred->cuotas>=cant_desde .and. if(cant_hasta==0,.t.,mae_cred->cuotas<=cant_hasta))
                     auxreglaok:= .f.
	          endif
	          if !(mae_cred->(round(impcuota*cuotas,2))>=mon_desde .and. if(mon_hasta==0,.t.,mae_cred->(round(impcuota*cuotas,2))<=mon_hasta))
	             auxreglaok:= .f.
	          endif
	          if !empty(com_inc)
	             if !(","+alltrim(mae_cred->codop)+","$","+strtran(alltrim(com_inc)," ","")+",")
  	                auxreglaok:= .f.
	             endif
	          endif
	          if !empty(com_exc)
	             if (","+alltrim(mae_cred->codop)+","$","+strtran(alltrim(com_exc)," ","")+",")
  	                auxreglaok:= .f.
	             endif
	          endif
		  if auxreglaok
		     xreglaok:= .t.
		     aAdd(aCreditos,{mae_cred->codop,mae_cred->nrocred,mae_cred->(recno()),promodet->Tipo})
		  endif
	       endif
	       mae_cred->(dbskip())
	    enddo
	 Case promodet->Tipo=="T  " //TARJETA
	    //BUSCAR SI HOY SACO LA TARJETA
	    
	 Case promodet->Tipo=="A  " //TARJETA
	    //BUSCAR SI HOY CARGO UN ADICIONAL

	 Case promodet->Tipo=="R  " //renovo un credito

	 Case promodet->Tipo=="PP " //PAGO DEL PRESTAMO //VER MONTO DEL PAGO
             //PORC_PAGO //DIAS_VTO dias antes del vto
     	     //MON_HASTA MON_DESDE
             //PLAN_INC PLAN_EXC

	     cta_cte->(dbsetorder(1))
	     for tc:= 1 to 2
	        if tc==1
	           mae_cred->(dbsetorder(1))
		   bbloque:= {|| mae_cred->(!eof() .and. codsolic==xdni)}
	        else
	           mae_cred->(dbsetorder(2))
		   bbloque:= {|| mae_cred->(!eof() .and. codgara==xdni)}
	        endif
	        mae_cred->(dbseek(xdni,.f.))
	        while eval(bbloque) 
	           auxreglaok:= .t.
  	           if !(mae_cred->cuotas>=cant_desde .and. if(cant_hasta==0,.t.,mae_cred->cuotas<=cant_hasta))
                      auxreglaok:= .f.
	           endif
	           if !(mae_cred->(round(impcuota*cuotas,2))>=mon_desde .and. if(mon_hasta==0,.t.,mae_cred->(round(impcuota*cuotas,2))<=mon_hasta))
	              auxreglaok:= .f.
	           endif
	           if !empty(com_inc)
	              if !(","+alltrim(mae_cred->codop)+","$","+strtran(alltrim(com_inc)," ","")+",")
  	                 auxreglaok:= .f.
	              endif
	           endif
	           if !empty(com_exc)
	              if (","+alltrim(mae_cred->codop)+","$","+strtran(alltrim(com_exc)," ","")+",")
  	                 auxreglaok:= .f.
	              endif
	           endif
                   if auxreglaok
                      xrecibo:= ""
                      xrecno:= 0
                      xrecrecibo:= 0
	              xpagos:= {}
		      xtotpagos:= 0
		      xpagavto:= 0
		      xctavto:= 0 
		      //buscar ultimo recibo
	              cta_cte->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
	              while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
	                 if cta_cte->codint==2 .and. cta_cte->fecalt==mydate()
			    if empty(xrecibo)
			       if rec_fac->(cmpreturn(dtos(mydate())+cta_cte->recibo,,1,.f.)) //.and. empty(rec_fac->premioid)
 		                  xrecrecibo:= 0
                                  while rec_fac->(!eof() .and. fecha==mydate() .and. recibo==cta_cte->recibo)			       
				     if rec_fac->codop==cta_cte->codop .and. rec_fac->nrocred==cta_cte->nrocred
			                xrecrecibo:= rec_fac->(recno())
					exit
				     endif
				     rec_fac->(dbskip())
				  enddo
				  if !empty(xrecrecibo)
			             xrecibo:= cta_cte->recibo
			             xrecno:= cta_cte->(recno())			       
				  endif
			       endif			       
			    else
			       if xrecibo<>cta_cte->recibo .and. xrecno<cta_cte->(recno())
			          if rec_fac->(cmpreturn(dtos(mydate())+cta_cte->recibo,,1,.f.)) //.and. empty(rec_fac->premioid)
 		                     xrecrecibo:= 0
                                     while rec_fac->(!eof() .and. fecha==mydate() .and. recibo==cta_cte->recibo)			       
				        if rec_fac->codop==cta_cte->codop .and. rec_fac->nrocred==cta_cte->nrocred
			                   xrecrecibo:= rec_fac->(recno())
					   exit
				        endif
				        rec_fac->(dbskip())
				     enddo
				     if !empty(xrecrecibo)
			                xrecibo:= cta_cte->recibo
			                xrecno:= cta_cte->(recno())			       
				     endif
			          endif			       
			       endif
			    endif
			 endif
			 cta_cte->(dbskip())
		      enddo
		      //fin buscar
		      if !empty(xrecibo)
	                 cta_cte->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
	                 while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
	                    if cta_cte->codint==2 .and. cta_cte->fecalt==mydate() .and. cta_cte->recibo==xrecibo
		               xpos:= ascan(xpagos,{|x| x[1]==cta_cte->cuota})
		   	       if xpos==0
			          auxvto:= VencimCuot(cta_cte->cuota)
			          if mydate() <= auxvto-promodet->dias_vto 
			             aAdd(xpagos,{cta_cte->cuota,cta_cte->(haber-debe),auxvto})
  			             xpagavto+= cta_cte->(haber-debe)				  
			          endif
			       else
			          xpagos[xpos,2]+= cta_cte->(haber-debe)
			          xpagavto+= cta_cte->(haber-debe)
			       endif
			       xtotpagos+= cta_cte->(haber-debe)
		            endif
	                    cta_cte->(dbskip())
	                 enddo
		         if round(xpagavto,2)<=0
		            auxreglaok:= .f.
		         else
		            if promodet->monto_pago>0
		               //si tiene un pago tantos dias antes del vencimiento
		      	       //superior a x monto tiene premio
		               if round(xpagavto,2)<promodet->monto_pago
			          auxreglaok:= .f.
			       endif		   
		            endif
		            if promodet->porc_pago>0
		               //si tiene un pago tantos dias antes del vencimiento
		   	       //y con ese pago es superior al x% de la cuota
			       //tiene premio
			       auxregla:= .f.
			       for xpos:= 1 to len(xpagos)
		                  if round(xpagos[xpos,2],2)>round(mae_cred->impcuota*(promodet->porc_pago/100),2)
			             auxregla:= .t.
			          endif
			       endfor
			       if !auxregla
			          auxreglaok:= .f.
			       endif
		            endif
		         endif
		      else
		         auxreglaok:= .f.
			 //no hay recibo
                      endif		
		   endif     
		   if auxreglaok
		      xreglaok:= .t.
		      aAdd(aRecibos,{mae_cred->codop,mae_cred->nrocred,xrecrecibo,promodet->Tipo,xrecibo})
		   endif	
		   mae_cred->(dbskip())
	        enddo
	     endfor
             mae_cred->(dbsetorder(1))

	 Case promodet->Tipo=="PT " //PAGO DE LA TARJETA //VER MONTO DEL PAGO
             //PORC_PAGO //DIAS_VTO dias antes del vto
     	     //MON_HASTA MON_DESDE
             //COM_INC COM_EXC
	     //buscar los pagos de tarjeta
	     auxrecibos:= {}
	     if !empty(xtitular)
  	        liquida->(dbsetorder(1))
  	        cta_tarj->(dbsetorder(1))
		cta_tarj->(dbseek(str(xtitular,8)+dtos(mydate()),.f.))
		while cta_tarj->(!eof() .and. titular==xtitular .and. fecmov==mydate())
		   if cta_tarj->codint==2
		      if liquida->(dbseek(cta_tarj->nroliq,.f.))
		         if mydate() <= liquida->fecvenc-promodet->dias_vto 
 		            xrecrecibo:= 0
		            if rec_fac->(cmpreturn(dtos(mydate())+cta_tarj->nrorec,,1,.f.)) //.and. empty(rec_fac->premioid)
                               while rec_fac->(!eof() .and. fecha==mydate() .and. recibo==cta_tarj->nrorec)			       
			          if rec_fac->titular==xtitular
			             xrecrecibo:= rec_fac->(recno())
				     exit
			          endif
			          rec_fac->(dbskip())
			       enddo
			    endif
			    if !empty(xrecrecibo)
    		               aAdd(auxRecibos,{cta_tarj->nrorec,cta_tarj->(haber-debe),xrecrecibo})
			    endif
			 endif
		      endif
		   endif
		   cta_tarj->(dbskip())
		enddo
	     endif    
         endCase
         regla+= if(xreglaok,".t.",".f.")
         regla+= strtran(strtran(upper(alltrim(Y_O_D)),"Y",".AND."),"O",".OR.")
         promodet->(dbskip())
      enddo
      
      xregla := &regla.
      if xregla

         select promopre
         xpv:= .t.
	 xfecha:= mydate()
	 xtime:= time()
	 xid:= 0
         promopre->(dbsetorder(1))
         promopre->(dbseek(str(promo->id),.f.))
         while promopre->(!eof() .and. promo_id==promo->id)
            if premios->(cmpreturn(promopre->premio_id,,1,.f.))
	       //registrar el premio
	       if xpv
	          xpv:= .f.
		  xid:= actRecurso(74)
	       endif
	       premio->(ndbappend())
	       premio->id:= xid
	       premio->fecha:= xfecha
	       premio->hora:= xtime
	       scupones:= ""
	       for c:= 1 to len(aCupones)
	           scupones+= "^"+alltrim(aCupones[c,3])+"|"+alltrim(str(aCupones[c,1],10,0))
		   cupones->(dbgoto(aCupones[c,2]))
		   cupones->(nrlock())
		   //cupones->premioid:= xid
	       endfor
	       if !empty(scupones)
	          scupones+= "^"
   	          premio->cupones:= scupones
	       endif
	       screditos:= ""
	       for c:= 1 to len(acreditos)
	           screditos+= "^"+alltrim(aCreditos[c,4])+"|"+alltrim(aCreditos[c,1])+"/"+alltrim(str(aCreditos[c,2],10,0))
		   mae_cred->(dbgoto(acreditos[c,3]))
		   mae_cred->(nrlock())
		   //mae_cred->premioid:= xid
	       endfor
	       if !empty(screditos)
	          screditos+= "^"
   	          premio->creditos:= screditos
	       endif
	       srecibos:= ""
	       for c:= 1 to len(arecibos)
	           srecibos+= "^"+alltrim(aRecibos[c,4])+"|"+alltrim(aRecibos[c,1])+"/"+alltrim(str(aRecibos[c,2],10,0))+">"+alltrim(aRecibos[c,5])
		   rec_fac->(dbgoto(arecibos[c,3]))
		   rec_fac->(nrlock())
		   //rec_fac->premioid:= xid
	       endfor
	       if !empty(srecibos)
	          srecibos+= "^"
   	          premio->recibos:= srecibos
	       endif
	       premio->dni:= xdni
	       premio->titular:= xtitular
	       premio->premio_id:= premios->id
	       premio->detalle:= premios->detalle
	       premio->tipo:= premios->tipo
	       premio->importe:= premios->importe
	       premio->porcentaje:= premios->porcentaje
	       premio->premio:= premios->premio
	       premio->formapago:= premios->formapago
	       premio->xx:= premios->xx
	       //ver si hay que imprimir algun comprobante
	       //tirita o algo parecido
	       dbunlockall()
	       dbcommitall()
            endif
            promopre->(dbskip())
         enddo
      endif
   endif
   select promo
   dbskip()
enddo
Return


Procedure lstPromos()
//listar promociones
StartPrn(,1)
SetOrientation(1)
select promo
dbgotop()
? replicate("-",100)              
? "    Codigo | Nombre     |Hab.|   Desde  |   Hasta  | Detalles"
? "*1-Detalles"
? "*2-Premios"   
// 1234567890 | 1234567890 | 12 | 12/12/12 | 12/12/12 |
// 123456789012345678901234
while !eof()
   ? replicate("-",100)              
   ? id,"|",denom,"|",if(habilitado,"Si","No"),"|",desde,"|",hasta,"|",alltrim(detalles)
   xcol:= 1
   select promodet
   promodet->(dbsetorder(1))
   promodet->(dbseek(str(promo->id),.f.))
   while promodet->(!eof() .and. promo_id==promo->id)
      ? "*1- "
      ?? alltrim(Y_O_D)+alltrim(vertpromo(TIPO))
      if !empty(CANT_DESDE)
         ?? " CUOTAS:",alltrim(str(CANT_DESDE))
      endif
      if !empty(CANT_HASTA)
         ?? "-",alltrim(str(CANT_HASTA))
      endif
      if !empty(MON_DESDE)
         ?? " MONTO:",alltrim(str(MON_DESDE))
      endif
      if !empty(MON_HASTA)
         ?? "-",alltrim(str(MON_HASTA))
      endif
      if !empty(PLAN_INC)
         ?? " INC: ",alltrim(PLAN_INC)
      endif      
      if !empty(PLAN_EXC)
         ?? " EXC: ",alltrim(PLAN_EXC)
      endif      
      if !empty(COM_INC)
         ?? " COM.INC: ",alltrim(COM_INC)
      endif      
      if !empty(COM_EXC)
         ?? " COM.EXC: ",alltrim(COM_EXC)
      endif      
      if !empty(PORC_PAGO)
         ?? " %"+alltrim(str(PORC_PAGO))
      endif
      if !empty(DIAS_VTO)
         ?? " VTO dias:"+alltrim(str(DIAS_VTO))
      endif
      ?? alltrim(Y_O_I)
      promodet->(dbskip())
   enddo

   select promopre
   xp:= 1
   promopre->(dbsetorder(1))
   promopre->(dbseek(str(promo->id),.f.))
   while promopre->(!eof() .and. promo_id==promo->id)
      if premios->(cmpreturn(promopre->premio_id,,1,.f.))
         ? "*2- "
         ?? "Premio ("+alltrim(str(xp))+"):",alltrim(premios->detalle)
         ? "     "
         ?? "Tipo ("+alltrim(str(xp))+"):",;
	    premios->tipo,;
	    alltrim(vertpremios(premios->tipo))
	 if !empty(premios->importe)
	    ?? " $"+alltrim(str(premios->importe))
	 endif
	 if !empty(premios->porcentaje)
	    ?? " %"+alltrim(str(premios->porcentaje))
	 endif
	 if !empty(premios->premio)    
	    ?? "",alltrim(premios->premio)
	 endif
	 if !empty(premios->formapago)
            ? "     "
	    ?? "Forma de Pago ("+alltrim(str(xp))+"):",premios->formapago,alltrim(verformapag(premios->formapago))
  	    if !empty(premios->xx)
	       ?? "",alltrim(str(premios->xx))
	    endif
	 endif
	 xp++
      endif
      promopre->(dbskip())
   enddo
   select promo
   dbskip()
enddo
SetOrientation()
Eject
Endprn()
Return

Function nid()
local rr:= recno()
local or:= indexord()
dbsetorder(1)
dbgobottom()
rta:= field->id+1
dbsetorder(or)
dbgoto(rr)
return rta

Function npid(p)
local rr:= recno()
local or:= indexord()
dbsetorder(1)
if dbseek(str(p,10),.f.,.t.)
   rta:= field->id+1
else
   rta:= 1
endif
dbsetorder(or)
dbgoto(rr)
return rta

Procedure promos()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"V","ID"             ,"9999999999",".T.",".T."               ,"NID()" })
aAdd(aDatos,{"DENOMINACION"        ,"M","DENOM"          ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DETALLES"            ,"M","DETALLES"       ,"@!S20"     ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"HABILITADO"          ,"M","HABILITADO"     ,"!"         ,".T.","SN"                ,Nil   })
aAdd(aDatos,{"DESDE"               ,"M","DESDE"          ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"HASTA"               ,"M","HASTA"          ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"REGLAS"            ,"F","'ENTER'"  ,"@!"      ,"PromoDet(ID)",".T.",Nil   })
aAdd(aDatos,{"PREMIOS"             ,"F","'ENTER'"  ,"@!"      ,"PromoPre(ID)",".T.",Nil   })

aAdd(aIndices,{"CODIGO:"   ,1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
promo->(abmTabla(,,,,aDatos,2,,aIndices))
Return

Procedure PromoPre(xID)
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"PROMO_ID"       ,"V","PROMO_ID"  ,"9999999999"  ,".T.   " ,".T."  ,"PROMO->ID" })
aAdd(aDatos,{"PREMIO_ID"      ,"M","PREMIO_ID" ,"9999999999"  ,".T.   " ,"ayupremio(premio_id)"  ,nil         })
aAdd(aDatos,{"DETALLE"        ,"F","LEFT(VERPREMIO(PREMIO_ID),55)" ,""  ,".T.   " ,".T."  ,nil         })

aAdd(aIndices,{"ID:",promopre->(indexcount())+1,'',.t.,.t.})

promopre->(abmTabla(,,,,aDatos,0,,aIndices,,{1,str(xID,10),"alltrim(str(PROMO_ID))=='"+alltrim(str(xid))+"'",".t.","STR(premio_ID)"}))

Return nil




Function AyuTipo(x)
local rta:= .f.
if empty(x)
   ayuda2("CODIGO DESCRIPCION","ID+'¦'+DETALLE","ID","TPREMIOS",{{"Código:",1}})
   rta:= .f.
else
   rta:= tpremios->(cmpReturn(x,,1,.f.))
endif
Return rta

Function AyuPromo(x)
local rta:= .f.
if empty(x)
   ayuda2("CODIGO DESCRIPCION","ID+'¦'+DETALLE","ID","TPROMO",{{"Código:",1}})
   rta:= .f.
else
   rta:= tpromo->(cmpReturn(x,,1,.f.))
endif
Return rta

Function AyuPremio(x)
local rta:= .f.
if empty(x)
   ayuda2("CODIGO DETALLES","STR(ID)+'¦'+DETALLE","STR(ID)","PREMIOS",{{"Código:",1}})
   rta:= .f.
else
   rta:= premios->(cmpReturn(x,,1,.f.))
endif
Return rta

Function verPremio(x)
rta:= premios->(cmpReturn(x,{|| detalle },1,.f.))
return rta

Function vertPremios(x)
rta:= tpremios->(cmpReturn(x,{|| detalle },1,.f.))
return rta

Function vertpromo(x)
rta:= tpromo->(cmpReturn(x,{|| detalle },1,.f.))
return rta

Function verformapag(x)
rta:= formapag->(cmpReturn(x,{|| detalle },1,.f.))
return rta


Function Ayufp(x)
local rta:= .f.
if empty(x)
   ayuda2("CODIGO DESCRIPCION","ID+'¦'+DETALLE","ID","FORMAPAG",{{"Código:",1}})
   rta:= .f.
else
   rta:= formapag->(cmpReturn(x,,1,.f.))
endif
Return rta

Procedure PromoDet(xID)
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"PROMO_ID"       ,"V","PROMO_ID"  ,"9999999999"  ,".T.   " ,".T."  ,"PROMO->ID" })
aAdd(aDatos,{"CODIGO"         ,"V","ID"        ,"9999999999"  ,".T.   " ,".T."  ,"NPID(PROMO->ID)"     })
aAdd(aDatos,{"Y_O_I"          ,"M","Y_O_I"     ,"@!"          ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"TIPO"           ,"M","TIPO"      ,"@!"          ,".T.   " ,"ayupromo(TIPO)"  ,nil         })
aAdd(aDatos,{"CANT;DESDE"     ,"M","CANT_DESDE","99999"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"CANT;HASTA"     ,"M","CANT_HASTA","99999"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"MONTO;DESDE"    ,"M","MON_DESDE" ,"999999"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"MONTO;HASTA"    ,"M","MON_HASTA" ,"999999"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"CANT;CUPONES"   ,"M","CANTCUP"   ,"99999"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"Y_O_D"          ,"M","Y_O_D"     ,"@!"          ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"PLANES;INCLUIDO","M","PLAN_INC"  ,"@!S20"       ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"PLANES;EXCLUIDO","M","PLAN_EXC"  ,"@!S20"       ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"COMERCIOS;INCLUIDO","M","COM_INC","@!S20"       ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"COMERCIOS;EXCLUIDO","M","COM_EXC","@!S20"       ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"PORC;PAGO","M","PORC_PAGO","9999999.99"         ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"DIAS;VTO","M","DIAS_VTO","99999"         ,".T.   " ,".T."  ,nil         })

aAdd(aIndices,{"ID:",promodet->(indexcount())+1,'',.t.,.t.})

promodet->(abmTabla(,,,,aDatos,0,,aIndices,,{1,str(xID,10),"alltrim(str(PROMO_ID))=='"+alltrim(str(xid))+"'",".t.","STR(ID)"}))

Return nil

Procedure Premios()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"ID"             ,"V","ID"  ,"9999999999"  ,".T.   " ,".T."  ,"NID()" })
aAdd(aDatos,{"DETALLE"         ,"M","DETALLE"     ,"@!S20"          ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"TIPO"           ,"M","TIPO"      ,"@!"          ,".T.   " ,"ayutipo(TIPO)"  ,nil         })
aAdd(aDatos,{"IMPORTE"        ,"M","IMPORTE","9999999.99"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"PORCENTAJE"     ,"M","PORCENTAJE","9999999.99"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"FORMA;PAGO"     ,"M","FORMAPAGO" ,"@!"  ,".T.   " ,"ayuFP(FORMAPAGO)"  ,nil         })
aAdd(aDatos,{"X"    ,"M","XX" ,"9999999999"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"PREMIO"         ,"M","PREMIO","@!S20"  ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"COMERCIOS"      ,"M","COMERCIOS","@!S20"       ,".T.   " ,".T."  ,nil         })
aAdd(aDatos,{"COMERCIOS;EXCLUIDOS","M","COMEXC","@!S20"       ,".T.   " ,".T."  ,nil         })

aAdd(aIndices,{"CODIGO:"   ,1,'',.t.,.t.})

premios->(abmTabla(,,,,aDatos,2,,aIndices))

Return nil