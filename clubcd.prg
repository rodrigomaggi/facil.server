#INCLUDE "print.ch"

Procedure Main(pbajas)
op:= 1

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

if pbajas==nil
   _bajas:= .f.
else
   _bajas:= upper(alltrim(pbajas))=="BAJAS"
endif
carred(.f.)

plaser:= GetPRN("LASER")
prndef(plaser)
xfec:= date()
fultcierre:= ctod('16/04/99')
ffecini:= ctod('31/03/99')
cls
xxxooo:= 1
if _bajas
    if ctrlproc->(dbseek("BAJASCD        ",.f.))
		ctrlproc->(nrlock())
        ctrlproc->fecha:= date()
		ctrlproc->hora:= time()
        ctrlproc->iniciado:= "S"
        ctrlproc->terminado:= " "
		ctrlproc->(dbunlock())
        ctrlproc->(dbcommit())
    endif

    bajascd(.t.)   
    
    if ctrlproc->(dbseek("BAJASCD        ",.f.))
		ctrlproc->(nrlock())
        ctrlproc->terminado:= "S"
		ctrlproc->(dbunlock())
        ctrlproc->(dbcommit())
    endif
    return
endif
While .t.
   cls
   @ 5,5 Prompt "Seleccion "
   @ 6,5 Prompt "Listado   "
   @ 7,5 Prompt "Activo CD "
   @ 8,5 Prompt "Bajas"
   @ 9,5 Prompt "Alta/Baja Manual"
   @10,5 Prompt "Estadisticas"
   @11,5 Prompt "PROMO"
   menu to xxxooo
   cls
   do case
   case xxxooo==0
      exit
   case xxxooo==1
      selec1()
   case xxxooo==2
      listarcd()
   case xxxooo==3
      activocd()
   case xxxooo==4
      bajascd(.f.)
   case xxxooo==5
      if getclave("R9?")
         abmmanual()
      endif
   case xxxooo==6
      estadcd()
   case xxxooo==7
      CARTAPROMO()
      //cartae1()
   endcase
enddo
return

Procedure cartaE1()
_grupo := " "
_cant:= 0
_facti:= ctod("")
_sinop:= ctod("")
if confirm("Envia Cartas",{"Si","No"})==1

   xcantidad:= 0
   select clubpref
   dbgotop()
   while !eof()
     if numcarta>0 
        //ver si no tiene credito o cupon en el anio 2005 en adelante
        xdni := clubpref->dni  
        mae_cli->(cmpreturn(xdni,,1,.f.))
        AddCarta(clubpref->numcarta,mae_cli->codigo,"CLUB"+clubpref->grupo,"",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CLUB"+clubpref->grupo,"CLUB"+clubpref->grupo)
     endif
     dbskip()
   enddo
endif

Return


Procedure cartapromo()
_grupo := " "
_cant:= 0
_facti:= ctod("")
_sinop:= ctod("")
_zona:= 0
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Grupo:" Get _Grupo Picture "!"
   @ 7,6 Say "Zona:" Get _Zona Picture "999" valid _zona==0 .or. zonas->(cmpreturn(_zona,,1,.f.))
   @ 8,6 Say "Sin Creditos o Cupones Desde:" Get _sinop valid !empty(_sinop)
   @ 9,6 Say "Cantidad a Mandar (0-Todos):" Get _cant Picture "9999999" valid _Cant >= 0
   Read
   if lastkey()==27
      exit
   endif   
   concartanum:= confirm("Cartas numeradas",{"Si","No"})==1
   if lastkey()==27
      exit
   endif   
   xcantidad:= 0
   select clubpref
   dbgotop()
   while !eof()
     if grupo==_grupo
      xok:= .t.
      //ver si no tiene credito o cupon en el anio 2005 en adelante
      xdni := clubpref->dni  
      //ver creditos
      xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.,.t.))
      if mae_cred->fecalta>=_sinop //2005 en adelante
         xok:= .f.
      endif	 
      if xok
         xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.,.t.))
         if mae_cred->fecalta>=_sinop
            xok:= .f.
         endif	 
      endif
      if xok	 
         xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
         if xtarjs
	    if cupones->(cmpreturn(tarjetas->titular,,1,.f.,.t.))
	       if cupones->fecmov>=_sinop
	          xok:= .f.
	       endif
	    endif
	 endif           
      endif
      if xok
         if _cant>0 .and. xcantidad>_cant //500
	    exit
	 endif
         mae_cli->(cmpreturn(xdni,,1,.f.))
	_mando:= .f.
	if _zona==0 
	    _mando:= .t.
	else
	    if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
		_mando:= barrios->zona==_zona
	    endif
	endif
	if _mando
	 if concartanum
	    param->(nrlock())
            ncar:= param->numcarta+1
            param->numcarta:= ncar
            param->(dbunlock())
            param->(dbcommit())
	 else
	    ncar:= 0
	 endif
	 clubpref->(nrlock())
	 clubpref->numcarta := ncar
         AddCarta(ncar,mae_cli->codigo,"CLUB"+grupo,"",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CLUB"+grupo,"CLUB"+grupo)
	 xcantidad++
	endif
      endif
     endif
     dbskip()
   enddo
enddo   

Return

Function estadcd()
startprn(,1)
select clubpref
TAA:= TAB:= TAC:= TAD:= 0
TDA:= TDB:= TDC:= TDD:= 0
dbgotop()
While !Eof()
   if empty(facti)
      do case
      case grupo=="A"
         TDA++
      case grupo=="B"
         TDB++
      case grupo=="C"
         TDC++
      case grupo=="D"
         TDD++
      endcase
   else
      do case
      case grupo=="A"
         TAA++
      case grupo=="B"
         TAB++
      case grupo=="C"
         TAC++
      case grupo=="D"
         TAD++
      endcase
   endif
   dbSkip()
   work()
enddo
? "CLUB PREFERENCIAL:        ",date(),time()
?
?
? "      ÚÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄ¿"
? "      ³GRUPO     ³ ACTIVOS  ³NO ACTIVOS³"
? "      ÃÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄ´"
? "      ³  A       ³"+STR(TAA,10,2)+"³"+STR(TDA,10,2)+"³"
? "      ³  B       ³"+STR(TAB,10,2)+"³"+STR(TDB,10,2)+"³"
? "      ³  C       ³"+STR(TAC,10,2)+"³"+STR(TDC,10,2)+"³"
? "      ÀÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÙ"
eject
endprn()
return

Function abmmanual()
local xdni:= 0
nRecu(5,5,10,70)
@ 6,6 Say "DNI:" Get xdni Picture "99999999"
Read

if !clubpref->(dbSeek(xdni,.f.))
   if confirm("Confirma el alta",{"Si","No"})==1
      clubpref->(ndbappend())
      clubpref->dni  := xdni
      clubpref->fecha:= date()
      clubpref->grupo:= "D"
      clubpref->codint:= 1
      clubpref->facti:= date()
   endif
else
   if confirm("Confirma la baja",{"Si","No"})==1
      clubpref->(nrlock())
      clubpref->(dbDelete())
   endif
endif
dbunlockall()
dbcommitall()
return

Function BajasCD(autom)
if autom .or. confirm("Confirma bajas CD",{"No","Si"})==2
   select param
   nrlock()
   param->bajascdf:= date()
   param->bajascdh:= time()
   dbunlock()
   dbCommit()
   Select clubpref
   dbgoTop()
   While !Eof()
      @ 1,1 say clubpref->dni
      //controlar que no este atrazado por mas de 15 dias
      //que no haya pasado a legales
      //que no este en seven
      xdni:= clubpref->dni
      xtl:= caj_tarj->(cmpreturn(clubpref->dni,,1,.f.))
      xcls:= .f.
      xclg:= .f.
      xseven := .f. //8/6/22 verseven(clubpref->dni,.f.) //moroso->(cmpreturn(rdni(clubpref->dni),,1,.f.))
      //ver tarjeta
      xats:= .f.
      xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
      if xtarjs
		//tarjeta solicitante
		tarjenleg:= .f.
		operomal:= .f.
		ultresuok:= 0
		cantresu:= 0
		cantresumal:= 0
        if tarjetas->(cmpreturn(xdni,,1,.f.))
	    	if caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
	       		tarjenleg:= .t.
	    	else
    	       	Cta_Tarj->(ordSetFocus(1))
    	       	Cierres->(ordSetFocus(2))
               	liquida->(dbSetOrder(2))
               	liquida->(dbSeek(str(tarjetas->titular),.f.))
               	while liquida->(!Eof() .and. titular==tarjetas->titular)
           	   		if liquida->fecvenc<date() 
	   	      			cantresu++
		       			ultresuok++
		       			if liquida->(sald_act+dSald_act)>5
		   	   				//buscar los pagos de este resumen y si pago el pago minimo
			   //
			   dPagosAcu:= 0
			   dDPagosAcu:= 0
			   cierres->(dbseek(liquida->feccierre,.f.))
			   cierres->(dbskip())
    			   Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(liquida->feccierre+1),,1,.t.))
    			   While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=cierres->feccierre)
            		       if cta_tarj->codint==2 .or. cta_tarj->codint==10 .or. cta_tarj->codint==12
            		   	   if Cta_Tarj->Moneda=="D"
                		       dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            			   else
                		       dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            			   endif
			       endif
			       cta_tarj->(dbskip())
			   enddo
			   if dPagosAcu+dDPagosAcu < liquida->((sald_act+dsald_act)*((pagomin-5)/100)) 
                	//el resumen tenia saldo y el pago no fue mayor al pago minimo menos un 5%
			       //error(str(liquida->titular),dtoc(liquida->feccierre),str(dPagosAcu+dDPagosAcu,10,2)+str(liquida->((sald_act+dsald_act)*((pagomin-5)/100)),10,2))
			       cantresumal++
			       ultresuok:= 0
            		   endif
		       endif
		   endif
        	   liquida->(dbSkip())
    	       enddo
	    endif
	 endif
	 if tarjenleg
	    operomal:= .t.
  	    //error("1")
	 else
	    if cantresu<7
	       //si son menos de 7 resumenes no puede tener operaciones mal
	       if cantresumal>0
	          operomal:= .t.
		  //error("2",str(cantresu,5),str(cantresumal,5))
	       endif
	    else
	       //con 7 o mas resumenes se le admite hasta un 20% de los resumenes mal
	       if cantresumal>0
	   	   if cantresumal/cantresu*100>=20
	               //si el 20% o mas esta mal entonces opero mal
    		       operomal:= .t.
		       //error("3",str(cantresu,5),str(cantresumal,5))
		   else
		       if ultresuok<=3
		          //si tiene mas del 80%ok pero no tiene ok los ultimos 3 resumenes
		          //no figura
		          //error("4"+str(ultresuok,5),str(cantresu,5),str(cantresumal,5))
		          operomal:= .t.
		       endif
		   endif
	       endif
	    endif
	 endif
         xats:= operomal
      endif
      xatg:= .f.
      xtarjg:= tarjetas->(cmpreturn(xdni,,4,.f.))
      if xtarjg
         //tarjeta solicitante
	 tarjenleg:= .f.
         operomal:= .f.
	 cantresu:= 0
	 cantresumal:= 0
	 ultresuok:= 0
         if tarjetas->(cmpreturn(xdni,,4,.f.))
	    if caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
	       tarjenleg:= .t.
	    else
    	       Cta_Tarj->(ordSetFocus(1))
    	       Cierres->(ordSetFocus(2))
               liquida->(dbSetOrder(2))
               liquida->(dbSeek(str(tarjetas->titular),.f.))
               while liquida->(!Eof() .and. titular==tarjetas->titular)
        	   if liquida->fecvenc<date() 
		       cantresu++
		       ultresuok++
		       if liquida->(sald_act+dSald_act)>5
			   //buscar los pagos de este resumen y si pago el pago minimo
			   //
			   dPagosAcu:= 0
			   dDPagosAcu:= 0
			   cierres->(dbseek(liquida->feccierre,.f.))
			   cierres->(dbskip())
    			   Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(liquida->feccierre+1),,1,.t.))
    			   While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=cierres->feccierre)
            		       if cta_tarj->codint==2 .or. cta_tarj->codint==10 .or. cta_tarj->codint==12
            			   if Cta_Tarj->Moneda=="D"
                		       dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            			   else
                		       dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            			   endif
			       endif
			       cta_tarj->(dbskip())
			   enddo
			   if dPagosAcu+dDPagosAcu < liquida->((sald_act+dsald_act)*((pagomin-5)/100)) 
                	       //el resumen tenia saldo y el pago no fue mayor al pago minimo menos un 5%
			       //error(str(liquida->titular),dtoc(liquida->feccierre),str(dPagosAcu+dDPagosAcu,10,2)+str(liquida->((sald_act+dsald_act)*((pagomin-5)/100)),10,2))
			       cantresumal++
			       ultresuok:= 0
            		   endif
		       endif
		   endif
        	   liquida->(dbSkip())
    	       enddo
	    endif
	 endif
	 if tarjenleg
	    operomal:= .t.
	 else
	    if cantresu<7
	       //si son menos de 7 resumenes no puede tener operaciones mal
	       if cantresumal>0
	          operomal:= .t.
	       endif
	    else
	       //con 7 o mas resumenes se le admite hasta un 20% de los resumenes mal
	       if cantresumal>0
		   if cantresumal/cantresu*100>=20
	               //si el 20% o mas esta mal entonces opero mal
    		       operomal:= .t.
		   else
		       if ultresuok<=3
		          //si tiene mas del 80%ok pero no tiene ok los ultimos 3 resumenes
		          //no figura
		          operomal:= .t.
		       endif
		   endif
	       endif
	    endif
	 endif
         xatg:= operomal
      endif
      xacs:= .f.
      //ver si tiene credito solic
      xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
      if xcres
         mae_cred->(dbsetorder(1))
         mae_Cred->(cmpreturn(xdni,,1,.f.))
         while mae_Cred->(!eof() .and. CODSOLIC==xdni)
            if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               xcls:= .t.
            endif
            if mae_cred->propio$"S "
               //ver si no esta atrazado por mas de 15 dias
               xsaldo:= 0
               For xcta:= 1 to mae_cred->cuotas
                  xsaldocta:= mae_cred->ImpCuota
                  cta_cte->(dbSetOrder(1))
                  cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                  while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                     xsaldocta+= cta_cte->(debe-haber)
                     cta_cte->(dbskip())
                  enddo
                  if xsaldocta>=5 .and. incmonth(Mae_Cred->FecVto,xcta-1)+15 < date()
                     //tiene una cuota sin cancelar y es una cuota vencida por mas de 15 dias
                     xacs:= .t.
                     exit
                  endif
               endfor
            endif
            mae_cred->(dbskip())
         enddo
      endif

      xacg:= .f.
      //ver si tiene credito garante
      xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
      if xcreg
         mae_cred->(dbsetorder(2))
         mae_Cred->(cmpreturn(xdni,,2,.f.))
         while mae_Cred->(!eof() .and. CODGARA==xdni)
            if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               xclg:= .t.
            endif
            if mae_cred->propio$"S "
               //ver si no esta atrazado por mas de 15 dias
               xsaldo:= 0
               For xcta:= 1 to mae_cred->cuotas
                  xsaldocta:= mae_cred->ImpCuota
                  cta_cte->(dbSetOrder(1))
                  cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                  while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                     xsaldocta+= cta_cte->(debe-haber)
                     cta_cte->(dbskip())
                  enddo
                  if xsaldocta>=5 .and. incmonth(Mae_Cred->FecVto,xcta-1)+15 < date()
                     //tiene una cuota sin cancelar y es una cuota vencida por mas de 15 dias
                     xacg:= .t.
                     exit
                  endif
               endfor
            endif
            mae_cred->(dbskip())
         enddo
      endif
      if xtl .or. xcls .or. xclg .or. xseven .or. xats .or. xatg .or. xacs .or. xacg
         //borrar del club cd
         //y agregar en los motivos de baja
	 /*
	 auxerror:= if(xtl,"TL","")+"-"
	 auxerror+= if(xcls,"CLS","")+"-"
	 auxerror+= if(xclg,"CLG","")+"-"
	 auxerror+= if(xseven,"SEVEN","")+"-"
	 auxerror+= if(xats,"ATS","")+"-"
	 auxerror+= if(xatg,"ATG","")+"-"
	 auxerror+= if(xacs,"ACS","")+"-"
	 auxerror+= if(xacg,"ACG","")+"-"
	 error(str(clubpref->dni),auxerror)
	 */
         clubpref->(nrlock())
         BajasCD->(ndbAppend())
         BajasCD->dni := clubpref->dni
         BajasCD->fecha:= date()
         BajasCD->hora:= time()
         BajasCD->TL:= xtl
         BajasCD->CLS:= xcls
         BajasCD->CLG:= xclg
         BajasCD->SEVEN:= xseven
         BajasCD->ATS:= xATS
         BajasCD->ATG:= xATG
         BajasCD->ACS:= xACS
         BajasCD->ACG:= xACG
	 bajascd->(dbunlock())
	 bajascd->(dbcommit())
         clubpref->(dbDelete())
         clubpref->(dbunlock())
         clubpref->(dbcommit())
      endif
      dbSkip()
      work()
   EndDo
endif
Return



Function ListarCD()
nRecu(5,5,10,50)
xgrupo:= " "
xmodo:= " "
xFec1:= date()
xFec2:= date()
@ 6,6 Say "Grupo:" Get xGrupo Picture "!"
@ 7,6 Say "[A]ctivos/[D]esactivados:" Get xmodo Picture "!" valid xmodo$"AD"
@ 8,6 Say "Fecha desde:" Get xfec1
@ 9,6 Say "      hasta:" Get xfec2 valid xfec2>=xfec1
read
if lastkey()==27
   return
endif
h:= 1
Startprn(,1)
Select clubpref
dbgoTop()
While !Eof()
   if xmodo=="D"
      xok:= empty(facti)
      if xok
         xok:= fecha>=xfec1 .and. fecha<=xfec2
      endif
   else
      xok:= !empty(facti)
      if xok
         xok:= facti>=xfec1 .and. facti<=xfec2
      endif
   endif
   if xok .and. grupo==xgrupo
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Fecha de emision:",date(),"           Hoja:",Str(h++,3)
         ? "Listados del grupo preferencial:",xgrupo
         ? "Periodo:",xfec1,xfec2
         ? "DNI      NOMBRE              FEC.ACTIV."
      endif
      ? dni,mae_cli->(cmpreturn(clubpref->dni,{|| nombre},1,.f.)),facti
      if mae_cli->nomandardo
         ?? "NO MANDAR CORREO AL DOM."
      endif
   endif
   dbSkip()
   work()
EndDo
eject
endprn()
Return

Function ActivoCD()
local aGrupo:= {}
nRecu(5,5,15,75)
xdni1:= 0
xSinCarta:= date()-365
xgrupo:= "T"
@ 6,6 Say "Grupo: (T-Todos)" Get xGrupo Picture "!"
@ 6,40 Say "Sin carta desde:" Get xSinCarta valid !empty(xSinCarta)
read
if lastkey()==27
   return
endif
xcant:= 0
xcont:= 0
xnoact:= 0
xacont:= 0
xanoact:= 0
Select clubpref
dbgotop()
while !Eof()
	if if(xgrupo=="T",.t.,grupo==xgrupo) .and. ultcarta(clubpref->dni)<=xSinCarta
    	if empty(facti) 
      		if mae_cli->(dbSeek(clubpref->dni,.f.))
         		if !mae_cli->nomandardo
            		xcont++
	    			aAdd(aGrupo,clubpref->(recno()))
         		else
            		xnoact++
         		endif
      		endif
    	else
      		if mae_cli->(dbSeek(clubpref->dni,.f.))
         		if !mae_cli->nomandardo
            		xacont++
         		else
            		xanoact++
         		endif
      		endif
    	endif
   	endif
  	dbSkip()
  	work()
enddo
ximpri:= " "
xcant:= xcont
xcant2:= xacont
vtopromo:= ctod("")
@ 7,6 Say "Cantidad sin activar con error de dom.: "+str(xnoact,10)
@ 8,6 Say "Cantidad sin activar: "+str(xcont,10)
@ 9,6 Say "Activar:" get xcant Picture "9999999999" valid xcant>=0 .and. xcant<=xcont
@10,6 Say "Cantidad Activa con error de dom.: "+str(xanoact,10)
@11,6 Say "Cantidad Activa sin carta desde: "+dtoc(xsincarta)+" "+str(xacont,10)
@12,6 Say "Nueva Carta:" get xcant2 Picture "9999999999" valid xcant2>=0 .and. xcant2<=xacont
@13,6 Say "[C]arta/[E]tiqueta/[A]mbos/[P]rocesador/[T]elefono:" get ximpri Picture "!" valid ximpri$"CEAPT"
@14,6 Say "Vencimiento de la Promocion:" Get vtopromo Valid vtopromo>=date()
read
if lastkey()==27
   return
endif

if xcant>0
	addproceso("ACTIVAR CLUB "+xgrupo,"ACTIVAR CLUB "+xgrupo+" CANT: "+alltrim(str(xcant,10))+" de "+alltrim(str(xcont,10))+" Modo: "+xImpri+" VTO:"+dtoc(vtopromo))
	xp:= procesos->(recno())

	xcontaux:= xcont
	xacti:= 0
	if ximpri$"PT"
		nuse("cartas/clientes.dbf",{},.t.,.t.)
	endif
	Select clubpref
	auxntx:= getnomdbfaux("CD",".NTX")
	if xgrupo=="T"
		index on dtos(fecha) to (auxntx) for Empty(facti)
	else
		index on dtos(fecha) to (auxntx) for grupo==xGrupo .and. Empty(facti) 
	endif

	aCli:= {}
	dbgoTop()
	auxsen:= .t.

	if xcant>0 .and. xcant<xcont .and. ximpri=="PT"
		auxsen:= .f.
		//dividir el grupo en 4 (agrupo)
		xdiv:= int(xcont/4) //antes trunc
		ximpdiv:= int(xcant/4) //antes trunc
		xini:= ximpdiv+1
		xdif:= xdiv-ximpdiv-1
		for xxx:= 1 to 4
			for jjj:= xini to xdiv
				agrupo[jjj]:= 0
			endfor
			if xxx<4
				xini:= xdiv+ximpdiv+1 
				xdiv:= xini+xdif
			else
				//solo que impdiv calculado asi
				//corrigiendo el redondeo
				ximpdiv:= (xcant - (xdif * 3)) 
				xini:= xdiv+ximpdiv+1
				xdiv:= xcont 
			endif
		endfor
		for xxx:= 1 to len(aGrupo)
			if aGrupo[xxx]>0
				dbgoto(aGrupo[xxx])
				if mae_cli->(dbSeek(clubpref->dni,.f.)) 
					nrlock()
					clubpref->facti:= xfec
					clubpref->fcarta:= date()
					clubpref->vto:= vtopromo
					ncar:= 0
					param->(nrlock())
					ncar:= param->numcarta+1
					param->numcarta:= ncar
					param->(dbunlock())
					param->(dbcommit())
					clubpref->numcarta := ncar
					AddCarta(ncar,mae_cli->codigo,"CLUB"+xgrupo,"",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CLUB"+xgrupo,"CLUB"+xgrupo)
					dbunlockall()
					dbcommitall()
				endif
			endif
		endfor
	endif

	if auxsen
		While xacti<xcant
			xcontAux:= 0
			xrn:= recno()
			xFecha:= Fecha
			While !Eof()
				if mae_cli->(dbSeek(clubpref->dni,.f.))
					if !mae_cli->nomandardo
						xcontAux++
					endif
				endif
				dbSkip()
				work()
			EndDo
			dbGoto(xrn)
			xcont:= xcontaux-xacti
			if xcont>0
				xsalto:= ((xcant-xacti)/xcont)*10
				if xsalto<=0
					xsalto:= 0.01
				endif
			else
				xsalto:= 0.01
			endif
			xxcontimp:= 0
			xcont2:= 0
			Select clubpref
			dbgoTop()
			While !Eof() .and. xacti<xcant
				if mae_cli->(dbSeek(clubpref->dni,.f.)) .and. ultcarta(clubpref->dni)<=xsincarta
					if !mae_cli->nomandardo
						if ximpri$"PT"
							nrlock()
							//field->facti:= date()
							clubpref->facti:= xfec
							clubpref->fcarta:= date()
							clubpref->vto:= vtopromo
							ncar:= 0
							param->(nrlock())
							ncar:= param->numcarta+1
							param->numcarta:= ncar
							param->(dbunlock())
							param->(dbcommit())
							clubpref->numcarta := ncar
							AddCarta(ncar,mae_cli->codigo,"CLUB"+xgrupo,"",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CLUB"+xgrupo,"CLUB"+xgrupo)
							dbunlockall()
							dbcommitall()
							xacti++
						else
							if xcont2<xsalto
								nrlock()
								field->facti:= date()
								field->fcarta:= date()
								field->vto:= vtopromo
								aAdd(aCli,mae_cli->(recno()))
								if ximpri$"CA"
									printcd(dni)
									xxcontimp++
									if xxcontimp >= 10
										Error("Inserte 10 mas")
										xxcontimp:= 0
									endif
								endif
								dbunlock()
								dbcommit()
								xacti++
							endif
							xcont2++
							if xcont2==10
								xcont2:= 0
							endif
						endif
					endif
				endif
				dbSkip()
				work()
			EndDo
		EndDo
		if ximpri$"EA"
			//imprimo etiquetas
			startprn(.f.,1)
			xcol:= 1
			xFila:= 1
			aHoja:= {}
			For i:= 1 to len(acli)
				mae_cli->(dbGoto(aCli[i]))
				if xcol>3
					xcol:= 1
					xFila++
				endif
				if xFila>8
					xFila:= 1
					For j:= 1 to min(len(aHoja),63)
						if right(str((j+5)/8,10,2),2)=="00"
							setComp(.t.)
							SetNegrita(.t.)
						endif
						?
						for co:= 1 to 3
							?? aHoja[j,co]," "
						endfor
						if right(str((j+5)/8,10,2),2)=="00"
							SetNegrita(.f.)
							setComp(.f.)
						endif
					EndFor
					Eject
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
				xStr:= padr(mae_cli->nombre,25)
				aHoja[xpos,xCol]:= xstr
				xStr:= padr(mae_cli->domicilio,52)
				aHoja[xpos+2,xCol]:= xstr
				if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
					xStr:= padr(barrios->descrip,25)
					aHoja[xpos+3,xCol]:= xstr
					xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
					aHoja[xpos+4,xcol]:= xstr
				else
					xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
					aHoja[xpos+3,xcol]:= xstr
				endif
				xCol++
			endFor
			For j:= 1 to min(len(aHoja),63)
				if right(str((j+5)/8,10,2),2)=="00"
					setComp(.t.)
					SetNegrita(.t.)
				endif
				?
				for co:= 1 to 3
					?? aHoja[j,co]," "
				endfor
				if right(str((j+5)/8,10,2),2)=="00"
					SetNegrita(.f.)
					setComp(.f.)
				endif
			EndFor
			Eject
			endprn(,,,,,pLaser)
		endif
	endif
	clubpref->(nuse())
	ferase(auxntx)
	if ximpri$"PT"
	   clientes->(dbclosearea())
	endif
	endproceso(,xp)
endif
//////////////////////////////////////////////////////////////////////////////////////
if xcant2>0
	addproceso("ENVIAR CARTA CLUB "+xgrupo,"ENVIAR CARTA CLUB "+xgrupo+" CANT: "+alltrim(str(xcant2,10))+" de "+alltrim(str(xacont,10))+" Modo: "+xImpri+" Sin carta: "+dtoc(xsincarta)+" VTO:"+dtoc(vtopromo))
	xp:= procesos->(recno())

	xcontaux:= xacont
	xacti:= 0
	if ximpri$"PT"
		nuse("cartas/clientes.dbf",{},.t.,.t.)
	endif
	Select clubpref
	auxntx:= getnomdbfaux("CD",".NTX")
	if xgrupo=="T"
		index on dtos(fecha) to (auxntx) for !Empty(facti) .and. facti<>date()
	else
		index on dtos(fecha) to (auxntx) for grupo==xGrupo .and. (!Empty(facti) .and. facti<>date())
	endif
	aCli:= {}
	dbgoTop()
	While xacti<xcant2
		xcontAux:= 0
		xrn:= recno()
		xFecha:= Fecha
		While !Eof()
			if mae_cli->(dbSeek(clubpref->dni,.f.))
				if !mae_cli->nomandardo
					xcontAux++
				endif
			endif
			dbSkip()
			work()
		EndDo
		dbGoto(xrn)
		xcont:= xcontaux-xacti
		if xcont>0
			xsalto:= ((xcant2-xacti)/xcont)*10
			if xsalto<=0
				xsalto:= 0.01
			endif
		else
			xsaldo:= 0.01
		endif
		xxcontimp:= 0
		xcont2:= 0
		Select clubpref
		dbgoTop()
		While !Eof() .and. xacti<xcant2
			if mae_cli->(dbSeek(clubpref->dni,.f.)) .and. ultcarta(clubpref->dni)<=xsincarta
				if !mae_cli->nomandardo
					if ximpri$"PT"
						nrlock()
						//field->facti:= date()
						clubpref->fcarta:= date()
						clubpref->vto:= vtopromo
						ncar:= 0
						param->(nrlock())
						ncar:= param->numcarta+1
						param->numcarta:= ncar
						param->(dbunlock())
						param->(dbcommit())
						clubpref->numcarta := ncar
						AddCarta(ncar,mae_cli->codigo,"CLUB"+xgrupo,"",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CLUB"+xgrupo,"CLUB"+xgrupo)
						dbunlockall()
						dbcommitall()
						xacti++
					else
						if xcont2<xsalto
							nrlock()
							field->fcarta:= date()
							aAdd(aCli,mae_cli->(recno()))
							if ximpri$"CA"
								printcd(dni)
								xxcontimp++
								if xxcontimp >= 10
									Error("Inserte 10 mas")
									xxcontimp:= 0
								endif
							endif
							dbunlock()
							dbcommit()
							xacti++
						endif
						xcont2++
						if xcont2==10
							xcont2:= 0
						endif
					endif
				endif
			endif
			dbSkip()
			work()
		EndDo
	EndDo
	if ximpri$"EA"
		//imprimo etiquetas
		startprn(.f.,1)
		xcol:= 1
		xFila:= 1
		aHoja:= {}
		For i:= 1 to len(acli)
		  mae_cli->(dbGoto(aCli[i]))
		  if xcol>3
			 xcol:= 1
			 xFila++
		  endif
		  if xFila>8
			 xFila:= 1
			 For j:= 1 to min(len(aHoja),63)
				if right(str((j+5)/8,10,2),2)=="00"
				   setComp(.t.)
				   SetNegrita(.t.)
				endif
				?
				for co:= 1 to 3
				   ?? aHoja[j,co]," "
				endfor
				if right(str((j+5)/8,10,2),2)=="00"
				   SetNegrita(.f.)
				   setComp(.f.)
				endif
			 EndFor
			 Eject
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
		  xStr:= padr(mae_cli->nombre,25)
		  aHoja[xpos,xCol]:= xstr
		  xStr:= padr(mae_cli->domicilio,52)
		  aHoja[xpos+2,xCol]:= xstr
		  if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
			 xStr:= padr(barrios->descrip,25)
			 aHoja[xpos+3,xCol]:= xstr
			 xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
			 aHoja[xpos+4,xcol]:= xstr
		  else
			 xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
			 aHoja[xpos+3,xcol]:= xstr
		  endif
		  xCol++
		endFor
		For j:= 1 to min(len(aHoja),63)
		  if right(str((j+5)/8,10,2),2)=="00"
			 setComp(.t.)
			 SetNegrita(.t.)
		  endif
		  ?
		  for co:= 1 to 3
			 ?? aHoja[j,co]," "
		  endfor
		  if right(str((j+5)/8,10,2),2)=="00"
			 SetNegrita(.f.)
			 setComp(.f.)
		  endif
		EndFor
		Eject
		endprn(,,,,,pLaser)
	endif
	clubpref->(nuse())
	ferase(auxntx)
	if ximpri$"PT"
		clientes->(dbclosearea())
	endif
	endproceso(,xp)
endif

Return

Function Printcd(x)
   startprint(pLaser,1)
   mae_cli->(dbSeek(x,.f.))
   ?
   ?
   ?
   ?
   ?
   ?
   ? nNegrita('     Se¤ores:  '+mae_Cli->nombre)
   ? nNegrita('     Domicilio:'+mae_cli->domicilio)
   ? nNegrita('               Barrio '+Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip})))
   ? nNegrita('               '+Str(mae_cli->CodPost,4)+"-"+mae_cli->Localidad)
   eject
   endprint()
return


Function selec1()
totA:= 0
totB:= 0
totC:= 0
if confirm("Proceso de altas al Club CD",{"Continuar","Cancelar"})==1
   xdesde:= 0
   @ 5,5 Say "DNI Desde:" get xdesde Picture "99999999"
   read
   addproceso("ALTAS CLUBCD","ALTAS AL CLUB CLIENTE DISTINGUIDO. DNI DESDE: "+str(xdesde,8))
   xp:= procesos->(recno())
   nuse("cartas/clientes.dbf",{},.t.,.t.)
   select param
   nrlock()
   param->altascdf:= date()
   param->altascdh:= time()
   dbunlock()
   dbCommit()
   select mae_cli
   dbsetorder(1)
   dbSeek(xdesde,.t.)
   while !Eof()
    if !mae_cli->nomandardo
      xdni := codigo
      endproceso("ULTIMO DNI: "+str(xdni,8),xp)
      xcantcred:= 0
      //ver si ya tuvo mail
      um:= ctod('')
      if !clubpref->(cmpreturn(xdni,,1,.f.)) 
         //ver si tiene tarjeta
         xcredcanc:= .f.
         xcredact:= .f.
         operomal50:= .f.
         boperomal50:= .f.
         goperomal50:= .f.
         bgoperomal50:= .f.
         canResuS:= 0
         canResuG:= 0
         bcanResuS:= 0
         bcanResuG:= 0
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
            //tener tarjeta solic o garante o credito solic o garante
            tarjvie:= .f.
            operotcs:= .f.
            operotcg:= .f.
            boperotcs:= .f.
            boperotcg:= .f.
            operocrs:= .f.
            operocrg:= .f.
	    operocrsf:= .f.
	    operocrgf:= .f.
            if xtarjs .or. xtarjg .or. xcres .or. xcreg .or. btarjs .or. btarjg
               //ver seven
               //ver legales tarjeta. si esta o estuvo no sale
               xtarjleg:= caj_tarj->(cmpreturn(xdni,,1,.f.))
               if xtarjleg
                  exit
               endif
               if tarjetas->(cmpreturn(xdni,,1,.f.))
                  xtarjleg:= caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
                  if xtarjleg
                     exit
                  endif
               endif
               if xcres
                  xsen:= .f.
		  mae_cred->(dbsetorder(1))
                  mae_Cred->(cmpreturn(xdni,,1,.f.))
                  operocrs:= .t.
                  while mae_Cred->(!eof() .and. CODSOLIC==xdni)
                     if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        xsen:= .t.
                        exit
                        // si esta o estuvo en legales no sale
                     endif
                     if mae_cred->propio$"S "
                        operocrsf:= .t.
                        if mae_cred->CUOTADEU>2
                           //debe mas de 2 cuotas
                           xsen:= .t.
                           exit
                        endif
                        if Empty(mae_Cred->cancelado)
                           xcc:= .t.
                           //ver si esta cancelado y si pago dentro del mes
                           For xcta:= 1 to mae_cred->cuotas
                              xsaldocta:= mae_cred->ImpCuota
                              cta_cte->(dbSetOrder(1))
                              cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                                 xsaldocta+= cta_cte->(debe-haber)
                                 if cta_cte->fecalt>xvtocta .and. xcta>0
                                    //si la cuota fue pagada mas tarde del mes en curso
                                    //no sale
                                    xsen:= .t.
                                    exit
                                 endif
                                 cta_cte->(dbskip())
                              enddo
                              if xsen
                                 //pago fuera de termino
                                 exit
                              endif
                              if xsaldocta>=0.01
                                 xcc:= .f.
                                 xcredact:= .t.
                                 if xsaldocta>5 .and. incmonth(Mae_Cred->FecVto,xcta-1) < date()
                                    //tiene una cuota sin cancelar y es una cuota vencida
                                    xsen:= .t.
                                    exit
                                 endif
                              endif
                           endfor
                           if xcc
                              xcredcanc:= .t.
                           endif
                           if xsen
                              //no pago en termino
                              exit
                           endif
                        else
                           //ver si pago dentro del mes de vencim.
                           xcredcanc:= .t.
                           For xcta:= 1 to mae_cred->cuotas
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              if CUltPago(xcta)>xvtocta
                                 //si la cuota fue pagada mas tarde del mes en curso
                                 //no sale
                                 xsen:= .t.
                                 exit
                              endif
                           endfor
                           if xsen
                              //no pago en termino
                              exit
                           endif
                        endif
                     else
                        //es un credito de credi rap o fama
                        if Empty(mae_Cred->cancelado)
                           //ver si esta cancelado y si pago dentro del mes
                           xsaldo:= 0
                           xcta:= 0
                           xsaldocta:= 0
                           cta_cte->(dbSetOrder(1))
                           cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                              xsaldocta:= mae_cred->ImpCuota
                              xcta:= cta_Cte->cuota
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              if (xcta>0 .and. xvtocta<=ffecini) .or. xcta==0
                                 while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                                    xsaldo+= cta_cte->(debe-haber)
                                    xsaldocta+= cta_cte->(debe-haber)
                                    if cta_cte->fecalt>xvtocta .and. xcta>0
                                       //si la cuota fue pagada mas tarde del mes en curso
                                       //no sale
                                       xsen:= .t.
                                       exit
                                    endif
                                    cta_cte->(dbskip())
                                 enddo
                                 if xcta>0
                                    if xsaldocta>=0.01 .or. xsen
                                       //tiene una cuota sin cancelar o pago fuera de
                                       //termino
                                       xsen:= .t.
                                       exit
                                    endif
                                 endif
                              else
                                 //tiene cuotas a vencer que no puedo saber si las pago mal
                                 xsaldo:= 0
                                 exit
                              endif
                           enddo
                           if xsaldo>=0.01 .or. xsen
                              //tiene saldo o no pago en termino
                              xsen:= .t.
                              exit
                           else
                              xcredcanc:= .t.
                           endif
                        else
                           xcredcanc:= .t.
                           //ver si pago dentro del mes de vencim.
                           For xcta:= 1 to mae_cred->cuotas
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              if CUltPago(xcta)>xvtocta
                                 //si la cuota fue pagada mas tarde del mes en curso
                                 //no sale
                                 xsen:= .t.
                                 exit
                              endif
                           endfor
                           if xsen
                              //tiene saldo o no pago en termino
                              exit
                           endif
                        endif
                     endif
                     xcantcred++
                     mae_cred->(dbskip())
                  enddo
                  if xsen
                     exit
                  endif
               endif
               if xcreg
                  xsen:= .f.
		  mae_cred->(dbsetorder(2))
                  mae_Cred->(cmpreturn(xdni,,2,.f.))
                  operocrg:= .t.
                  while mae_Cred->(!eof() .and. CODGARA==xdni)
                     if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        xsen:= .t.
                        exit
                     endif
                     if mae_cred->propio$"S "
                        operocrgf:= .t.
                        if mae_cred->CUOTADEU>2
                           //debe mas de 2 cuotas
                           xsen:= .t.
                           exit
                        endif
                        if Empty(mae_Cred->cancelado)
                           xcc:= .t.
                           //ver si esta cancelado y si pago dentro del mes
                           For xcta:= 1 to mae_cred->cuotas
                              xsaldocta:= mae_cred->ImpCuota
                              cta_cte->(dbSetOrder(1))
                              cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                                 xsaldocta+= cta_cte->(debe-haber)
                                 if cta_cte->fecalt>xvtocta .and. xcta>0
                                    //si la cuota fue pagada mas tarde del mes en curso
                                    //no sale
                                    xsen:= .t.
                                    exit
                                 endif
                                 cta_cte->(dbskip())
                              enddo
                              if xsen
                                 //pago fuera de termino
                                 exit
                              endif
                              if xsaldocta>=0.01
                                 xcc:= .f.
                                 xcredact:= .t.
                                 if xsaldocta>5 .and. incmonth(Mae_Cred->FecVto,xcta-1) < date()
                                    //tiene una cuota sin cancelar y es una cuota vencida
                                    xsen:= .t.
                                    exit
                                 endif
                              endif
                           endfor
                           if xcc
                              xcredcanc:= .t.
                           endif
                           if xsen
                              //no pago en termino
                              exit
                           endif
                        else
                           //ver si pago dentro del mes de vencim.
                           xcredcanc:= .t.
                           For xcta:= 1 to mae_cred->cuotas
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              if CUltPago(xcta)>xvtocta
                                 //si la cuota fue pagada mas tarde del mes en curso
                                 //no sale
                                 xsen:= .t.
                                 exit
                              endif
                           endfor
                           if xsen
                              //tiene saldo o no pago en termino
                              exit
                           endif
                        endif
                     else
                        //es un credito de credi rap o fama
                        if Empty(mae_Cred->cancelado)
                           //ver si esta cancelado y si pago dentro del mes
                           xsaldo:= 0
                           xcta:= 0
                           xsaldocta:= 0
                           cta_cte->(dbSetOrder(1))
                           cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                              xsaldocta:= mae_cred->ImpCuota
                              xcta:= cta_Cte->cuota
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              if (xcta>0 .and. xvtocta<=ffecini) .or. xcta==0
                                 while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                                    xsaldo+= cta_cte->(debe-haber)
                                    xsaldocta+= cta_cte->(debe-haber)
                                    if cta_cte->fecalt>xvtocta .and. xcta>0
                                       //si la cuota fue pagada mas tarde del mes en curso
                                       //no sale
                                       xsen:= .t.
                                       exit
                                    endif
                                    cta_cte->(dbskip())
                                 enddo
                                 if xcta>0
                                    if xsaldocta>=0.01 .or. xsen
                                       //tiene una cuota sin cancelar o pago fuera de
                                       //termino
                                       xsen:= .t.
                                       exit
                                    endif
                                 endif
                              else
                                 //tiene cuotas a vencer que no puedo saber si las pago mal
                                 xsaldo:= 0
                                 exit
                              endif
                           enddo
                           if xsaldo>=0.01 .or. xsen
                              //tiene saldo o no pago en termino
                              xsen:= .t.
                              exit
                           else
                              xcredcanc:= .t.
                           endif
                        else
                           //ver si pago dentro del mes de vencim.
                           xcredcanc:= .t.
                           For xcta:= 1 to mae_cred->cuotas
                              xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                              if CUltPago(xcta)>xvtocta
                                 //si la cuota fue pagada mas tarde del mes en curso
                                 //no sale
                                 xsen:= .t.
                                 exit
                              endif
                           endfor
                           if xsen
                              //tiene saldo o no pago en termino
                              exit
                           endif
                        endif
                     endif
                     xcantcred++
                     mae_cred->(dbskip())
                  enddo
                  if xsen
                     exit
                  endif
               endif
               //si los creditos estan ok o no tuvo creditos verifico tarjetas
               if xtarjs
                  //tarjeta solicitante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  operomal:= .f.
                  operomal50:= .f.
                  canResuS:= 0
                  pagostcs:= .f.
                  operotcs:= .f.
                  xtarjleg:= .f.
                  tarjetas->(cmpreturn(xdni,,1,.f.))
                  tarjetas->(dbSetOrder(1))
                  while tarjetas->(!Eof() .and. dni==xdni)
                      if tarjetas->titular==tarjetas->dni
                         xtarjleg:= caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
                         if xtarjleg
                            //tarjeta en legales
                            operomal:= .t.
                            operomal50:= .t.
                            exit
                         endif
                         if cta_Tarj->(dbSeek(str(tarjetas->titular,8),.f.))
                            operotcs:= .t.
                            while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                               if cta_tarj->codint==2
                                  //tuvo por lo menos un pago
                                  pagostcs:= .t.
                                  exit
                               endif
                               cta_tarj->(dbSkip())
                            enddo
                         endif
                         if operotcs
                            if pagostcs
                               //opero y tuvo pagos
                               //ver como opero esa tarjeta
                               canResuS:= 0
//////////////
				cantresu:= 0
				cantresumal:= 0
				ultresuok:= 0
				Cta_Tarj->(ordSetFocus(1))
    				Cierres->(ordSetFocus(2))
        			liquida->(dbSetOrder(2))
        			liquida->(dbSeek(str(tarjetas->titular),.f.))
        			while liquida->(!Eof() .and. titular==tarjetas->titular)
        			    if liquida->fecvenc<date() 
					cantresu++
					ultresuok++
					if liquida->(sald_act+dSald_act)>5
					    //buscar los pagos de este resumen y si pago el pago minimo
					    //
					    dPagosAcu:= 0
					    dDPagosAcu:= 0
					    cierres->(dbseek(liquida->feccierre,.f.))
					    cierres->(dbskip())
    					    Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(liquida->feccierre+1),,1,.t.))
    					    While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=cierres->feccierre)
            					if cta_tarj->codint==2 .or. cta_tarj->codint==10 .or. cta_tarj->codint==12
            					    if Cta_Tarj->Moneda=="D"
                					dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            					    else
                					dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            					    endif
						endif
						cta_tarj->(dbskip())
					    enddo
					    if dPagosAcu+dDPagosAcu < liquida->((sald_act+dsald_act)*((pagomin-5)/100)) 
                				//el resumen tenia saldo y el pago no fue mayor al pago minimo menos un 5%
						cantresumal++
						ultresuok:= 0
            				    endif
					endif
				    endif
                    		    canResuS++
        			    liquida->(dbSkip())
    				enddo
				if cantresu<7
				    //si son menos de 7 resumenes no puede tener operaciones mal
	    			    if cantresumal>0
	    			       operomal:= .t.
	    			    endif
	 			else
				    //con 7 o mas resumenes se le admite hasta un 20% de los resumenes mal
				    if cantresumal>0
				    	if cantresumal/cantresu*100>=20
				            //si el 20% o mas esta mal entonces opero mal
    				    	    operomal:= .t.
					else
					    if ultresuok<=3
		    				//si tiene mas del 80%ok pero no tiene ok los ultimos 3 resumenes
		    				//no figura
		    				operomal:= .t.
					    endif
				    	endif
				    endif
				endif
//////////////			       
                            else
                               operomal:= .t.
                               operomal50:= .t.
                               //porque opero y no tuvo pagos
                            endif
                            if operomal
                               exit
                            endif
                         endif
                      endif
                      tarjetas->(dbSkip())
                  enddo
                  if xtarjleg .or. operomal
                     exit
                  endif
               endif
               if xtarjg
                  //tarjeta garante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  operomal:= .f.
                  goperomal50:= .f.
                  canResuG:= 0
                  pagostcg:= .f.
                  operotcg:= .f.
                  xtarjleg:= .f.
                  if tarjetas->(cmpreturn(xdni,,4,.f.))
                         xtarjleg:= caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
                         if xtarjleg
                            //tarjeta en legales
                            operomal:= .t.
                            goperomal50:= .t.
                            exit
                         endif
                         if cta_Tarj->(dbSeek(str(tarjetas->titular,8),.f.))
                            operotcg:= .t.
                            while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                               if cta_tarj->codint==2
                                  //tuvo por lo menos un pago
                                  pagostcg:= .t.
                                  exit
                               endif
                               cta_tarj->(dbSkip())
                            enddo
                         endif
                         if operotcg
                            if pagostcg
                               //opero y tuvo pagos
                               //ver como opero esa tarjeta
                               canResuG:= 0
//////////////
				cantresu:= 0
				cantresumal:= 0
				ultresuok:= 0
				Cta_Tarj->(ordSetFocus(1))
    				Cierres->(ordSetFocus(2))
        			liquida->(dbSetOrder(2))
        			liquida->(dbSeek(str(tarjetas->titular),.f.))
        			while liquida->(!Eof() .and. titular==tarjetas->titular)
        			    if liquida->fecvenc<date() 
				        cantresu++
					ultresuok++
					if liquida->(sald_act+dSald_act)>5
					    //buscar los pagos de este resumen y si pago el pago minimo
					    //
					    dPagosAcu:= 0
					    dDPagosAcu:= 0
					    cierres->(dbseek(liquida->feccierre,.f.))
					    cierres->(dbskip())
    					    Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(liquida->feccierre+1),,1,.t.))
    					    While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=cierres->feccierre)
            					if cta_tarj->codint==2 .or. cta_tarj->codint==10 .or. cta_tarj->codint==12
            					    if Cta_Tarj->Moneda=="D"
                					dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            					    else
                					dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            					    endif
						endif
						cta_tarj->(dbskip())
					    enddo
					    if dPagosAcu+dDPagosAcu < liquida->((sald_act+dsald_act)*((pagomin-5)/100)) 
                				//el resumen tenia saldo y el pago no fue mayor al pago minimo menos un 5%
                				cantresumal++
						ultresuok:= 0
            				    endif
					endif
				    endif
                    		    canResuG++
        			    liquida->(dbSkip())
    				enddo
				if cantresu<7
				    //si son menos de 7 resumenes no puede tener operaciones mal
	    			    if cantresumal>0
	    			       operomal:= .t.
	    			    endif
	 			else
				    //con 7 o mas resumenes se le admite hasta un 20% de los resumenes mal
				    if cantresumal>0
				    	if cantresumal/cantresu*100>=20
				            //si el 20% o mas esta mal entonces opero mal
    				    	    operomal:= .t.
					else
					    if ultresuok<=3
		    				//si tiene mas del 80%ok pero no tiene ok los ultimos 3 resumenes
		    				//no figura
		    				operomal:= .t.
					    endif
				    	endif
				    endif
				endif
//////////////			       

                            else
                               operomal:= .t.
                               goperomal50:= .t.
                            endif
                            if operomal
                               exit
                            endif
                         endif
		  endif
                  if xtarjleg .or. operomal
                     exit
                  endif
               endif
               //blue card
               if btarjs
                  //tarjeta solicitante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  bcanResuS:= 0
                  boperomal50:= .f.
                  boperomal:= .f.
                  bpagostcs:= .f.
                  boperotcs:= .f.
                  btarjleg:= .f.
                  btarjeta->(cmpreturn(xdni,,1,.f.))
                  btarjeta->(dbSetOrder(1))
                  while btarjeta->(!Eof() .and. dni==xdni)
                      if btarjeta->titular==btarjeta->dni
                         btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                         if btarjleg
                            //tarjeta en legales
                            boperomal:= .t.
                            boperomal50:= .t.
                            exit
                         endif
                         if bcta_tar->(dbSeek(str(btarjeta->titular,8),.f.))
                            boperotcs:= .t.
                            while bcta_tar->(!Eof() .and. titular==btarjeta->titular)
                               if bcta_tar->codint==2
                                  //tuvo por lo menos un pago
                                  bpagostcs:= .t.
                                  exit
                               endif
                               bcta_tar->(dbSkip())
                            enddo
                         endif
                         if boperotcs
                            if bpagostcs
                               //opero y tuvo pagos
                               //ver como opero esa tarjeta
                               bcanResuS:= 0
                               bliquida->(dbSetOrder(2))
                               bliquida->(dbSeek(str(btarjeta->titular),.f.))
                               while bliquida->(!Eof() .and. titular==btarjeta->titular)
                                  if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>5 .and. bliquida->pagos<=bliquida->sald_ant*0.30
                                     //el resumen tenia saldo y el pago no fue mayor al 30% del mismo
                                     boperomal:= .t.
                                     boperomal50:= .t.
                                     exit
                                  endif
                                  if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>5 .and. bliquida->pagos<=bliquida->sald_ant*0.50
                                     //el resumen tenia saldo y el pago no fue mayor al 50% del mismo
                                     boperomal50:= .t.
                                  endif
                                  bcanResuS++
                                  bliquida->(dbSkip())
                               enddo
                            else
                               boperomal:= .t.
                               boperomal50:= .t.
                               //porque opero y no tuvo pagos
                            endif
                            if boperomal
                               exit
                            endif
                         endif
                      endif
                      btarjeta->(dbSkip())
                  enddo
                  if btarjleg .or. boperomal
                     exit
                  endif
               endif
               if btarjg
                  //tarjeta garante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  bcanResuG:= 0
                  bgoperomal50:= .f.
                  boperomal:= .f.
                  bpagostcg:= .f.
                  boperotcg:= .f.
                  btarjleg:= .f.
                  btarjeta->(cmpreturn(xdni,,4,.f.))
                  btarjeta->(dbSetOrder(4))
                  while btarjeta->(!Eof() .and. garante==xdni)
                      if btarjeta->titular==btarjeta->dni
                         btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                         if btarjleg
                            //tarjeta en legales
                            boperomal:= .t.
                            bgoperomal50:= .t.
                            exit
                         endif
                         if bcta_tar->(dbSeek(str(btarjeta->titular,8),.f.))
                            boperotcg:= .t.
                            while bcta_tar->(!Eof() .and. titular==btarjeta->titular)
                               if bcta_tar->codint==2
                                  //tuvo por lo menos un pago
                                  bpagostcg:= .t.
                                  exit
                               endif
                               bcta_tar->(dbSkip())
                            enddo
                         endif
                         if boperotcg
                            if bpagostcg
                               //opero y tuvo pagos
                               //ver como opero esa tarjeta
                               bcanResuG:= 0
                               bliquida->(dbSetOrder(2))
                               bliquida->(dbSeek(str(btarjeta->titular),.f.))
                               while bliquida->(!Eof() .and. titular==btarjeta->titular)
                                  if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>5 .and. bliquida->pagos<=bliquida->sald_ant*0.30
                                     //el resumen tenia saldo y el pago no fue mayor al 30% del mismo
                                     boperomal:= .t.
                                     bgoperomal50:= .t.
                                     exit
                                  endif
                                  if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>5 .and. bliquida->pagos<=bliquida->sald_ant*0.50
                                     //el resumen tenia saldo y el pago no fue mayor al 50% del mismo
                                     bgoperomal50:= .t.
                                  endif
                                  bcanResuG++
                                  bliquida->(dbSkip())
                               enddo
                            else
                               boperomal:= .t.
                               bgoperomal50:= .t.
                            endif
                            if boperomal
                               exit
                            endif
                         endif
                      endif
                      btarjeta->(dbSkip())
                  enddo
                  if btarjleg .or. boperomal
                     exit
                  endif
               endif
               //fin blue card
               //la persona no esta incorrecta en tarjetas y/o creditos
               //pues sino hubiese salido antes.
               //falta ver que si no opero con algo

               if !xcredcanc
                  //no puedo evaluar los creditos
                  //opero bien con tarjeta ?
                  //sino salgo y continuo con el que sigue
                  //if operomal50 .or. boperomal50 .or. goperomal50 .or. bgoperomal50
                  if boperomal50 .or. bgoperomal50
                     xsen:= .t.
                     exit
                  endif
                  if !(operotcs .or. operotcg .or. boperotcs .or. boperotcg)
                     xsen:= .t.
                     exit
                  endif
                  if !(canResuS>=5 .or. canResuG>=5 .or. bCanResuS>=5 .or. bCanResuG>=5)
                     xsen:= .t.
                     exit
                  endif
               endif
               xseven := .f. //8/6/22 verseven(xdni,.t.) //moroso->(cmpreturn(rdni(xdni),,1,.f.))
               //no seven
               if xseven
                  exit
               endif
               if operotcs .or. operotcg .or. operocrsf .or. operocrgf //.or. boperotcs .or. boperotcg
                  ok:= .t.
               endif
            endif
            exit
         enddo
         if ok
            //calcular la categoria
            //opero con tarjeta blue o facil
            xgrupo:= "C"
            //if !(boperotcs .or. boperotcg .or. operotcs .or. operotcg)
            if !(operotcs .or. operotcg)
               xgrupo:= "C"
            else
               if xcantcred>=3
                  xgrupo:= "A"
               else
                  if xcantcred>=1
                     xgrupo:= "B"
                  endif
               endif
            endif
            //guardo mail
            clubpref->(ndbappend())
            clubpref->dni  := xdni
            clubpref->fecha:= xfec
            clubpref->grupo:= xgrupo
            clubpref->codint:= 1
            do case
            case xgrupo=="A"
               totA++
            case xgrupo=="B"
               totB++
            case xgrupo=="C"
               totC++
            endcase
	    //activo directamente
	    /*
	    if xgrupo=="A"
               clubpref->facti:= xfec
	       clubpref->fcarta:= date()
	       ncar:= 0
	       param->(nrlock())
               ncar:= param->numcarta+1
               param->numcarta:= ncar
               param->(dbunlock())
               param->(dbcommit())
      	       clubpref->numcarta := ncar
               AddCarta(ncar,mae_cli->codigo,"CLUB"+xgrupo,"",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CLUB"+xgrupo,"CLUB"+xgrupo)
	    endif  
	    */
	       
         endif
      endif
      @ 5,5 Say "Grupo A"+Str(totA,10)+"          "
      @ 6,5 Say "Grupo B"+Str(totB,10)+"          "
      @ 7,5 Say "Grupo C"+Str(totC,10)+"          "
      @ 24,5 Say str(xdni,8)
    endif  
    skip
   enddo
   endproceso(,xp)   
endif
return

Procedure AddCarta(nro,xdni,tc,cod,cre,titu,domi,xbarrio,cp,loc,emp,codemp,xdepto,xmotivo)
ifnil(@nro,0)
ifnil(@emp,"")
ifnil(@codemp,0)
ifnil(@xdepto,"")
ifnil(@xmotivo,"")
ctrlcart->(ndbappend())
ctrlcart->cartanum:= nro
ctrlcart->fecha:= date()
ctrlcart->hora:= time()
ctrlcart->dni:= xdni
ctrlcart->tipocart:= tc
ctrlcart->codop:= cod
ctrlcart->nrocred:= cre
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
clientes->numcarta  := nro
clientes->codop     := cod
clientes->nrocred   := cre
clientes->tarjeta   := tarjetas->(cmpReturn(titu,{|| ntarj},1,.f.,.t.))
xref:= ""
if !empty(cod)
   xref+= "CREDITO: "+alltrim(cod)+"/"+alltrim(str(cre,10,0))+" "
endif
if !empty(titu)
   xref+= "TARJETA Nº: "+alltrim(clientes->tarjeta)
endif
clientes->fecha:= mydate()
clientes->referencia:= xref
clientes->dpto      := xdepto
clientes->motivo    := xmotivo
clientes->emprecod  := codemp
clientes->nombemp   := emp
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
clientes->zona	    := barrios->zona
clientes->(dbunlock())
clientes->(dbcommit())
Return


Function CUltPago(x)
local fecult:=ctod('')
histpago->(ordSetFocus(1))
histpago->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. histpago->cuota==x
   if fecult<histpago->fecha
      fecult:= histpago->fecha
   endif
   histpago->(dbSkip())
EndDo
Return fecult

Function verseven(xDni,xmodo)
local mdni,xsexo,rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)

cantseven:= hSeven(val(mdni),xsexo,date()-30)
if cantseven[1]<0
   //si hay error entonces considero
   //que no esta en el seven 4/8/2010
   rta:= xmodo
else
   if cantseven[1]+cantseven[2]>0
      rta:= .t.
   endif
endif
Return rta


Function rdni(x,xsexo)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{||xsexo:=sexo, DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
if !xsexo$"MF"
   xsexo:= nil
endif
return strzero(rdni,8)

function ultcarta(xdni)
local rta:= ctod("")
local or:= ctrlcart->(indexord())
local rn:= ctrlcart->(recno())
ctrlcart->(dbsetorder(3))
ctrlcart->(dbseek(str(xdni,8),.f.))
while ctrlcart->(!eof() .and. dni==xdni)
    if left(ctrlcart->tipocart,4)=="CLUB"
       if rta<ctrlcart->fecha
          rta:= ctrlcart->fecha
       endif
    endif
    ctrlcart->(dbskip())
enddo
ctrlcart->(dbgoto(rn))
ctrlcart->(dbsetorder(or))
return rta

Function GetBarrio(x)
return barrios->(cmpReturn(x,{|| descrip },1,.f.))
