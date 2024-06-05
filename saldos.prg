#include "print.ch"
#include "inkey.ch"

Procedure SaldoChGJ(auxfec)
while .t.
   	aFCli:= {}
   	if auxfec==nil
      	if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
         	xfecha:= myDate()-2
      	else
         	xfecha:= myDate()-1
      	endif
      	xdeta:= "N"
      	nrecu(5,5,10,70)
      	@ 6,6 Say "Saldo Al:" get xfecha
      	@ 7,6 Say "Detallado:" get xdeta Picture "!" valid xdeta$"SN"
      	read
      	if lastkey()==27
         	exit
      	endif
      	startprn(,1)
   	else
      	xfecha:= auxfec
      	xDeta:= "N"
      	?
   	endif
   	aSaldos:= {}
   	? "Listado de Cheques en Gestion Judicial y Devueltos. Al",xfecha
   	? "Fecha de Emision:",myDate(),time()
   	? Replicate("-",80)
   	aAbo:= {}
	chenabo:= 0
	chrecabo:= 0
	chingabo:= 0
	chendev:= 0
	chrecdev:= 0
	chingdev:= 0
	chpasedev:= 0
	
	aRengCh:= {}

	if select("FCLI")==0
		FACIL:= "/datos/sistema/facil/"
		nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
	endif
		
	cheq_ter->(dbsetorder(5)) //ordenado por fecha de carga
	cheq_ter->(dbgotop())
	while cheq_ter->(!eof())
   
      	rrrrr:= cheq_ter->(recno())
      
		fe:= ctod("")
		fia:= ctod("")
		sabo:= ""
		chs:= chtStatus(@fe,@sabo,@fia)
		cheq_ter->(dbsetorder(5)) //ordenado por fecha de carga
		cheq_ter->(dbgoto(rrrrr))

		if (chs==4 .and. cheq_ter->dev_fecin<mydate()-30) .or. chs==6
			//devuelto o abogado

			chCli()
			xdni:= val(substr(fcli->cuit,4,8))
			scli:= fcli->nombre
			cc:= fcli->cuit
			if val(left(cc,2))>=00 .and. val(left(cc,2))<30
				if empty(fcli->sexo)
					if ascan(aFcli,fcli->(recno()))==0
						aAdd(aFCli,fcli->(recno()))
						? "FALTAN CARGAR LOS DATOS DE ",fcli->nombre
					endif
				endif
			endif

			chLib()
			xdni:= val(substr(fcli->cuit,4,8))
			scli:= fcli->nombre
			cc:= fcli->cuit
			if val(left(cc,2))>=00 .and. val(left(cc,2))<30
				if empty(fcli->sexo)
					if ascan(aFcli,fcli->(recno()))==0
						aAdd(aFCli,fcli->(recno()))
						? "FALTAN CARGAR LOS DATOS DE ",fcli->nombre
					endif
				endif
			endif
      	endif 
      
		/*
		el estado de hoy
		4 -> devuelto
		5 -> recuperado
		6 -> en abogado
		7 -> recuperado en abogado
		el estado de ayer
		*/
      	if chs==7
         	fra:= fe
      	else
         	fra:= ctod("")
      	endif
      	if chs==5
         	fre:= fe
      	else
         	fre:= ctod("")
      	endif
      	if chs>=6
         	fab:= fia
      	else
         	fab:= ctod("")
      	endif
      	if chs>=4
         	fdev:= cheq_ter->dev_fecin
      	else
         	fdev:= ctod("")
      	endif 
      	if !empty(fab) .and. fab<=xfecha
         	xposabo:= ascan(aAbo,{|x| x[1] == sabo})
	 		if xposabo==0
	    		aAdd(aAbo,{sAbo,0,0,0})
	    		xposabo:= len(aAbo)
	 		endif
    	endif
      	if str(chs,1)$'4567' .and. empty(fe)
         	//error(cheq_ter->nrocheque,dtoc(fdev),dtoc(fe))      
         	//error(str(chs,1),dtoc(fdev)+dtoc(fre),dtoc(fab)+dtoc(fra))      
      	endif
        //cheque en status actual devuelto a recuperado
	 	//el cheque tiene q estar devuelto antes de hoy u hoy
	 	//el cheque tiene q no estar recuperado o recuperado hoy o despues de hoy
      	if str(chs,1)$'4567' .and. fdev<=xfecha .and. (empty(fe) .or. fe>=xfecha)
         	cNombre:= alltrim(fcli->(cmpreturn(cheq_ter->Cliente,{|| nombre},1,.f.)))
         	cLib:= alltrim(fcli->(cmpreturn(cheq_ter->Cli2,{|| nombre},1,.f.)))

      
         	if fra==xfecha
	    		chrecabo+= cheq_ter->importe_ch
				aAbo[xposabo,2]+= cheq_ter->importe_ch
				aAdd(aRengCh,{cheq_ter->nrocheque,"","","REC ABO"})
				xPCH:= len(aRengCH)
				aRengCH[xPCH,2]+= cheq_ter->nrocheque+" "+str(-cheq_ter->importe_ch,10,2)+" REC ABO"
				aRengCH[xPCH,3]+= " CL:"+cNombre
				//setcomp(.t.)
				//?? " CL:"+cNombre
	            if cLib<>cNombre
  			    	aRengCH[xPCH,3]+= " LIB:"+cLib 
               		//?? " LIB:"+cLib
            	endif
            	//setcomp(.f.)
	 		endif
	 		if !empty(fab) .and. fab<xfecha 
	    		if empty(fra) .or. fra>=xfecha
   	       			chenabo+= cheq_ter->importe_ch
	       			aAbo[xposabo,3]+= cheq_ter->importe_ch
	       			if xdeta=="S"
	          			aAdd(aRengCh,{cheq_ter->nrocheque,"","",sabo})
	          			xPCH:= len(aRengCH)
	          			aRengCH[xPCH,2]+= cheq_ter->nrocheque+" "+str(cheq_ter->importe_ch,10,2)+" "+sabo
        	  			aRengCH[xPCH,3]+= " CL:"+cNombre
	          			//? cheq_ter->nrocheque,str(cheq_ter->importe_ch,10,2),sabo
  	          			//setcomp(.t.)
	          			//?? " CL:"+cNombre
	          			if cLib<>cNombre
     	             		aRengCH[xPCH,3]+= " LIB:"+cLib 
	             			//?? " LIB:"+cLib
	          			endif
	          			//setcomp(.f.)
   	       			endif
	    		endif
	 		else
	    		if fab==xfecha
	       			if fdev<xfecha
	          			//pasa de devuelto a abogado
  	          			chpasedev+= cheq_ter->importe_ch
	       			endif
	       			chingabo+= cheq_ter->importe_ch
	       			aAbo[xposabo,4]+= cheq_ter->importe_ch
	       			aAdd(aRengCh,{cheq_ter->nrocheque,"","","ING ABO"})
	       			xPCH:= len(aRengCH)
	       			aRengCH[xPCH,2]+= cheq_ter->nrocheque+" "+str(cheq_ter->importe_ch,10,2)+" ING ABO"
               		aRengCH[xPCH,3]+= " CL:"+cNombre
               		//? cheq_ter->nrocheque,str(cheq_ter->importe_ch,10,2),"ING ABO"
	       			//setcomp(.t.)
	       			//?? " CL:"+cNombre
	       			if cLib<>cNombre
                  		aRengCH[xPCH,3]+= " LIB:"+cLib 
	          			//?? " LIB:"+cLib
	       			endif
	       			//setcomp(.f.)
	    		endif
	 		endif
	 
			if fre==xfecha
				chrecdev+= cheq_ter->importe_ch
				aAdd(aRengCh,{cheq_ter->nrocheque,"","","REC DEV"})
				xPCH:= len(aRengCH)
				aRengCH[xPCH,2]+= cheq_ter->nrocheque+" "+str(-cheq_ter->importe_ch,10,2)+" ING ABO"
				aRengCH[xPCH,3]+= " CL:"+cNombre
				//? cheq_ter->nrocheque,str(-cheq_ter->importe_ch,10,2),"REC DEV"
				//setcomp(.t.)
				//?? " CL:"+cNombre
				if cLib<>cNombre
					aRengCH[xPCH,3]+= " LIB:"+cLib 
					//?? " LIB:"+cLib
				endif
				//setcomp(.f.)
			endif	 
	 		if fdev<xfecha
	    		if empty(fab) .or. fab>=xfecha .or. fre>=xfecha
  	       			chendev+= cheq_ter->importe_ch
	       			if xdeta=="S"
                  		aAdd(aRengCh,{cheq_ter->nrocheque,"","","DEVUELTO"})
                  		xPCH:= len(aRengCH)
                  		aRengCH[xPCH,2]+= cheq_ter->nrocheque+" "+str(cheq_ter->importe_ch,10,2)+" DEVUELTO"
                  		aRengCH[xPCH,3]+= " CL:"+cNombre
	          			//? cheq_ter->nrocheque,str(cheq_ter->importe_ch,10,2),"DEVUELTO"
  	          			//setcomp(.t.)
	          			//?? " CL:"+cNombre
	          			if cLib<>cNombre
                     		aRengCH[xPCH,3]+= " LIB:"+cLib 
	             			//?? " LIB:"+cLib
	          			endif
	          			//setcomp(.f.)		  
   	       			endif
	    		endif	    
	 		else
  	    		if fdev==xfecha
	       			chingdev+= cheq_ter->importe_ch
               		aAdd(aRengCh,{cheq_ter->nrocheque,"","","ING DEV"})
               		xPCH:= len(aRengCH)
               		aRengCH[xPCH,2]+= cheq_ter->nrocheque+" "+str(cheq_ter->importe_ch,10,2)+" ING DEV"
               		aRengCH[xPCH,3]+= " CL:"+cNombre
               		//? cheq_ter->nrocheque,str(cheq_ter->importe_ch,10,2),"ING DEV"
	       			//setcomp(.t.)
	       			//?? " CL:"+cNombre
	       			if cLib<>cNombre
                  		aRengCH[xPCH,3]+= " LIB:"+cLib 
	          			//?? " LIB:"+cLib
	       			endif
	       			//setcomp(.f.)
	    		endif
	 		endif
      	endif  

      	cheq_ter->(dbskip())
   	enddo

   	setcomp(.t.)
   	? "       ABOGADO:"," DEVUELTOS"
   	for xposabo:= 1 to len(aAbo)
      	if aAbo[xposabo,3]<>0 .or. aAbo[xposabo,2]<>0 .or. aAbo[xposabo,4]<>0
         	?? "",padl(aAbo[xposabo,1],10)
      	endif
   	end for   
   	?? "","     TOTAL"
   	? "SALDO ANTERIOR:",str(chendev,10,2)
   	for xposabo:= 1 to len(aAbo)
      	if aAbo[xposabo,3]<>0 .or. aAbo[xposabo,2]<>0 .or. aAbo[xposabo,4]<>0
         	?? "",str(aAbo[xposabo,3],10,2)
      	endif
   	end for   
   	?? "",str(chenabo+chendev,10,2)   
   	if chpasedev<>0
      	? "PASE A ABOGADO:",str(-chpasedev,10,2)
      	for xposabo:= 1 to len(aAbo)
         	if aAbo[xposabo,3]<>0 .or. aAbo[xposabo,2]<>0 .or. aAbo[xposabo,4]<>0
            	?? "",str(0,10,2)
         	endif
      	end for   
      	?? "",str(-chpasedev,10,2)   
   	endif
   
   
   	? "RECUPERADO HOY:",str(-chrecdev,10,2)
   	for xposabo:= 1 to len(aAbo)
      	if aAbo[xposabo,3]<>0 .or. aAbo[xposabo,2]<>0 .or. aAbo[xposabo,4]<>0
         	?? "",str(-aAbo[xposabo,2],10,2)
      	endif
   	end for   
   	?? "",str(-(chrecabo+chrecdev),10,2)
   
   	? "INGRESADOS HOY:",str(chingdev,10,2)
   	for xposabo:= 1 to len(aAbo)
      	if aAbo[xposabo,3]<>0 .or. aAbo[xposabo,2]<>0 .or. aAbo[xposabo,4]<>0
         	?? "",str(aAbo[xposabo,4],10,2)
      	endif
   	end for   
   	?? "",str(chingabo+chingdev,10,2)

   	? "SALDO ACTUAL..:",str(chendev+chingdev-chrecdev-chpasedev,10,2)
   	for xposabo:= 1 to len(aAbo)
      	if aAbo[xposabo,3]<>0 .or. aAbo[xposabo,2]<>0 .or. aAbo[xposabo,4]<>0
         	?? "",str(aAbo[xposabo,3]+aAbo[xposabo,4]-aAbo[xposabo,2],10,2)
      	endif
   	end for   
   	?? "",str((chendev+chingdev-chrecdev-chpasedev)+(chenabo+chingabo-chrecabo),10,2)

   	setcomp(.f.)
   	?
   	? "Cheques     Importe Movimiento Detalles"
   	aRengCH:= aSort(aRengCH,,,{|x,y| x[4]+x[1]<y[4]+y[1]})
   	for xPCH:= 1 to len(aRengCH)
       	? aRengCH[xPCH,2]
       	setcomp(.t.)
       	?? aRengCH[xPCH,3]
       	setcomp(.f.)
   	end for
   
   	if auxfec==nil
      	eject
      	endprn(,,,,,pSubdiarios)
   	else
      	exit
   	endif
   
   
enddo

Return

Procedure SalDepLeg()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
	if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
		xfecha:= myDate()-2
	else
		xfecha:= myDate()-1
	endif
	xdeta:= "N"
	nrecu(5,5,10,70)
	@ 6,6 Say "Saldo Al:" get xfecha
	@ 7,6 Say "Detallado:" get xdeta Picture "!" valid xdeta$"SN"
	read
	if lastkey()==27
		exit
	endif
	aSaldos:= {}
	startprn(,1)
	if !PrDev()
		addproceso("SUBD. TARJ. LEGALES","SUBDIARIO SALDO DE TARJETAS EN LEGALES "+dtoc(xfecha)+" Modo:"+xDeta)
		_xp:= procesos->(recno())
	else
		_xp:= 0
	endif

	? "Listado de Saldos del Dep.Leg. y Moratorias. Al",xfecha
	? "Fecha de Emision:",myDate(),time()
	aAbog:= {}
	tdeudaini:= 0
	tdebe:= 0
	thaber:= 0
	taju:= 0
	cdeudaini:= 0
	aCA:= {}
	cdebe:= 0
	chaber:= 0
	caju:= 0
	aDatos:= {}
	select aj_Tarj
	dbSetOrder(1) //str(titular)+dtos(fecmov)
	dbGoTop()
	while !Eof()
		if fecmov<=xfecha
			xtitu:= aj_tarj->titular
			mae_cli->(dbSeek(xtitu,.f.))
			caj_tarj->(dbSeek(aj_tarj->titular,.f.))
			if xdeta=="S"
				setcomp(.t.)
				? xtitu,mae_cli->nombre,""
			endif
			xabog:= caj_tarj->abogado
			if xabog==0
				xabog:= 4
			endif
			xabogant:= 0
			cambioabo:= 0
			cam_abo->(dbSeek(str(xtitu,8)+dtos(xfecha),.t.))
			while cam_abo->(!eof() .and. titular==xtitu)
				if cam_abo->fecha > xfecha
					if xabog<>cam_abo->abogant .and. xabogant==0
						//hay un cambio de abogado
						xabogant:= cam_abo->abogant
					endif
				else
					if cambioabo==0
						cambioabo:= cam_abo->abogant
					endif
				endif
				cam_abo->(dbSkip())
			enddo
			if xabogant<>0
				xabog:= xabogant
			endif
			xposa:= aScan(aAbog,{|x| x[1]==xabog})
			if xposa==0
				aAdd(aAbog,{xabog,0,0,0,0,0,0,0})
				xposa:= len(aAbog)
			endif
			xdeudaini:= 0
			if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
				xdeudaini:= caj_tarj->deudajudi
			else
				if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
					xdeudaini:= cuentas->saldo
				endif
			endif
			ddeudaini:= 0
			dpase:= 0
			xpase:= 0
			xajuste:= 0
			yapaso:= .f.
			xdebe:= 0
			xhaber:= 0
			xajuant:= 0
			xaju:= 0
			if fecmov<xfecha
				while !eof() .and. titular==xtitu .and. fecmov<xfecha
					if codint==1
						if yapaso
							Error("ojo",str(xtitu))
						endif
						if xdeudaini==0
							xdeudaini:= debe-haber
						endif
						xpase:= debe-haber
						xajuste:= xpase-xdeudaini
						if xdeta=="S"
							?? str(xpase,10,2),str(xdeudaini,10,2),""
						endif
						yapaso:= .t.
					else
						xdebe+= debe
						xhaber+= haber
					endif
					dbskip()
					work()
				enddo
				if round(xdeudaini+xdebe-xhaber,2)<0
					xajuant:= -(xdeudaini+xdebe-xhaber)
				else
					if !empty(caj_tarj->cancela) .and. caj_tarj->cancela<xfecha
						if round(xdeudaini+xdebe-xhaber,2)>0
							xajuant:= -(xdeudaini+xdebe-xhaber)
						endif
					endif
				endif
			endif
			if !str(cambioabo,1)$"045"
				pca:= aScan(aCA,{|x| x[1]==xabog .and. x[2]==cambioabo})
				if pca==0
					aAdd(aCA,{xabog,cambioabo,xdeudaini+xdebe-xhaber+xajuant})
				else
					aCA[pca,3]+= xdeudaini+xdebe-xhaber+xajuant
				endif
			endif
			while !eof() .and. titular==xtitu .and. fecmov==xfecha
				if codint==1
					if yapaso
						Error("ojo",str(xtitu))
					endif
					if xdeudaini==0
						xdeudaini:= debe-haber
					endif
					xpase:= debe-haber
					xajuste:= xpase-xdeudaini
					if xdeta=="S"
						?? str(xpase,10,2),str(xdeudaini,10,2),""
					endif
					yapaso:= .t.
					xpos:= aScan(aDatos,{|x| x[1]==codint .and. x[2]==xabog})
					if xpos==0
						aAdd(aDatos,{codint,xabog,0,0,0,0})
						xpos:= len(aDatos)
					endif
					aDatos[xpos,4]+= xdeudaini
					aDatos[xpos,6]+= xpase
				else
					xdebe+= debe
					xhaber+= haber
					xpos:= aScan(aDatos,{|x| x[1]==codint .and. x[2]==xabog})
					if xpos==0
						aAdd(aDatos,{codint,xabog,0,0,0,0})
						xpos:= len(aDatos)
					endif
					aDatos[xpos,4]+= debe
					aDatos[xpos,5]+= haber
				endif
				dbskip()
				work()
			enddo
			if xdeta=="S"
				?? str(xdebe,10,2),str(xhaber,10,2),""
			endif
			if round(xdeudaini+xdebe-xhaber,2)<0
				xaju:= -(xdeudaini+xdebe-xhaber)
			else
				if !empty(caj_tarj->cancela) .and. caj_tarj->cancela<=xfecha
					if round(xdeudaini+xdebe-xhaber,2)>0
						xaju:= -(xdeudaini+xdebe-xhaber)
					endif
				endif
			endif
	 
			xajuhoy:= xajuant-xaju
			if xdeta=="S"
				?? str(xaju,10,2),str(xdeudaini+xdebe-xhaber+xaju,10,2),caj_tarj->cancela,str(xajuhoy,10,2)
				setcomp(.f.)
			else
				if xajuhoy<>0
					? xtitu,mae_cli->nombre,str(xAjuHoy,10,2),"Ajuste del dia",xajuant,xaju
				endif
			endif
			if !empty(caj_tarj->cancela) .and. caj_tarj->cancela<xfecha //el signo < esta aproposito
				cdeudaini+= xdeudaini
				cdebe+= xdebe
				chaber+= xhaber
				caju+= xaju
			else
				tdeudaini+= xdeudaini
				tdebe+= xdebe
				thaber+= xhaber
				taju+= xaju
				aAbog[xposa,2]+= xdeudaini
				aAbog[xposa,3]+= xdebe
				aAbog[xposa,4]+= xhaber
				aAbog[xposa,5]+= xaju
				if xajuhoy>0
					aAbog[xposa,6]+= xajuhoy
				else
					aAbog[xposa,7]+= xajuhoy
				endif
			endif
		else
			xtitu:= titular
		endif
		if titular==xtitu
			dbSeek(str(xtitu+1,8),.t.)
		endif
		work()
	enddo
	if xdeta=="S"
		setcomp(.t.)
		? "TOTAL GENERAL                                               ",str(tdeudaini,10,2),str(tdebe,10,2),str(thaber,10,2),str(taju,10,2),str(tdeudaini+tdebe-thaber+taju,10,2)
		? "TOTAL CANCELACIONES                                         ",str(cdeudaini,10,2),str(cdebe,10,2),str(chaber,10,2),str(caju,10,2),str(cdeudaini+cdebe-chaber+caju,10,2)
	endif
	? "ABOGADO                              SALDO"
	saltotal:= 0
	salant:= 0
	For xposa:= 1 to len(aAbog)
		xabog:= aAbog[xposa,1]
		auxsaldo:= aAbog[xposa,2]+aAbog[xposa,3]-aAbog[xposa,4]+aAbog[xposa,5]
		For jj:= 1 to len(aDatos)
			if aDatos[jj,2]==aAbog[xposa,1]
				auxsaldo -= aDatos[jj,4]-aDatos[jj,5]
			endif
		EndFor
		if round(aAbog[xposa,6],2)<>0
			auxsaldo+= aAbog[xposa,6]
		endif
		if round(aAbog[xposa,7],2)<>0
			auxsaldo+= aAbog[xposa,7]
		endif
		aAbog[xposa,8]:= auxsaldo
	Endfor
	xcol:= 0
	For xposa:= 1 to len(aAbog)
		xabog:= aAbog[xposa,1]
		xtc:= 0
		xtc2:= 0
		/// veo los cambios de abogado
		for j:= 1 to len(aCA)
			if aCA[j,1]==xabog
				xtc+= aCA[j,3]
			endif
			if aCA[j,2]==xabog
				xtc2+= aCA[j,3]
			endif
		endfor
		if round(xtc,2)<>0 .or. round(xtc2,2)<>0 .or.;
			round(aAbog[xposa,2]+aAbog[xposa,3]-aAbog[xposa,4]+aAbog[xposa,5],2)<>0 .or.;
			round(aAbog[xposa,8]+xtc2-xtc,2)<>0
			?
			? abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
			xcol:= pcol()
			?? "",Str(aAbog[xposa,8]+xtc2-xtc,10,2) 
			for j:= 1 to len(aCA)
				if aCA[j,1]==xabog
					? padl("PASE DE "+alltrim(abogado->(cmpreturn(aCA[j,2],{|| nombre},1,.f.))),xcol)
					?? "",str(aCA[j,3],10,2)
				endif
				if aCA[j,2]==xabog
					? padl("PASE A "+alltrim(abogado->(cmpreturn(aCA[j,1],{|| nombre},1,.f.))),xcol)
					?? "",str(-aCA[j,3],10,2)
				endif
			endfor
			auxsaldo:= aAbog[xposa,2]+aAbog[xposa,3]-aAbog[xposa,4]+aAbog[xposa,5]
			saltotal+= auxsaldo
			For jj:= 1 to len(aDatos)
				if aDatos[jj,2]==aAbog[xposa,1]
					? padl(ajt_con->(cmpreturn(aDatos[jj,1], {|| nombre},1,.f.)),xcol)
					?? "",str(aDatos[jj,4]-aDatos[jj,5],10,2)
					if aDatos[jj,1]==1
						?? "",str(aDatos[jj,6],10,2)
					endif
					auxsaldo -= aDatos[jj,4]-aDatos[jj,5]
				endif
			EndFor
			if round(aAbog[xposa,6],2)<>0
				? padl("Ajustes de cuenta:",xcol)
				?? "",str(-aAbog[xposa,6],10,2)
				auxsaldo+= aAbog[xposa,6]
			endif
			if round(aAbog[xposa,7],2)<>0
				? padl("Intereses Punito.:",xcol)
				?? "",str(-aAbog[xposa,7],10,2)
				auxsaldo+= aAbog[xposa,7]
			endif
			? padl("Saldo Actual:",xcol)
			?? "",Str(aAbog[xposa,2]+aAbog[xposa,3]-aAbog[xposa,4]+aAbog[xposa,5],10,2)
			salant+= auxsaldo
		endif
	Endfor
	?
	? padl("Total Saldo Anterior:",xcol)
	?? "",str(salant,10,2)
	? padl("Total Saldo Actual:",xcol)
	?? "",str(saltotal,10,2)
	eject
	endprn(,,,,,pSubdiarios)
	if _xp>0
		endproceso(,_xp)
	endif
enddo


Return

Procedure xSalDepLeg()
while .t.
   if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
      xfecha:= myDate()-2
   else
      xfecha:= myDate()-1
   endif
   nrecu(5,5,10,70)
   @ 6,6 Say "Saldo Al:" get xfecha
   read
   if lastkey()==27
      exit
   endif
   aSaldos:= {}
   startprn(,1)
   ? "Listado de Saldos del Dep.Leg. y Moratorias. Al",xfecha
   ? "Fecha de Emision:",myDate(),time()
   aDatos:= {}
   select aj_Tarj
   dbSetOrder(2)
   dbGoTop()
   while !Eof() .and. fecmov<=xfecha
      xabog:= 0
      caj_tarj->(dbSeek(aj_tarj->titular,.f.))
      xabog:= caj_tarj->abogado
      if xabog==0
         xabog:= 4
      endif
      if codint==1
         xdeudaini:= debe-haber
         if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
            xdeudaini:= caj_tarj->deudajudi
         else
            if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
               xdeudaini:= cuentas->saldo
            endif
         endif
      endif
      xpos:= aScan(aDatos,{|x| x[1]==codint .and. x[2]==xabog})
      if xpos==0
         aAdd(aDatos,{codint,xabog,0,0,0,0})
         xpos:= len(aDatos)
      endif
      xpos2:= aScan(aSaldos,{|x| x[1]==aj_tarj->titular})
      if xpos2==0
         aAdd(aSaldos,{aj_tarj->titular,0,0,0})
         xpos2:= len(aSaldos)
      endif
      if codint==1
         if FecMov==xFecha
            aDatos[xpos,5]+= xdeudaini
         else
            aDatos[xpos,3]+= xdeudaini
         endif
         aSaldos[xpos2,2]+= xdeudaini
      else
         if FecMov==xFecha
            aDatos[xpos,5]+= debe
            aDatos[xpos,6]+= haber
         else
            aDatos[xpos,3]+= debe
            aDatos[xpos,4]+= haber
         endif
         aSaldos[xpos2,3]+= debe
         aSaldos[xpos2,4]+= haber
      endif
      dbskip()
      work()
   enddo
   aDatos:= aSort(aDatos,,,{|x,y| str(x[2],5)+str(x[1],5) < str(y[2],5)+str(y[1],5)})
   aSaldos:= aSort(aSaldos,,,{|x,y| x[1] < y[1]})
   xpos:= 1
   while xpos<=len(aDatos)
      xabog:= aDatos[xpos,2]
      xtot1:= xtot2:= 0
      xposant:= xpos
      while xpos<=len(aDatos) .and. xabog == aDatos[xpos,2]
          xtot1+= aDatos[xpos,3]-aDatos[xpos,4]
          xtot2+= aDatos[xpos,5]-aDatos[xpos,6]
          xpos++
      enddo
      xpos:= xposant
      ? "----------------------------------------------------------------------"
      ? "Abogado:",xabog,abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
      ? "SALDO ANTERIOR ",str(xtot1,12,2)
      while xpos<=len(aDatos) .and. xabog == aDatos[xpos,2]
          if aDatos[xpos,5]<>0 .or. aDatos[xpos,6]<>0
             ? ajt_con->(cmpreturn(aDatos[xpos,1], {|| nombre},1,.f.)),"  ",str(aDatos[xpos,5]-aDatos[xpos,6],12,2)
          endif
          xpos++
      enddo
      ? "SALDO ACTUAL   ",str(xtot1+xtot2,12,2)
      ?
   enddo
   setcomp(.t.)
   xtot1:= 0
   xtot2:= 0
   xtot3:= 0
   xajustes:= 0
   ctot1:= 0
   ctot2:= 0
   ctot3:= 0
   mae_cli->(dbSetOrder(1))
   For xpos2:= 1 to len(aSaldos)
      mae_cli->(dbSeek(aSaldos[xpos2,1],.f.))
      caj_tarj->(dbSeek(aSaldos[xpos2,1],.f.))
      ? str(aSaldos[xpos2,1],8),Mae_cli->nombre,str(aSaldos[xpos2,2],10,2),str(aSaldos[xpos2,3],10,2),str(aSaldos[xpos2,4],10,2),str(aSaldos[xpos2,2]+aSaldos[xpos2,3]-aSaldos[xpos2,4],10,2),caj_tarj->cancela
      if !empty(caj_tarj->cancela)
         ctot1+= aSaldos[xpos2,2]
         ctot2+= aSaldos[xpos2,3]
         ctot3+= aSaldos[xpos2,4]
      else
         xtot1+= aSaldos[xpos2,2]
         xtot2+= aSaldos[xpos2,3]
         xtot3+= aSaldos[xpos2,4]
         if aSaldos[xpos2,2]+aSaldos[xpos2,3]-aSaldos[xpos2,4] < 0
            xajustes+= abs(aSaldos[xpos2,2]+aSaldos[xpos2,3]-aSaldos[xpos2,4])
         endif
      endif
   EndFor
   ? "Deudas ini",xtot1
   ? "      Debe",xtot2
   ? "     Haber",xtot3
   ? "   Ajustes",xajustes
   ? "     Saldo",xtot1+xtot2-xtot3+xAjustes
   ?
   ? "Deudas ini",ctot1
   ? "      Debe",ctot2
   ? "     Haber",ctot3
   ? "     Saldo",ctot1+ctot2-ctot3
   eject
   endprn(,,,,,pSubdiarios)
enddo


Return
