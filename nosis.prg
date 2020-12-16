#include "print.ch"
#include "inkey.ch"

procedure altas_nosis()
local btarj:= {|| !PROPIO$NOPROPIO}
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
openalq()

mae_cred->(dbsetorder(3))
mae_cred->(dbgotop())
while mae_cred->(!eof())
	if !mae_cred->propio$NOPROPIO
		_info:= .f.
		//si esta en legales... o mora 3
		if caj_cred->(cmpReturn(mae_cred->(codop+Str(nrocred)),,1,.f.,,btarj))
			if empty(caj_cred->cancela)
				_info:= .t.
				_sit:= "Legales"
			endif
		else
			mm:= getmora()
			if mm>=3
				_info:= .t.
				_sit:= "Mora: "+alltrim(str(mm))
			endif
		endif
		if _info
			//cambiado 14/01/2020 rdni
			xnombre1:= ""
			xnombre2:= ""
			do case
			case empty(mae_cred->ctrlseve)
				mandanosis({val(rdni(mae_cred->codsolic,,@xnombre1)),val(rdni(mae_cred->codgara,,@xnombre2))},_sit,mae_cred->(codop+str(nrocred)),"C",{xnombre1,xnombre2})
			case mae_cred->ctrlseve=="A"
				//no controlo nada
			case mae_cred->ctrlseve=="S"
				//S no controlar solic
				mandanosis({val(rdni(mae_cred->codgara,,@xnombre2))},_sit,mae_cred->(codop+str(nrocred)),"C",{xnombre2})
			case mae_cred->ctrlseve=="G"
				//G no controlar garante
				mandanosis({val(rdni(mae_cred->codsolic,,@xnombre1))},_sit,mae_cred->(codop+str(nrocred)),"C",{xnombre1})
			endcase
		endif
	endif
	Say(mae_cred->(codop+Str(nrocred)),maxrow(),1)
	mae_cred->(dbskip())
enddo
tarjetas->(ordSetFocus(2))
tarjetas->(dbGoTop())
While tarjetas->(!eof())
	if tarjetas->(eval(btarj))
		_info:= .f.
		if caj_Tarj->(cmpReturn(tarjetas->titular,,1,.f.,,btarj))
			if empty(caj_tarj->cancela)
				_info:= .t.
				_sit:= "Legales"
			endif
		endif
		if _info
			if tarjetas->ctrlseve==" "
				xnombre1:= ""
				mandanosis({val(rdni(tarjetas->dni,,@xnombre1))},_sit,str(tarjetas->titular),"T",{xnombre1})
			endif
		endif
	endif
	tarjetas->(dbSkip())
	Say(str(tarjetas->dni)+space(10),maxrow(),1)
enddo

NosisAlqRC()
NosisChequesRC()

if nosis->(dbseek(dtos(date()),.f.))
	startprint('/srv/sistema/facil_'+left(dtos(date()),6),3)
	t:= chr(9)
	?? "DNI"+t+"APELLIDO Y NOMBRE"
	while nosis->(!eof() .and. fecha==date())
		xdni:= nosis->dni
		do case
		case nosis->tipo=="A"
			apersonas->(dbSeek(xdni,.f.))
			//xnombre:= hb_translate(alltrim(apersonas->nombre),"cp850","UTF8")
			xnombre:= alltrim(apersonas->nombre)
		case nosis->tipo=="H"
			xnombre:= alltrim(nosis->nombre)
		otherwise
			if !empty(nosis->nombre)
				xnombre:= alltrim(nosis->nombre)
			else
				mae_cli->(cmpreturn(xdni,,1,.f.))
				xnombre:= alltrim(mae_cli->nombre)
			endif
		endcase
		while nosis->(!eof() .and. fecha==date() .and. xdni==nosis->dni)
			nosis->(dbskip())
		enddo
		? str(xdni)+t+xnombre
	enddo
	endprint()
	__x:= getlstarch()
	__x2:= 'facil_'+left(dtos(date()),6)
	__run("cp "+__x+" "+__x2+".txt")
	__run("chmod 777 "+__x2+".txt")
	__run("libreoffice --nologo --calc "+__x2+".txt")
	__run("chmod 777 "+__x2+".xlsx")
	__arch:= __x2+".xlsx"
	Error("Primero armar el excell")
	if file(__arch) .and. confirm("Envia Referencias comerciales a Nosis",{"Si","No"})==1
		addproceso('NOSIS RC','NOSIS RC facil_'+left(dtos(date()),6)+'.xlsx enviado a ffernandez@nosis.com.ar desde facilcardsa@gmail.com')
		_xp:= procesos->(recno())
		@ 1,1 Say ""
		__run('php -f /var/www/phpmailer/mailRCNosis.php '+__arch)
		endproceso(,_xp)
		error("Referencias Comerciales Enviadas","mailRCNosis.php")
	else
		error("No se envio el archivo","Error en el proceso")
	endif
endif
return

procedure NosisChequesRC()
local aSol
local aGar

	FACIL:= "/datos/sistema/facil/"
	nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
	aStatus:= {"CART","TRAN","EGRE","DEV.","REC.","ABO.","RE.A"}

	xfechatope:= lstday(ctod("01/"+strzero(month(mydate()),2)+"/"+str(year(mydate())-5,4)))
   
	aSol:= {}
	aGar:= {}
	xcheq:= "CHEQ.DV" //"CH:"+nrocheque

	select cheq_ter
	dbSetOrder("FECHACAR")
	dbgotop()
	while !eof()
		xst:= chtStatus()

		if (xst==4 .and. dev_fecin<mydate()-30) .or. xst==6
			//devuelto o abogado
			//tiene q ir al seven...
			//primero ver si ya no esta en seven
			if xst==6
				if dev_fecin<xfechatope
					xcheq:= "CHE.JG"
				else
					xcheq:= "CHEQ.JG"
				endif
			else
				if dev_fecin<xfechatope
					xcheq:= "CHE.DV"
				else
					xcheq:= "CHEQ.DV"
				endif
			endif
			chCli()
			
			xdni:= val(substr(fcli->cuit,4,8))
			if !empty(fcli->nombre1)
				scli:= fcli->nombre1
			else
				scli:= fcli->nombre
			endif
			cc:= fcli->cuit
			if fcli->controlsev<>"N" .and. xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30
				//mandar al seven
       
				if empty(fcli->sexo)
					rta:= ActuFCli(.t.)
					if rta
						if fcli->sexo$"MF"
							xdni:= val(substr(fcli->cuit,4,8))
							cc:= fcli->cuit
							if !(xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30)
								rta:= .f.
							endif
						else
							rta:= .f.
						endif
					endif
				else
					if fcli->sexo$"MF"
						rta:= .t.
					else
						rta:= .f.
					endif
				endif

				if rta
					if !empty(fcli->nombre1)
						xnom:= fcli->nombre1
					else
						xnom:= fcli->nombre
					endif
					xdom:= fcli->domicilio
					xtip:=  str(fcli->tipodoc) 
					xsexo:= fcli->sexo 
	  
					xpos:= aScan(aSol,{|x| x[1]==fcli->(recno())})
					if xpos==0
						aAdd(aSol,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
						xpos:= len(aSol)
					endif
					if xst==4
						aSol[xpos,3]:= .t.
						aSol[xpos,7]:= .f.
					endif
					if xst==6
						aSol[xpos,4]:= .t.
						aSol[xpos,8]:= .f.
					endif
				endif
			endif
			
			cldni:= xdni

			xdni:= val(substr(fcli->cuit2,4,8))
			scli:= fcli->nombre2
			cc:= fcli->cuit2
			if xdni>0
			  if fcli->controlsev<>"N" .and. xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30
				//mandar al seven
       
				if empty(fcli->sexo2)
					rta:= ActuFCli(.t.)
					if rta
						if fcli->sexo2$"MF"
							xdni:= val(substr(fcli->cuit2,4,8))
							cc:= fcli->cuit2
							if !(xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30)
								rta:= .f.
							endif
						else
							rta:= .f.
						endif
					endif
				else
					if fcli->sexo2$"MF"
						rta:= .t.
					else
						rta:= .f.
					endif
				endif

				if rta
					xnom:= fcli->nombre2
					xdom:= fcli->domicilio
					xtip:=  str(fcli->tipodoc) 
					xsexo:= fcli->sexo2
	  
					xpos:= aScan(aSol,{|x| x[1]==-fcli->(recno())})
					if xpos==0
						aAdd(aSol,{-fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
						xpos:= len(aSol)
					endif
					if xst==4
						aSol[xpos,3]:= .t.
						aSol[xpos,7]:= .f.
					endif
					if xst==6
						aSol[xpos,4]:= .t.
						aSol[xpos,8]:= .f.
					endif
				endif
			  endif
			endif

			cldni2:= xdni

			chLib()
			xdni:= val(substr(fcli->cuit,4,8))
			if !empty(fcli->nombre1)
				scli:= fcli->nombre1
			else
				scli:= fcli->nombre
			endif
			cc:= fcli->cuit
			if fcli->controlsev<>"N" .and. (xdni<>cldni .and. xdni<>cldni2) .and. xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30
				//mandar al seven

				if empty(fcli->sexo)
					rta:= ActuFCli(.t.)
					if rta
						if fcli->sexo$"MF"
							xdni:= val(substr(fcli->cuit,4,8))
							cc:= fcli->cuit
							if !(xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30)
								rta:= .f.
							endif
						else
							rta:= .f.
						endif
					endif
				else
					if fcli->sexo$"MF"
						rta:= .t.
					else
						rta:= .f.
					endif
				endif

				if rta
					if !empty(fcli->nombre1)
						xnom:= fcli->nombre1
					else
						xnom:= fcli->nombre
					endif
					xdom:= fcli->domicilio
					xtip:=  str(fcli->tipodoc)
					xsexo:= fcli->sexo

					xpos:= aScan(aGar,{|x| x[1]==fcli->(recno())})
					if xpos==0
						aAdd(aGar,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
						xpos:= len(aGar)
					endif
					if xst==4
						aGar[xpos,3]:= .t.
						aGar[xpos,7]:= .f.		  
					endif
					if xst==6
						aGar[xpos,4]:= .t.
						aGar[xpos,8]:= .f.		  
					endif
				endif    	  
			endif

			grdni:= xdni

			xdni:= val(substr(fcli->cuit2,4,8))
			scli:= fcli->nombre2
			cc:= fcli->cuit
			if xdni>0
			   if fcli->controlsev<>"N" .and. (xdni<>cldni .and. xdni<>cldni2 .and. xdni<>grdni) .and. xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30
				//mandar al seven

				if empty(fcli->sexo2)
					rta:= ActuFCli(.t.)
					if rta
						if fcli->sexo2$"MF"
							xdni:= val(substr(fcli->cuit2,4,8))
							cc:= fcli->cuit2
							if !(xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30)
								rta:= .f.
							endif
						else
							rta:= .f.
						endif
					endif
				else
					if fcli->sexo2$"MF"
						rta:= .t.
					else
						rta:= .f.
					endif
				endif

				if rta
					xnom:= fcli->nombre2
					xdom:= fcli->domicilio
					xtip:=  str(fcli->tipodoc)
					xsexo:= fcli->sexo2

					xpos:= aScan(aGar,{|x| x[1]==-fcli->(recno())})
					if xpos==0
						aAdd(aGar,{-fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
						xpos:= len(aGar)
					endif
					if xst==4
						aGar[xpos,3]:= .t.
						aGar[xpos,7]:= .f.		  
					endif
					if xst==6
						aGar[xpos,4]:= .t.
						aGar[xpos,8]:= .f.		  
					endif
				endif    	  
			   endif
			endif

		endif
		work()
		dbskip()
	enddo
   
	/*
	3 --- devuelto
	4 --- en abogado
	5 --- recup
	6 --- recup abog   
	7 --- esta en seven por ch dev 
	8 --- esta en seven por ch abo
	*/
	for xpos:= 1 to len(aSol)
		if aSol[xpos,3] .and. !aSol[xpos,7]
			xcheq:= "CHEQ.DV"
         
			//mandar al seven como moroso por cheque devuelto
			if aSol[xpos,1]<0
				fcli->(dbgoto(-aSol[xpos,1]))
				xnom:= fcli->nombre2
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo2 
				xdni:= aSol[xpos,2]
			else
				fcli->(dbgoto(aSol[xpos,1]))
				if !empty(fcli->nombre1)
					xnom:= fcli->nombre1
				else
					xnom:= fcli->nombre
				endif
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo 
				xdni:= aSol[xpos,2]
			endif
			
			mandanosis({xdni},"CH.DEV",xcheq,"H",{xnom})
		  
		endif
		if aSol[xpos,4] .and. !aSol[xpos,8]
			//mandar al seven como moroso por cheque en abogado
			xcheq:= "CHEQ.JG"
	 
			if aSol[xpos,1]<0
				fcli->(dbgoto(-aSol[xpos,1]))
				xnom:= fcli->nombre2
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo2 
				xdni:= aSol[xpos,2]
			else
				fcli->(dbgoto(aSol[xpos,1]))
				if !empty(fcli->nombre1)
					xnom:= fcli->nombre1
				else
					xnom:= fcli->nombre
				endif
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo 
				xdni:= aSol[xpos,2]
			endif

			mandanosis({xdni},"CH.JG",xcheq,"H",{xnom})

		endif
	endfor

	for xpos:= 1 to len(aGar)
		if aGar[xpos,3] .and. !aGar[xpos,7]
			xcheq:= "CHEQ.DV"
         
			//mandar al seven como moroso por cheque devuelto
			if aGar[xpos,1]<0
				fcli->(dbgoto(-aGar[xpos,1]))
				xnom:= fcli->nombre2
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo2
				xdni:= aGar[xpos,2]
			else
				fcli->(dbgoto(aGar[xpos,1]))
				if !empty(fcli->nombre1)
					xnom:= fcli->nombre1
				else
					xnom:= fcli->nombre
				endif
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo
				xdni:= aGar[xpos,2]
			endif

			mandanosis({xdni},"CH.MG",xcheq,"H",{xnom})
		  
		endif
		if aGar[xpos,4] .and. !aGar[xpos,8]
			//mandar al seven como moroso por cheque en abogado
			xcheq:= "CHEQ.JG"
			
			if aGar[xpos,1]<0
				fcli->(dbgoto(-aGar[xpos,1]))
				xnom:= fcli->nombre2
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo2
				xdni:= aGar[xpos,2]
			else
				fcli->(dbgoto(aGar[xpos,1]))
				if !empty(fcli->nombre1)
					xnom:= fcli->nombre1
				else
					xnom:= fcli->nombre
				endif
				xdom:= fcli->domicilio
				xtip:=  str(fcli->tipodoc) 
				xsexo:= fcli->sexo
				xdni:= aGar[xpos,2]
			endif

			mandanosis({xdni},"CH.JG",xcheq,"H",{xnom})
			
		endif	 
	endfor

	fCli->(nuse())
Return


Procedure NosisAlqRC()
local c:= 0
local xtope:= fstday(lstday(mydate())-40) //usar esto si el tope es mora 2. van al seven de mora 2 sin pago a cuenta o mas de mora 2
deptos->(dbSetOrder(1))
deptos->(dbgotop())
while deptos->(!eof())
	acontratos:= {}
	xcontrato:= getContrato(deptos->prop_id,deptos->id,@acontratos)
	if xcontrato>0
		contrato->(dbSetOrder(1))
		if contrato->(dbSeek(xcontrato,.f.))
			propi->(cmpreturn(deptos->prop_id,,1,.f.))
			xcred:= deptos->(alltrim(prop_id)+alltrim(id))+"/"+alltrim(str(xcontrato))	    
			s:= {}
			enleg:= enlegales(xcontrato,,@s)
			rta:= StatusContrato(xcontrato)
			if rta<>nil
				__rta:= rta[1] 
				if rta[3]>=day(mydate())
					__rta:= incmonth(__rta,1)
				endif
	    
				if __rta<xtope .or. (enleg .and. s[3]<>"CANCELADO")
				
					if enleg
						_sit:= "Legales"
					else
						_sit:= "Mora"
					endif

					mandanosis({contrato->locador,contrato->locador2,contrato->locador3,contrato->garante,contrato->garante2,contrato->garante3},_sit,xcred,"A")

				endif
			endif
		endif
	endif
	deptos->(dbskip())
enddo
Return

function mandanosis(aDNI,_sit,_cuenta,_tipo,_nom)
for d:= 1 to len(aDNI)
	if aDNI[d]<>0
		nosis->(ndbappend())
		nosis->fecha:= date()
		nosis->dni:= aDNI[d]
		nosis->situacion:= _sit
		nosis->cuenta:= _cuenta
		nosis->tipo:= _tipo
		if _nom<>nil
			nosis->nombre:= _nom[d]
		endif		
		nosis->(dbunlock())
		nosis->(dbcommit())
    endif
endfor
return

Function mailnosisbcra()
local xnum:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
    nRecu(5,5,10,70)
    @ 6,6 Say "Numero de CD bcra" get xnum Picture "99999999" valid xnum>0 .and. file("/datos/bcra/"+strzero(xnum,8)+"/ID_PRES.TXT")
    Read
    if lastkey()==27
	exit
    endif
    buff:= memoread("/datos/bcra/"+strzero(xnum,8)+"/ID_PRES.TXT")
    xper:= substr(buff,11,8)
    if confirm("Periodo: "+xper,{"Enviar","Cancelar"})==1

	addproceso("NOSIS CSDF","mail enviado a recibank@nosis.com desde facilcardsa@gmail.com")
	_xp:= procesos->(recno())

	@ 1,1 Say ""
	__run('php -f /var/www/phpmailer/mailnosiscsdf.php '+strzero(xnum,8)+'/'+xper)

	endproceso(,_xp)

	error("BCRA CSDF Enviadas a recibank@nosis.com","enviado desde facilcardsa@gmail.com","mailnosiscsdf.php")
	exit
    endif
enddo
Return
