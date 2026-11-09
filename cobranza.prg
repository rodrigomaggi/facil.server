#include "print.ch"
#include "inkey.ch"

procedure CobranzaIntegrada()
local xdni:= _ultdni
local c
local essolic
local aMsg:= {}
local xDetaJud:= ""
local xConf:= "S"
local auxgastos:= 0
local aImpu:= {}
local aRta:= {}
local _icap:= _iint:= _ipun:= _igas:= _idescgr:= _idescex:= 0
local _pun:= 0
local _nomb:= ""
local rc:= chr(10)
local buff:= "<?php"+rc
local dbuff := "$deta2 = ["+rc
local tbuff := "$deta = array ("+rc
local descu_ppc:= 0
local liq_ppc:= ''
local _tneto:= 0
local _texento:= 0
local _ntarj:= ""

local stp:= 0
local xInteres:= 0
local xIntCob:= 0
local xNroLiq:= ""
local wtarje:= 0
local xCartas:= 0
local xSalGast:= 0
local xDInteres:= 0
local xDIntCob:= 0
local std:= 0
local xsdia:= 0
local xdsdia:= 0
local xInteresF:= 0
local xIntCobF:= 0
local xInteresP:= 0
local xIntCobP:= 0
local scredleg:= ""
local xtotalant:= 0
local rd:= 0
local xFormaPago:= 0

//si soy garante de algun credito... estos creditos tienen que estar al dia para no perder el descuento

fecminppc:= ctod("01/04/2018") //fecha minima en que el ppc lo pierde por no tener pagado los creditos CE
pierdeportarjeta:= .f.

pierdepuntualidad:= ""

while .t.
    cls
	NU:= "CI" //11/05/2020
	xtotalant:= 0
	_montobco:= 0
	_bco:= 0
	@ 0,1 Say "[-1 VER DEPOSITOS]"
	@ 1,1 Say "DNI:" Get xdni valid {|| if(xdni==-1,ayu_depositos(@xdni,@_montobco,@_bco),.t.), ayucli(@xdni)} Picture "99999999"
    Read
    if lastkey()==27
		exit
	endif

	if _montobco<>0
		@ 0,20 Say "Bco: "+_bco+" "+str(_montobco,15,2)
	endif

	xCancelar:= .f. //activar esto si quiero cancelar la cuenta .. poniendo el descuento luego de haber pagado
	_ultdni:= xdni
	cobdni:= xdni
	_nomb:= mae_cli->nombre
	@ 0,30 Say mae_cli->email
	@ 1,16 Say mae_cli->nombre
	if !empty(mae_cli->email) .and. "@"$mae_cli->email
		tienemail:= .t.
	else
		tienemail:= .f.
	endif
	//mostrar todos los creditos que tiene vigentes... sin cancelar y que no estan en abogado

	xFormaPago:= 0
	hayactivos:= .f.
	hayextrajud:= .f.
	soloactivos:= .t.
	xConf:= "S"
	aCred:= {}

	tbuff := "$deta = array ("+rc
	_tneto:= 0
	_texento:= 0
	_ntarj:= ""
	
	scredleg:= ""

	stp:= 0
	xInteres:= 0
	xIntCob:= 0
	xNroLiq:= ""
	wtarje:= 0
	xCartas:= 0
	xSalGast:= 0
	xDInteres:= 0
	xDIntCob:= 0
	std:= 0
	xsdia:= 0
	xdsdia:= 0
	xInteresF:= 0
	xIntCobF:= 0
	xInteresP:= 0
	xIntCobP:= 0
	GastoTarj:= 0


	_icap:= _iint:= _ipun:= _igas:= _idescgr:= _idescex:= 0
	_pun:= 0
	buff:= "<?php"+rc
	dbuff := "$deta2 = ["+rc

	comillas:= '"'
	
    buff += "$tipo = 'RECIBO';"+rc
    buff += "$fecha = '"+dtoc(date())+"';"+rc
	buff += "$dni = '"+alltrim(str(cobdni,8))+"';"+rc
	buff += "$nombre = "+comillas+ctrlchar(alltrim(mae_cli->nombre))+comillas+";"+rc
	buff += "$domicilio = "+comillas+ctrlchar(alltrim(mae_cli->domicilio))+comillas+";"+rc
	_domi:= mae_cli->domicilio
	
	saldoctatarj:= 0
	menstarjeta:= ""
	deudatarj:= 0
	_pm:= 0
	
	//veo si tiene tarjeta y si tiene saldo
	if tarjetas->(cmpReturn(xdni,,2,.f.))
		if en_ajt(tarjetas->titular)
			if empty(caj_tarj->cancela)
				if str(caj_tarj->abogado,1)$"045"
					menstarjeta:= "TARJETA DE CREDITO EN EXTRAJUDICIAL"
				else
					menstarjeta:= "TARJETA DE CREDITO EN ABOGADO "+Abogado->(cmpReturn(caj_tarj->abogado,{|| Nombre},1,.f.))
				endif
			else
				if str(caj_tarj->abogado,1)$"045"
					menstarjeta:= "TARJETA DE CREDITO EN EXTRAJUDICIAL CANCELADA EL "+DTOC(caj_tarj->cancela)
				else
					menstarjeta:= "TARJETA DE CREDITO EN ABOGADO "+alltrim(Abogado->(cmpReturn(caj_tarj->abogado,{|| Nombre},1,.f.)))+" CANCELADA EL "+DTOC(caj_tarj->cancela)
				endif
			endif
		else
			saldoctatarj:= 0
			cta_tarj->(dbsetorder(1))
			cta_tarj->(dbseek(str(tarjetas->titular),.f.))
			while cta_tarj->(!eof() .and. titular==tarjetas->titular)
				saldoctatarj+= cta_tarj->(debe-haber)
				cta_tarj->(dbskip())
			enddo
			std:= 0
			stp:= saldo_tarj(tarjetas->titular,@xInteres,@xIntCob,@xNroLiq,@wtarje,@xCartas,,,,,@xSalGast,,@xDInteres,@xDIntCob,@std,,,,@xsdia,@xdsdia,@xInteresF,@xIntCobF,@xInteresP,@xIntCobP)
			GastoTarj:= xSalGast
			_pm:= 0
			if stp>0
				liquida->(dbsetorder(2))
				liquida->(dbseek(str(tarjetas->titular),.f.,.t.))
				_pm:= max(round(liquida->(sald_act*pagomin/100),2),0)
			endif
			if stp<>0 .or. std<>0
				//menstarjeta:= "TARJETA DE CREDITO CON SALDO $"+alltrim(str(stp,10,2))
				deudatarj:= stp
			else
				//menstarjeta:= "TARJETA DE CREDITO AL DIA"
			endif
		endif
	endif
	//fin tarjeta

	aCredLeg:= {}	
	aCred:= {}
	//creditos como solicitante
	mae_cred->(dbsetorder(1))
	mae_cred->(dbseek(xdni,.f.))	
	while mae_cred->(!eof() .and. codsolic==xdni)
		xnocanc:= .f.
		if !mae_cred->propio$NOPROPIO
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
					if str(caj_cred->abogado,1)$"045"
						//ver si esta en moratoria
						rtamorato:= EnMoratoria(mae_cred->codop,mae_cred->nrocred)
						if !rtamorato[1]				
							aAdd(aCred,{mae_cred->(recno()),"E"})
							hayextrajud:= .t.
						else
							aAdd(aCredLeg,{mae_cred->(recno()),"En Moratoria"})
							scredleg+= mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
						endif
					else
						aAdd(aCredLeg,{mae_cred->(recno()),"Abog: "+abogado->(cmpreturn(caj_cred->abogado,{|| nombre},1,.f.))})
						scredleg+= mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
					endif
               endif
            else
               if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
					aAdd(aCred,{mae_cred->(recno()),"A"})
					hayactivos:= .t.
               endif
            endif
		endif
		mae_cred->(dbskip())
	enddo

	//creditos como garante
	mae_cred->(dbsetorder(2))
	mae_cred->(dbseek(xdni,.f.))	
	while mae_cred->(!eof() .and. codgara==xdni)
		xnocanc:= .f.
		if !mae_cred->propio$NOPROPIO .and. mae_cred->codgara<>mae_cred->codsolic
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
					if str(caj_cred->abogado,1)$"045"
						//ver si esta en moratoria
						rtamorato:= EnMoratoria(mae_cred->codop,mae_cred->nrocred)
						if !rtamorato[1]				
							aAdd(aCred,{mae_cred->(recno()),"E"})
							hayextrajud:= .t.
						else
							aAdd(aCredLeg,{mae_cred->(recno()),"En Moratoria"})
							scredleg+= mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
						endif
					else
						aAdd(aCredLeg,{mae_cred->(recno()),"Abog: "+abogado->(cmpreturn(caj_cred->abogado,{|| nombre},1,.f.))})
						scredleg+= mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
					endif
               endif
            else
               if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
					aAdd(aCred,{mae_cred->(recno()),"A"})
					hayactivos:= .t.
               endif
            endif
		endif
		mae_cred->(dbskip())
	enddo
	mae_cred->(dbsetorder(1))

	aGrilla:= {}
	
	tsaldovenc:= 0
	tsaldomes:= 0
	tsaldoprox:= 0
	tsaldofutu:= 0
	tsaldoseguro:= 0
	gsaldovenc:= 0
	gsaldomes:= 0
	gsaldoprox:= 0
	gsaldofutu:= 0
	gsaldoseguro:= 0
	
	totalabona:= 0
	abonatarj:= 0
	ant:= 0

	aInfoPierdeDescu:= {}
	aPierdeDescu:= {}
	pierdeportarjeta:= .f.

	_col:= 18
	
	@ 2,1 say "S/G COD  CRED.MORA   VTO   CUOTA   SEGURO    VENCIDO "+padl(tmes(mydate()),10)+" "+padl(tmes(lstday(mydate())+1),10)+" VTO FUTURO SALDO TOT.      ABONA"
		    // 123 123 123456 12 12/12/12 01/12 12123.11 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890
    for c:= 1 to len(aCred)
		mae_cred->(dbgoto(aCred[c,1]))
		cod:= mae_cred->codop
		cre:= mae_cred->nrocred
		
		mae_oper->(cmpreturn(cod,,1,.f.))
				
		_mora:= getmora()
		essolic:= mae_cred->codsolic==xdni
		@ 2+c,1 Say if(aCred[c,2]=="A",if(essolic,"SOL","GAR"),if(essolic,"SEJ","GEJ"))+" "+mae_cred->(codop+"-"+str(nrocred,6))+" "+str(_mora,2)
		_col:= col()
		
		vtopc:= ctod("")
		ctapc:= 0
		saldovenc:= 0
		saldomes:= 0
		saldoprox:= 0
		saldofutu:= 0
		saldoseguro:= 0
		
		auxgastos:= mae_cred->gastos
		
		//armar una grilla con las cuotas
		For I:= 1 to mae_cred->cuotas
			_p:= 0
			saldoCuot:= SaldoCuota(I)
			if round(saldocuot,2)>0
				up:= UltPago(I)
				vc:= vencimcuot(I)
				if empty(vtopc)
					vtopc:= vc
					ctapc:= i
				endif
				ss:= 0
				if mae_cred->seguro>0 .and. i<mae_cred->cuotas .and. aCred[c,2]=="A"
					ss:= saldoseguro(i)
				endif
				if vc<myDate()
					if up>vc
						dp:= myDate()-up
						rd:= restardias(myDate(),up)
					else
						if mae_cred->diavenc2==0
							dp:= myDate()-vc
							rd:= restardias(myDate(),vc)
						else
							if fstday(vc)==fstDay(myDate()) .or. mae_cred->diavenc2>=17
								dp:= myDate()-(fstday(vc)-1+mae_cred->diavenc2) // el dia 7 del mes en curso
								rd:= restardias(myDate(),(fstday(vc)-1+mae_cred->diavenc2))
							else
								dp:= myDate()-fstday(vc)+1
								rd:= restardias(myDate(),fstday(vc)+1)
							endif
						endif
					endif
					xtasa:= mae_oper->TasaInt/30*(dp-rd)
					_p:= round(max(SaldoCuot,0)*xtasa,2)
				endif
				
				auxidescu:= 0

				if mae_cred->descpunt>0 .and. myDate()<=vc .and. round(saldocuot,2)>0 .and. aCred[c,2]=="A"
					auxidescu:= round((mae_cred->impcuota*(mae_cred->descpunt/100)),0) //cambiado por redondeo el 19/09/2023
					if saldocuot<auxidescu
						auxidescu:= saldocuot						
					endif
				endif
								
				aAdd(aGrilla,{mae_cred->(codop+str(nrocred)),vc,saldocuot-auxidescu+ss+_p+auxgastos,up,auxidescu,ss,_p,i,auxgastos})
				if vc<fstday(mydate())
					saldovenc+= saldocuot-auxidescu+ss+_p+auxgastos
				else
					if fstday(vc)==fstday(mydate())
						saldomes+= saldocuot-auxidescu+ss+_p+auxgastos
					else
						if fstday(vc)==lstday(mydate())+1
							saldoprox+= saldocuot-auxidescu+ss+_p+auxgastos
						else
							saldofutu+= saldocuot-auxidescu+ss+_p+auxgastos
						endif
					endif
				endif
				saldoseguro+= ss
				auxgastos:= 0
								
			endif
		endfor		
		//fin de armar grilla 
		campo:= "cobranza"+strzero(c,2)
		tope:= "tope"+strzero(c,2)
		credito:= "credito"+strzero(c,2)
		minimo:= "minimo"+strzero(c,2)
		esactivo:= "esactivo"+strzero(c,2)
		if saldovenc+saldomes>saldovenc+saldomes+saldoprox+saldofutu-saldoseguro //cambiado por que cuando hay cancelacion el seguro no se cobra
			&campo:= saldovenc+saldomes+saldoprox+saldofutu-saldoseguro
			totalabona+= saldovenc+saldomes+saldoprox+saldofutu-saldoseguro
		else
			&campo:= saldovenc+saldomes
			totalabona+= saldovenc+saldomes //quiza aqui el problema deberiamos restar el saldoseguro si hay cancelacion
		endif
		&minimo:= saldovenc+saldomes
		&esactivo:= aCred[c,2]=="A"
		ant:= 0
		&tope:= saldovenc+saldomes+saldoprox+saldofutu-saldoseguro
		&credito:= mae_cred->(codop+str(nrocred))

		if aCred[c,2]=="A"
			if vtopc<mydate()
				if _mora>1
					XColor:= 'R+/N'
				else
					XColor:= 'GR+/N'
				endif
			else
				if fstday(vtopc)==fstday(mydate())
					XColor:= 'W+/N'
				else
					XColor:= 'W/N'
				endif			
			endif
		else
			if vtopc<mydate()
				if _mora>1
					XColor:= 'R+/GR'
				else
					XColor:= 'GR+/GR'
				endif
			else
				if fstday(vtopc)==fstday(mydate())
					XColor:= 'W+/GR'
				else
					XColor:= 'W/GR'
				endif			
			endif
		endif
		@ c+2,_col+1 say dtoc(vtopc)+" "+str(ctapc,2)+"/"+str(mae_cred->cuotas)+" "+str(saldoseguro,8,2)+" "+str(saldovenc,10,2)+" "+str(saldomes,10,2)+" "+str(saldoprox,10,2)+" "+str(saldofutu,10,2)+" "+str(saldovenc+saldomes+saldoprox+saldofutu-saldoseguro,10,2) color xcolor
		_col2:= col()+1
		@ c+2,_col2 get (&campo) Picture "9999999.99" valid (&campo)>=0 .and. round((&campo),2)<=round((&tope),2) .and. vertotal(&campo,ant,&credito,&minimo) when {|| ant:= &campo, soloactivos==&esactivo}
		if essolic
			tsaldovenc+= saldovenc
			tsaldomes+= saldomes
			tsaldoprox+= saldoprox
			tsaldofutu+= saldofutu
			tsaldoseguro+= saldoseguro
		else
			gsaldovenc+= saldovenc
			gsaldomes+= saldomes
			gsaldoprox+= saldoprox
			gsaldofutu+= saldofutu
			gsaldoseguro+= saldoseguro
		endif
    endfor
    hayalgo:= .f.
    if tsaldovenc+tsaldomes+tsaldoprox+tsaldofutu>0
		@ len(aCred)+4,_col+1 say "TOTAL SOLICIT: "+str(tsaldoseguro,8,2)+" "+str(tsaldovenc,10,2)+" "+str(tsaldomes,10,2)+" "+str(tsaldoprox,10,2)+" "+str(tsaldofutu,10,2)+" "+str(tsaldovenc+tsaldomes+tsaldoprox+tsaldofutu-tsaldoseguro,10,2)
		hayalgo:= .t.
	endif
    if gsaldovenc+gsaldomes+gsaldoprox+gsaldofutu>0
		@ len(aCred)+5,_col+1 say "TOTAL GARANTE: "+str(tsaldoseguro,8,2)+" "+str(gsaldovenc,10,2)+" "+str(gsaldomes,10,2)+" "+str(gsaldoprox,10,2)+" "+str(gsaldofutu,10,2)+" "+str(gsaldovenc+gsaldomes+gsaldoprox+gsaldofutu-gsaldoseguro,10,2)
		hayalgo:= .t.
		rentar:= 7
	else
		rentar:= 6
	endif
    if deudatarj>0 .or. saldoctatarj>0
		hayalgo:= .t.
		totalabona+= deudatarj
		abonatarj:= deudatarj
		
		if deudatarj>0
			if round(deudatarj,2) > round(liquida->(sald_act*(100-pagomin)/100),2)
				mintarj:= round(deudatarj,2) - round(liquida->(sald_act*(100-pagomin)/100),2)
			else
				mintarj:= 0
			endif
		else
			mintarj:= 0
		endif	       		
		
		_detagto:= ""
		if gastotarj>0
			_detagto:= "(GTO:"+alltrim(str(gastotarj))+")"
		endif
		@ len(aCred)+rentar  ,_col+1 say "TOTAL TARJETA: (SPM:"+alltrim(str(mintarj))+")"+_detagto get abonatarj Picture "9999999.99" valid abonatarj>=GastoTarj .and. abonatarj<=max(deudatarj,saldoctatarj) .and. vertotal(abonatarj,ant,"TARJETA",mintarj) when {|| ant:= abonatarj, soloactivos}
		@ len(aCred)+rentar+1,_col+1 say "SALDO CTA.CTE: "+alltrim(str(saldoctatarj))+" SALDO AL DIA: "+alltrim(str(deudatarj))
		hayactivos:= .t.
    endif

    tren:= maxrow()-len(aCredLeg)-2
    
    for l:= 1 to len(aCredLeg)
		mae_cred->(dbgoto(aCredLeg[l,1]))
		@ tren+l,1 Say mae_cred->(codop+str(nrocred))+" "+aCredLeg[l,2] color "R+/N"
    endfor
    
    tren:= maxrow()    
    tcol:= maxcol()-30
    if !empty(menstarjeta)
		@ tren-1,1 Say menstarjeta color "R+/N"
	endif
	redondeo:= 0
	if round(totalabona,2)<>int(totalabona)
		redondeo:= 1-(round(totalabona,2)-int(totalabona))
	endif
	@ tren,tcol say "ABONADO: "+str(totalabona,11,2)+" R"+right(str(redondeo,4,2),3)

    if hayalgo
		if hayactivos .and. hayextrajud
			soloactivos:= !(confirm("Cobranza de:",{"Activos","Extrajudicial"})==2)
			vergrilla(.f.,.f.)
			@ tren,tcol say "ABONADO: "+str(totalabona,11,2)+" R"+right(str(redondeo,4,2),3)
		else
			if hayactivos
				soloactivos:= .t.
			else
				soloactivos:= .f.
			endif
		endif
		@ tren,tcol+27 Get xConf Picture "!" valid xConf$"SN"
		ok8:= setkey(K_F8, {|| DetalleCredito() })
		Read
		setkey(K_F8, ok8)
	else
		if !empty(scredleg)
			scredleg:= "Creditos en legales "+scredleg
		endif
		Error("Sin creditos en cartera activa y sin tarjeta en cartera activa",scredleg,menstarjeta)
	endif
	if lastkey()==27 .or. xConf=="N"
		loop
	endif
	if totalabona>0 .and. xConf=="S"
		if !empty(pierdepuntualidad)
			Error(pierdepuntualidad)
			_m1:= ""
			_m2:= ""
			_m3:= ""
			for xpos2:= 1 to len(aInfoPierdeDescu)
				if xpos2==1
					_m1 := aInfoPierdeDescu[xpos2,1]+" "+aInfoPierdeDescu[xpos2,2]
				endif
				if xpos2==2
					_m2 := aInfoPierdeDescu[xpos2,1]+" "+aInfoPierdeDescu[xpos2,2]
				endif
				if xpos2>=3
					_m3 += aInfoPierdeDescu[xpos2,1]+" "+aInfoPierdeDescu[xpos2,2]+"|"
				endif
			endfor
			if !empty(_m1)
				Error(_m1,_m2,_m3)
			endif
		endif
		xformapago:= confirm("Confirma emision de recibo por "+alltrim(str(totalabona,11,2)),{"No","Efectivo","Macro","Roela","MP"},15,40,"B")
		if xformapago>=2 //2 Efectivo 3 Macro 4 Roela 5 MP
			if xformapago>=3 //3 Macro 4 Roela 5 MP
				if !n_Login()
					loop
				endif
				nu:= n_userid() //PONER EL LOGIN
				// aca control banco
				//validar que este autorizado
				__saldodepo:= get_saldo_depos(cobdni,0,if(xformapago==3,"810",if(xformapago==4,"840","870")))
				if round(totalabona,2)>round(__saldodepo,2)
					Error("Saldo de Depositos en Banco",str(__saldodepo,15,2),"El monto abonado "+alltrim(str(totalabona,15,2))+", es mayor")
					loop
				endif

				if !servidores_afip()
					Error("Si el servicio de afip no esta ok","no se puede cobrar por banco","Reintente mas tarde")
					Loop
				endif
				
			else
				NU:= "CI" //11/05/2020
			endif
			//primero grabar la cobranza
			
			_recno_rf:= 0
			if soloactivos
				_numrec:= ActRecurso(8) // tomo numerador de recibos 6-SUC1  8-SUC2
				__Recibo:= "B2-"+AllTrim(Str(_numrec))
			else
				_numrec:= ActRecurso(34) // tomo numerador de recibos 6-SUC1  8-SUC2
				__Recibo:= "B3-"+AllTrim(Str(_numrec))
			endif
            
			buff += "$recibo2 = '"+alltrim(__recibo)+"';"+rc
            
			for c:= 1 to len(aCred)
				mae_cred->(dbgoto(aCred[c,1]))
				cod:= mae_cred->codop
				cre:= mae_cred->nrocred
				essolic:= mae_cred->codsolic==cobdni
		
				mae_oper->(cmpreturn(cod,,1,.f.))

				tope:= "tope"+strzero(c,2)
				campo:= "cobranza"+strzero(c,2)
				totcobrado:= round(&campo,2)
				pierdeppc:= len(aPierdeDescu)>0
				pierdeportarjeta:= aScan(aPierdeDescu,"TARJETA")>0
				cobraseg:= &campo<&tope
				
				if totcobrado>0
					//grabar cobranza
					//if len(aPierdeDescu)>0 pierdelosppc
					//si campo es igual a tope... no se cobran los seguros.
					//ir cobrando cuota por cuota hasta llegar al total
					//_as:= ">>>"+alltrim(cod)+"-"+alltrim(str(cre,10))
					//dbuff += '"'+_as+'" => "'+alltrim(str(totcobrado,16,2))+"<<<"+'",'+rc
					dbuff += "['"+alltrim(cod)+"-"+alltrim(str(cre,10))+" $"+alltrim(str(totcobrado,16,2))+"','CAP','INT.','PUN','GTOS','DESC.','TOTAL','SEGURO'],"+rc
					
					mae_cred->(nRLock())

	                rec_fac->(ndbAppend())
	                replace rec_fac->codop   with mae_cred->codop
	                replace rec_fac->nrocred with mae_cred->nrocred
	                replace rec_fac->recibo  with __recibo
	                replace rec_fac->fecha   with mydate()
	                replace rec_fac->total   with totcobrado
	                replace rec_fac->totp    with totcobrado
	                replace rec_fac->pesos   with totcobrado
					if enDolares(mae_cred->codop)
						replace rec_fac->cotiza  with coti->vd
					endif    
					do case
					case xformapago==3
						replace rec_fac->banco with "810" //macro
					case xformapago==4
						replace rec_fac->banco with "840" //roela
					case xformapago==5
						replace rec_fac->banco with "870" //mp
					endcase
					if _recno_rf==0
						_recno_rf:= rec_fac->(recno())
					endif
	                           
	                totdescuppc:= 0
	                
					for g:= 1 to len(aGrilla)
						if aGrilla[g,1]==mae_cred->(codop+str(nrocred))
							vc:= aGrilla[g,2]
							_saldo:= round(aGrilla[g,3],2)
							_up:= aGrilla[g,4]
							_dppc:= aGrilla[g,5]
							__seguro:= ""
							if cobraseg
								_seg:= round(aGrilla[g,6],2)
							else
								_seg:= 0
								_saldo-= round(aGrilla[g,6],2)
							endif
							_pun:= aGrilla[g,7]
							_cta:= aGrilla[g,8]
							_gto:= aGrilla[g,9]
							if pierdeppc .and. essolic .and. (mae_cred->fecalta>fecminppc .or. pierdeportarjeta)
								_saldo+= _dppc
								_dppc:= 0
							endif
							if round(totcobrado,2)>=round(_saldo,2)
								totcobrado-= round(_saldo,2)
								cobrocta:= round(_saldo,2)
								acuenta:= .f.
							else
								if _dppc>0
									//como es un pago a cuenta... el descuento no va
									_saldo+= _dppc
									_dppc:= 0
								endif
								cobrocta:= round(totcobrado,2)
								totcobrado:= 0
								acuenta:= .t.
							endif							
							if cobrocta<_seg
								_saldoseg:= _seg-cobrocta
								_seg:= cobrocta
							else
								_saldoseg:= 0
							endif
							if _seg<>0
								cta_cte->(ndbAppend())
								reg:= cta_cte->(Recno())
								replace cta_cte->USERID  with "SEG"
								replace cta_cte->CODIGO  with mae_cred->codsolic
								replace cta_cte->DEBE    with _seg
								replace cta_cte->HABER   with 0
								replace cta_cte->CODOP   with mae_Cred->codop
								replace cta_cte->NROCRED with mae_cred->nrocred
								replace cta_cte->CUOTA   with _cta
								replace cta_cte->FECALT  with myDate()
								replace cta_cte->FECMOV  with myDate()
								replace cta_cte->CODINT  with 5
								replace cta_cte->RECIBO  with __Recibo 
								cta_cte->(ndbunlock())
								cta_cte->(ndbAppend())
								reg:= cta_cte->(Recno())
								replace cta_cte->USERID  with "SEG"
								replace cta_cte->CODIGO  with mae_cred->codsolic
								replace cta_cte->DEBE    with 0
								replace cta_cte->HABER   with _seg
								replace cta_cte->CODOP   with mae_Cred->codop
								replace cta_cte->NROCRED with mae_cred->nrocred
								replace cta_cte->CUOTA   with _cta
								replace cta_cte->FECALT  with myDate()
								replace cta_cte->FECMOV  with myDate()
								replace cta_cte->CODINT  with 2
								replace cta_cte->RECIBO  with __Recibo 
								cta_cte->(ndbunlock())		
								if round(_saldoseg,2)<=0
									__seguro:= "Seg.Cta "+alltrim(str(_cta+1,2))+" $"+alltrim(str(_seg,12,2))+" Pagado"
								else
									__seguro:= "Seg.Cta "+alltrim(str(_cta+1,2))+" $"+alltrim(str(_seg,12,2))+" Pago a cuenta"
								endif								
							endif
							
							if _pun<>0
								cta_cte->(ndbAppend())
								replace cta_cte->USERID  with nu
								replace cta_cte->CODIGO  with mae_cred->codsolic
								replace cta_cte->DEBE    with _pun
								replace cta_cte->HABER   with 0
								replace cta_cte->CODOP   with mae_Cred->codop
								replace cta_cte->NROCRED with mae_cred->nrocred
								replace cta_cte->CUOTA   with _cta
								replace cta_cte->FECALT  with myDate()
								replace cta_cte->FECMOV  with myDate()
								replace cta_cte->CODINT  with 3
								replace cta_cte->RECIBO  with __Recibo
							endif
							if _gto<>0
								cta_cte->(ndbAppend())
								replace cta_cte->USERID  with nu
								replace cta_cte->CODIGO  with mae_cred->codsolic
								replace cta_cte->DEBE    with _gto
								replace cta_cte->HABER   with 0
								replace cta_cte->CODOP   with mae_Cred->codop
								replace cta_cte->NROCRED with mae_cred->nrocred
								replace cta_cte->CUOTA   with _cta
								replace cta_cte->FECALT  with myDate()
								replace cta_cte->FECMOV  with myDate()
								replace cta_cte->CODINT  with 5
								replace cta_cte->RECIBO  with __Recibo
								
								mae_cred->gastos:= mae_cred->gastos-_gto
							endif
							if _dppc<>0
								cta_cte->(ndbAppend())
								replace cta_cte->USERID  with nu
								replace cta_cte->CODIGO  with mae_cred->codsolic
								replace cta_cte->DEBE    with 0
								replace cta_cte->HABER   with _dppc
								replace cta_cte->CODOP   with mae_Cred->codop
								replace cta_cte->NROCRED with mae_cred->nrocred
								replace cta_cte->CUOTA   with _cta
								replace cta_cte->FECALT  with myDate()
								replace cta_cte->FECMOV  with myDate()
								replace cta_cte->CODINT  with 4
								replace cta_cte->RECIBO  with __Recibo
								totdescuppc+= _dppc
							endif
							if round(cobrocta-_seg,2)<>0
								cta_cte->(ndbAppend())
								replace cta_cte->USERID  with nu
								replace cta_cte->CODIGO  with mae_cred->codsolic
								replace cta_cte->DEBE    with 0
								replace cta_cte->HABER   with cobrocta-_seg
								replace cta_cte->CODOP   with mae_Cred->codop
								replace cta_cte->NROCRED with mae_cred->nrocred
								replace cta_cte->CUOTA   with _cta
								replace cta_cte->FECALT  with myDate()
								replace cta_cte->FECMOV  with myDate()
								replace cta_cte->CODINT  with 2
								replace cta_cte->RECIBO  with __Recibo
							endif
							
							if !acuenta
								Replace mae_cred->cuotAdeu  with mae_cred->cuotadeu-1
							endif						
							
							if soloactivos							
							
								aRta:= ImputaPagos(__Recibo,.f.,_cta)
							
								aAdd(aImpu,{mae_cred->(recno()),aClone(aRta)})
							
								_icap+= aRta[1]
								_iint+= aRta[2]
								_ipun+= aRta[3]
								_igas+= aRta[4]
								auxdes:= aRta[5]
								if auxdes>=aRta[2]+aRta[3]+aRta[4]
									_idescgr+= aRta[2]+aRta[3]+aRta[4]
									_idescex+= auxdes-(aRta[2]+aRta[3]+aRta[4])
								else
									_idescgr+= auxdes
								endif
								if acuenta
									_obs:= "A CUENTA "+str(_cta,2)+"/"+str(mae_cred->cuotas,2)
								else
									_obs:= "CUOTA "+str(_cta,2)+"/"+str(mae_cred->cuotas,2)
								endif
                        		if cod=="PPC" .and. aRta[5]<>0
                            		descu_ppc+= aRta[5]
									if !alltrim(mae_cred->factura)$liq_ppc					
										liq_ppc+= ", "+alltrim(mae_cred->factura)
									endif
                        		endif
								dbuff += "['"+alltrim(cod)+"-"+alltrim(str(cre,10))+" "+_obs+"',"+alltrim(str(aRta[1]))+","+alltrim(str(aRta[2]))+","+alltrim(str(aRta[3]))+","+alltrim(str(aRta[4]))+","+alltrim(str(-aRta[5]))+","+alltrim(str(aRta[1]+aRta[2]+aRta[3]+aRta[4]-aRta[5]))+",'"+__seguro+"'],"+rc
								
							endif
						endif
						if round(totcobrado,2)<=0
							exit
						endif
					endfor
					
					if !soloactivos							
					
						aRta:= ImputaPagos(__Recibo,.t.,0)
					
						aAdd(aImpu,{mae_cred->(recno()),aClone(aRta)})
					
						_icap+= aRta[1]
						auxint:= aRta[2]
						if auxint<>0
							if mae_cred->exento=="S"
					    		//si es exento el interes lo paso al capital
			    				_icap+= auxint
					    		auxint:= 0
        					endif     
						endif
						_iint+= auxint
						_ipun+= aRta[3]
						_igas+= aRta[4]
						auxdes:= aRta[5]
						if auxdes>=auxint+aRta[3]+aRta[4]
							_idescgr+= auxint+aRta[3]+aRta[4]
							_idescex+= auxdes-(auxint+aRta[3]+aRta[4])
						else
							_idescgr+= auxdes
						endif
						_obs:= ""
						dbuff += "['"+alltrim(cod)+"-"+alltrim(str(cre,10))+" "+_obs+"',"+alltrim(str(aRta[1]))+","+alltrim(str(aRta[2]))+","+alltrim(str(aRta[3]))+","+alltrim(str(aRta[4]))+","+alltrim(str(-aRta[5]))+","+alltrim(str(aRta[1]+aRta[2]+aRta[3]+aRta[4]-aRta[5]))+",'"+__seguro+"'],"+rc
						
					endif			
					
					replace rec_fac->benef   with totdescuppc

					if mae_cred->cuotAdeu<=0
						if en_ajc(mae_cred->codop,mae_cred->nrocred)
							//extrajudicial
							caj_cred->(nrlock())
							caj_cred->cancela:= mydate()
						endif
					endif
				endif
			endfor		
			
			//fin de grabar
			//grabar tarjeta
			if round(abonatarj,2)>0
			
				__numtarj:= tarjetas->ntarj
		
				buff += "$tarjeta = '"+__numtarj+"';"+rc 
				
				tbuff += '"----------------------------------------------------------------------------------" => "------------------",'+rc
				tbuff += '">>>TARJETA FACIL CARD '+alltrim(__numtarj)+'" => "'+alltrim(str(abonatarj,12,2))+'",'+rc
				tbuff += '"-----------------------------------------------------------------------------------" => "------------------",'+rc
				

				//dbuff += "['TARJETA FACIL CARD "+alltrim(__numtarj))+" $"+alltrim(str(abonatarj,16,2))+"','CAP','INT.','PUN','GTOS','DESC.','TOTAL','SEGURO'],"+rc
			
                rec_fac->(ndbAppend())
				replace rec_fac->titular with tarjetas->titular
                replace rec_fac->recibo  with __recibo
                replace rec_fac->fecha   with mydate()
                replace rec_fac->total   with abonatarj
                replace rec_fac->totp    with abonatarj
                replace rec_fac->pesos   with abonatarj
				do case
				case xformapago==3
					replace rec_fac->banco with "810" //macro
				case xformapago==4
					replace rec_fac->banco with "840" //roela
				case xformapago==5
					replace rec_fac->banco with "870" //mp
				endcase
                if _recno_rf==0
					_recno_rf:= rec_fac->(recno())
				endif
                
				tarje:= abonatarj-gastoTarj
				if tarje<>0
					cta_Tarj->(ndbAppend())
					replace cta_Tarj->USERID  with nu
					replace cta_Tarj->NROREC  with __Recibo
					replace cta_Tarj->TITULAR with tarjetas->titular
					replace cta_Tarj->DNI     with tarjetas->titular
					replace cta_Tarj->NTARJ   with tarjetas->nTarj
					replace cta_Tarj->FECALT  with myDate()
					replace cta_Tarj->FECMOV  with myDate()
					replace cta_Tarj->CODINT  with 2
					replace cta_Tarj->DEBE    with 0
					replace cta_Tarj->HABER   with tarje
					replace cta_Tarj->NROLIQ  with xnroliq
					cta_Tarj->(ndbunlock())
				endif
				if Round(gastoTarj,2)<>0
					cta_Tarj->(ndbAppend())
					replace cta_Tarj->USERID  with nu
					replace cta_Tarj->TITULAR with tarjetas->titular
					replace cta_Tarj->DNI     with tarjetas->titular
					replace cta_Tarj->NTARJ   with tarjetas->nTarj
					replace cta_Tarj->FECALT  with myDate()
					replace cta_Tarj->FECMOV  with myDate()
					replace cta_Tarj->CODINT  with 10
					replace cta_Tarj->DEBE    with 0
					replace cta_Tarj->HABER   with gastoTarj
					replace cta_Tarj->NROLIQ  with xnroliq
					replace cta_Tarj->NROREC  with __Recibo
					cta_Tarj->(ndbunlock())
				endif
				// descargo la carta de tarjetas
				Liquida->(nRLock())
				Replace Liquida->CarCancel with Liquida->Cartas
				Liquida->(ndbunlock())
				// fin
				if !empty(round(xInteresF-xIntCobF,2))
					cta_Tarj->(ndbAppend())
					replace cta_Tarj->TITULAR with tarjetas->titular
					replace cta_Tarj->DNI     with tarjetas->titular
					replace cta_Tarj->NTARJ   with tarjetas->nTarj
					replace cta_Tarj->FECALT  with myDate()
					replace cta_Tarj->FECMOV  with myDate()
					replace cta_Tarj->CODINT  with 6
					replace cta_Tarj->DEBE    with xInteresF-xIntCobF
					replace cta_Tarj->HABER   with 0
					replace cta_Tarj->NROLIQ  with xnroliq
					replace cta_Tarj->NROREC  with __Recibo
					replace cta_Tarj->USERID  with "FINAN"
					cta_Tarj->(ndbunlock())
				endif
				if round(xInteresF-xIntCobF,2)<>0
					imputarj->(ndbappend())
					imputarj->titular := tarjetas->titular
					imputarj->ntarj := tarjetas->ntarj
					imputarj->codint:= 5
					imputarj->fecha:= myDate()
					imputarj->recibo:= __Recibo
					imputarj->venc:= myDate()
					imputarj->punitorios:= (xInteresF-xIntCobF)
				endif
				if !empty(round(xInteresP-xIntCobP,2))
					cta_Tarj->(ndbAppend())
					replace cta_Tarj->TITULAR with tarjetas->titular
					replace cta_Tarj->DNI     with tarjetas->titular
					replace cta_Tarj->NTARJ   with tarjetas->nTarj
					replace cta_Tarj->FECALT  with myDate()
					replace cta_Tarj->FECMOV  with myDate()
					replace cta_Tarj->CODINT  with 6
					replace cta_Tarj->DEBE    with xInteresP-xIntCobP
					replace cta_Tarj->HABER   with 0
					replace cta_Tarj->NROLIQ  with xnroliq
					replace cta_Tarj->NROREC  with __Recibo
					replace cta_Tarj->USERID  with "PUNI"
					cta_Tarj->(ndbunlock())
				endif
				if round(xInteresP-xIntCobP,2)<>0
					imputarj->(ndbappend())
					imputarj->titular := tarjetas->titular
					imputarj->ntarj := tarjetas->ntarj
					imputarj->codint:= 5
					imputarj->fecha:= myDate()
					imputarj->recibo:= __Recibo
					imputarj->venc:= myDate()
					imputarj->punitorios:= (xInteresP-xIntCobP)
				endif
				
				ImputaMov(tarjetas->titular,tarjetas->ntarj,tarje+gastoTarj,__Recibo,"",0)

				tResult:= {0,0,0,0}
				xtotalant:= 0
				
				if impu_pag_liq(tarjetas->titular,padr(xnroliq,14),padr(__recibo,14),@tResult)
						
					xtotalant:= 0
			
					if tResult[2]>0 //si hay pago anticipado de tarjeta
							//desgloso el pago actual del pago anticipado
					    _tg:= tResult[3]
					    _te:= tResult[4]
					    _ta:= tResult[2]
				
					    if _te>0
							if _ta>_te
							    _ta-= _te
							    _te:= 0
							else
							    _te-= _ta
							    _ta:= 0
							endif
					    endif
					    if _tg>0
							if _ta>_tg
							    _ta-= _tg
							    _tg:= 0
							else
							    _tg-= _ta
							    _ta:= 0
							endif
					    endif
				
						if round(_tg,2)>0 //monto gravado
							tbuff += '"TARJETA FACIL CARD INTERESES Y OTROS" => "'+alltrim(str(_tg,16,2))+'",'+rc
							_tneto += _tg
						endif
					    if round(_te,2)>0 //monto exento
							tbuff += '"TARJETA FACIL CARD CAPITAL" => "'+alltrim(str(_te,16,2))+'",'+rc
							_texento += _te
					    endif
						if round(tResult[3]-_tg,2)>0 //monto gravado
				
							tbuff += '"ANTICIPO FACIL CARD INTERESES Y OTROS" => "'+alltrim(str(tResult[3]-_tg,16,2))+'",'+rc
				
							_tneto += tResult[3]-_tg
							if tResult[3]-_tg<=_texento
							    tbuff += '"NC ANTICIPO FACIL CARD CAPITAL" => "'+alltrim(str(-(tResult[3]-_tg),16,2))+'",'+rc
							    _texento -= tResult[3]-_tg
							else
							    if _texento>0
									tbuff += '"NC ANTICIPO FACIL CARD CAPITAL" => "'+alltrim(str(-(_texento),16,2))+'",'+rc
							    else
									xtotalant:= (tResult[3]-_tg)-_texento
									_texento:= 0
							    endif
							endif
						endif
					else
						if tResult[3]>0 //monto gravado
							tbuff += '"TARJETA FACIL CARD INTERESES Y OTROS" => "'+alltrim(str(tResult[3],16,2))+'",'+rc
							_tneto += tResult[3]
						endif
					    if tResult[4]>0 //monto exento
							tbuff += '"TARJETA FACIL CARD CAPITAL" => "'+alltrim(str(tResult[4],16,2))+'",'+rc
							_texento += tResult[4]
					    endif
					endif
								
				endif			

			endif
			//fin de grabar tarjeta			
			//grabar banco
			if xformapago>=3 .and. totalabona>0
				aID:= grabarbanco(xformapago,__recibo,cobdni,totalabona) //3 Macro 4 Roela 5 MP
				rec_fac->(dbgoto(_recno_rf))
				rec_Fac->(nrlock())
				rec_fac->id1:= aID[1]
				rec_fac->id2:= aID[2]
			endif

			dbunlockall()
			dbcommitall()
			
			//facturar
			//_cap _int _pun _gas _descgr _descex
			
			tarjneto:= _tneto
			tarjcap:= _texento
			
			_tneto:= round((tarjneto+_iint+_ipun+_igas-_idescgr)/1.21,2)
			_tiva:= round((tarjneto+_iint+_ipun+_igas-_idescgr)-_tneto,2)
			_texento:= round(tarjcap+_icap-_idescex,2)
			
			xfactura:= ""

			if xtotalant>0
				tbuff += '"Pago anticipo de Tarjeta" => "'+alltrim(str(-xtotalant,16,2))+'",'+rc

				buff += "$totalant = '$"+alltrim(str(xtotalant,16,2))+"';"+rc
				buff += "$totalfac = '$"+alltrim(str(totalabona+xtotalant,16,2))+"';"+rc
    
			endif

			tbuff += ");"+rc
			dbuff += "];"+rc

			buff += dbuff
			buff += tbuff

	        if descu_ppc<>0
				liq_ppc:= substr(liq_ppc,3) //para sacar la primer coma
    	        buff += "$descu_ppc1 = '(*) Beneficio Premio Cuota Puntual Ref.Liq. "+alltrim(liq_ppc)+"';"+rc
        	    buff += "$descu_ppc2 = '    Total del Premio Otorgado en este comprobante: $"+alltrim(str(descu_ppc,16,2))+"';"+rc
        	endif

			buff += "$total = '$"+alltrim(str(totalabona,16,2))+"';"+rc
			do case
			case xformapago==2
				buff += "$formapago = 'Efectivo';"+rc
			case xformapago==3
				buff += "$formapago = 'Dep/Transf Bco Macro"+if(tienemail,""," (Sin Mail)")+"';"+rc
			case xformapago==4
				buff += "$formapago = 'Dep/Transf Bco Roela"+if(tienemail,""," (Sin Mail)")+"';"+rc
			case xformapago==5
				buff += "$formapago = 'Dep/Transf Mercado Pago"+if(tienemail,""," (Sin Mail)")+"';"+rc
			endcase

			r1:= r2:= r3:= ""
			GetNumLet(totalabona,2,75,75,75,'*',@r1,@r2,@r3,'')
			buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
			buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
			buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc

			if _tiva<0.01 .and. _tneto>0
				_tiva:= 0
				_texento+= _tneto
				_tneto:= 0
			endif

			buff += "$neto = '"+str(_tneto,16,2)+"';"+rc
			buff += "$iva = '"+str(_tiva,16,2)+"';"+rc
			buff += "$exento = '"+str(_texento,16,2)+"';"+rc

			_letra:= "B"
			_cuit:= '30694291674'
			if soloactivos
				_pvta:= '0008'
				_provrec:= 83
			else
				_pvta:= '0009'
				_provrec:= 84
			endif
			_tipocomp:= '06' //B
			
			_dni:= alltrim(str(cobdni))
			_tipodoc:= '96' //dni

			_interno:= alltrim(__recibo)

			__fescr:= savescreen()
			__fer:= row()
			__fec:= col()

			@ 5,1 Say _interno+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))
			@ 6,1 Say ""

			if fe_conectada()
				if internet_conectado() .or. xformapago>=3 //internet conectado o es por banco
					bloqueafe()
					__run('php -f /srv/sistema/fe/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno)
					desbloqueafe()

					//esperar respuesta
					_arch:= "/srv/sistema/fe/"+_interno+".fe"
					while !file(_arch)
					enddo
					inkey(1)
					//leer respuesta

					_rec:= ""

					_ferta:= memoread(_arch)
					_resultado:= leerfe(_ferta,"Resultado")
					_code:= leerfe(_ferta,"Code")
					_msg:= leerfe(_ferta,"Msg")
			
				else
					_resultado:= nil
				endif
				rta:= .f.

				if _resultado<>nil
					if _resultado=="A"
						_Cuit:= leerfe(_ferta,"Cuit")
						_CAE:= leerfe(_ferta,"CAE")
						_CAEFchVto:= leerfe(_ferta,"CAEFchVto")
						_FchProceso:= leerfe(_ferta,"FchProceso")
						_Fch:= substr(_FchProceso,1,4)+"-"+substr(_FchProceso,5,2)+"-"+substr(_FchProceso,7,2)
						_FchProceso:= substr(_FchProceso,7,2)+"/"+substr(_FchProceso,5,2)+"/"+substr(_FchProceso,1,4)+" "+substr(_FchProceso,9,2)+":"+substr(_FchProceso,11,2)+":"+substr(_FchProceso,13,2)
	
						_CbteDesde:= leerfe(_ferta,"CbteDesde")
						_codbar:= codbar(_cuit,_tipocomp,_pvta,_cae,_caefchvto)
						_rec:= _letra+_pvta+"-"+strzero(val(_CbteDesde),8)

						buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
						buff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
						buff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
						buff += "$qnro = "+alltrim(str(val(_cbtedesde)))+";"+rc //numero
						buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
						buff += "$qcont = "+_tipodoc+";"+rc

						buff += "$cae = '"+_CAE+"';"+rc
						buff += "$vtocae = '"+_CAEFchVto+"';"+rc
						buff += "$codbar = '"+_codbar+"';"+rc
						buff += "$recibo = '"+alltrim(_rec)+"';"+rc //ojo aca va el oficial
						buff += "?>"
					
						ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
						fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
						fwrite(fh,buff)
						fclose(fh)
			
						librovta->(ndbappend())
						if soloactivos
							librovta->REF:= "B2"
						else
							librovta->REF:= "B3"
						endif
						librovta->COMPROB:= __recibo
						librovta->id:= 0
						librovta->fecha:= ctod(left(_FchProceso,10))
						librovta->hora:= substr(_FchPRoceso,12)
						librovta->tipo:= "F"
						librovta->factura:= _rec
						librovta->letra:= _letra
						librovta->nombre:= _nomb
						librovta->cuit:= alltrim(str(cobdni))
						librovta->tc:= "C" //"C" //I insc M monto C cf E exento
						librovta->td:= "2" //"2" //C cuit 2 dni
						librovta->domicilio:= _domi //mae_cli->domicilio
						librovta->neto0:= _texento
						librovta->neto21:= _tneto
						librovta->iva21:= _tiva
						librovta->cae:= _cae
						librovta->caevto:= _caefchvto
						librovta->fechaproc:= _FchProceso
						librovta->codbar:= _codbar
						librovta->(dbunlock())
						librovta->(dbcommit())

						rec_fac->(dbgoto(_recno_rf))
						rec_fac->(nrlock())
						rec_fac->FISCAL:= _rec
						rec_fac->CAE:= _cae
						rec_fac->FECHAPROC:= _FchProceso
						rec_fac->CAEVTO:= _CAEFchVto
						rec_fac->CODBAR:= _codbar
						rec_fac->NETO:= _tneto
						rec_fac->IVA:= _tiva
						rec_fac->EXENTO:= _texento
						rec_fac->(dbunlock())
						rec_fac->(dbcommit())
					
						__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')
						if file('/srv/sistema/fe/'+alltrim(_rec)+'.pdf')
							_opt:= " -o inputslot=MPTRAY " 
							__run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(_rec)+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
						else
							Error("ocurrio un error","se facturo, pero no se genero el pdf",_rec)
						endif
						xfactura:= _rec

						rta:= .t.
					else
						_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)
						buff += "$recibo = '"+alltrim(_provisorio)+"';"+rc //ojo aca va el oficial
						buff += "?>"
						rec_fac->(dbgoto(_recno_rf))
						rec_fac->(nrlock())
						rec_fac->PROVISORIO:= _provisorio
						rec_fac->(dbunlock())
						rec_fac->(dbcommit())
						//error("No facturado","Resultado "+_resultado+" "+_Code,_msg)
					endif
				else
					_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)
					buff += "$recibo = '"+alltrim(_provisorio)+"';"+rc //ojo aca va el oficial
					buff += "?>"
					rec_fac->(dbgoto(_recno_rf))
					rec_fac->(nrlock())
					rec_fac->PROVISORIO:= _provisorio
					rec_fac->(dbunlock())
					rec_fac->(dbcommit())
				endif

				if !rta
					ferase('/srv/sistema/fe/'+alltrim(_provisorio)+'.php')
					fh:= fcreate('/srv/sistema/fe/'+alltrim(_provisorio)+'.php')
					fwrite(fh,buff)
					fclose(fh)
					__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_provisorio)+'.php')
					_opt:= " -o inputslot=MPTRAY " 
					__run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(_provisorio)+' /srv/sistema/fe/'+alltrim(_provisorio)+'.pdf')
					xfactura:= ""
					//Error("No se facturo","se emite un recibo sin CAE","no valido como factura")
				endif
				restore screen from __fescr
				setpos(__fer,__fec)
						
				//fin de facturar
			
				//imprimir
				//fin de imprimir
				//fin de imprimir factura electronica
				
			else
				if if_conectada()
				
					//por controlador fiscal
					ReciboCF_EJ(__Recibo,cobdni)
									
				endif
			endif 
			
		endif
	endif
    
enddo
Return


Function grabarbanco(xformapago,__recibo,cobdni,totalabona,rabo) //3 Macro 4 Roela
local xid1,xid2
local xbanco:= "810"
local xo:= ""
local xcomp:= str(cobdni,8)
local xdepext:= "D"
local sbanco:= "MACRO"

ifnil(@rabo,0)

if rabo<>0
	xcomp:= left(Abogado->(cmpReturn(rabo,{|| Nombre},1,.f.)),8)
endif

do case
case xformapago==3
	xbanco:= "810" //macro
	sbanco:= "MACRO"
case xformapago==4
	xbanco:= "840" //roela
	sbanco:= "ROELA"
case xformapago==5
	xbanco:= "870" //mp
	sbanco:= "M.P."
endcase

   xid1:= ActRecurso(56)
   transval->(ndbAppend())
   transval->ID         := xid1
   transval->FECHA      := myDate()
   transval->HORA       := time()
   transval->INGEGR     := "E"
   transval->PESOS      := totalabona
   transval->OBS        := xComp
   transval->USERID     := n_userid()
   transval->SUCURSAL   := 2
   transval->DESTINO    := 0
   prnTransVal(xid1,transval->FECHA,"E",totalabona,0,0,0,0,0,0,0,0,xComp,transval->USERID,2,0,,.f.,sbanco) //13/10/2020 .f. es para que no se imprima

   dbunlockall()
   dbcommitall()

   xid2:= ActRecurso(43)
   depobco->(ndbAppend())
   depobco->ID         := xid2
   depobco->FECHA      := myDate()
   depobco->HORA       := time()
   depobco->NROCOMP    := xcomp
   depobco->MONTO      := totalabona
   depobco->BCO        := xbanco
   depobco->DEPEXT     := "D"
   depobco->MONEDA     := "P"
   ctaban->(ndbAppend())
   ctaban->nromov  := xid2
   ctaban->ctabanc := xbanco
   ctaban->fecemis := myDate()
   ctaban->fecacre := myDate()
   ctaban->fecconf := myDate()
   ctaban->compid  := xcomp

   if xdepext=="D"
      ctaban->codmov  := "DEP"
      ctaban->debe    := totalabona
      ctaban->detalle := "DEPOSITO EN EFECTIVO "
      xnota:= "DEP.EF. "+xcomp+"-"+__recibo
   else
      ctaban->codmov  := "EXT"
      ctaban->haber   := totalabona
      ctaban->detalle := "EXTRACCION PARA CAJA EFECTIVO"
      xnota:= "EXTR.EF. "+xcomp+"-"+__recibo
   endif                                                                                                                 //temporal
   nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,,,,,ctaban->nromov,,,940)
   CtaBan->NroInt := nInterno
   dbunlockall()
   dbcommitall()

	//aca control banco
	vinc_pago_deposito(if(rabo==0,cobdni,0),rabo,xbanco,totalabona,__recibo)

Return {xid1,xid2}



Function ReciboCF_EJ(num_rec,cobdni) //abogado
local cmd:= ""
local aDatos:= {}
local xtotal:= 0
local xtotseg:= 0
local xtotalant:= 0
local aseguro:= {}
local ddni:= 0
local doble:= chr(244)   
local fecrec:= date()
local xfactura:= ""
local _recibo:= 0
local _suc:= 0
local tpagos:= 0
local tdescu:= 0
local tinte:= 0
local xdescugral:= 0
local es_exj:= .t.
local ximprime:= .t.
local _ntarj:= ""
test:= .f.

_recibo:= val(substr(num_rec,4))
_suc:= val(substr(num_rec,2,1))

if !rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))
    Error("Error en archivo de recibos")
    return ""
else
	mae_cli->(cmpreturn(cobdni,,1,.f.))

	ddni:= mae_cli->codigo
	if mae_cli->dni<>0
		ddni:= mae_cli->dni
	endif
	
	cmd+= ifcmd({"b",alltrim(mae_cli->nombre),alltrim(str(ddni,8)),"C","2",alltrim(mae_cli->Domicilio)})

    cmd+= ifcmd({"@","B","S"})

    cmd+= ifcmd({"A",doble+"RECIBO:"+alltrim(num_rec)+" "+alltrim("Extrajudicial"),"0"})
    /*
    if escancelacion
		cmd+= ifcmd({"A",doble+"CANCELACION","0"})
    else
		cmd+= ifcmd({"A",doble+"PAGO A CUENTA","0"})
    endif
    */
endif

tarjrepe:= {}
credrepe:= {}

while rec_fac->(!eof() .and. alltrim(recibo)==alltrim(num_rec) .and. fecha==fecrec)

    xcod:= rec_fac->codop
    xcred:= rec_fac->nrocred
    xdescugral:= 0
	if en_ajc(xcod,xcred)
		xabog:= caj_cred->abogado

		rec_fac->(nrlock())
		rec_fac->abogado := xabog
		rec_fac->(dbunlock())
		rec_fac->(dbcommit())

		//es un credito
		if ascan(credrepe,xcod+str(xcred))==0
			aAdd(credrepe,xcod+str(xcred))
		
			mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))

			mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))

			_descuentos:= _gastosrec:= _capital:= _interes:= _punitorios:= xinteres:= 0

			impuPago->(ordSetFocus(2))
			ImpuPago->(cmpReturn(DtoS(fecRec)+AllTrim(Num_Rec),,2,.f.))
			While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec) .and. Fecha==fecRec)
				if impupago->codop==xcod .and. impupago->nrocred==xcred
					_descuentos+= ImpuPago->Descuentos  //Descuentos
					_gastosrec += ImpuPago->GastosRec   //Gastos
					_capital   += Impupago->capital   //capital
					xInteres   := ImpuPago->Interes   //Interes
					if xInteres<>0
						if mae_cred->exento<>"S"
							//ver si es sobre una cuota que vencio en enero de 2005 o mas
							if year(vencimcuot(impupago->cuota))<2005
								//si es exento el interes lo paso al capital
								_capital+= xinteres
								xinteres:= 0
							endif
						else
							//si es exento el interes lo paso al capital
							_capital+= xinteres
							xinteres:= 0
						endif     
					endif
					xfa:= .t. // 5/10/2015
					__id:= id2ej(fstday(fecrec),@xfa)
					if xfa
						_punitorios+= ImpuPago->Punitorios  //Punitorios
						_Interes+= xInteres               //Interes
					else
						_intaux:= round(xinteres*__id,2)
						_Capital+= (xinteres-_intaux)   //Capital
						_interes+= _Intaux                       //Interes

						_punaux:= round(ImpuPago->Punitorios*__id,2)
						_capital+= (ImpuPago->Punitorios-_punaux)  //Punitorios
						_punitorios+= _punaux  //Punitorios
					endif
				endif
				ImpuPago->(dbSkip())
			EndDo
			impuPago->(ordSetFocus(1))

			//exento
			xexento:= _capital+_gastosrec
			xgravado:= _interes+_punitorios-_descuentos

			xtotal+= xexento+xgravado
			if !empty(caj_cred->cancela)
				_canc:= " - CANCELACION "
			else
				_canc:= " - PAGO A CUENTA "
			endif

			cmd+= ifcmd({"A",xcod+alltrim(str(xcred))+_canc+"-"+alltrim(mae_cli->nombre),"0"})
			if xexento>0
				cmd+= ifcmd({"B","CAPITAL Y MONTOS EXENTOS","1.000",alltrim(str(xexento,12,2)),"00.00","M","0.00","0","T"}) //T incluye iva //B no incluye iva
			endif
			if xgravado>0
				cmd+= ifcmd({"B","INTERESES, PUNITORIOS Y OTROS","1.000",alltrim(str(xgravado,12,2)),"21.00","M","0.00","0","T"})
			else
				if xgravado<0
					xdescu:= -xgravado
					if xdescu>xexento
						xdescugral+= xdescu-xexento //donde descuento general es un descuento a aplicar
						//a toda la factura
						xdescu:= xexento
					endif
					cmd+= ifcmd({"U","DESCUENTO SOBRE MONTOS NO GRAVADOS",alltrim(str(xdescu,12,2)),"m","0","T"})
				endif
			endif
		endif
    endif
    if xdescugral>0
		//poner descuento general
		cmd+= ifcmd({"T","DESCUENTO GENERAL",alltrim(str(xdescugral,12,2)),"m","0","T"})
    endif
    rec_fac->(dbskip())
enddo

if xtotal==0
    cmd+= ifcmd({"B","AJUSTE 1 CENTAVO","1.000","0.01","00.00","M","0.00","0","T"})
    xtotal:= 0.01
endif
cmd+= ifcmd({"D","Su Pago",alltrim(str(xtotal,12,2)),"T","0"})
cmd+= ifcmd({"E","2"})

xfactura:= ""

if !rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))
   Error("Error en archivo de recibos")
   return ""
else
	ximprime:= .t.
	rec_fac->(nrlock())
	xfactura:= ""
	rta:= sndcmd(cmd,"JUF",num_rec,@xfactura)
	if empty(xfactura)
	    while rec_fac->(!eof() .and. alltrim(recibo)==alltrim(num_rec) .and. fecha==fecrec)
			rec_fac->(nrlock())
			rec_fac->fiscal:= "ERROR"
			rec_fac->(dbskip())
	    enddo
		dbunlockall()
		dbcommitall()
		error("Error en factura fiscal","Anular o Reimprimir",num_rec)
	else
	    while rec_fac->(!eof() .and. alltrim(recibo)==alltrim(num_rec) .and. fecha==fecrec)
			rec_fac->(nrlock())
			rec_fac->fiscal:= xfactura
			rec_fac->(dbskip())
	    enddo
		dbunlockall()
		dbcommitall()
	endif
endif
return xfactura



function DetalleCredito()
local rv:= readvar()
local scr:= savescreen()
local i
local r:= row()+1
local sp:= space(10)
if left(rv,9)=="(COBRANZA"
	//es un credito
	@ r,1 Say "+-------------------------------------------------------------------+"+sp color "I"
	r++
	@ r,1 Say "|CT| VENCIM.|       SALDO|ULT.PAGO|DESC.PPC|SEGURO|PUNITOR.|  GASTOS|"+sp color "I"
		     // 12 12/12/12 123456789012 12/12/12 12345678 123456 12345678 12345678
	r++
	credito:= "credito"+substr(rv,10,2)
	cr:= &credito
	for i:= 1 to len(aGrilla)
		if cr==aGrilla[i,1]
			//aAdd(aGrilla,{mae_cred->(codop+str(nrocred)),vc,saldocuot-auxidescu+ss+_p+auxgastos,up,auxidescu,ss,_p,i,auxgastos})
			@ r,1 Say "|"+str(aGrilla[i,8],2)+"|"+dtoc(aGrilla[i,2])+"|"+str(aGrilla[i,3],12,2)+"|"+dtoc(aGrilla[i,4])+"|"+str(aGrilla[i,5],8,2)+"|"+str(aGrilla[i,6],6,2)+"|"+str(aGrilla[i,7],8,2)+"|"+str(aGrilla[i,9],8,2)+"|"+sp color "I"
			r++
		endif
	endfor
	@ r,1 Say "+-------------------------------------------------------------------+"+sp color "I"
	r++
	ninkey(0)
else
	if rv=="ABONATARJ"
		//es la tarjeta
		//error("TARJETA")
		consu_tarj(tarjetas->NTarj,.t.)
	endif
endif
restore screen from scr
return

function verGrilla(pierdeppc,pierdeportarjeta)
local c,g,auxidescu,_saldo,vtopc
local cod
local cre
local _mora
local saldovenc
local saldomes
local saldoprox
local saldofut
local saldoseguro
local totdescu
local xcolor
local teniadesc
local essolic

pierdepuntualidad:= ""

    for c:= 1 to len(aCred)
		mae_cred->(dbgoto(aCred[c,1]))
		cod:= mae_cred->codop
		cre:= mae_cred->nrocred
		essolic:= mae_cred->codsolic==cobdni
		
		mae_oper->(cmpreturn(cod,,1,.f.))
			

		_mora:= getmora()
		vtopc:= ctod("")

		saldovenc:= 0
		saldomes:= 0
		saldoprox:= 0
		saldofutu:= 0
		saldoseguro:= 0		
		totdescu:= 0
		teniadesc:= 0
		
		for g:= 1 to len(aGrilla)
			if aGrilla[g,1]==mae_cred->(codop+str(nrocred))
				vc:= aGrilla[g,2]
				if empty(vtopc)
					vtopc:= vc
				endif
				
				if pierdeppc .and. essolic .and. (mae_cred->fecalta>fecminppc .or. pierdeportarjeta)
					auxidescu:= aGrilla[g,5]
				else
					auxidescu:= 0
				endif
				teniadesc+= aGrilla[g,5]
				
				_saldo:= aGrilla[g,3]				
				totdescu+= auxidescu
				saldoseguro+= aGrilla[g,6]
				
				if vc<fstday(mydate())
					saldovenc+= _saldo+auxidescu
				else
					if fstday(vc)==fstday(mydate())
						saldomes+= _saldo+auxidescu
					else
						if fstday(vc)==lstday(mydate())+1
							saldoprox+= _saldo+auxidescu
						else
							saldofutu+= _saldo+auxidescu
						endif
					endif
				endif
			endif
		endfor

		tope:= "tope"+strzero(c,2)
		&tope:= saldovenc+saldomes+saldoprox+saldofutu-saldoseguro //pongo como tope los creditos con o sin descuento....
		campo:= "cobranza"+strzero(c,2)

		if soloactivos
			if aCred[c,2]=="E"
				totalabona-= &campo
				&campo:= 0
				redrawget(getlist)
			endif
		else
			if aCred[c,2]=="A"
				totalabona-= &campo
				&campo:= 0
				redrawget(getlist)
			endif
		endif					
		
		if &campo>&tope
			totalabona-= &campo
			&campo:= &tope
			totalabona+= &campo
			redrawget(getlist)  //si el monto abonado es mayor al tope lo bajo... 
		endif

		//aca falta colores extra jud
		if aCred[c,2]=="A"	
			if soloactivos
				if vtopc<mydate()
					if _mora>1
						XColor:= 'R+/N'
					else
						XColor:= 'GR+/N'
					endif
				else
					if fstday(vtopc)==fstday(mydate())
						XColor:= 'W+/N'
					else
						XColor:= 'W/N'
					endif			
				endif
				if pierdeppc .and. essolic .and. (mae_cred->fecalta>fecminppc .or. pierdeportarjeta) .and. teniadesc>0
					xcolor:= left(xcolor,len(xcolor)-1)+"B" //con fondo azul los que tenian descuento y lo perdieron
					pierdepuntualidad+= mae_cred->(alltrim(codop)+" "+alltrim(str(nrocred)))+" "
				endif
			else
				xcolor:= 'W/N' 
			endif
		else
			if !soloactivos
				if vtopc<mydate()
					if _mora>1
						XColor:= 'R+/GR'
					else
						XColor:= 'GR+/GR'
					endif
				else
					if fstday(vtopc)==fstday(mydate())
						XColor:= 'W+/GR'
					else
						XColor:= 'W/GR'
					endif			
				endif
			else
				xcolor:= 'W/N'
			endif
		endif
		
		@ c+2,34 say str(saldoseguro,8,2)+" "+str(saldovenc,10,2)+" "+str(saldomes,10,2)+" "+str(saldoprox,10,2)+" "+str(saldofutu,10,2)+" "+str(saldovenc+saldomes+saldoprox+saldofutu-saldoseguro,10,2) color xcolor

    endfor

	if !empty(pierdepuntualidad)
		pierdepuntualidad := "Pierde puntualidad "+pierdepuntualidad
	endif
	@ 22,34 say padr(pierdepuntualidad,50)  color "GR+/N"

return

function vertotal(a,ant,credito,minimo)
local xpos,xpos2,_m
totalabona-= ant
totalabona+= a
if a<minimo
	xpos:= aScan(aPierdeDescu,credito)	
	if xpos==0
		aAdd(aPierdeDescu,credito)
	endif
	_m:= "Faltan "+alltrim(str(minimo-a))+" Pesos"
	xpos2:= aScan(aInfoPierdeDescu,{|x| x[1]==credito})
	if xpos2==0
		aAdd(aInfoPierdeDescu,{credito,_m})
	endif
else
	xpos:= aScan(aPierdeDescu,credito)	
	if xpos>0
		aPierdeDescu:= aDel(aPierdeDescu,xpos)
		aPierdeDescu:= aSize(aPierdeDescu,Len(aPierdeDescu)-1)
	endif
	xpos2:= aScan(aInfoPierdeDescu,{|x| x[1]==credito})
	if xpos2>0
		aInfoPierdeDescu:= aDel(aInfoPierdeDescu,xpos2)
		aInfoPierdeDescu:= aSize(aInfoPierdeDescu,Len(aInfoPierdeDescu)-1)
	endif
endif
if len(aPierdeDescu)>0
	pierdeportarjeta:= aScan(aPierdeDescu,"TARJETA")>0
	verGrilla(.t.,.t.)
else
	verGrilla(.f.,.f.)
endif
redondeo:= 0
if round(totalabona,2)<>int(totalabona)
	redondeo:= 1-(round(totalabona,2)-int(totalabona))
endif
@ tren,tcol say "ABONADO: "+str(totalabona,11,2)+" R"+right(str(redondeo,4,2),3)
return .t.

