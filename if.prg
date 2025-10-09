#include "print.ch"
#include "inkey.ch"

static _ip_hasar:= "192.168.100.80" //245

function if_conectada() //if no existe mas
return .f. 

function fe_conectada()
return .t. //file(factelect)

function internet_conectado()
return !file(sininternet)

function servidores_afip(mostrar)

	local _interno:= dtos(date())+strtran(time(),":","")
	local _ferta:= ''
	local _resultado:= ''
	local _code:= ''
	local _msg:= ''
	local _arch:= ''

	menDesde("Espere un momento","Chequeando servidores de afip",_interno)

	bloqueafe()
	__run('php -f /srv/sistema/fe/fe.php 0 0 0 0 0 0 0 '+_interno)
	desbloqueafe()

	//esperar respuesta
	_arch:= "/srv/sistema/fe/"+_interno+".es"
	while !file(_arch)
	enddo
	inkey(1)
	//leer respuesta

	_ferta:= memoread(_arch)
	_resultado:= leerfe(_ferta,"Error")
	_code:= leerfe(_ferta,"Code")
	_msg:= leerfe(_ferta,"Msg")

	menHasta()

	if val(_resultado)==0
		//0 es error ---- 1 es ok
		Error(_resultado,_code,_msg)
	else
		if mostrar<>nil
			if mostrar==.t.
				Error("Estado de Servidores Afip OK",_code,_msg)
			endif
		endif
	endif

return val(_resultado)<>0 //devuelve verdadero si los servidores de afip estan ok

procedure reimprime_fe()
local xfact:= space(14)
if !n_Login()
   return
endif
if !Autorizado({"EXTRASUP"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
    nRecu(5,5,10,70)
    @ 6,6 Say "Factura Electronica N�" Get xfact Picture "!9999-99999999" valid file("/srv/sistema/fe/"+xfact+".pdf")
    Read
    if lastkey()==27
	exit
    endif
    __run("evince /srv/sistema/fe/"+xfact+".pdf")
enddo
return

procedure print_cierre(_f)
local pv
local aTC:= {1,3,6,8}
local xfecha
fec1:= date()-1
fec2:= date()-1
while .t.
    if _f==nil
	nRecu(5,5,10,70)
        @ 6,6 Say "Fecha desde:" Get fec1
	@ 7,6 Say "      hasta:" Get fec2 valid fec2>=fec1
        Read
	if lastkey()==27
	    exit
        endif
	startprn()
    else
	fec1:= _f
	fec2:= _f
    endif
    h:= 1

    pimptotal:= 0
    pimptotconc:= 0
    pimpneto:= 0
    pimpopex:= 0
    pimptrib:= 0
    pimpiva:= 0

    aTotales:= {}

    
    for f:= fec1 to fec2
    
	tit_zetafe()
        xfecha:= dtos(f)+"  "

	fact_ws->(dbsetorder(2))
        ///cbtefch+str(punto)+str(tipo)+str(compr) ///orden 2
	dimptotal:= 0
        dimptotconc:= 0
	dimpneto:= 0
        dimpopex:= 0
	dimptrib:= 0
        dimpiva:= 0
    
	algo:= .f.

        for pv:= 8 to 11
    	    for t:= 1 to len(aTC)
		tc:= aTC[t]
		if tc==3 .or. tc==8
		    xsigno:= -1
		else
		    xsigno:= 1
		endif

		if fact_ws->(dbseek(xfecha+str(pv,4)+str(tc,2),.f.))

		    algo:= .t.
		    ximptotal:= 0
		    ximptotconc:= 0
		    ximpneto:= 0
		    ximpopex:= 0
		    ximptrib:= 0
		    ximpiva:= 0
	    
		    xdesde:= fact_ws->compr
		    xhasta:= fact_ws->compr-1
		    //ver si el dia anterior termino con el xdesde-1
		    if xdesde>1
			fact_ws->(dbsetorder(1))
			fact_ws->(dbskip(-1))
			if fact_ws->compr<>xdesde-1
			    if fact_ws->compr+1==xdesde-1
				? "Error de secuencia. Falta el: "+strzero(tc,2)+"-"+strzero(pv,4)+"-"+strzero(xdesde-1,8)
			    else
				? "Error de secuencia. Falta desde el: "+strzero(tc,2)+"-"+strzero(pv,4)+"-"+strzero(fact_ws->compr+1,8)+" Hasta el: "+strzero(xdesde-1,8)
    			    endif
			endif
			fact_ws->(dbskip(1))
			fact_ws->(dbsetorder(2))
		    endif		    
		    while fact_ws->(!eof() .and. cbtefch==xfecha .and. punto==pv .and. tipo==tc)
			if xhasta+1<>fact_ws->compr
			    if xhasta+1 == fact_ws->compr-1
				? "Error de secuencia. Falta el: "+strzero(tc,2)+"-"+strzero(pv,4)+"-"+strzero(xhasta+1,8)
			    else
				? "Error de secuencia. Falta desde el: "+strzero(tc,2)+"-"+strzero(pv,4)+"-"+strzero(xhasta+1,8)+" Hasta el: "+strzero(fact_ws->compr-1,8)
    			    endif
			endif
			ximptotal+= fact_ws->imptotal*xsigno
	    		ximptotconc+= fact_ws->imptotconc*xsigno
			ximpneto+= fact_ws->impneto*xsigno
			ximpopex+= fact_ws->impopex*xsigno
			ximptrib+= fact_ws->imptrib*xsigno
			ximpiva+= fact_ws->impiva*xsigno
			xhasta:= fact_ws->compr
			fact_ws->(dbskip())
		    enddo
		    tit_zetafe()
		    setcomp(.t.)
		    ? f,str(pv,2),str(tc,2),strzero(xdesde,8),strzero(xhasta,8),strzero(xhasta-xdesde+1,4),str(ximptotal,12,2),str(ximpneto,12,2),str(ximpiva,12,2),str(ximpopex,12,2)
		    setcomp(.f.)

		    dimptotal  += ximptotal
		    dimptotconc+= ximptotconc
	    	    dimpneto   += ximpneto
	    	    dimpopex   += ximpopex
	    	    dimptrib   += ximptrib
	    	    dimpiva    += ximpiva

		    pimptotal  += ximptotal
		    pimptotconc+= ximptotconc
	            pimpneto   += ximpneto
	            pimpopex   += ximpopex
	            pimptrib   += ximptrib
	            pimpiva    += ximpiva

		    xpos:= ascan(aTotales,{|x| x[1]==pv .and. x[2]==tc})
		    if xpos==0
		        aAdd(aTotales,{pv,tc,0,0,0,0,0,0})
		        xpos:= len(atotales)
		    endif
		    atotales[xpos,3]+= ximptotal
                    atotales[xpos,4]+= ximptotconc
                    atotales[xpos,5]+= ximpneto
                    atotales[xpos,6]+= ximpopex
                    atotales[xpos,7]+= ximptrib
                    atotales[xpos,8]+= ximpiva

	        endif
	    endfor
        endfor
        if algo
	    tit_zetafe()
	    setcomp(.t.)
            ? f,"            Subtotal del dia",str(dimptotal,12,2),str(dimpneto,12,2),str(dimpiva,12,2),str(dimpopex,12,2)
	    setcomp(.f.)
        endif
    endfor
    fact_ws->(dbsetorder(1))
    if _f==nil
	tit_zetafe()
        setcomp(.t.)
	? "                    Total del periodo",str(pimptotal,12,2),str(pimpneto,12,2),str(pimpiva,12,2),str(pimpopex,12,2)
        aTotales:= aSort(aTotales,,,{|x,y| str(x[1],2)+str(x[2],2) <= str(y[1],2)+str(y[2],2)})
	for t:= 1 to len(aTotales)
	    ? PadL("Total de:"+str(aTotales[t,1],2)+"-"+str(aTotales[t,2],2)+":",37),str(aTotales[t,3],12,2),str(aTotales[t,5],12,2),str(aTotales[t,8],12,2),str(aTotales[t,6],12,2)
        endfor
	setcomp(.f.)
	eject
        endprn()
    else
	exit
    endif
enddo
return

function tit_zetafe()
if h==1 .or. prow()>58
    if h>1
	eject
    endif
    ? "Control Facturas Electronicas:",date(),time(),"Hoja:",str(h++,3)
    ? "Periodo:",fec1,fec2
    Setcomp(.t.)
    ? "Fecha    PV TC    DESDE    HASTA CANT        TOTAL         NETO          IVA       EXENTO"
    // 12/12/12 00 00 00000000 00000000 0000 123456789012 123456789012 123456789012 123456789012
    Setcomp(.f.)
endif
return

procedure arre_cae()
for i:= 1 to 1
    _interno:= "a0011-"+strzero(i,8)
    //leer respuesta
    _arch:= "/srv/sistema/fe/"+_interno+".fe"

    if file(_arch)
		_ferta:= memoread(_arch)
		_resultado:= leerfe(_ferta,"Resultado")
		_code:= leerfe(_ferta,"Code")
		_msg:= leerfe(_ferta,"Msg")
		_tipocomp:= padl(leerfe(_ferta,"CbteTipo"),2,"0")
		_pvta:= padl(leerfe(_ferta,"PtoVta"),4,"0")
		_cuit:= leerfe(_ferta,"Cuit")

		rta:= .f.

		if _resultado<>nil
			if _resultado=="A"
				_Cuit:= leerfe(_ferta,"Cuit")
				_CAE:= leerfe(_ferta,"CAE")
				_CAEFchVto:= leerfe(_ferta,"CAEFchVto")
				_FchProceso:= leerfe(_ferta,"FchProceso")
				_FchProceso:= substr(_FchProceso,7,2)+"/"+substr(_FchProceso,5,2)+"/"+substr(_FchProceso,1,4)+" "+substr(_FchProceso,9,2)+":"+substr(_FchProceso,11,2)+":"+substr(_FchProceso,13,2)
			
				_CbteDesde:= leerfe(_ferta,"CbteDesde")
				_codbar:= codbar(_cuit,_tipocomp,_pvta,_cae,_caefchvto)
					
				if _tipocomp=="03"
					_letra:= "a"
				else
					_letra:= "b"
				endif
				
				_rec:= _letra+_pvta+"-"+strzero(val(_CbteDesde),8)

				if librovta->(dbseek(_rec,.f.))
					librovta->(nrlock())
					
					librovta->cae:= _cae
					librovta->caevto:= _caefchvto
					librovta->fechaproc:= _FchProceso
					librovta->codbar:= _codbar

					librovta->(dbunlock())
					librovta->(dbcommit())
				else
					error(_rec)
				endif
			endif
		endif
    else
		error(_arch)
    endif
endfor
return

Procedure SinInternet()
local arch:= sininternet //no se usa mas... la if no existe solo va por fe.
local auxop:= 0
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
do case
case file(arch)
    buff:= memoread(arch)
    error("Sistema desconectado de internet",buff)
    if confirm("Volver a conectar sistema a internet?",{"Si","No"})==1
		ferase(arch)
		if file(arch)
	    	error("No se pudo conectar sistema internet","borre archivo",arch)
		else
		    error("Sistema Conectado a Internet")
		endif
    endif
otherwise
    auxop:= confirm("Desconecta sistema de internet?",{"No","Si"})
    if auxop==2
		memowrit(arch,lnetname()+"|"+dtoc(date())+"|"+time())
		run("chmod 777 "+arch)
		if file(arch)
	    	error("Sistema Desconectado a Internet")
		else
		    error("No se pudo desconectar sistema de internet")
		endif
    endif
endcase
Return


Procedure SinFiscal()
local arch:= sinfiscal //ver archivo prestamo.prg /datos/sistema/sinfiscal.txt
local archfe:= factelect //datos/sistema/factelect.txt
local auxop:= 0
if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
do case
case file(arch)
	//estoy sin impresora fiscal
    buff:= memoread(arch)
    error("Sin impresora fiscal",buff)
    if confirm("Volver a conectar impresora fiscal?",{"Si","No"})==1
		ferase(arch)
		if file(arch)
	    	error("No se pudo conectar impresora fiscal","borre archivo",arch)
		else
		    error("Impresora fiscal conectada")
		endif
    endif
case file(archfe)
    buff:= memoread(archfe)
    error("Con Factura Electronica",buff)
    if confirm("Volver a conectar impresora fiscal?",{"Si","No"})==1
		ferase(archfe)
		if file(archfe)
	    	error("No se pudo conectar impresora fiscal","borre archivo",archfe)
		else
		    error("Impresora fiscal conectada")
		endif
    endif
otherwise
    auxop:= confirm("Desconecta impresora fiscal?",{"Fact.Elec","matriz de punto","No"})
    if auxop==2
		memowrit(arch,lnetname()+"|"+dtoc(date())+"|"+time())
		run("chmod 777 "+arch)
		if file(arch)
	    	error("impresora fiscal desconectada")
		else
		    error("No se pudo desconectar impresora fiscal","sale por B2")
		endif
    endif
    if auxop==1
		memowrit(archfe,lnetname()+"|"+dtoc(date())+"|"+time())
		run("chmod 777 "+archfe)
		if file(archfe)
		    error("impresora fiscal desconectada","sale por electronica")
		else
		    error("No se pudo desconectar impresora fiscal")
		endif
    endif
endcase
Return

procedure citicompras()
local xdesde:= fstday(fstday(date())-1)
local xhasta:= fstday(date())-1
local xPeriodo:= substr(dtoc(xdesde),4)
local aAlic:= ''
local aVent:= ''
local aXLS:= ''
local t:= chr(9)
while .t.
    nrecu(5,5,10,70)
    @ 6,6 Say "Periodo:" get xPeriodo Picture "99/9999" valid !empty(ctod("01/"+xPeriodo)) .and. ctod("01/"+xPeriodo)<fstday(date())
    read
    if lastkey()==27
		exit
    endif

	//ver si el periodo esta cerrado
	if ctod("01/"+xperiodo)>param->cierrecomp
		error("El periodo no esta cerrado","ultimo libro cerrado: "+dtoc(param->cierrecomp))
		loop
	endif



    texento:= tneto:= tiva:= ttotal:= 0

    xdesde:= ctod("01/"+xPeriodo)
    xhasta:= lstday(xdesde)
    xarch:= left(dtos(xdesde),6)
    lf:= chr(13)+chr(10)
    aComp:= ''
    aAlic:= ''

    compras->(dbsetorder(2)) //dtos(periodo)+dtos(fecha)
    compras->(dbseek(dtos(xdesde),.t.))
	while compras->(!eof() .and. periodo<=xhasta)
		if compras->prov_id>0 .and. compras->letra$"AC"
			proveed->(dbSeek(compras->prov_id,.f.))
			xletra:= compras->letra		
			xes_nc:= compras->tipocom_id==2
			xsigno:= 1
			do case
			case xletra=="A"
			    if xes_nc
					xsigno:= -1
					xtipo:= 3 //nc A
			    else
					xtipo:= 1 //fact A
			    endif
			case xletra=="C"
			    if xes_nc
					xsigno:= -1
					xtipo:= 13 //nota de credito C
			    else
					xtipo:= 11 //factura C
			    endif
			endcase
			
			xpunto:= compras->prefijo
			xcompr:= compras->nrocomp		
			
		    xtipodoc:= 80 //cuit
			
		    if compras->iva<>0
				_aux:= round(compras->iva/compras->neto*100,1)
		    else
				_aux:= 0
		    endif
		    
		    cneto0:= 0
		    cneto21:= 0
		    civa21:= 0
		    cneto105:= 0
		    civa105:= 0
		    cneto27:= 0
		    civa27:= 0
		    cnetoe:= 0
		    civae:= 0		  
		    erroriva:= .f.  
		    do case
		    case _aux==0
				cneto0:= compras->neto
		    case _aux==21
				cneto21:= compras->neto
				civa21:= compras->iva
		    case _aux==10.5
				cneto105:= compras->neto
				civa105:= compras->iva
		    case _aux==27
				cneto27:= compras->neto
				civa27:= compras->iva
		    otherwise
				cnetoe:= compras->neto
				civae:= compras->iva
				erroriva:= .t.
	    	endcase
	    	cneto27+= compras->neto27
	    	civa27+= compras->iva27
	    	cneto105+= compras->neto105
	    	civa105+= compras->iva105	
					
			_ca:= 0			
			
			_total:= compras->total*xsigno	
			
			_exento:= cneto0*xsigno
			cneto0:= 0
			
			_exento+= compras->exento*xsigno

		    if xletra=="C"
				cneto0:= _exento*xsigno
				_exento:= 0
		    endif
			
			_ret_per:= compras->perc_ret*xsigno
			
			_imp_int:= compras->imp_int*xsigno
			
			_iibb:= compras->perc_ib*xsigno
			
			_iibb_muni:= compras->ibmuni*xsigno
			
			_neto  := cneto21*xsigno
			_iva   := civa21*xsigno
			__cuit:= strzero(val(strtran(strtran(proveed->cuit,"-",""),"/","")),20)

			if xletra=="C"
				//cuando son letra C no van alicuotas
			else
				if (cneto105+cneto27+cneto21)==0
					aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+str(xtipodoc,2)+__cuit+strzero(cneto0*xsigno,15,0)+"0003"+strzero(0,15,0)+lf
					_ca++
				else
					if cneto105<>0
						aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+str(xtipodoc,2)+__cuit+strzero(cneto105*xsigno*100,15,0)+"0004"+strzero(civa105*xsigno*100,15,0)+lf
						_ca++
					endif
					if cneto21<>0
						aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+str(xtipodoc,2)+__cuit+strzero(cneto21*xsigno*100,15,0)+"0005"+strzero(civa21*xsigno*100,15,0)+lf
						_ca++
					endif
					if cneto27<>0
						aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+str(xtipodoc,2)+__cuit+strzero(cneto27*xsigno*100,15,0)+"0006"+strzero(civa27*xsigno*100,15,0)+lf
						_ca++
					endif
				endif
			endif
			
			aComp+= dtos(compras->fecha)+strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+space(16)+str(xtipodoc,2)+__cuit+;
			proveed->(Padr(caracterespecial(Alltrim(nombre)),30))+;
			strzero((_total)*100,15,0)+;
			strzero(0,15,0)+;
			strzero(_exento*100,15,0)+;
			strzero(_ret_per*100,15,0)+;
			strzero(0,15,0)+; //aca esta mal
			strzero(_iibb*100,15,0)+;
			strzero(_iibb_muni*100,15,0)+;
			strzero(_imp_int*100,15,0)+;
			'PES'+;
			'0001000000'+;
			str(_ca,1)+; //cantidad de alicuotas
			if(civa21+civa27+civa105<>0,'0','N')+;
			strzero((civa21+civa105+civa27)*xsigno*100,15,0)+;
			strzero(0,15,0)+;
			strzero(0,11,0)+space(30)+strzero(0,15,0)+lf

			
			tiva+= civa21+civa27+civa105
			tneto+= cneto21+cneto27+cneto105
			ttotal+= compras->total
			
		endif
		compras->(dbskip())
    enddo
    compras->(dbsetorder(1))

    aComp:= left(aComp,len(aComp)-2)
    aAlic:= left(aAlic,len(aAlic)-2)

    memowrit('/srv/iva/calic'+xarch+'.txt',aAlic)
    memowrit('/srv/iva/compr'+xarch+'.txt',aComp)

    Error("Citi Compras Generado","Total: "+str(tTotal,15,2),"Neto:"+str(tNeto,15,2)+" Iva:"+str(tIva,15,2))

    if file('/srv/iva/calic'+xarch+'.txt') .and. file('/srv/iva/compr'+xarch+'.txt') 

		__run('chmod 777 /srv/iva/calic'+xarch+'.txt')
		__run('chmod 777 /srv/iva/compr'+xarch+'.txt')

		__run('php -f /var/www/phpmailer/mailciticompras.php '+alltrim(str(tTotal,15,2))+' '+alltrim(str(tNeto,15,2))+' '+alltrim(str(tIva,15,2))+' '+xarch)

		error("Mail Citi Compras enviado a Estudio Contable")
    else
		Error("No existen los archivos")
    endif

enddo
return



procedure citiventas()
local xdesde:= fstday(fstday(date())-1)
local xhasta:= fstday(date())-1
local xPeriodo:= substr(dtoc(xdesde),4)
local aAlic:= ''
local aVent:= ''
local aXLS:= ''
local t:= chr(9)
while .t.
    nrecu(5,5,10,70)
    @ 6,6 Say "Periodo:" get xPeriodo Picture "99/9999" valid !empty(ctod("01/"+xPeriodo)) .and. ctod("01/"+xPeriodo)<fstday(date())
    read
    if lastkey()==27
		exit
    endif

    texento:= tneto:= tiva:= 0
    aexento:= aneto:= aiva:= 0
    iexento:= ineto:= iiva:= 0

    xdesde:= ctod("01/"+xPeriodo)
    xhasta:= lstday(xdesde)
    xarch:= left(dtos(xdesde),6)
    lf:= chr(13)+chr(10)
    aVent:= ''
    aAlic:= ''
    aXLS:= ''
	aXLS+= "Fecha"+t+"Tipo Comp"+t+"Punto Vta"+t+"Comprob"+t+"Tipo Doc"+t+"Doc Numero"+t+;
		"Nombre"+t+"Total"+t+"Exento"+t+"Neto"+t+"Iva"+lf

    librovta->(dbsetorder(2))
    librovta->(dbseek(dtos(xdesde),.t.))
    while librovta->(!eof() .and. fecha<=xhasta)
		xsigno:= 1
		if librovta->letra=="A"
		    if librovta->tipo=="C"
				xsigno:= -1
				xtipo:= 3
		    else
				xtipo:= 1
		    endif
		else
		    if librovta->tipo=="C"
				xsigno:= -1
				xtipo:= 8
		    else
				xtipo:= 6
		    endif
		endif
		xpunto:= val(substr(librovta->factura,2,4))
		xcompr:= val(substr(librovta->factura,7,8))
		if librovta->td=="C"  //C es cuit - 2 es dni
		    xtipodoc:= 80
		else
		    xtipodoc:= 96
		endif
		
		_exento:= librovta->neto0*xsigno
		_neto  := librovta->neto21*xsigno
		_iva   := librovta->iva21*xsigno
	
		texento+= librovta->neto0 //*xsigno
		tneto  += librovta->neto21 //*xsigno
		tiva   += librovta->iva21 //*xsigno
	
		if left(librovta->ref,3)=="ALQ"
		    aexento+= librovta->neto0 //*xsigno
		    aneto  += librovta->neto21 //*xsigno
		    aiva   += librovta->iva21 //*xsigno
		endif
	
		if librovta->letra=="A"
		    iexento+= librovta->neto0 //*xsigno
		    ineto  += librovta->neto21 //*xsigno
		    iiva   += librovta->iva21 //*xsigno
		endif
	
		aVent+= dtos(librovta->fecha)+strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+"000000000000"+strzero(xcompr,8)+str(xtipodoc,2)+strzero(val(librovta->cuit),20)+;
		Librovta->(Padr(caracterespecial(Alltrim(Nombre)),30))+;
		strzero((_exento+_neto+_iva)*100,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		strzero(_exento*100,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		'PES'+;
		'0001000000'+;
		'1'+;
		if(_iva<>0,'0','N')+;
		strzero(0,15,0)+;
		'00000000'+lf
		if _iva<>0
		    aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+strzero(_neto*100,15,0)+"0005"+strzero(_iva*100,15,0)+lf
		else
		    aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+strzero(_neto*100,15,0)+"0003"+strzero(_iva*100,15,0)+lf
		endif
	
		aXLS+= dtoc(librovta->fecha)+t+strzero(xtipo,3)+t+strzero(xpunto,5)+t+strzero(xcompr,8)+t+str(xtipodoc,2)+t+str(val(librovta->cuit),20)+t+;
		Librovta->(Padr(caracterespecial(Alltrim(Nombre)),30))+t+;
		xstr((_exento+_neto+_iva)*xsigno,15,2)+t+;
		xstr(_exento*xsigno,15,2)+t+;
		xstr(_neto*xsigno,15,2)+t+;
		xstr(_iva*xsigno,15,2)+lf
		librovta->(dbskip())
    enddo
    librovta->(dbsetorder(1))

    aVent:= left(aVent,len(aVent)-2)
    aAlic:= left(aAlic,len(aAlic)-2)
    aXLS:= left(aXLS,len(aXLS)-2)

    memowrit('/srv/iva/alic'+xarch+'.txt',aAlic)
    memowrit('/srv/iva/vent'+xarch+'.txt',aVent)
    memowrit('/srv/iva/xls'+xarch+'.csv',aXLS)

    Error("Citi Generado","Capital: "+str(tExento,15,2),"Neto:"+str(tNeto,15,2)+" Iva:"+str(tIva,15,2))

    if file('/srv/iva/xls'+xarch+'.csv')
		//__run('libreoffice --calc /srv/iva/xls'+xarch+'.csv')
	endif

    if file('/srv/iva/alic'+xarch+'.txt') .and. file('/srv/iva/vent'+xarch+'.txt') //.and. file('/srv/iva/xls'+xarch+'.xls')

		__run('chmod 777 /srv/iva/alic'+xarch+'.txt')
		__run('chmod 777 /srv/iva/vent'+xarch+'.txt')
		//__run('chmod 777 /srv/iva/xls'+xarch+'.csv')
		//__run('chmod 777 /srv/iva/xls'+xarch+'.xls')

		__run('php -f /var/www/phpmailer/mailciti.php '+alltrim(str(tExento,15,2))+' '+alltrim(str(tNeto,15,2))+' '+alltrim(str(tIva,15,2))+' '+xarch+' '+alltrim(str(aExento,15,2))+' '+alltrim(str(aNeto,15,2))+' '+alltrim(str(aIva,15,2))+' '+alltrim(str(iExento,15,2))+' '+alltrim(str(iNeto,15,2))+' '+alltrim(str(iIva,15,2)))

		error("Mail Citi Ventas enviado a Estudio Contable")
    else
		Error("No existen los archivos")
    endif


enddo
return

procedure citiventas2()
local xdesde:= fstday(fstday(date())-1)
local xhasta:= fstday(date())-1
local xPeriodo:= substr(dtoc(xdesde),4)
local aAlic:= ''
local aVent:= ''
local t:= chr(9)
while .t.
    nrecu(5,5,10,70)
    @ 6,6 Say "Periodo:" get xPeriodo Picture "99/9999" valid !empty(ctod("01/"+xPeriodo)) .and. ctod("01/"+xPeriodo)<fstday(date())
    read
    if lastkey()==27
		exit
    endif

    texento:= tneto:= tiva:= 0
    aexento:= aneto:= aiva:= 0
    iexento:= ineto:= iiva:= 0

    xdesde:= ctod("01/"+xPeriodo)
    xhasta:= lstday(xdesde)
    xarch:= left(dtos(xdesde),6)
    lf:= chr(13)+chr(10)
    aVent:= ''
    aAlic:= ''

    faact_ws->(dbsetorder(2)) //cbtefch -- 10   20180501  punto 4 tipo 2 compr 8
    faact_ws->(dbseek(dtos(xdesde),.t.))
    while faact_ws->(!eof() .and. cbtefch<=dtos(xhasta))
		xsigno:= 1
		xtipo:= faact_ws->tipo
		xpunto:= faact_ws->punto
		xcompr:= faact_ws->cbtedesde
		xtipodoc:= faact_ws->doctipo
		xdocnro:= faact_ws->docnro
		if xtipo==3 .or. xtipo==8
			xsigno:= -1
		endif

		_exento:= faact_ws->impopex
		_neto  := faact_ws->impneto
		_iva   := faact_ws->impiva

		texento+= _exento*xsigno
		tneto  += _neto*xsigno
		tiva   += _iva*xsigno
	
		if xtipo==1 .or. xtipo==3
		    iexento+= _exento*xsigno
		    ineto  += _neto*xsigno
		    iiva   += _iva*xsigno
		endif
	
		aVent+= alltrim(faact_ws->cbtefch)+strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+"000000000000"+strzero(xcompr,8)+str(xtipodoc,2)+strzero(xdocnro,20)+;
		space(30)+;
		strzero((_exento+_neto+_iva)*100,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		strzero(_exento*100,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		strzero(0,15,0)+;
		'PES'+;
		'0001000000'+;
		'1'+;
		if(_iva<>0,'0','N')+;
		strzero(0,15,0)+;
		'00000000'+lf
		if _iva<>0
		    aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+strzero(_neto*100,15,0)+"0005"+strzero(_iva*100,15,0)+lf
		else
		    aAlic+= strzero(xtipo,3)+strzero(xpunto,5)+"000000000000"+strzero(xcompr,8)+strzero(_neto*100,15,0)+"0003"+strzero(_iva*100,15,0)+lf
		endif
	
		faact_ws->(dbskip())
    enddo
    faact_ws->(dbsetorder(1))

    aVent:= left(aVent,len(aVent)-2)
    aAlic:= left(aAlic,len(aAlic)-2)

    memowrit('/srv/iva2/alic'+xarch+'.txt',aAlic)
    memowrit('/srv/iva2/vent'+xarch+'.txt',aVent)

    Error("Citi Generado","Capital: "+str(tExento,15,2),"Neto:"+str(tNeto,15,2)+" Iva:"+str(tIva,15,2))

enddo
return


function letraesp(x)
local rta:= ""
do case
case asc(x)==195
    rta:= "N"
case asc(x)==241
    rta:= "N"
case asc(x)==154
    rta:= "U"
case asc(x)==165
    rta:= ""
case asc(x)==145
    rta:= ""
case asc(x)<=90
    rta:= x
otherwise
    error("?",x,str(asc(x)))
endcase
return rta

procedure libroiva()
local xdesde:= fstday(fstday(date())-1)
local xhasta:= fstday(date())-1
local xAgru:= "S"
local h:= 0
local xhoja:= 0
while .t.
    nrecu(5,5,10,70)
    @ 6,6 Say "Desde:" get xdesde valid !empty(xdesde)
    @ 7,6 Say "Hasta:" get xhasta valid xhasta>=xdesde
    @ 8,6 Say "Hoja:" Get xHoja Picture "9999999999" valid xhoja>0
    @ 9,6 Say "Agrupado:" get xAgru Picture "!" valid xAgru$"SN"
    read
    if lastkey()==27
		exit
    endif

    atotales:= {}
    startprn(,1)
    xneto0:= 0
    xneto21:= 0
    xiva21:= 0
    ptotales:= {}
    librovta->(dbsetorder(2))
    librovta->(dbseek(dtos(xdesde),.t.))
    while librovta->(!eof() .and. fecha<=xhasta)
		xfec:= librovta->fecha
		bneto0:= bneto21:= biva21:= 0
		bdesde:= {{7,0,0,0,0,0},{8,0,0,0,0,0},{9,0,0,0,0,0},{10,0,0,0,0,0},{11,0,0,0,0,0}}
		while librovta->(!eof() .and. fecha==xfec)
		    if h==0 .or. prow()>60
				if h>0
				    eject
	    		endif
				? 'LIBRO IVA VENTA - CONTROLADOR FISCAL              HOJA: '+Str(xhoja++,4)
				? "FACIL S.A. CUIT: 3069421674   PERIODO:",xdesde,xhasta
				h++
				setcomp(.t.)
				? "  Fecha  Tipo Comprob.Desde         Hasta  Capital+NoGr Neto Gravado      IVA          Total CUIT       TC CLIENTE"
				// 12/12/1234 1 b0007-12345678 b0007-12345678 123456789012 123456789012 1234567890 123456789012 12123456781 1 
				setcomp(.f.)
		    endif
		    __p:= ascan(ptotales,{|x| x[1]==left(librovta->factura,5) })
		    if __p==0
				aAdd(ptotales,{left(librovta->factura,5),0,0,0})
				__p:= len(ptotales)
		    endif
		    pTotales[__p,2]+= librovta->neto0
		    pTotales[__p,3]+= librovta->neto21
		    pTotales[__p,4]+= librovta->iva21
		    if librovta->tipo=="C" .or. librovta->letra=="A" .or. xagru=="N"
				setcomp(.t.)
				? librovta->fecha,librovta->tipo,upper(librovta->factura),space(14),str(librovta->neto0,12,2),str(librovta->neto21,12,2),str(librovta->iva21,10,2),str(librovta->(neto0+neto21+iva21),12,2),librovta->cuit,librovta->tc,librovta->nombre
				setcomp(.f.)
		    else
				bneto0+= librovta->neto0
				bneto21+= librovta->neto21
				biva21+= librovta->iva21
				xpre:= ascan(bdesde,{|x| x[1]==val(substr(librovta->factura,2,4))})
				if bdesde[xpre,2]==0 .or. bdesde[xpre,2]>val(substr(librovta->factura,7))
				    bdesde[xpre,2]:= val(substr(librovta->factura,7))
				endif
				if bdesde[xpre,3]<val(substr(librovta->factura,7))
				    bdesde[xpre,3]:= val(substr(librovta->factura,7))
				endif
				bdesde[xpre,4]+= librovta->neto0
				bdesde[xpre,5]+= librovta->neto21
				bdesde[xpre,6]+= librovta->iva21
		    endif
		    xneto0+= librovta->neto0
		    xneto21+= librovta->neto21
		    xiva21+= librovta->iva21
	
		    if left(librovta->comprob,3)=="B2-" .or. left(librovta->comprob,3)=="B3-"
				refaux:= left(librovta->comprob,2)
		    else
				refaux:= ""
		    endif
		    xxp:= aScan(aTotales,{|x| x[1]==alltrim(librovta->ref)+refaux})
		    if xxp==0
				aAdd(aTotales,{alltrim(librovta->ref)+refaux,librovta->neto0,librovta->neto21,librovta->iva21})
		    else
				aTotales[xxp,2]+= librovta->neto0
				aTotales[xxp,3]+= librovta->neto21
				aTotales[xxp,4]+= librovta->iva21
		    endif
		    librovta->(dbskip())
		enddo
		for xpre:= 1 to len(bdesde)
		    if bdesde[xpre,2]>0
				auxpre:= strzero(bdesde[xpre,1],4)
				setcomp(.t.)
				? xfec,"F B"+auxpre+"-"+strzero(bdesde[xpre,2],8),"B"+auxpre+"-"+strzero(bdesde[xpre,3],8),str(bdesde[xpre,4],12,2),str(bdesde[xpre,5],12,2),str(bdesde[xpre,6],10,2),str(bdesde[xpre,4]+bdesde[xpre,5]+bdesde[xpre,6],12,2)
	    		setcomp(.f.)
		    endif
		endfor
    enddo
    setcomp(.t.)
    ? "                                  TOTAL:",str(xneto0,12,2),str(xneto21,12,2),str(xiva21,10,2),str(xneto0+xneto21+xiva21,12,2)
    setcomp(.f.)
    for xxp:= 1 to len(aTotales)
		? padr(aTotales[xxp,1],8),aTotales[xxp,2],aTotales[xxp,3],aTotales[xxp,4]
    endfor
    ? 
    ? "Agrupado por prefijo"
    fact_ws->(dbsetorder(2)) //cbtefch+str(punto)+str(tipo)+str(compr)
    aws:= {}
    fact_ws->(dbseek(dtos(xdesde),.t.))
    while fact_ws->(!eof() .and. cbtefch<=dtos(xhasta))
		xpos:= ascan(aws,{|x| x[1]==fact_ws->punto .and. x[2]==fact_ws->tipo })
		if xpos==0
		    aAdd(aws, {fact_ws->punto,fact_ws->tipo,0,0,0,0,0,0})
		    xpos:= len(aws)
		endif
		aws[xpos,3]+= fact_ws->imptotal
		aws[xpos,4]+= fact_ws->imptotconc
		aws[xpos,5]+= fact_ws->impneto
		aws[xpos,6]+= fact_ws->impopex
		aws[xpos,7]+= fact_ws->imptrib
		aws[xpos,8]+= fact_ws->impiva
		fact_ws->(dbskip())
    enddo
    for xxp:= 1 to len(pTotales)
		? padr(pTotales[xxp,1],8),pTotales[xxp,2],pTotales[xxp,3],pTotales[xxp,4]
		xpto:= val(substr(pTotales[xxp,1],2,4))
		do case
		case left(pTotales[xxp,1],1)=="A"
		    xtipo:= 1
		    xsigno:= 1
		case left(pTotales[xxp,1],1)=="B"
		    xtipo:= 6
		    xsigno:= 1
		case left(pTotales[xxp,1],1)=="a"
		    xtipo:= 3
		    xsigno:= -1
		case left(pTotales[xxp,1],1)=="b"
		    xtipo:= 8
		    xsigno:= -1
		endcase
		xpos:= ascan(aws,{|x| x[1]==xpto .and. x[2]==xtipo })
		if xpos==0
		    ?? " Error en ws"
		else
		    if abs((aws[xpos,3]*xsigno)-(pTotales[xxp,2]+pTotales[xxp,3]+pTotales[xxp,4]))>0.01
				? " Diferencia en el total",abs((aws[xpos,3]*xsigno)-(pTotales[xxp,2]+pTotales[xxp,3]+pTotales[xxp,4]))
		    endif	
		    if abs((aws[xpos,6]*xsigno)-(pTotales[xxp,2]))>0.01
				? " Diferencia en el no gravado",abs((aws[xpos,1]*xsigno)-(pTotales[xxp,2]))
		    endif	
		    if abs((aws[xpos,5]*xsigno)-(pTotales[xxp,3]))>0.01
				? " Diferencia en el neto",abs((aws[xpos,1]*xsigno)-(pTotales[xxp,3]))
		    endif	
		    if abs((aws[xpos,8]*xsigno)-(pTotales[xxp,4]))>0.01
				? " Diferencia en el iva",abs((aws[xpos,1]*xsigno)-(pTotales[xxp,4]))
		    endif	
		endif
    endfor
    librovta->(dbsetorder(1))
    eject
    endprn()

enddo
return

function caracterespecial(xnombre)
local rta:= ''
local l
local c

xnombre:= strtran(xnombre,chr(195)+chr(145),"�")
xnombre:= strtran(xnombre,chr(241),"�")

for l:= 1 to len(xnombre)
    c:= substr(xnombre,l,1)
    if c$" /-().'" .or. isalpha(c) .or. isdigit(c)
		rta+= c
    else
		Error(xnombre,c,str(asc(c)))
		rta+= "?"
    endif
endfor
return rta

function ifcmd(aCmd)
local cmd:= ""
local i:= 0
for i:= 1 to len(aCmd)-1
    cmd+= aCmd[i]+""
endfor
cmd+= aCmd[len(aCmd)]+chr(10)
return cmd

function bloqueafe()
local arch:= '/srv/sistema/febloq.txt'
local buff:= ""
local cmd:= ""
local rta:= {}
local aDir
while .t.
	aDir:= Directory(arch)
	if len(aDir)==1
		//bloqueada
		if (et(aDir[1,3],aDir[1,4])>180)
			//si el archivo tiene mas de 5 minutos (300 segundos) lo borro
			desbloqueafe()
			exit
		else
			buff:= memoread(arch)
			Errort("Espere un momento.... ","impresora ocupada",buff)
		endif
	else
		exit
	endif
enddo
//nuevo bloqueo
memowrit(arch,lnetname()+"|"+dtoc(date())+"|"+time())
return 

function desbloqueafe()
local arch:= '/srv/sistema/febloq.txt'
ferase(arch)
return .t.

function desbloquea_fe()
local buff:= ""
if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
buff:= memoread('/srv/sistema/febloq.txt')
addproceso("DESBLOQUEO DE FACTURA ELECTRONICA",buff)
_xp:= procesos->(recno())
desbloqueafe()
endproceso(,_xp)
Error("Factura Electronica desbloqueada")
return .t.




function bloqueaif(xcomp)
local arch:= '/srv/sistema/ifbloq.txt'
local buff:= ""
local cmd:= ""
local rta:= {}
if file(arch)
    buff:= memoread(arch)
    while file(arch)
	Errort("Espere un momento.... ","impresora ocupada",buff)
    enddo
endif
memowrit(arch,lnetname()+"|"+dtoc(date())+"|"+time())
//a1H 161 status request
//2ah 42 
cmd:= ifcmd({"*"})
while .t.
    rta:= sndcmd(cmd,"STS",xcomp)
    if len(rta)==0
	//errort("Error en impresora","error de conexion")
    else
	if rta[1,7] .and. rta[1,9] //printer rta //fiscal rta
	    exit
        else
    	    error1:= ""
	    error2:= ""
	    if !rta[1,7]
		error1:= rta[1,8]
	    endif
	    if !rta[1,9]
		error2:= rta[1,10]
	    endif
	    //errort("Error en impresora",error1,error2)
	endif
    endif
enddo
return .t.

function desbloquea_if()
local buff:= ""
if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
buff:= memoread('/srv/sistema/ifbloq.txt')
addproceso("DESBLOQUEO DE CONTROLADOR FISCAL",buff)
_xp:= procesos->(recno())
desbloqueaif()
endproceso(,_xp)
Error("Controlador desbloqueado")
return .t.

function desbloqueaif()
local arch:= '/srv/sistema/ifbloq.txt'
ferase(arch)
return .t.

function cancelaif()
local cmd //152 98h
local rta
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
cmd:= ifcmd({chr(152)})
rta:= sndcmd(cmd,"CAN","")
return rta

function reimprime_cf()
local cmd //153
local rta
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
cmd:= ifcmd({chr(153)})
rta:= sndcmd(cmd,"REP","")
return rta

function cierre_xz(xcierre)
local cmd 
local rta
cmd:= ifcmd({"9",xcierre})
rta:= sndcmd(cmd,"C."+xcierre,time())
return rta

function reporte_if_fec()
local cmd 
local rta
local xfec1:= xfec2:= date()
local scr:= saveScreen()
local xmodo:= "Z"
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
    nRecu(5,5,10,70)
    @ 6,6 Say "Desde:" Get xfec1 valid !empty(xfec1)
    @ 7,6 Say "Hasta:" Get xfec2 valid xfec2 > xfec1
    @ 8,6 Say "Datos [G]lobales / [Z]etas:" get xModo Picture "!" valid xmodo$"GZ"
    read
    if lastkey()==27
	exit
    endif
    //3ah 58 
    cmd:= ifcmd({chr(58),substr(dtos(xfec1),3),substr(dtos(xfec2),3),xmodo})
    rta:= sndcmd(cmd,"REP."+xmodo,time())
enddo
restore screen from scr
return rta

function buscafactura_if()
local scr:= saveScreen()
local xcomp:= space(14)

if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif

while .t.

    nRecu(5,5,11,70)                        
    @ 6,6 Say "Comprob:" Get xComp Picture "A9999-99999999" valid !empty(xComp) .and. librovta->(cmpreturn(xcomp,,1,.f.))
    read
    if lastkey()==27
	exit
    endif
    @ 7,6 Say "Fecha: "+dtoc(librovta->fecha)+" "+librovta->hora+" Tipo: "+librovta->tipo
    @ 8,6 Say "Nombre: "+librovta->nombre
    @ 9,6 Say "DNI/CUIT: "+librovta->cuit
    @10,6 Say "TOTAL: "+str(librovta->(neto0+neto21+iva21),14,2)
    ninkey(0)
    
enddo
restore screen from scr
return 

function factura_vs()
local cmd 
local rta
local scr:= saveScreen()
local xcomp:= space(14)
local xnota1:= space(50)
local xnota2:= space(50)
local xnota3:= space(50)
local xneto:= 0
local xexento:= 0
LOCAL xtotal:= 0
local xdni:= 0
local xcuit:= space(13)
local imputadoa:= space(14)
local xnombre:= space(30)
local xdomicilio:= space(30)
local rc:= chr(10)
local buff:= "<?php"+rc

if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
    Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
    return
endif

xpvta:= 11

while .t.

    nRecu(4,5,20,70)
    @ 5,6 Say "Si es NC: Imputado a:" Get xComp Picture "!9999-99999999" valid empty(xComp) .or. librovta->(cmpreturn(xcomp,,1,.f.))
    read
    if lastkey()==27
		exit
    endif
    buff:= "<?php"+rc
    
    if !empty(xcomp)
		xtc:= librovta->tc
		xnombre:= librovta->nombre
		xdomicilio:= librovta->domicilio
		if librovta->td=="2"
	    	xPE:= 1
		    xdni:= val(librovta->cuit)
		    mae_cli->(cmpreturn(xdni,,1,.f.))
		    @ 6,6 Say "Cliente:" Get xdni Picture "99999999" valid {|| r:= mae_cli->(cmpreturn(xdni,,1,.f.)),xdomicilio:= mae_cli->domicilio,xnombre:= mae_cli->nombre, say(mae_cli->domicilio,8,30), say(mae_cli->nombre,6,30) ,r} when .f.
		else
		    xPE:= 2
		    xcuit:= left(librovta->cuit,2)+"-"+substr(librovta->cuit,3,8)+"-"+substr(librovta->cuit,11,1)
		    @ 6,6 Say "CUIT:" get xcuit Picture "99-99999999-9" valid !empty(xcuit) when .f.
		endif
		@ 6,30 Get xnombre Picture "@!" valid !empty(xnombre) when .f.
		@ 7,6 Say "Tipo Contrib: (I/E/M)" Get xtc Picture "!" valid xtc$"IEM" when .f.
		@ 8,6 Say "Domicilio:" Get xdomicilio Picture "@!" valid !empty(xdomicilio) when .f.
		xpvta:= val(substr(xcomp,2,4))
    else
		xPE:= confirm("Seleccione:",{"DNI","CUIT"})
		if xPE==0
		    exit
		endif
		if xPE==1
		    @ 6,6 Say "Cliente:" Get xdni Picture "99999999" valid {|| r:= mae_cli->(cmpreturn(xdni,,1,.f.)),xdomicilio:= mae_cli->domicilio,xnombre:= mae_cli->nombre, say(mae_cli->domicilio,8,30), say(mae_cli->nombre,6,30) ,r}
		    @ 7,6 Say "Tipo Contrib: Cons Final"
		    @ 8,6 Say "Domicilio:"
		    xtc:= "C"
		else
			xtc:= "I"
		    @ 6,6 Say "CUIT:" get xcuit Picture "99-99999999-9" valid !empty(xcuit)
		    @ 6,30 Get xnombre Picture "@!" valid !empty(xnombre)
	    	@ 7,6 Say "Tipo Contrib: (I/E/M)" Get xtc Picture "!" valid xtc$"IEM"
		    @ 8,6 Say "Domicilio:" Get xdomicilio Picture "@!" valid !empty(xdomicilio)
		endif
    endif
    @10,6 Say "Neto Gravado (sin iva):" Get xNeto Picture "9999999.99" valid xneto>=0 when {|| xneto:= if(!empty(xcomp),round(librovta->neto21,2),xneto) ,.t.}
    @11,6 Say "Neto Exento:" Get xExento Picture "9999999.99" valid xexento>=0 when {|| xexento:= if(!empty(xcomp),round(librovta->neto0,2),xexento) ,.t.}
    @12,6 Say "Total:" Get xTotal Picture "9999999.99" when {|| xtotal:= (xneto*1.21)+xexento,.f.}
    @13,6 Say "Nota Explicativa:" Get xNota1 Picture "@!" valid !empty(xNota1)
    @14,6 Say "                 " Get xNota2 Picture "@!" 
	@15,6 Say "Punto de Venta:" Get xPvta Picture "9999" valid xpvta>0
    read
    if lastkey()==27
		exit
    endif
    if xtotal>0 
		if !empty(xcomp)
	    	xopc:= confirm("Confirma Nota de Credito",{"No","Fact.Electronica"})
		else
		    xopc:= confirm("Confirma Factura",{"No","Fact.Electronica"})
		endif
		__ok:= xopc>1
    else
		__ok:= .f.
    endif
	_rec:= ''
    if __ok
	    //va por webservice factura electronica

	    if xPE==1
	        xletra:= "B"
	    else
	        if xtc$"IM"
	    	    xletra:= "A"
			else
			    xletra:= "B"
			endif
	    endif

	    buff += "$fecha = '"+dtoc(date())+"';"+rc
	    buff += '$nota = "'+alltrim(xnota1)+' '+alltrim(xnota2)+'";'+rc
	    buff += "$total = '$"+alltrim(str(xtotal,15,2))+"';"+rc

	    r1:= r2:= r3:= ""
	    GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
	    buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
	    buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
	    buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc

	    _tneto:= round(xneto,2)

	    _tiva:= round(_tneto*.21,2)

	    _texento:= xtotal-(_tneto+_tiva)

    	buff += "$neto = '"+str(_tneto,15,2)+"';"+rc
	    buff += "$iva = '"+str(_tiva,15,2)+"';"+rc
	    buff += "$exento = '"+str(_texento,15,2)+"';"+rc

	    if !empty(xcomp)
			buff += "$dni = '"+alltrim(librovta->cuit)+"';"+rc

			buff += '$nombre = "'+alltrim(librovta->nombre)+'";'+rc

			buff += '$domicilio = "'+alltrim(librovta->domicilio)+'";'+rc

			buff += "$tipo = 'NOTA CREDITO';"+rc

			buff += "$recibo2 = '"+xcomp+"';"+rc

			buff += "$esnc = 'SI';"+rc

			_letra:= xletra
			_cuit:= '30694291674'
			_pvta:= strzero(xpvta,4)

			_nroorig:= substr(xcomp,7,8) 
			if xletra=="A"
				_tipocomp:= '03'
				_tipocomp_orig:= '01'
			else
				_tipocomp:= '08'
				_tipocomp_orig:= '06'
			endif

			_dni:= alltrim(librovta->cuit)
			if librovta->td=="C"
		    	_tipodoc:= '80' //cuit
			else
		    	_tipodoc:= '96' //dni
			endif
			_interno:= alltrim(xcomp)+"NC"
			_compasoc:= ' '+_pvta+' '+_tipocomp_orig+' '+_nroorig

	    else
			buff += "$dni = '"+alltrim(str(xdni))+"';"+rc

			buff += "$nombre = '"+alltrim(xnombre)+"';"+rc

			buff += "$domicilio = '"+alltrim(xdomicilio)+"';"+rc

			buff += "$tipo = 'FACTURA';"+rc

			_letra:= xletra
			_cuit:= '30694291674'
			_pvta:= strzero(xpvta,4)

			//_pvta:= '0011' //FACTURAS DE VARIOS VAN POR EL COTIZA

			if xletra=="A"
		    	_tipocomp:= '01'
			else
			    _tipocomp:= '06'
			endif
			if xPE==2
			    _tipodoc:= '80' //cuit
			    _dni:= alltrim(strtran(xcuit,"-",""))
				buff += "$cuit_cont = '"+_dni+"';"+rc
			else
			    _tipodoc:= '96' //dni
			    _dni:= alltrim(str(xdni))
			endif
			_interno:= _dni+dtos(date())+strtran(time(),":","")
			_compasoc:= ' 0 0 0'
	    endif
		xcir:= ' 5'
		do case
			case xtc=="C"
				xcir:= ' 5'
			case xtc=="I"
				xcir:= ' 1'
			case xtc=="E"
				xcir:= ' 4'
			case xtc=="M"
				xcir:= ' 6'
		endcase


	    bloqueafe()
	    __run('php -f /srv/sistema/fe/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno+_compasoc+xcir)
	    desbloqueafe()

	    xfactura:= ""

	    //esperar respuesta
	    _arch:= "/srv/sistema/fe/"+_interno+".fe"
	    while !file(_arch)
	    enddo
	    inkey(1)
	    //leer respuesta

	    _ferta:= memoread(_arch)
	    _resultado:= leerfe(_ferta,"Resultado")
	    _code:= leerfe(_ferta,"Code")
	    _msg:= leerfe(_ferta,"Msg")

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
		    
			    if !empty(xcomp)
					_rec:= lower(_letra+_pvta+"-"+strzero(val(_CbteDesde),8))
				else
					_rec:= _letra+_pvta+"-"+strzero(val(_CbteDesde),8)
		    	endif

				buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
				buff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
				buff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
				buff += "$qnro = "+alltrim(str(val(_cbtedesde)))+";"+rc //numero
				buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc


			    buff += "$recibo = '"+_rec+"';"+rc
			    buff += "$codbar = '"+_codbar+"';"+rc
			    buff += "$cae = '"+_cae+"';"+rc
			    buff += "$vtocae = '"+_caefchvto+"';"+rc

			    if !empty(xcomp)
					_ref:= librovta->ref
					_nomb:= librovta->nombre
					xdomicilio:= librovta->domicilio
					xtd:= librovta->td
					_tc:= librovta->tc
			    else
					_ref:= "FACVS"
					_nomb:= xnombre
					if xPE==1
					    xtd:= "2"
					else
					    xtd:= "C"
					endif
					_tc:= xtc
			    endif

			    librovta->(ndbappend())
			    librovta->REF:= _ref
    		    librovta->COMPROB:= xcomp
			    librovta->id:= 0
			    librovta->fecha:= ctod(left(_FchProceso,10))
			    librovta->hora:= substr(_FchPRoceso,12)
			    if !empty(xcomp)
					librovta->tipo:= "C"
			    else
					librovta->tipo:= "F"
			    endif
			    librovta->factura:= _rec
			    librovta->imputadoa:= xcomp
		    	librovta->letra:= _letra
			    librovta->nombre:= _nomb
			    librovta->cuit:= _dni
			    librovta->tc:= _tc //I insc M monto C cf E exento
			    librovta->td:= xtd //C cuit 2 dni
			    librovta->domicilio:= xDomicilio
			    if !empty(xcomp)
					librovta->neto0:= _texento*-1
					librovta->neto21:= _tneto*-1
					librovta->iva21:= _tiva*-1
			    else
					librovta->neto0:= _texento
					librovta->neto21:= _tneto
					librovta->iva21:= _tiva
			    endif
			    librovta->cae:= _cae
			    librovta->caevto:= _caefchvto
			    librovta->fechaproc:= _FchProceso
			    librovta->codbar:= _codbar
			    librovta->(dbunlock())
			    librovta->(dbcommit())
			    rta:= .t.
			else
			    Error(_resultado,_code,_msg)
			endif
	    else
			Error("No se pudo facturar")
	    endif

	    buff += "?>"

	    if empty(_rec)
			fh:= fcreate('/srv/sistema/fe/'+dtos(date())+strtran(time(),":","")+'.php')
	    else
			ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
			fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
	    endif
	    fwrite(fh,buff)
	    fclose(fh)

	    if rta
			__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')
    		__run('lp -d '+pFactE+' -n 1 -t '+alltrim(_rec)+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
			Error("Buscar "+_rec+" en...",pFactE)
	    endif

	    //fin webservice
    else
		exit
    endif
enddo
restore screen from scr
return rta

function factura_contador()
	local cmd 
	local rta
	local scr:= saveScreen()
	local xcomp:= space(14)
	local xnota1:= space(50)
	local xnota2:= space(50)
	local xnota3:= space(50)
	local xneto:= 0
	local xexento:= 0
	LOCAL xtotal:= 0
	local xdni:= 0
	local xcuit:= space(13)
	local imputadoa:= space(14)
	local xnombre:= space(30)
	local xdomicilio:= space(30)
	local rc:= chr(10)
	local buff:= "<?php"+rc

	local auxiva:= 0
	
	if !n_Login()
	   return
	endif
	if !(Autorizado({"SUPER","SUPLENTE"}) .or. alltrim(n_whoami())=="CRISTIAN")
		Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
		return
	endif
	
	xpvta:= 3
	
	while .t.
	
		nRecu(4,5,20,80)
		@ 5,6 Say "Si es NC: Imputado a:" Get xComp Picture "!9999-99999999" valid empty(xComp) .or. (librocta->(cmpreturn(xcomp,,1,.f.)) .and. val(substr(xcomp,2,4))==xpvta)
		read
		if lastkey()==27
			exit
		endif

		_rec:= ""

		buff:= "<?php"+rc
		
		if !empty(xcomp)
			xtc:= librovta->tc
			xnombre:= librocta->nombre
			xdomicilio:= librocta->domicilio
			if librocta->td=="2"
				xPE:= 1
				xdni:= val(librocta->cuit)
				//mae_cli->(cmpreturn(xdni,,1,.f.))
				@ 6,6 Say "Cliente:" Get xdni Picture "99999999" valid !empty(xdni) when .f. //{|| r:= mae_cli->(cmpreturn(xdni,,1,.f.)),xdomicilio:= mae_cli->domicilio,xnombre:= mae_cli->nombre, say(mae_cli->domicilio,8,30), say(mae_cli->nombre,6,30) ,r} when .f.
			else
				xPE:= 2
				xcuit:= left(librocta->cuit,2)+"-"+substr(librocta->cuit,3,8)+"-"+substr(librocta->cuit,11,1)
				@ 6,6 Say "CUIT:" get xcuit Picture "99-99999999-9" valid !empty(xcuit) when .f.
			endif
			@ 6,30 Get xnombre Picture "@!" valid !empty(xnombre) when .f.
			@ 7,6 Say "Tipo Contrib: (I/E/M)" Get xtc Picture "!" valid xtc$"CIEM" when .f.
			@ 8,6 Say "Domicilio:" Get xdomicilio Picture "@!" valid !empty(xdomicilio) when .f.
		else
			xPE:= confirm("Seleccione:",{"DNI","CUIT"})
			if xPE==0
				exit
			endif
			if xPE==1
				@ 6,6 Say "Cliente:" Get xdni Picture "99999999" valid !empty(xdni) //{|| r:= mae_cli->(cmpreturn(xdni,,1,.f.)),xdomicilio:= mae_cli->domicilio,xnombre:= mae_cli->nombre, say(mae_cli->domicilio,8,30), say(mae_cli->nombre,6,30) ,r}
				@ 6,30 Get xnombre Picture "@!" valid !empty(xnombre)
				@ 7,6 Say "Tipo Contrib: Cons Final"
				@ 8,6 Say "Domicilio:" Get xdomicilio Picture "@!" valid !empty(xdomicilio)
				xtc:= "C"
			else
				xtc:= "I"
				@ 6,6 Say "CUIT:" get xcuit Picture "99-99999999-9" valid !empty(xcuit)
				@ 6,30 Get xnombre Picture "@!" valid !empty(xnombre)
				@ 7,6 Say "Tipo Contrib: (I/E/M)" Get xtc Picture "!" valid xtc$"IEM"
				@ 8,6 Say "Domicilio:" Get xdomicilio Picture "@!" valid !empty(xdomicilio)
			endif
		endif
		@10,6 Say "Neto Gravado (sin iva):" Get xNeto Picture "9999999.99" valid xneto>=0 when {|| xneto:= if(!empty(xcomp),round(librocta->neto21,2),xneto) ,.t.}
		@10,45 Say "Iva" Get auxiva Picture "9999999.99" when {|| auxiva:= round(xNeto*.21,2), .f.}
		@11,6 Say "Neto Exento:" Get xExento Picture "9999999.99" valid xexento>=0 when {|| xexento:= if(!empty(xcomp),round(librocta->neto0,2),xexento) ,.t.}
		@12,6 Say "Total:" Get xTotal Picture "9999999.99" when {|| xtotal:= (xneto*1.21)+xexento,.f.}
		@13,6 Say "Nota Explicativa:" Get xNota1 Picture "@!" valid !empty(xNota1)
		@14,6 Say "                 " Get xNota2 Picture "@!" 
		@15,6 Say "Punto de Venta:" Get xPvta Picture "9999" when .f.
		read
		if lastkey()==27
			exit
		endif
		if xtotal>0 
			if !empty(xcomp)
				xopc:= confirm("Confirma Nota de Credito",{"No","Fact.Electronica"})
			else
				xopc:= confirm("Confirma Factura",{"No","Fact.Electronica"})
			endif
			__ok:= xopc>1
		else
			__ok:= .f.
		endif
		if __ok
			//va por webservice factura electronica
	
			if xPE==1
				xletra:= "B"
			else
				if xtc=="I" .or. xtc=="M"
					xletra:= "A"
				else
					xletra:= "B"
				endif
			endif

			xcir:= ' 5'
			do case
				case xtc=="C"
					xtipocont:= "Consumidor Final"
					xcir:= ' 5'
				case xtc=="I"
					xtipocont:= "Responsable Inscripto"
					xcir:= ' 1'
				case xtc=="E"
					xtipocont:= "Exento"
					xcir:= ' 4'
				case xtc=="M"
					xtipocont:= "Monotributo"
					xcir:= ' 6'
			endcase
	
			buff += "$tipocont = '"+xtipocont+"';"+rc
			buff += "$fecha = '"+dtoc(date())+"';"+rc
			buff += '$nota1 = "'+alltrim(xnota1)+'";'+rc
			buff += '$nota2 = "'+alltrim(xnota2)+'";'+rc
			buff += "$total = '$"+alltrim(str(xtotal,15,2))+"';"+rc
	
			r1:= r2:= r3:= ""
			GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
			buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
			buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
			buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc
	
			_tneto:= round(xneto,2)
	
			_tiva:= round(_tneto*.21,2)
	
			_texento:= xtotal-(_tneto+_tiva)
	
			buff += "$neto = '"+str(_tneto,15,2)+"';"+rc
			buff += "$iva = '"+str(_tiva,15,2)+"';"+rc
			buff += "$exento = '"+str(_texento,15,2)+"';"+rc
	
			if !empty(xcomp)
				buff += "$dni = '"+alltrim(librocta->cuit)+"';"+rc
	
				buff += '$nombre = "'+alltrim(librocta->nombre)+'";'+rc
	
				buff += '$domicilio = "'+alltrim(librocta->domicilio)+'";'+rc
	
				buff += "$tipo = 'NOTA CREDITO';"+rc
	
				buff += "$recibo2 = '"+xcomp+"';"+rc
	
				buff += "$esnc = 'SI';"+rc
	
				_letra:= xletra
				_cuit:= '23187676509'
				_pvta:= strzero(xpvta,4)
				
				_nroorig:= substr(xcomp,7,8) 
				if xletra=="A"
					_tipocomp:= '03'
					_tipocomp_orig:= '01'
				else
					_tipocomp:= '08'
					_tipocomp_orig:= '06'
				endif
			
				_dni:= alltrim(librocta->cuit)
				if librocta->td=="C"
					_tipodoc:= '80' //cuit
				else
					_tipodoc:= '96' //dni
				endif
				_interno:= alltrim(xcomp)+"NC"
			else
				buff += "$dni = '"+alltrim(str(xdni))+"';"+rc
	
				buff += "$nombre = '"+alltrim(xnombre)+"';"+rc
	
				buff += "$domicilio = '"+alltrim(xdomicilio)+"';"+rc
	
				buff += "$tipo = 'FACTURA';"+rc
	
				_letra:= xletra
				_cuit:= '23187676509'
				_pvta:= strzero(xpvta,4)

				if xletra=="A"
					_tipocomp:= '01'
				else
					_tipocomp:= '06'
				endif
				if xPE==2
					_tipodoc:= '80' //cuit
					_dni:= alltrim(strtran(xcuit,"-",""))
					buff += "$cuit_cont = '"+_dni+"';"+rc
				else
					_tipodoc:= '96' //dni
					_dni:= alltrim(str(xdni))
				endif
				_interno:= _dni+dtos(date())+strtran(time(),":","")
			endif
	
			bloqueafe()
			if empty(xcomp)
				__run('php -f /srv/sistema/mawas_fe/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno+' 0 0 0'+xcir)
			else
				__run('php -f /srv/sistema/mawas_fe/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno+' '+_pvta+' '+_tipocomp_orig+' '+_nroorig+xcir)
			endif
			desbloqueafe()
	
			xfactura:= ""
	
			//esperar respuesta
			_arch:= "/srv/sistema/mawas_fe/"+_interno+".fe"
			while !file(_arch)
			enddo
			inkey(1)
			//leer respuesta
	
			_ferta:= memoread(_arch)
			_resultado:= leerfe(_ferta,"Resultado")
			_code:= leerfe(_ferta,"Code")
			_msg:= leerfe(_ferta,"Msg")
	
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
				
					if !empty(xcomp)
						_rec:= lower(_letra+_pvta+"-"+strzero(val(_CbteDesde),8))
					else
						_rec:= _letra+_pvta+"-"+strzero(val(_CbteDesde),8)
					endif
	
					buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
					buff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
					buff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
					buff += "$qnro = "+alltrim(str(val(_cbtedesde)))+";"+rc //numero
					buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
					buff += "$qcont = "+_tipodoc+";"+rc

	
					buff += "$recibo = '"+_rec+"';"+rc
					buff += "$codbar = '"+_codbar+"';"+rc
					buff += "$cae = '"+_cae+"';"+rc
					buff += "$vtocae = '"+_caefchvto+"';"+rc
	
					if !empty(xcomp)
						_ref:= librocta->ref
						_nomb:= librocta->nombre
						xdomicilio:= librocta->domicilio
						xtd:= librocta->td
						_tc:= librocta->tc
					else
						_ref:= "FACVS"
						_nomb:= xnombre
						if xPE==1
							xtd:= "2"
						else
							xtd:= "C"
						endif
						_tc:= xtc
					endif
	
					librocta->(ndbappend())
					librocta->REF:= _ref
					librocta->COMPROB:= xcomp
					librocta->id:= 0
					librocta->fecha:= ctod(left(_FchProceso,10))
					librocta->hora:= substr(_FchPRoceso,12)
					if !empty(xcomp)
						librocta->tipo:= "C"
					else
						librocta->tipo:= "F"
					endif
					librocta->factura:= _rec
					librocta->imputadoa:= xcomp
					librocta->letra:= _letra
					librocta->nombre:= _nomb
					librocta->cuit:= _dni
					librocta->tc:= _tc //I insc M monto C cf E exento
					librocta->td:= xtd //C cuit 2 dni
					librocta->domicilio:= xDomicilio
					if !empty(xcomp)
						librocta->neto0:= _texento*-1
						librocta->neto21:= _tneto*-1
						librocta->iva21:= _tiva*-1
					else
						librocta->neto0:= _texento
						librocta->neto21:= _tneto
						librocta->iva21:= _tiva
					endif
					librocta->cae:= _cae
					librocta->caevto:= _caefchvto
					librocta->fechaproc:= _FchProceso
					librocta->codbar:= _codbar
					librocta->(dbunlock())
					librocta->(dbcommit())
					rta:= .t.
				else
					Error(_resultado,_code,_msg)
				endif
			else
				Error("No se pudo facturar")
			endif
	
			buff += "?>"
	
			if empty(_rec)
				fh:= fcreate('/srv/sistema/mawas_fe/'+dtos(date())+strtran(time(),":","")+'.php')
			else
				ferase('/srv/sistema/mawas_fe/'+alltrim(_rec)+'.php')
				fh:= fcreate('/srv/sistema/mawas_fe/'+alltrim(_rec)+'.php')
			endif
			fwrite(fh,buff)
			fclose(fh)
	
			if rta
				__run('php -f /srv/sistema/mawas_fe/recibo.php '+alltrim(_rec)+'.php')
				__run('lp -d '+pFactE+' -n 1 -t '+alltrim(_rec)+' /srv/sistema/mawas_fe/'+alltrim(_rec)+'.pdf')
				Error("Buscar "+_rec+" en...",pFactE)
			endif
	
			//fin webservice
		else
			exit
		endif
	enddo
	restore screen from scr
	return rta
	

function nota_credito_if(__fiscal,__nota,__nc)
local cmd 
local rta
local scr:= saveScreen()
local xcomp:= space(14)
local xnota:= space(50)
local xneto:= 0
local xexento:= 0
LOCAL xtotal:= 0
local rc:= chr(10)
local buff:= "<?php"+rc

if __fiscal==nil
    if !n_Login()
		return
    endif
    if !Autorizado({"SUPER","SUPLENTE"})
		Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
		return
    endif
endif
while .t.

    if __fiscal==nil
        nRecu(5,5,11,70)                        
		@ 6,6 Say "Comprob:" Get xComp Picture "!9999-99999999" valid !empty(xComp) .and. librovta->(cmpreturn(xcomp,,1,.f.))
        @ 7,6 Say "Neto Gravado (sin iva):" Get xNeto Picture "9999999.99" valid xneto>=0 when {|| xneto:= round(librovta->neto21,2),.t.}
		@ 8,6 Say "Neto Exento:" Get xExento Picture "9999999.99" valid xexento>=0 when {|| xexento:= round(librovta->neto0,2),.t.}
        @ 9,6 Say "Total:" Get xTotal Picture "9999999.99" when {|| xtotal:= round((xneto*1.21)+xexento,2),.f.}
		@10,6 Say "Nota Explicativa:" Get xNota Picture "@!"
        read
		if lastkey()==27
	    	exit
        endif
    else
		xComp:= __fiscal
		if librovta->(cmpreturn(xcomp,,1,.f.))
    	    xneto:= round(librovta->neto21,2)
	    	xExento:= round(librovta->neto0,2)
    	    xTotal:= round((xneto*1.21)+xexento,2)
	    	xNota:= __nota
		else
	    	error(__fiscal,"No encontrado")
	    	exit
		endif
    endif

    buff:= "<?php"+rc

    if xtotal>0 
		if __fiscal==nil
    	    xopc:= confirm("Confirma nota de credito",{"No","Si"})
	    	if val(substr(xcomp,2,4))>7 .and. xopc==2
				xopc:= 3
	    	endif
		else
	    	xopc:= 2
	    	if val(substr(xcomp,2,4))>7
				xopc:= 3
	    	endif
		endif
    else
		xopc:= 1
    endif
    if xopc==2
		cmd:= ""

		cmd+= ifcmd({"b",alltrim(librovta->nombre),alltrim(librovta->cuit),librovta->tc,librovta->td,alltrim(librovta->Domicilio)})
		//es nota de credito
		xletra:= left(xcomp,1)

		cmd+= ifcmd({chr(147),"1",xcomp})

		cmd+= ifcmd({"�",if(xletra=="A","R","S"),"S",""})
	
		cmd+= ifcmd({"A",alltrim(xnota),"0"})

		if xneto>0
	    	cmd+= ifcmd({"B","MONTO GRAVADO:","1.000",alltrim(str(xneto,12,2)),"21.00","M","0.00","0","B"})
		endif
		if xexento>0
	    	cmd+= ifcmd({"B","MONTO EXENTO:","1.000",alltrim(str(xexento,12,2)),"0.00","M","0.00","0","B"})
		endif
		cmd+= ifcmd({"�","3"})

		xfactura:= ""
		rta:= sndcmd(cmd,"NC",xcomp,@xfactura)

    endif
    if xopc==3

		xletra:= left(xcomp,1)

		buff += "$dni = '"+alltrim(librovta->cuit)+"';"+rc

		buff += '$nombre = "'+alltrim(librovta->nombre)+'";'+rc

		buff += '$domicilio = "'+alltrim(librovta->domicilio)+'";'+rc

		buff += "$fecha = '"+dtoc(date())+"';"+rc

		buff += "$tipo = 'NOTA CREDITO';"+rc

		buff += "$recibo2 = '"+xcomp+"';"+rc

		buff += "$nota = '"+alltrim(xnota)+"';"+rc

		buff += "$esnc = 'SI';"+rc

		buff += "$total = '$"+alltrim(str(xtotal,16,2))+"';"+rc

		r1:= r2:= r3:= ""
		GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
		buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
		buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
		buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc

		_tneto:= round(xneto,2)

		_tiva:= round(_tneto*.21,2)

		_texento:= xtotal-(_tneto+_tiva)

		buff += "$neto = '"+str(_tneto,15,2)+"';"+rc
		buff += "$iva = '"+str(_tiva,15,2)+"';"+rc
		buff += "$exento = '"+str(_texento,15,2)+"';"+rc

		_letra:= xletra
		_cuit:= '30694291674'
		_pvta:= substr(xcomp,2,4) // '0011' //cotiza
		_nroorig:= substr(xcomp,7,8) // '0011' //cotiza
		if xletra=="A"
			_tipocomp:= '03'
			_tipocomp_orig:= '01'
		else
			_tipocomp:= '08'
			_tipocomp_orig:= '06'
		endif
		_dni:= alltrim(librovta->cuit)
		if librovta->td=="C"
			_tipodoc:= '80' //cuit
		else
			_tipodoc:= '96' //dni
		endif

		_interno:= alltrim(xcomp)+"NC"

		
		bloqueafe()
		__run('php -f /srv/sistema/fe/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno+' '+_pvta+' '+_tipocomp_orig+' '+_nroorig)
		desbloqueafe()

		xfactura:= ""

		//esperar respuesta
		_arch:= "/srv/sistema/fe/"+_interno+".fe"
		while !file(_arch)
		enddo
		inkey(1)
		//leer respuesta

		_ferta:= memoread(_arch)
		_resultado:= leerfe(_ferta,"Resultado")
		_code:= leerfe(_ferta,"Code")
		_msg:= leerfe(_ferta,"Msg")

		rta:= .f.

		_rec:= ''
		if _resultado<>nil
	    	if _resultado=="A"
				_Cuit:= leerfe(_ferta,"Cuit")
				_CAE:= leerfe(_ferta,"CAE")
				_CAEFchVto:= leerfe(_ferta,"CAEFchVto")
				_FchProceso:= leerfe(_ferta,"FchProceso")
				_FchProceso:= substr(_FchProceso,7,2)+"/"+substr(_FchProceso,5,2)+"/"+substr(_FchProceso,1,4)+" "+substr(_FchProceso,9,2)+":"+substr(_FchProceso,11,2)+":"+substr(_FchProceso,13,2)
		
				_Fch:= substr(_FchProceso,1,4)+"-"+substr(_FchProceso,5,2)+"-"+substr(_FchProceso,7,2)

				_CbteDesde:= leerfe(_ferta,"CbteDesde")
		
				buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
				buff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
				buff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
				buff += "$qnro = "+alltrim(str(val(_cbtedesde)))+";"+rc //numero
				buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
				buff += "$qcont = "+_tipodoc+";"+rc

				_codbar:= codbar(_cuit,_tipocomp,_pvta,_cae,_caefchvto)
				_rec:= lower(_letra+_pvta+"-"+strzero(val(_CbteDesde),8))
				__nc:= _rec
				buff += "$recibo = '"+_rec+"';"+rc
				buff += "$codbar = '"+_codbar+"';"+rc
				buff += "$cae = '"+_cae+"';"+rc
				buff += "$vtocae = '"+_caefchvto+"';"+rc
		
				_ref:= librovta->ref
				_nomb:= librovta->nombre
				xdomicilio:= librovta->domicilio
				xtd:= librovta->td
				_tc:= librovta->tc

				librovta->(ndbappend())
				librovta->REF:= _ref
				librovta->COMPROB:= xcomp
				librovta->id:= 0
				librovta->fecha:= ctod(left(_FchProceso,10))
				librovta->hora:= substr(_FchPRoceso,12)
				librovta->tipo:= "C"
				librovta->factura:= _rec
				librovta->imputadoa:= xcomp
				librovta->letra:= _letra
				librovta->nombre:= _nomb
				librovta->cuit:= _dni
				librovta->tc:= _tc //I insc M monto C cf E exento
				librovta->td:= xtd //C cuit 2 dni
				librovta->domicilio:= xDomicilio
				librovta->neto0:= _texento*-1
				librovta->neto21:= _tneto*-1
				librovta->iva21:= _tiva*-1
				librovta->cae:= _cae
				librovta->caevto:= _caefchvto
				librovta->fechaproc:= _FchProceso
				librovta->codbar:= _codbar
				librovta->(dbunlock())
				librovta->(dbcommit())
				rta:= .t.
		    else
				Error(_resultado,_code,_msg)
		    endif
		else
	    	Error("No se pudo facturar")
		endif

		buff += "?>"

		if empty(_rec)
	    	fh:= fcreate('/srv/sistema/fe/'+dtos(date())+strtran(time(),":","")+'.php')
		else
		    ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
	    	fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
		endif
		fwrite(fh,buff)
		fclose(fh)

		if rta
			__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')
	    	__run('lp -d '+pFactE+' -n 1 -t '+alltrim(_rec)+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
	    	Error("Buscar la nota de credito en la impresora",pFactE)
		endif
    endif
    if __fiscal<>nil
		exit
    endif
enddo
restore screen from scr
return rta

function nota_credito_descuento_if(xcod,xcred)
local cmd 
local rta
local scr:= saveScreen()
local xnota:= space(50)
local xDescuento:= 0

if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
    Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
    return
endif

while .t.

    nRecu(5,5,8,70)
    @ 6,6 Say "Descuento:" Get xDescuento Picture "9999999.99" valid xDescuento>0 
    @ 7,6 Say "Nota Explicativa:" Get xNota Picture "@!" valid !empty(xnota)
    read
    if lastkey()==27
	exit
    endif
    if  confirm("Confirma nota de credito",{"No","Si"})==2
	cmd:= ""

	mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
	cmd+= ifcmd({"b",alltrim(mae_cli->nombre),alltrim(str(mae_cred->codsolic)),"C","2",alltrim(mae_cli->Domicilio)})

	//es nota de credito
	xletra:= "B"

	cmd+= ifcmd({chr(147),"1",alltrim(xcod)+"-"+alltrim(str(xcred))})

	cmd+= ifcmd({"�",if(xletra=="A","R","S"),"S",""})
	
	if !empty(xnota)
	    cmd+= ifcmd({"A",alltrim(xnota),"0"})
	endif

	cmd+= ifcmd({"B","DESCUENTO:","1.000",alltrim(str(xdescuento,12,2)),"21.00","M","0.00","0","T"})

	cmd+= ifcmd({"�","2"})

	xfactura:= ""
	rta:= sndcmd(cmd,"NCD",alltrim(xcod)+"-"+alltrim(str(xcred)),@xfactura)

	if !empty(xfactura)
	    //grabo la nota de credito
	    //grabar en cta_cte
	    //y en impupago
	    //y en rec_fac
	    rec_fac->(ndbappend())
	    rec_fac->codop:= xcod
	    rec_fac->nrocred:= xcred
	    rec_fac->recibo:= ""
	    rec_fac->fecha:= date()
	    rec_fac->userid:= n_userid()
	    rec_fac->ctrldesc:= xdescuento
	    rec_fac->fiscal:= xfactura
	    
	    cta_cte->(ndbappend())
	    //grabar el punitorio de la cuota
	    //y grabar el descuento
	    //y si sobra el descuento sigue en la cuota siguiente
	    
	else
	    //error 
	    Error("Nota de credito no grabada")
	endif

    endif
enddo
restore screen from scr
return rta


function sndcmd(cmd,xref,xcomp,xfactura,xneto0,xneto105,xneto21,xiva105,xiva21)
local arch
local rta:= {}
local buff
local ca:= select()
local fh
if left(cmd,1)<>"*"
    bloqueaif(xcomp)
endif
arch:= "/srv/sistema/spooler/"+dtos(date())+time()
cmd:= left(cmd,len(cmd)-1)
fh:= fCreate(arch+".txt")
fWrite(fh,cmd)
fClose(fh)
__run("./sndcmd -t "+_ip_hasar+" "+arch+".txt > "+arch+".rta")
if left(cmd,1)<>"*"
    desbloqueaif()
endif
buff:= memoread(arch+".rta")
rta:= leer_if(buff,xref,xcomp,@xfactura,@xneto0,@xneto105,@xneto21,@xiva105,@xiva21,if(left(cmd,1)=="*",3,nil))
ferase(arch+".txt")
ferase(arch+".rta")
select (ca)
return rta

procedure opendbf_if()
if select('impfis')==0
    use /srv/sistema/impfis shared new
endif
if select('librovta')==0
    use /srv/sistema/librovta index librovt1,librovt2 shared new
endif
if select('cierre')==0
    use /srv/sistema/cierre shared new
endif
return

function leer_if(buff,xref,xcomp,xfactura,xneto0,xneto105,xneto21,xiva105,xiva21,time)
local xpos
local xenvio:= ""
local envio:= ""
local xresp:= ""
local resp:= ""
local rta:= {}
local aEnvio:= {}
local aResp:= {}
local xid:= 0
local xfecha:= date()
local xhora:= time()
local xsigno:= 1
local ximputadoa:= ""
local xletra:= ""
local xtipo:= ""
local stat_abre_cierra:= 0
local aerror:= {}
opendbf_if()
ifnil(@xcomp,"")
ifnil(@xref,"")
xneto0:= xneto105:= xneto21:= xiva105:= xiva21:= 0
xpercep:= xpercep21:= 0

xfactura:= ""
xnombre:= ""
xcuit:= ""
xtc:= ""
xtd:= ""
xDomicilio:= ""

while .t.
    xpos:= at("Envio     : [",buff)
    if xpos==0
	exit
    endif
    buff:= substr(buff,xpos)
    xpos:= at("]"+chr(10),buff)
    if xpos==0
	exit
    endif
    envio:= left(buff,xpos)
    buff:= substr(buff,xpos+2)

    xpos:= at("Respuesta : [",buff)
    if xpos==0
	exit
    endif
    buff:= substr(buff,xpos)
    xpos:= at("]"+chr(10),buff)
    if xpos==0
	exit
    endif
    resp:= left(buff,xpos)
    buff:= substr(buff,xpos+2)

    xenvio:= envio
    aEnvio:= {}
    xpos:= at('[',xenvio)
    if xpos>0
	xenvio:= substr(xenvio,xpos+1)
        while .t.
	    xpos:= at("|",xenvio)
	    if xpos>0
		aAdd(aEnvio,left(xenvio,xpos-1))
	    else
		aAdd(aEnvio,left(xenvio,len(xenvio)-1))
		exit
	    endif
	    xenvio:= substr(xenvio,xpos+1)
	enddo
    endif

    xresp:= resp
    aResp:= {}
    xpos:= at('[',xresp)
    if xpos>0
	xresp:= substr(xresp,xpos+1)
        while .t.
	    xpos:= at("|",xresp)
	    if xpos>0
		aAdd(aResp,left(xresp,xpos-1))
	    else
		aAdd(aResp,left(xresp,len(xresp)-1))
		exit
	    endif
	    xresp:= substr(xresp,xpos+1)
	enddo
    endif

    envio:= strtran(envio,"Envio     : ","")
    resp:= strtran(resp,"Respuesta : ","")


    pdeta:= ""
    fdeta:= ""
    prta:= statusprinter(HexToBin(aResp[1]),@pdeta)
    frta:= statusfiscal(HexToBin(aResp[2]),@fdeta)
    
    aAdd(rta,{envio,aenvio,resp,aresp,HexToBin(aResp[1]),HexToBin(aResp[2]),prta,pdeta,frta,fdeta})

    if xid==0
	impfis->(dbgobottom())
	xid:= impfis->id+1 //??actrecurso
    endif

    impfis->(dbappend())
    impfis->id := xid
    impfis->fecha:= xfecha
    impfis->hora:= xhora
    impfis->ref:= xref
    impfis->comprob:= xcomp
    impfis->statprn:= HexToBin(aResp[1])
    impfis->statfis:= HexToBin(aResp[2])
    impfis->cmd:= substr(envio,2,1)
    impfis->param:= envio
    impfis->res:= resp


    if impfis->cmd$"@E��" //es un comando de apertura o de cierre de comprobante
			  //@E factura y el 3 y 4 son nota de credito
	if impfis->cmd$"�"
	    //es nota de credito //remito
	    if aEnvio[2]=="R"
		xtipo:= "C"
		xletra:= "A" //nota de credito A
		xsigno:= -1
	    endif
	    if aEnvio[2]=="S"
		xtipo:= "C"
		xletra:= "B" //nota de credito B
		xsigno:= -1
	    endif
	    if aEnvio[2]=="r"
		xtipo:= "R"
		xletra:= "R" //remito
	    endif
	endif
	if impfis->cmd$"@"
	    xtipo:= "F"
	    //es factura
	    if aEnvio[2]$"AaD"
		xletra:= "A" //factura recibo debito A
	    endif
	    if aEnvio[2]$"BbE"
		xletra:= "B" //factura recibo debito B
	    endif
	endif
	if len(aResp)>=3
	    if xsigno==-1
		impfis->factura := lower(aResp[3])
	    else
		impfis->factura := aResp[3]
	    endif
	    if stat_abre_cierra==0
		if xsigno==-1
		    xfactura:= lower(aResp[3])
		else
		    xfactura:= aResp[3]
		endif
	    endif
	    stat_abre_cierra++
	else
	    xfactura:= ""
	endif
    else
	impfis->factura := xfactura
    endif
    if impfis->cmd$"�"
	//imputado a...
	if len(aEnvio)>=3
	    ximputadoa:= aEnvio[3]
	    impfis->imputadoa:= aEnvio[3]
	endif
    else
	impfis->imputadoa:= ximputadoa
    endif
    if impfis->cmd$"B"
	if !empty(xfactura) .and. prta .and. frta
	    if aEnvio[9]=="T" .and. xletra=="B"
		//los montos se estan enviando con iva
		//hay que restar el iva
		do case 
		case val(aEnvio[5])==21
		    rneto:= round(val(aEnvio[3])*val(aEnvio[4])/1.21*xsigno,2)
		    xneto21+= rneto
		    xiva21+= round((val(aEnvio[3])*val(aEnvio[4])*xsigno)-rneto,2)
		case val(aEnvio[5])==10.50
		    rneto:= round(val(aEnvio[3])*val(aEnvio[4])/1.105*xsigno,2)
		    xneto105+= rneto
		    xiva105+= round((val(aEnvio[3])*val(aEnvio[4])*xsigno)-rneto,2)
		case val(aEnvio[5])==0
		    rneto:= round(val(aEnvio[3])*val(aEnvio[4])*xsigno,2)
		    xneto0+= rneto
		endcase
	    else
		rneto:= val(aEnvio[3])*val(aEnvio[4])*xsigno
		do case 
		case val(aEnvio[5])==21
		    xneto21+= rneto
		    xiva21+= rneto*.21
		case val(aEnvio[5])==10.50
		    xneto105+= rneto
		    xiva105+= rneto*.105
		case val(aEnvio[5])==0
		    xneto0+= rneto
		endcase
	    endif
	endif
    endif
    if impfis->cmd$"UT" //descuento individual 
	//descuentos 
	if !empty(xfactura) .and. prta .and. frta
	    rneto:= round(-val(aEnvio[3]),2)
	    xneto0+= rneto
	endif
    endif
    if impfis->cmd=="b"
	xnombre:= aEnvio[2]
	xcuit:= aEnvio[3]
	xtc:= aEnvio[4] //I insc, A No responsable, C consum final, M monot
			//S monot social o peq contr eventual o peq cont eventual social
			//T no categoriazado
	xtd:= aEnvio[5] //C Cuit, L Cuil, 0 LE, 1 LC, 2 DNI,3 pasaporte, 4 CI, espacio en blanco es sin calificador
	xDomicilio:= aEnvio[6] //hasta 50 caracteres
    endif
    if impfis->cmd=="`"
	if !empty(xfactura) .and. prta .and. frta
	    if aEnvio[2]=="**.**"
		xpercep+= val(aEnvio[4])
	    else
		xpercep21+= val(aEnvio[4])
	    endif
	endif
    endif
    if impfis->cmd=="9"
	//es un cierre X o Z
	if prta .and. frta
	    cierre->(dbappend())
	    cierre->id:= xid
	    cierre->fecha:= date()
	    cierre->hora:= time()
	    cierre->res:= resp
	    cierre->letra:= aEnvio[2]
	    cierre->numero:= val(aResp[3]) //7
	    cierre->dfc:= val(aResp[4]) //0
	    cierre->dnfh:= val(aResp[5]) //3 //suma las notas de credito y rto doc no fiscales homologados
	    cierre->dnf:= val(aResp[6]) //1
	    cierre->df:= val(aResp[7]) //1
	    cierre->ultb:= val(aResp[9]) //8
	    cierre->ulta:= val(aResp[10]) //22
	    cierre->ventadf:= val(aResp[11]) //890.00
	    cierre->ivadf:= val(aResp[12])  //147.00
	    cierre->nogravdf:= val(aResp[13]) //0.00
	    cierre->perdf:= val(aResp[14]) //43.00
	    cierre->ultncb:= val(aResp[16]) //3
	    cierre->ultnca:= val(aResp[17]) //0
	    cierre->creditos:= val(aResp[18]) //230.00
	    cierre->ivanc:= val(aResp[19]) //32.32
	    cierre->nogravnc:= val(aResp[20]) //3.06 monto imp int notas de credito
	    cierre->pernc:= val(aResp[21]) //0.00
	    cierre->ultrem:= val(aResp[23]) //ult rem
	    cierre->ncc:= val(aResp[24]) //0
	    cierre->dfb:= val(aResp[25]) //0
	    cierre->dfa:= val(aResp[26]) //1
	    cierre->ncb:= val(aResp[27]) //nc B
	    cierre->nca:= val(aResp[28]) //nc A
	endif
    endif
    impfis->(dbunlock())
    impfis->(dbcommit())

    error1:= ""
    error2:= ""
    if !prta
	error1:= "P|"+aResp[1]+"|"+pdeta+"|"+HexToBin(aResp[1])
    endif
    if !frta
	error2:= "F|"+aResp[2]+"|"+fdeta+"|"+HexToBin(aResp[2])
    endif
    if !prta .or. !frta
	aAdd(aerror,{envio,resp,error1,error2})
    endif
enddo

if stat_abre_cierra==2
    //grabar la factura en el libro iva
    if xsigno==-1
        xfactura:= lower(xletra)+"0007-"+xfactura
    else
        xfactura:= xletra+"0007-"+xfactura
    endif
    librovta->(ndbappend())
    librovta->id:= xid
    librovta->fecha:= xfecha
    librovta->hora:= xhora
    librovta->tipo:= xtipo
    librovta->letra:= xletra
    librovta->factura:= xfactura
    librovta->imputadoa:= ximputadoa
    librovta->nombre:= xnombre
    librovta->cuit:= xcuit
    librovta->tc:= xtc
    librovta->td:= xtd
    librovta->domicilio:= xDomicilio
    librovta->neto0:= xneto0
    librovta->neto105:= xneto105
    librovta->neto21:= xneto21
    librovta->iva105:= xiva105
    librovta->iva21:= xiva21
    librovta->percep:= xpercep
    librovta->percep21:= xpercep21
    librovta->(dbunlock())
    librovta->(dbcommit())
else
    xfactura:= ""
endif
if len(rta)==0
    saymsg({{"error de conexion","o impresora apagada"}},time)
else
    if len(aError)>0
	saymsg(aError,time)
    endif
endif
return rta

Function statusfiscal(e,deta) //segundo parametro normalemete 3000 o 0000 si viene un B020 0 B010 es error
local rta:= .t. 
deta:= ""
if substr(e,16-0,1)=="1"
    deta+= "Bit 0: Error en chequeo de memoria fiscal. "
    rta:= .f.
endif
if substr(e,16-1,1)=="1"
    deta+= "Bit 1: Error en chequeo de memoria de trabajo. "
    rta:= .f.
endif
if substr(e,16-3,1)=="1"
    deta+= "Bit 3: Comando desconocido. "
    rta:= .f.
endif
if substr(e,16-4,1)=="1"
    deta+= "Bit 4: Datos no validos en un campo. "
    rta:= .f.
endif
if substr(e,16-5,1)=="1"
    deta+= "Bit 5: Comando no valido para el estado fiscal actual. "
    rta:= .f.
endif
if substr(e,16-6,1)=="1"
    deta+= "Bit 6: Desborde total. "
    rta:= .f.
endif
if substr(e,16-7,1)=="1"
    deta+= "Bit 7: Memoria fiscal llena, bloqueada, o dada de baja. "
    rta:= .f.
endif
if substr(e,16-8,1)=="1"
    deta+= "Bit 8: Memoria fiscal a punto de llenarse. "
    rta:= .f.
endif
if substr(e,16-9,1)=="1"
    deta+= "Bit 9: Terminal fiscal certificada. "
endif
if substr(e,16-10,1)=="1"
    deta+= "Bit 10: Terminal fiscal fiscalizada. "
endif
if substr(e,16-11,1)=="1"
    deta+= "Bit 11: Error en ingreso de fecha. "
    rta:= .f.
endif
if substr(e,16-12,1)=="1"
    deta+= "Bit 12: Documento fiscal abierto. "
endif
if substr(e,16-13,1)=="1"
    deta+= "Bit 13: Documento abierto. "
endif
if substr(e,16-14,1)=="1"
    deta+= "Bit 14: STATPRN activado. "
    rta:= .f.
endif
if substr(e,16-15,1)=="1"
    deta+= "Bit 15: Bit 0 a 8 alguno esta activado. "
    rta:= .f.
endif
return rta
                                                                       //15                0
function statusprinter(e,deta) //es el primer parametro normalemte C080 [1100 0000 1000 0000]
local rta:= .t. //devuelve true si esta ok la impresora
deta:= ""
if substr(e,16-0,1)=="1"
    deta+= "Bit 0: Impresora ocupada. "
    rta:= .f.
endif
if substr(e,16-2,1)=="1"
    deta+= "Bit 2: Error de impresora. "
    rta:= .f.
endif
if substr(e,16-3,1)=="1"
    deta+= "Bit 3: Impresora offline. "
    rta:= .f.
endif
if substr(e,16-4,1)=="1"
    deta+= "Bit 4: Falta papel del diario. "
    rta:= .f.
endif
if substr(e,16-5,1)=="1"
    deta+= "Bit 5: Falta papel de ticket. "
    rta:= .f.
endif
if substr(e,16-6,1)=="1"
    deta+= "Bit 6: Buffer de impresora lleno. "
    rta:= .f.
endif
if substr(e,16-7,1)=="1"
    deta+= "Bit 7: Buffer de impresora vacio. "
endif
if substr(e,16-8,1)=="1"
    deta+= "Bit 8: Tapa de impresora abierta. "
    rta:= .f.
endif
if substr(e,16-14,1)=="1"
    deta+= "Bit 14: Cajon de dinero cerrado o ausente. "
endif
if substr(e,16-15,1)=="1"
    deta+= "Bit 15: bits 2-5, 8 y 14 alguno este activo. "
endif
return rta

Function HexToBin( cHex )
local rta:= ""
local d
local c
cHex := upper(alltrim(cHex))
for d:= 1 to len(cHex)
    c:= substr(cHex,d,1)
    if c$"0123456789ABCDEF"
	do case
	case c=="0"
	    rta+= "0000"
	case c=="1"
	    rta+= "0001"
	case c=="2"
	    rta+= "0010"
	case c=="3"
	    rta+= "0011"
	case c=="4"
	    rta+= "0100"
	case c=="5"
	    rta+= "0101"
	case c=="6"
	    rta+= "0110"
	case c=="7"
	    rta+= "0111"
	case c=="8"
	    rta+= "1000"
	case c=="9"
	    rta+= "1001"
	case c=="A"
	    rta+= "1010"
	case c=="B"
	    rta+= "1011"
	case c=="C"
	    rta+= "1100"
	case c=="D"
	    rta+= "1101"
	case c=="E"
	    rta+= "1110"
	case c=="F"
	    rta+= "1111"
	endcase
    else
	rta:= ""
	exit
    endif
endfor
return rta

/*
function codbar(_cuit,_tc,_pv,_cae,_vto)
local _codvar:= _cuit+_tc+_pv+_cae+_vto
local x
local espar:= .f.
local sumapar:= 0
local sumaimpar:= 0
local suma:= 0
if len(_codvar)<>39
    return "error"
endif
for x:= 1 to len(_codvar)
    if espar
    sumapar+= val(substr(_codvar,x,1))
    else
    sumaimpar+= val(substr(_codvar,x,1))
    endif
    espar:= !espar
endfor
sumaimpar:= sumaimpar * 3
suma:= val(right(alltrim(str(sumaimpar+sumapar)),1))
if suma==0
    _codvar:= _codvar+"0"
else
    _codvar:= _codvar+str(10-suma,1)
endif
return _codvar
*/

/*
Function LeerFE(buff,campo)
local rta:= nil
local xpos
local subbuff:= ""
xpos:= at("["+campo+"] =>",buff)
if xpos>0
    subbuff:= substr(buff,xpos+6+len(campo))
    xpos:= at(chr(10),subbuff)
    if xpos>0
	rta:= left(subbuff,xpos-1)
    else
	rta:= subbuff
    endif
endif
Return rta
*/
