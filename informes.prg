#include "print.ch"
#include "inkey.ch"

function lsttiras()
local xFec1:= xFec2:= date()
while .t.
	nRecu(5,5,8,40)
	@ 6,6 Say "Desde:" Get xFec1 valid !empty(xFec1)
	@ 7,6 Say "Haste:" Get xFec2 valid xFec2>=xFec1
	read
	if lastkey()==27
		exit
	endif
	select tiras
	set filter to fecha>=xfec1 .and. fecha<=xfec2
	dbgotop()
	col:= 1
	fila:= 1
	aTira:= {}
	pagina:= {}
	xvaleid:= 0
	while !eof()
		if cab
			if len(aTira)>0
				if xvaleid==0
					PrintTira(@pagina,aTira,@fila,@col)
				endif
			endif
			if left(reng,6)=="VALE N"
				xvaleid:= val(substr(reng,10,10))
				if movvales->(dbseek(xvaleid,.f.))
					if empty(movvales->fecrend)
						xvaleid:= 0 //si no esta rendido se publica la tira
					else
						if movvales->fecrend>tiras->fecha
							//se rindio dias despues de la fecha de emision
							//se publica
							xvaleid:= 0
						else
							//se rindio el mismo dia que se publico...
							//no se publica
						endif
					endif
				else
					//no esta mas en los vales
					//no se publica
				endif
			else
				xvaleid:= 0
			endif
			//inicia la tira
			aTira:= {}
			aAdd(aTira,left(reng,32))
		else
			aAdd(aTira,left(reng,32))
		endif
		dbskip()
	enddo
	if len(aTira)>0
		if xvaleid==0
			PrintTira(@pagina,aTira,@fila,@col)
		endif
	endif
	startprn()
	? "Tiras Periodo",xFec1,xFec2
	setcomp(.t.)
	for r:= 1 to len(pagina)
		? pagina[r]
	endfor
	setcomp(.f.)
	eject
	endprn()
enddo
return

function PrintTira(pagina,aTira,fila,col)
for r:= 1 to len(aTira)+1
	while len(pagina)<fila+r-1
		aAdd(Pagina,space(33*(col-1)))
	enddo
	pagina[fila+r-1]:= padr(pagina[fila+r-1],33*(col-1))
	do case
	case r==1
		xm:= "/"
	case len(aTira)+1==r
		xm:= "\"
	otherwise
		xm:= "|"
	endcase
	if r>len(aTira)
		pagina[fila+r-1]+= xm+replicate("-",32)
	else
		pagina[fila+r-1]+= xm+aTira[r]
	endif
endfor
col++
if col==5
	fila:= len(pagina)+1
	col:= 1
endif
return

function leerfiltro(filtro)
local rta:= ""
local buff:= MemoRead(alltrim(filtro))
local xpos
local aRta:= {}
while .t.
   xpos:= at("<var>",buff)
   if xpos==0
      exit
   endif
   buff:= substr(buff,xpos+5)
   xpos:= at("</var><val>",buff)
   if xpos==0
      exit
   endif
   var:= left(buff,xpos-1)
   buff:= substr(buff,xpos+6+5)
   if xpos==0
      exit
   endif
   xpos:= at("</val>",buff)
   if xpos==0
      exit
   endif
   val:= left(buff,xpos-1)
   buff:= substr(buff,xpos+6)
   if var!='rec'
      if !empty(val)
         rta+= alltrim(var)+": "+alltrim(val)+" | "
         if len(rta)>60
            aAdd(aRta,rta)
            rta:= ""
         endif
      endif
   endif
enddo
if len(rta)>0
   aAdd(aRta,rta)
   rta:= ""
endif
return aRta

Procedure EstMailing()
xfec1:= xfec2:= mydate()
while .t.
	nrecu(5,5,10,70)
	@ 6,6 Say "Desde:" Get xfec1
	@ 7,6 Say "Hasta:" Get xfec2 valid xfec2>=xfec1
	Read
	if lastkey()==27
		exit
   endif
   aError:= {}
   aimg:= {}
	aResu:= {}
	ctrlcart->(dbsetorder(1))
	ctrlcart->(dbseek(dtos(xfec1),.t.))
	while ctrlcart->(!eof() .and. fecha<=xfec2)
		if alltrim(ctrlcart->adj)=="MAILING"
			xpos:= ascan(aResu,{|x| x[1]==ctrlcart->tipocart .and. x[2]==ctrlcart->fecha .and. x[4]==ctrlcart->imagen .and. x[6]==ctrlcart->filtro})
			if xpos==0
            aAdd(aResu,{ctrlcart->tipocart,ctrlcart->fecha,0,ctrlcart->imagen,ctrlcart->tema,ctrlcart->filtro,0,0})
            if !empty(ctrlcart->imagen)
               if aScan(aimg,alltrim(ctrlcart->imagen))==0
                  aAdd(aimg,alltrim(ctrlcart->imagen))
               endif
            endif
				xpos:= len(aResu)
			endif
			aResu[xpos,3]++
         if "mail enviado ok"$alltrim(ctrlcart->respuesta)
			   aResu[xpos,7]++
         else
            if !empty(ctrlcart->respuesta)
               aResu[xpos,8]++
               aAdd(aError,{xpos,ctrlcart->(recno())})
            endif
         endif
		endif
		ctrlcart->(dbskip())
	enddo
	startprn(,1)
	? "Resumen de mailing, periodo:",xfec1,xfec2
	for xpos:= 1 to len(aResu)
      ? aResu[xpos,1],aResu[xpos,2],"(",aResu[xpos,3],aResu[xpos,7],aResu[xpos,8],")",aResu[xpos,4],aResu[xpos,5]
      if !empty(aResu[xpos,6])
         aRta:= leerfiltro(aResu[xpos,6])
         for xx:= 1 to len(aRta)
            if xx==1
               ? "*** Filtro:"
            else
               ? "***        "
            endif
            ?? aRta[xx]
         endfor
         ?
      endif
      for e:= 1 to len(aError)
         if aError[e,1]==xpos
            ctrlcart->(dbgoto(aError[e,2]))
            ? ctrlcart->dni,ctrlcart->email,hb_Translate(ctrlcart->respuesta,"UTF8","cp850")
         endif
      end for
	end for
   endprn()
   if !empty(aImg)
      while .t.
         xpos:= confirm("Ver",aImg)
         if xpos>0
            __run("firefox http://localhost/phpmailer/contador/"+aImg[xpos])
         else
            exit
         endif
      enddo
   endif
enddo
Return

Procedure Caja2()

if !n_Login()
	Return
endif
if !Autorizado("EXTRASUP")
	Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	Return
endif


xfecha1:= date()
xfecha2:= date()
xmodo:= "V"

while .t.

	nRecu(5,5,10,70)
	@ 6,6 Say "Fecha Desde:" get xfecha1
	@ 7,6 Say "      Hasta:" get xfecha2 valid xfecha2>=xfecha1
	@ 8,6 Say "Fecha [C]arga/[V]encim:" get xmodo Picture "!" valid xmodo$"CV" //V tengo que mostrar todo lo que vence en estas fecha
																			   //C tengo que mostrar todo lo que se cargo en estas fechas
	read
	if lastkey()==27
		exit
	endif

	StartPrn(,1)
	aOrden:= {}
	select opago
	dbsetorder(2) //dtos(fecha)+str(id)
	set filter to codint==9 .and. !anulada .and. !empty(fecegr)
	dbgotop()
	while !eof()
		_tot_op:= efectivo+chterc+chprop+recgas

		select cambioch
		locate for nroop==opago->id .and. !anulada
		xok:= found()

		select opago
		if xok
			xok2:= .f.
			if xmodo=="C"
				if fecha>=xfecha1 .and. fecha<=xfecha2
					//ingreso en el periodo
					xok2:= .t.
				endif
			endif
			if xmodo=="V"
				if cambioch->fecha>=xfecha1 .and. cambioch->fecha<=xfecha2
					//egreso en el periodo
					xok2:= .t.
				endif
			endif
			if xok2
				aadd(aOrden,{opago->id,cambioch->fecha,opago->fecha,cambioch->compr,_tot_op,cambioch->fiscal,cambioch->nombre})
			endif
		endif
		dbskip()
	enddo
	if xmodo=="C"
		aOrden:= asort(aOrden,,,{|x,y| dtos(x[3])+str(x[1],10)<dtos(y[3])+str(y[1],10)})
	else
		aOrden:= asort(aOrden,,,{|x,y| dtos(x[2])+str(x[1],10)<dtos(y[2])+str(y[1],10)})
	endif
	? "Listado de Mutuos:",xfecha1,xfecha2,if(xmodo=="V","Venc","Carga"),"   Emitido el",date()
	? 
	setcomp(.t.)
	? "    Nro OP Fec.Ing.  Vencim.           Monto Mutuo           Factura        Cliente"
	setcomp(.f.)
	// 1234567890 12/12/12 12/12/12 123456789012345 123456789012345 12345-12345678 
	 //12345678901234567890123456789012345678901234567890123456789012345678901234567890							
	_monto1:= 0
	_monto2:= 0
	for o:= 1 to len(aOrden)
		setcomp(.t.)
		? str(aOrden[o,1],10),aOrden[o,3],aOrden[o,2]
		?? "",str(aOrden[o,5],15,2)
		?? "",aOrden[o,4],aOrden[o,6],alltrim(aOrden[o,7])
		setcomp(.f.)
		_monto1+= aOrden[o,5]
		if !empty(aOrden[o,6])
			//facturado
			_monto2+= aOrden[o,5]
		endif
	endfor
	? "Total Mutuos:",alltrim(str(_monto1,15,2)),"Facturado:",alltrim(str(_monto2,15,2)),"Saldo:",alltrim(str(_monto1-_monto2,15,2))
	eject
	Endprn()
enddo
Return


Procedure Caja2vie()

if !n_Login()
	Return
endif
if !Autorizado("EXTRASUP")
	Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	Return
endif


xfecha1:= date()
xfecha2:= date()

while .t.

	nRecu(5,5,10,70)
	@ 6,6 Say "Fecha Desde:" get xfecha1
	@ 7,6 Say "      Hasta:" get xfecha2 valid xfecha2>=xfecha1
	read
	if lastkey()==27
		exit
	endif

	xord:= confirm("Ordenado por:",{"Fecha Ingreso","Vencimiento","Ord.Pag."})

	StartPrn()
	aOrden:= {}
	select opago
	dbsetorder(2) //dtos(fecha)+str(id)
	set filter to codint==9 .and. !anulada .and. !empty(fecegr)
	dbgotop()
	while !eof()
		_tot_op:= efectivo+chterc+chprop+recgas

		select cambioch
		locate for nroop==opago->id .and. !anulada
		xok:= found()

		select opago
		if xok
			xingreso:= .f.
			xegreso:= .f.
			if fecha>=xfecha1 .and. fecha<=xfecha2
				//ingreso en el periodo
				xingreso:= .t.
			endif
			if cambioch->fecha>=xfecha1 .and. cambioch->fecha<=xfecha2
				//egreso en el periodo
				xegreso:= .t.
			endif
			if xingreso
				aadd(aOrden,{opago->id,opago->fecha,opago->fecha,cambioch->fecha,_tot_op,"I",cambioch->compr,cambioch->nombre})
			endif
			if xegreso
				aadd(aOrden,{opago->id,cambioch->fecha,opago->fecha,cambioch->fecha,_tot_op,"E",cambioch->fiscal,cambioch->nombre})
			endif
		endif
		dbskip()
	Enddo
	if xord<=1
		aOrden:= asort(aOrden,,,{|x,y| dtos(x[2])+str(x[1],10)<dtos(y[2])+str(y[1],10)})
	else
		if xord==2
			aOrden:= asort(aOrden,,,{|x,y| dtos(x[4])+str(x[1],10)<dtos(y[4])+str(y[1],10)})
		else
			aOrden:= asort(aOrden,,,{|x,y| str(x[1],10)<str(y[1],10)})
		endif
	endif
	? "Listado de Mutuos:",xfecha1,xfecha2,"   Emitido el",date()
	?
	setcomp(.t.)
	? "    Nro OP Fec.Ing.  Vencim.        Ingresos  Egresos           Saldo Factura/Mutuo   Cliente"
	setcomp(.f.)
	// 1234567890 12/12/12 12/12/12 123456789012345 123SI123 123456789012345 12345-12345678
									
	_saldo:= 0
	for o:= 1 to len(aOrden)
		xsigno:= 1
		if aOrden[o,6]=="E"
			xsigno:= -1
		endif
		setcomp(.t.)
		? str(aOrden[o,1],10),aOrden[o,3],aOrden[o,4]
		if aOrden[o,6]=="E"
			?? "          ",str(xsigno*aOrden[o,5],15,2)
			_saldo-= aOrden[o,5]
		else
			?? "",str(xsigno*aOrden[o,5],15,2)+"          "
			_saldo+= aOrden[o,5]
		endif
		?? str(_saldo,15,2),aOrden[o,7],alltrim(aOrden[o,8])
		setcomp(.f.)
	endfor
	eject
	Endprn()
enddo
Return

Procedure ProyecTar()


Procedure CuponesxComercio_2017()
local i
local h
local atitu
h:= 1
aTitu:= {}
startprn()
Select cupones
set filter to year(fecalt)==2017
dbgotop()
while !eof()
    xpos:= ascan(aTitu,{|x| x[1]==comercio})
    if xpos==0
	aAdd(aTitu,{comercio,0})
	xpos:= len(aTitu)
    endif
    aTitu[xpos,2]++
    dbskip()
enddo

aTitu:= aSort(aTitu,,,{|x,y| x[1]<y[1]})

select comercio
dbsetorder(1)
For i:= 1 to len(aTitu)
    if comercio->(cmpreturn(aTitu[i,1],,1,.f.))
	if h==1 .or. prow()>60
	    if h>1
		eject()
	    endif
	    ? "Comercios con cupones 2017.    Hoja",str(h++,3)
	    ? "COMER NOMBRE                         CUPONES"
	     //12345 123456789012345678901234567890 1234567"
	endif
	? comercio,nombre,str(aTitu[i,2],7)
    endif
endfor
eject
endprn()
Return

Procedure InfoTarjetaOpera2017()
//personas que operaron en el 2017 que no estan en legales y que no tienen tarjeta vigente
h:= 1
startprn()
select tarjetas
dbsetorder(2)
set filter to venc<=lstday(date())
dbgotop()
while !Eof()
    if !en_ajt(tarjetas->titular) .and. tarjetas->titular==tarjetas->dni .and. opero2017(tarjetas->titular)
	if h==1 .or. prow()>60
	    if h>1
		eject()
	    endif
	    ? "Tarjetas Titulares Vencidas al 31/12/2017 con operaciones en 2017  Hoja",str(h++,3)
	endif
	setcomp(.t.)
	? dni,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),mae_cli->telefono,mae_cli->celular,alltrim(mae_Cli->email)
	setcomp(.f.)
    endif
    dbskip()
enddo
eject
endprn()
Return

function opero2017(xtitu)
liquida->(dbsetorder(2)) //str(titular)+str(ano)+str(mes)
if liquida->(dbseek(str(xtitu,8),.f.,.t.))
    return liquida->ano>=2017
endif
return .f.

Procedure InfoTarjetaActivas()
//personas que tienen tarjeta vigente
h:= 1
startprn()
select tarjetas
dbsetorder(2)
set filter to venc>lstday(date())
dbgotop()
while !Eof()
    if !en_ajt(tarjetas->titular) .and. tarjetas->titular==tarjetas->dni
	if h==1 .or. prow()>60
	    if h>1
		eject()
	    endif
	    ? "Tarjetas Titulares Vigentes Activas al 01/01/2018   Hoja",str(h++,3)
	endif
	setcomp(.t.)
	? dni,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),mae_cli->telefono,mae_cli->celular,alltrim(mae_Cli->email)
	setcomp(.f.)
    endif
    dbskip()
enddo
eject
endprn()
Return

Procedure info2Creditosomas()
startprn(,1)
adni:= {}
select mae_cred
set order to 1
set filter to cuotadeu>0 .and. !propio$nopropio
dbgotop()
while !eof()
    xpos:= ascan(adni,{|x| x[1]==codsolic})
    if xpos==0
	aAdd(adni,{codsolic,1})
    else
	adni[xpos,2]++
    endif
    if codgara>0 .and. codgara<>codsolic
	xpos:= ascan(adni,{|x| x[1]==codgara})
	if xpos==0
	    aAdd(adni,{codgara,1})
	else
	    adni[xpos,2]++
        endif
    endif
    dbskip()
enddo
for i:= 1 to len(adni)
    if adni[i,2]>1
	? adni[i,1],mae_cli->(cmpreturn(adni[i,1],{|| nombre},1,.f.)),adni[i,2]
    endif
endfor
endprn()
Return

********************************
* Listado de Saldos de Tarjetas
********************************
Procedure est_tarjetas()
    if !n_Login()
	Return
    endif
    if !Autorizado("EXTRASUP")
	Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	Return
    endif
    //tomo el archivo de cuentas corrientes
    //tomo el archivo de cupones
    //tomo el archivo de imputaciones de pago
    //y con eso armo la estadistica
    aC:= {}
    t:= chr(9)

    aSaldos:= {}
    lf:= ctod("")
    lfc:= ctod("")
    cierres->(dbsetorder(2)) //feccierre
    imputarj->(dbsetorder(1)) //ordenado por titular
    imputarj->(dbgotop())
    while imputarj->(!eof())
	xtitu:= imputarj->titular
	@ 5,5 SAY STR(XTITU,8)
	apagosp:= 0
	apagosd:= 0
	epagosp:= 0
	epagosd:= 0
	pagosext:= 0
	pagosjud:= 0
	aGrilla:= {}
	while imputarj->(!eof() .and. titular==xtitu) 
	    if imputarj->moneda=="D"
		xmoneda:= "D"
	    else
	        xmoneda:= "P"
	    endif
	    if imputarj->codint==1
		//cupon
		xpos:= aScan(aGrilla,{|x| x[1]==imputarj->venc .and. x[2]==xmoneda})
		if xpos==0             //  1         2   3 4 5 6 7 8 9 1011121314
		    aAdd(aGrilla,{imputarj->venc,xmoneda,0,0,0,0,0,0,0,0,0,0,0,0})
		                       //1 periodo
				       //2 moneda
				       //3 monto cuota cupones
				       //4 pagos en activos
				       //5 pendiente en activos
				       //6 pasado a extrajud
				       //7 pagos en extrajud
				       //8 pendiente en extrajud
				       //9 pasado a incobrable
				       //10 cobrado en incobrable
				       //11 pendiente en incobrable
				       //12 pasado a legales
				       //13 cobros en legales
				       //14 saldo en abog
		    xpos:= len(aGrilla)
		endif
		aGrilla[xpos,3]+= imputarj->(capital+interes)
	    endif
	    if imputarj->codint==2
		//pago
		if imputarj->moneda=="D"
		    if left(imputarj->recibo,2)$"^B3^B5^"
			epagosd+= -imputarj->(capital+interes)
		    else
			apagosd+= -imputarj->(capital+interes)
		    endif
		else
		    if left(imputarj->recibo,2)$"^B3^B5^"
			epagosp+= -imputarj->(capital+interes)
		    else
			apagosp+= -imputarj->(capital+interes)
		    endif
		endif
	    endif
	    imputarj->(dbskip())
	enddo
	xpagos:= apagosp
	if xpagos>0
	    for i:= 1 to len(aGrilla)
		if xpagos<=0
		    exit
		endif
		if aGrilla[i,2]=="P"
		    if xpagos>=aGrilla[i,3]-aGrilla[i,4]
			ximpu:= aGrilla[i,3]-aGrilla[i,4]
			xpagos-= ximpu
			aGrilla[i,4]+= ximpu
		    else
			ximpu:= xpagos
			xpagos:= 0
			aGrilla[i,4]+= ximpu
		    endif
		endif
	    endfor
	endif
	xpagos:= apagosd
	if xpagos>0
	    for i:= 1 to len(aGrilla)
		if xpagos<=0
		    exit
		endif
		if aGrilla[i,2]=="D"
		    if xpagos>=aGrilla[i,3]-aGrilla[i,4]
			ximpu:= aGrilla[i,3]-aGrilla[i,4]
			xpagos-= ximpu
			aGrilla[i,4]+= ximpu
		    else
			ximpu:= xpagos
			xpagos:= 0
			aGrilla[i,4]+= ximpu
		    endif
		endif
	    endfor
	endif
	if caj_tarj->(dbseek(xtitu,.f.)) 
	    //si paso a legales
	    //no hay nada pendiente en activos
	    //poner en 6 lo que quedo pendiente de activos
	    //6 es lo que paso a extrajud
	    //7 son los pagos en extrajud
	    //8 son lo que quedo pendiente en extrajud
	    for i:= 1 to len(aGrilla)
		aGrilla[i,6]+= aGrilla[i,3]-aGrilla[i,4]
	    endfor
	    xpagos:= epagosp
	    if xpagos>0
		for i:= 1 to len(aGrilla)
		    if xpagos<=0
			exit
		    endif
		    if aGrilla[i,2]=="P"
			if xpagos>=aGrilla[i,6]-aGrilla[i,7]
			    ximpu:= aGrilla[i,6]-aGrilla[i,7]
			    xpagos-= ximpu
			    aGrilla[i,7]+= ximpu
			else
			    ximpu:= xpagos
			    xpagos:= 0
			    aGrilla[i,7]+= ximpu
			endif
		    endif
		endfor
	    endif
	    xpagos:= epagosd
	    if xpagos>0
		for i:= 1 to len(aGrilla)
		    if xpagos<=0
			exit
		    endif
		    if aGrilla[i,2]=="D"
			if xpagos>=aGrilla[i,6]-aGrilla[i,7]
			    ximpu:= aGrilla[i,6]-aGrilla[i,7]
			    xpagos-= ximpu
			    aGrilla[i,7]+= ximpu
			else
			    ximpu:= xpagos
			    xpagos:= 0
			    aGrilla[i,7]+= ximpu
			endif
		    endif
		endfor
	    endif
	    //ver si quedo algo pendiente en extrajud
	    //ver los pagos en legales //extrajud (antes) y jud
	    pagosjud:= 0
	    pagosext:= 0
	    if aj_tarj->(dbseek(str(xtitu,8),.f.))
	        while aj_tarj->(!eof() .and. titular==xtitu)
	    	    if aj_tarj->codint==2
		        if !empty(caj_tarj->fec2)
			    if aj_tarj->fecmov>=caj_tarj->fec2
			        pagosjud+= aj_tarj->(haber-debe)
			    else
			        pagosext+= aj_tarj->(haber-debe)
			    endif
			else
	 		    pagosext+= aj_tarj->(haber-debe)
			endif
		    endif
		    aj_tarj->(dbskip())
		enddo
	    endif
	    /////////////////////
	    xpagos:= pagosext
	    if xpagos>0
	        for i:= 1 to len(aGrilla)
	    	    if xpagos<=0
		        exit
		    endif
		    if aGrilla[i,2]=="P"
		        if xpagos>=aGrilla[i,6]-aGrilla[i,7]
		            ximpu:= aGrilla[i,6]-aGrilla[i,7]
		            xpagos-= ximpu
		            aGrilla[i,7]+= ximpu
		        else
		            ximpu:= xpagos
		            xpagos:= 0
		            aGrilla[i,7]+= ximpu
		        endif
		    endif
		endfor
	    endif	
	    if xpagos>0
	        for i:= 1 to len(aGrilla)
	    	    if xpagos<=0
		        exit
		    endif
		    if aGrilla[i,2]=="D"
		        if xpagos>=aGrilla[i,6]-aGrilla[i,7]
		            ximpu:= aGrilla[i,6]-aGrilla[i,7]
		            xpagos-= ximpu
		            aGrilla[i,7]+= ximpu
		        else
		            ximpu:= xpagos
		            xpagos:= 0
		            aGrilla[i,7]+= ximpu
		        endif
		    endif
		endfor
	    endif	
	    //
	    if str(caj_tarj->abogado,1)$"0456"
		//no fue a abogado
		if !empty(caj_tarj->cancela)
		    //cancelado
		    for i:= 1 to len(aGrilla)
		        //8 pendiente en extrajud
		        //6 lo que paso a extrajud
		        //7 pagos en extrajud
		        aGrilla[i,7]:= aGrilla[i,6]
		    endfor
		else
		    if !empty(caj_tarj->fec3)
			//paso a incobrable
		    	//sigue estando pendiente pero en incobrable
		    	for i:= 1 to len(aGrilla)
		    	    //9 pasado a incobrable
			    //8 pendiente en extrajud
			    //6 lo que paso a extrajud
			    //7 pagos en extrajud
			    aGrilla[i,9]:= aGrilla[i,6]-aGrilla[i,7]
			endfor
			if pagosjud>0
			    //tomarlos como pago en extrajud
			    xpagos:= pagosjud
	    		    if xpagos>0
		    		for i:= 1 to len(aGrilla)
		    		    if xpagos<=0
			    		exit
				    endif
				    if aGrilla[i,2]=="P"
			    		if xpagos>=aGrilla[i,9]-aGrilla[i,10]
				    	    ximpu:= aGrilla[i,9]-aGrilla[i,10]
			    	    	    xpagos-= ximpu
			    	    	    aGrilla[i,10]+= ximpu
					else
					    ximpu:= xpagos
			    	    	    xpagos:= 0
			    	    	    aGrilla[i,10]+= ximpu
					endif
			    	    endif
				endfor
			    endif	
			    //////////////
	    		    if xpagos>0
		    		for i:= 1 to len(aGrilla)
		    		    if xpagos<=0
			    		exit
				    endif
				    if aGrilla[i,2]=="D"
			    		if xpagos>=aGrilla[i,9]-aGrilla[i,10]
					    ximpu:= aGrilla[i,9]-aGrilla[i,10]
			    		    xpagos-= ximpu
			    		    aGrilla[i,10]+= ximpu
					else
			    		    ximpu:= xpagos
			    		    xpagos:= 0
			    		    aGrilla[i,10]+= ximpu
					endif
				    endif	
				endfor
			    endif	
			endif
		    	//pendiente en inco
		    	for i:= 1 to len(aGrilla)
		    	    //8 pendiente en extrajud
		    	    //6 lo que paso a extrajud
			    //7 pagos en extrajud
			    aGrilla[i,11]:= aGrilla[i,9]-aGrilla[i,10]
			endfor
		    else
		        //no esta en incob
			//esta en extrajud
			//restar los pagos en extrajud
			xpagos:= pagosjud
	    		if xpagos>0
		    	    for i:= 1 to len(aGrilla)
		    	        if xpagos<=0
					exit
				endif
				if aGrilla[i,2]=="P"
			    	    if xpagos>=aGrilla[i,6]-aGrilla[i,7]
					ximpu:= aGrilla[i,6]-aGrilla[i,7]
			    	    	xpagos-= ximpu
			    	    	aGrilla[i,7]+= ximpu
				    else
				        ximpu:= xpagos
			    		xpagos:= 0
			    	    	aGrilla[i,7]+= ximpu
				    endif
			    	endif
			    endfor
			endif	
			//////////////
	    		if xpagos>0
		    	    for i:= 1 to len(aGrilla)
		    	        if xpagos<=0
				    exit
				endif
				if aGrilla[i,2]=="D"
			    	    if xpagos>=aGrilla[i,6]-aGrilla[i,7]
				        ximpu:= aGrilla[i,6]-aGrilla[i,7]
			    	        xpagos-= ximpu
			    	        aGrilla[i,7]+= ximpu
				    else
			    	        ximpu:= xpagos
			    	        xpagos:= 0
			    	        aGrilla[i,7]+= ximpu
				    endif
				endif	
			    endfor
			endif	
			/////////////////
		        //pendiente en extrajud
		        for i:= 1 to len(aGrilla)
		            //8 pendiente en extrajud
		    	    //6 lo que paso a extrajud
			    //7 pagos en extrajud
			    aGrilla[i,8]:= aGrilla[i,6]-aGrilla[i,7]
			endfor
		    endif
		endif
	    else
	        //pasado a abogados
	        for i:= 1 to len(aGrilla)
	    	    //7 pagos en extrajud
		    //6 lo que paso a extrajud
		    //12 pasado a abogados
		    aGrilla[i,12]:= aGrilla[i,6]-aGrilla[i,7]
		endfor
		if !empty(caj_tarj->cancela)
		    //cancelado
		    for i:= 1 to len(aGrilla)
		        //13 cobros en legales
		        //8 pendiente en extrajud
		        //6 lo que paso a extrajud
		        //7 pagos en extrajud
		        aGrilla[i,13]:= aGrilla[i,12]
		    endfor
		else
		    if !empty(caj_tarj->fec3)
		        // pasar a incobrable y luego los pagos se restan como incob
			for i:= 1 to len(aGrilla)
		    	    //9 pasado a incobrable
			    //8 pendiente en extrajud
			    //6 lo que paso a extrajud
			    //7 pagos en extrajud
			    aGrilla[i,9]:= aGrilla[i,12]
			endfor
			//y poner los pagos en 10
			//y el saldo en 11
			xpagos:= pagosjud
	    		if xpagos>0
		    	    for i:= 1 to len(aGrilla)
		    		if xpagos<=0
			    	    exit
				endif
				if aGrilla[i,2]=="P"
			    	    if xpagos>=aGrilla[i,9]-aGrilla[i,10]
					ximpu:= aGrilla[i,9]-aGrilla[i,10]
			    		xpagos-= ximpu
			    		aGrilla[i,10]+= ximpu
				    else
			    		ximpu:= xpagos
			    		xpagos:= 0
			    		aGrilla[i,10]+= ximpu
				    endif
				endif
			    endfor
			endif	
	    		if xpagos>0
		    	    for i:= 1 to len(aGrilla)
		    		if xpagos<=0
			    	    exit
				endif
				if aGrilla[i,2]=="D"
			    	    if xpagos>=aGrilla[i,9]-aGrilla[i,10]
					ximpu:= aGrilla[i,9]-aGrilla[i,10]
			    		xpagos-= ximpu
			    		aGrilla[i,10]+= ximpu
				    else
			    		ximpu:= xpagos
			    		xpagos:= 0
			    		aGrilla[i,10]+= ximpu
				    endif
				endif
			    endfor
			endif	
		        //paso a pendiente incobrable
		        for i:= 1 to len(aGrilla)
		            //pasado a incobrable de abogados
		    	    //falta restar los pagos en abogado
			    aGrilla[i,11]:= aGrilla[i,9]-aGrilla[i,10]
			endfor
		    else
			/////////////////////////////
			//restar los cobros en legales
			xpagos:= pagosjud
	    		if xpagos>0
		    	    for i:= 1 to len(aGrilla)
		    		if xpagos<=0
			    	    exit
				endif
				if aGrilla[i,2]=="P"
			    	    if xpagos>=aGrilla[i,12]-aGrilla[i,13]
					ximpu:= aGrilla[i,12]-aGrilla[i,13]
			    		xpagos-= ximpu
			    		aGrilla[i,13]+= ximpu
				    else
			    		ximpu:= xpagos
			    		xpagos:= 0
			    		aGrilla[i,13]+= ximpu
				    endif
				endif
			    endfor
			endif	
	    		if xpagos>0
		    	    for i:= 1 to len(aGrilla)
		    		if xpagos<=0
			    	    exit
				endif
				if aGrilla[i,2]=="D"
			    	    if xpagos>=aGrilla[i,12]-aGrilla[i,13]
					ximpu:= aGrilla[i,12]-aGrilla[i,13]
			    		xpagos-= ximpu
			    		aGrilla[i,13]+= ximpu
				    else
			    		ximpu:= xpagos
			    		xpagos:= 0
			    		aGrilla[i,13]+= ximpu
				    endif
				endif
			    endfor
			endif	
		        //pendiente en abogado
		        for i:= 1 to len(aGrilla)
		            //12 pendiente en abogado
			    //falta restar cobros en abogado
			    aGrilla[i,14]:= aGrilla[i,12]-aGrilla[i,13]
			endfor
		    endif
		endif
	    endif
	else
	    //si tiene epagosp o epagosd son pagos en b3 de alguien que volvio a activo
	    //tomarlo como activo
	    //aaaaaaaaaaaaa
	    xpagos:= epagosp
	    if xpagos>0
	        for i:= 1 to len(aGrilla)
		    if xpagos<=0
		        exit
		    endif
		    if aGrilla[i,2]=="P"
		        if xpagos>=aGrilla[i,3]-aGrilla[i,4]
		    	    ximpu:= aGrilla[i,3]-aGrilla[i,4]
			    xpagos-= ximpu
			    aGrilla[i,4]+= ximpu
		    	else
			    ximpu:= xpagos
			    xpagos:= 0
			    aGrilla[i,4]+= ximpu
			endif
		    endif
	    	endfor
	    endif
	    xpagos:= epagosd
	    if xpagos>0
		for i:= 1 to len(aGrilla)
		    if xpagos<=0
		        exit
		    endif
		    if aGrilla[i,2]=="D"
		        if xpagos>=aGrilla[i,3]-aGrilla[i,4]
		    	    ximpu:= aGrilla[i,3]-aGrilla[i,4]
			    xpagos-= ximpu
			    aGrilla[i,4]+= ximpu
		        else
			    ximpu:= xpagos
			    xpagos:= 0
			    aGrilla[i,4]+= ximpu
		        endif
		    endif
	    	endfor
	    endif
	/////////////////	
	    //calcular lo que esta pendiente en activos
	    for i:= 1 to len(aGrilla)
	        aGrilla[i,5]:= aGrilla[i,3]-aGrilla[i,4]
	    endfor
	endif	    
	for i:= 1 to len(aGrilla)
	    xpos:= aScan(aSaldos,{|x|  x[1]==aGrilla[i,1] .and. x[2]==aGrilla[i,2]})
	    if xpos==0
		aAdd(aSaldos,{aGrilla[i,1],aGrilla[i,2],0,0,0,0,0,0,0,0,0,0,0,0})
		xpos:= len(aSaldos)
	    endif
	    for j:= 3 to 14
	        aSaldos[xpos,j]+= aGrilla[i,j]
	    endfor
	endfor

/*
		                       //1 periodo
				       //2 moneda
				       //3 monto cuota cupones
				       //4 pagos en activos
				       //5 pendiente en activos
				       //6 pasado a extrajud
				       //7 pagos en extrajud
				       //8 pendiente en extrajud
				       //9 pasado a incobrable
				       //10 pasado a legales
				       //11 cobros en legales
				       //12 saldo en abog
				       //13 saldo en incob

*/
    enddo
    startprint('/srv/sistema/esttarj.cvs',3)
    aSaldos:= aSort(aSaldos,,,{|x,y| x[2]+dtos(x[1])<y[2]+dtos(y[1])})

    ?? "Periodo",t,;
       "Moneda",t,;
       "Cupones",t,;
       "Pagos",t,;
       "Pend.Act",t,;
       "A EJ",t,;
       "Pagos EJ",t,;
       "Pend.EJ",t,;
       "A Inco",t,;
       "Pagos Inc",t,;
       "Pend Inc",t,;
       "A Abog",t,;
       "Pagos Ab",t,;
       "Pend Abog"
    
    for i:= 1 to len(aSaldos)
	? aSaldos[i,1],t,aSaldos[i,2]
	for j:= 3 to 14
	    ?? t,xstr(aSaldos[i,j],10,2)
	endfor
    endfor
    endprint()
    __x:= getlstarch()
    __run("oocalc "+__x)
return

function getfc(f)
if lf==f
   return lfc
else
    lf:= f
    cierres->(dbseek(f,.t.))
    lfc:= fstday(cierres->fecvenc)
    return lfc
endif

procedure vieest_tarjetas()
    if !n_Login()
	Return
    endif
    if !Autorizado("EXTRASUP")
	Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	Return
    endif
    //tomo el archivo de liquidaciones
    aC:= {}
    t:= chr(9)
    startprint('/srv/sistema/esttarj.cvs',3)
    liquida->(dbsetorder(0))
    liquida->(dbgotop())
    while liquida->(!eof())
	xvenc:= fstday(liquida->fecvenc)
	xpos:= aScan(aC,{|x| x[1]==xvenc })
	if xpos==0
	    aAdd(aC,{xvenc,0,0,0,0,0,0})
	    xpos:= len(aC)
	endif
	aC[xpos,2]+= liquida->(sald_act+dsald_act)
	aC[xpos,3]+= liquida->(compras+dcompras)
	aC[xpos,5]+= liquida->((sald_act+dsald_act)*(pagomin/100))

	xvenc:= fstday(xvenc-1)
	xpos:= aScan(aC,{|x| x[1]==xvenc })
	if xpos==0
	    aAdd(aC,{xvenc,0,0,0,0,0,0})
	    xpos:= len(aC)
	endif
	aC[xpos,4]+= liquida->(pagos+dpagos)

	liquida->(dbskip())
    enddo
    aC:= asort(aC,,,{|x,y| x[1]<=y[1]})
    for xpos:= 1 to len(aC)
	?? aC[xpos,1],t
	?? aC[xpos,2],t
	?? aC[xpos,3],t
	?? aC[xpos,4],t
	?? aC[xpos,5]
	?
    endfor
    endprint()
    __x:= getlstarch()
    __run("oocalc "+__x)

return

procedure vendxcred()
local cc
local acuadro
local xopc
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xopc:=0
xdeta:= "S"
xdr:= "S"
xfec1:= xfec2:= date()
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Desde:" Get xFec1 Valid !empty(xFec1)
   @ 7,6 Say "Hasta:" Get xFec2 Valid xFec2>=xFec1
   @ 8,6 Say "Detalla:" Get xDeta Picture "!" valid xDeta$"SN"
   @ 9,6 Say "Deta Renov:" Get xDR Picture "!" valid xDR$"SN"
   read
   if lastkey()==27
      exit
   endif
   /*
   xopc:= confirm("AGRUPADO POR:",{"INFORME","AUTORIZA"})
   if xopc==0
      loop
   endif
   */
   aCuadro:= {}
   startprn(,1)
   mae_cred->(dbsetorder(4)) //dtos(fecalta)
   mae_cred->(dbseek(dtos(xfec1),.t.))
   while mae_cred->(!eof() .and. fecalta<=xfec2)
      //ver en cada credito quien tomo los datos. la autorizacion
      //ver si es una renovacion o si es un credito de un cliente. 
      //o si es una renovacion
      //cliente es si tenia credito o tarjeta anterior al credito que esta sacando.
      //renovacion es si el credito se esta sacando el mismo dia que cancela el credito anterior
      //o paga la tarjeta.
      v:= _getvendedor() //Return {rta,rFecha,rTime,fecconfd,fecconfe,xTel}
      if v[1]=="50000005"
         Error(mae_cred->codop+str(mae_cred->nrocred))
      endif
      //? mae_cred->fecalta,mae_cred->codop,mae_cred->nrocred
      enajc:= en_AJC(mae_cred->codop,mae_cred->nrocred) 	    
      enabog:= .f.
      if enajc
         if !str(caj_cred->abogado,1)$"045"
	    enabog:= .t.
	 endif
      endif
      if !empty(v[1])
         info:= padr(left(n_whoami(v[1]),8),8)
      else
         info:= "SIN INFO"
      endif
      auto:= padr(left(n_whoami(getautoriz()),8),8)
      cc:= ascan(aCuadro,{|x| x[1]==info .and. x[2]==auto})
      if cc==0
         aAdd(aCuadro,{info,auto,{0,0,0},{0,0,0},{0,0,0}})
	 cc:= len(aCuadro)
      endif
      escliente:= .f.
      esrenov:= .f.
      auxfecalta:= mae_cred->fecalta
      auxrn:= mae_cred->(recno())
      xdni:= mae_cred->codsolic
      mae_cred->(dbsetorder(1))
      mae_cred->(dbskip(-1))
      if xdni==mae_cred->codsolic
         escliente:= .t.
	 //ver si pago algo en la fecha del nuevo credito
	 //
	 cta_cte->(dbsetorder(1))
	 cta_cte->(dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.))
	 if cta_cte->fecalt==auxfecalta
	    esrenov:= .t.
	 endif
      endif
      mae_cred->(dbskip())
      if !escliente
         mae_cred->(dbsetorder(2))
         mae_cred->(dbskip(-1))
         if xdni==mae_cred->codgara
            escliente:= .t.
         endif
         mae_cred->(dbskip())
      endif
      mae_cred->(dbsetorder(4))
      mae_cred->(dbgoto(auxrn))
      if tarjetas->(dbseek(xdni,.f.))
         if tarjetas->fecalta<mae_cred->fecalta-10
            escliente:= .t.
         endif
	 if !esrenov
	    //verificar si no pago la tarjeta
	    cta_tarj->(dbsetorder(1))
	    if cta_tarj->(dbseek(str(tarjetas->titular)+dtos(auxfecalta),.f.))
	       while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov==auxfecalta)
	          if cta_tarj->codint==2
		     esrenov:= .t.
		     exit
	          endif
	          cta_tarj->(dbskip())
	       enddo
	    endif
	 endif
      endif	 
      if xDR=="N"
         esrenov:= .f.
      endif
      if esrenov
         if enajc
            acuadro[cc,5,2]++
            if enabog
               acuadro[cc,5,3]++
            endif
	 else
            acuadro[cc,5,1]++
         endif
      else
         if escliente
            if enajc
               acuadro[cc,4,2]++
               if enabog
                  acuadro[cc,4,3]++
               endif
            else
               acuadro[cc,4,1]++
            endif
         else
            if enajc
               acuadro[cc,3,2]++
               if enabog
                  acuadro[cc,3,3]++
               endif
            else
               acuadro[cc,3,1]++
            endif
	 endif
      endif
      mae_cred->(dbskip())
   enddo
   grilla:= ""
   t:= chr(9)
   lf:= chr(10)+chr(13)
   for xopc:= 1 to 2
      if xopc==1
         aCuadro:= asort(acuadro,,,{|x,y| x[1]+x[2]<=y[1]+y[2]})
      else
         aCuadro:= asort(acuadro,,,{|x,y| x[2]+x[1]<=y[2]+y[1]})
      endif
      ? "PERIODO",xfec1,xfec2
      grilla+= "PERIODO"+t+dtoc(xfec1)+t+dtoc(xfec2)+lf
      setcomp(.t.)
      if xopc==1
         if xDeta=="S"
	    auxtit:= " INFORME|AUTORIZA|"
	    grilla+= "INFORME"+t+"AUTORIZA"+t
	 else
	    auxtit:= " INFORME         |"
	    grilla+= "INFORME"+t
	 endif
         if xDR=="S"
            ? "                  ======= NUEVOS ========+======= CLIENTES ======+======== RENOV ========+==== TOTAL GENERAL ====+"
            ?           auxtit+"C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|"
         //    12345678 12345678 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345
	    grilla+= "N.C.AC."+t+"N.EX.J."+t+"N.ABOG."+t+"NUEVOS"+t+"CL.C.AC."+t+"CL.EX.J."+t+"CL.ABOG."+t+"CLIENTES"+t+"REN.C.AC."+t+"REN.EX.J."+t+"REN.ABOG."+t+"RENOVACIONES"+t+"C.AC."+t+"EX.J."+t+"ABOG."+t+"TOTAL"+lf
         else
            ? "                  ======= NUEVOS ========+======= CLIENTES ======+==== TOTAL GENERAL ====+"
            ?            auxtit+"C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|"
         //    12345678 12345678 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345
	    grilla+= "N.C.AC."+t+"N.EX.J."+t+"N.ABOG."+t+"NUEVOS"+t+"CL.C.AC."+t+"CL.EX.J."+t+"CL.ABOG."+t+"CLIENTES"+t+"C.AC."+t+"EX.J."+t+"ABOG."+t+"TOTAL"+lf
         endif
      else
         if xDeta=="S"
	    auxtit:= "AUTORIZA|INFORME |"
	    grilla+= "AUTORIZA"+t+"INFORME"+t
	 else
	    auxtit:= "AUTORIZA         |"
	    grilla+= "AUTORIZA"+t
	 endif
         if xDR=="S"
            ? "                  ======= NUEVOS ========+======= CLIENTES ======+======== RENOV ========+==== TOTAL GENERAL ====+"
            ?            auxtit+"C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|"
         //    12345678 12345678 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345
	    grilla+= "N.C.AC."+t+"N.EX.J."+t+"N.ABOG."+t+"NUEVOS"+t+"CL.C.AC."+t+"CL.EX.J."+t+"CL.ABOG."+t+"CLIENTES"+t+"REN.C.AC."+t+"REN.EX.J."+t+"REN.ABOG."+t+"RENOVACIONES"+t+"C.AC."+t+"EX.J."+t+"ABOG."+t+"TOTAL"+lf
         else
            ? "                  ======= NUEVOS ========+======= CLIENTES ======+==== TOTAL GENERAL ====+"
            ?            auxtit+"C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|C.AC. EX.J. ABOG.|TOTAL|"
         //    12345678 12345678 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345 12345
	    grilla+= "N.C.AC."+t+"N.EX.J."+t+"N.ABOG."+t+"NUEVOS"+t+"CL.C.AC."+t+"CL.EX.J."+t+"CL.ABOG."+t+"CLIENTES"+t+"C.AC."+t+"EX.J."+t+"ABOG."+t+"TOTAL"+lf
         endif
      endif
      gtot31:= gtot32:= gtot33:= 0
      gtot41:= gtot42:= gtot43:= 0
      gtot51:= gtot52:= gtot53:= 0
      cc:= 1
      while cc<=len(acuadro)
         info:= acuadro[cc,xopc]
         xtot31:= xtot32:= xtot33:= 0
         xtot41:= xtot42:= xtot43:= 0
         xtot51:= xtot52:= xtot53:= 0
         while cc<=len(acuadro) .and. info==acuadro[cc,xopc]
            if xopc==1
               auto:= acuadro[cc,2]
   	    else
               auto:= acuadro[cc,1]
	    endif
	    if xdeta=="S"
	       if xdr=="S"
                  ? info+"|"+auto+"|"+str(acuadro[cc,3,1],5),str(acuadro[cc,3,2],5),str(acuadro[cc,3,3],5)+"|"+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3],5)+"|"+str(acuadro[cc,4,1],5),str(acuadro[cc,4,2],5),str(acuadro[cc,4,3],5)+"|"+str(acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3],5)+"|"+str(acuadro[cc,5,1],5),str(acuadro[cc,5,2],5),str(acuadro[cc,5,3],5)+"|"+str(acuadro[cc,5,1]+acuadro[cc,5,2]+acuadro[cc,5,3],5)+"|"+str(acuadro[cc,3,1]+acuadro[cc,4,1]+acuadro[cc,5,1],5),str(acuadro[cc,3,2]+acuadro[cc,4,2]+acuadro[cc,5,2],5),str(acuadro[cc,3,3]+acuadro[cc,4,3]+acuadro[cc,5,3],5)+"|"+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3]+acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3]+acuadro[cc,5,1]+acuadro[cc,5,2]+acuadro[cc,5,3],5)+"|"
                  grilla+= info+t+auto+t+str(acuadro[cc,3,1],5)+t+str(acuadro[cc,3,2],5)+t+str(acuadro[cc,3,3],5)+t+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3],5)+t+str(acuadro[cc,4,1],5)+t+str(acuadro[cc,4,2],5)+t+str(acuadro[cc,4,3],5)+t+str(acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3],5)+t+str(acuadro[cc,5,1],5)+t+str(acuadro[cc,5,2],5)+t+str(acuadro[cc,5,3],5)+t+str(acuadro[cc,5,1]+acuadro[cc,5,2]+acuadro[cc,5,3],5)+t+str(acuadro[cc,3,1]+acuadro[cc,4,1]+acuadro[cc,5,1],5)+t+str(acuadro[cc,3,2]+acuadro[cc,4,2]+acuadro[cc,5,2],5)+t+str(acuadro[cc,3,3]+acuadro[cc,4,3]+acuadro[cc,5,3],5)+t+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3]+acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3]+acuadro[cc,5,1]+acuadro[cc,5,2]+acuadro[cc,5,3],5)+lf
	       else
                  ? info+"|"+auto+"|"+str(acuadro[cc,3,1],5),str(acuadro[cc,3,2],5),str(acuadro[cc,3,3],5)+"|"+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3],5)+"|"+str(acuadro[cc,4,1],5),str(acuadro[cc,4,2],5),str(acuadro[cc,4,3],5)+"|"+str(acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3],5)+"|"+str(acuadro[cc,3,1]+acuadro[cc,4,1]+acuadro[cc,5,1],5),str(acuadro[cc,3,2]+acuadro[cc,4,2]+acuadro[cc,5,2],5),str(acuadro[cc,3,3]+acuadro[cc,4,3]+acuadro[cc,5,3],5)+"|"+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3]+acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3]+acuadro[cc,5,1]+acuadro[cc,5,2]+acuadro[cc,5,3],5)+"|"
                  grilla+= info+t+auto+t+str(acuadro[cc,3,1],5)+t+str(acuadro[cc,3,2],5)+t+str(acuadro[cc,3,3],5)+t+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3],5)+t+str(acuadro[cc,4,1],5)+t+str(acuadro[cc,4,2],5)+t+str(acuadro[cc,4,3],5)+t+str(acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3],5)+t+str(acuadro[cc,3,1]+acuadro[cc,4,1]+acuadro[cc,5,1],5)+t+str(acuadro[cc,3,2]+acuadro[cc,4,2]+acuadro[cc,5,2],5)+t+str(acuadro[cc,3,3]+acuadro[cc,4,3]+acuadro[cc,5,3],5)+t+str(acuadro[cc,3,1]+acuadro[cc,3,2]+acuadro[cc,3,3]+acuadro[cc,4,1]+acuadro[cc,4,2]+acuadro[cc,4,3]+acuadro[cc,5,1]+acuadro[cc,5,2]+acuadro[cc,5,3],5)+lf
	       endif
	    endif
            xtot31+= acuadro[cc,3,1]	 
            xtot32+= acuadro[cc,3,2]	 
            xtot33+= acuadro[cc,3,3]	 
            xtot41+= acuadro[cc,4,1]	 
            xtot42+= acuadro[cc,4,2]	 
            xtot43+= acuadro[cc,4,3]	 
            xtot51+= acuadro[cc,5,1]	 
            xtot52+= acuadro[cc,5,2]	 
            xtot53+= acuadro[cc,5,3]	 
            gtot31+= acuadro[cc,3,1]	 
            gtot32+= acuadro[cc,3,2]	 
            gtot33+= acuadro[cc,3,3]	 
            gtot41+= acuadro[cc,4,1]	 
            gtot42+= acuadro[cc,4,2]	 
            gtot43+= acuadro[cc,4,3]	 
            gtot51+= acuadro[cc,5,1]	 
            gtot52+= acuadro[cc,5,2]	 
            gtot53+= acuadro[cc,5,3]	 
            cc++
         enddo
         ? replicate("-",120)
         if xdr=="S"
            ? info+"|"+"TOTAL ->"+"|"+str(xtot31,5),str(xtot32,5),str(xtot33,5)+"|"+str(xtot31+xtot32+xtot33,5)+"|"+str(xtot41,5),str(xtot42,5),str(xtot43,5)+"|"+str(xtot41+xtot42+xtot43,5)+"|"+str(xtot51,5),str(xtot52,5),str(xtot53,5)+"|"+str(xtot51+xtot52+xtot53,5)+"|"+str(xtot31+xtot41+xtot51,5),str(xtot32+xtot42+xtot52,5),str(xtot33+xtot43+xtot53,5)+"|"+str(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53,5)+"|"
            ? info+"|"+"    % ->"+"|"+str(xtot31/(xtot31+xtot32+xtot33)*100,5,1)+"|"+str(xtot32/(xtot31+xtot32+xtot33)*100,5,1)+"|"+str(xtot33/(xtot31+xtot32+xtot33)*100,5,1)+"|     |"+str(xtot41/(xtot41+xtot42+xtot43)*100,5,1)+"|"+str(xtot42/(xtot41+xtot42+xtot43)*100,5,1)+"|"+str(xtot43/(xtot41+xtot42+xtot43)*100,5,1)+"|     |"+str(xtot51/(xtot51+xtot52+xtot53)*100,5,1)+"|"+str(xtot52/(xtot51+xtot52+xtot53)*100,5,1)+"|"+str(xtot53/(xtot51+xtot52+xtot53)*100,5,1)+"|     |"+str((xtot31+xtot41+xtot51)/(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53)*100,5,1),str((xtot32+xtot42+xtot52)/(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53)*100,5,1),str((xtot33+xtot43+xtot53)/(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53)*100,5,1)+"|     |"
	    grilla+= info+t
	    if xdeta=="S"
	       grilla+= "TOTAL"+t
	    endif
	    grilla+= str(xtot31,5)+t+str(xtot32,5)+t+str(xtot33,5)+t+str(xtot31+xtot32+xtot33,5)+t+str(xtot41,5)+t+str(xtot42,5)+t+str(xtot43,5)+t+str(xtot41+xtot42+xtot43,5)+t+str(xtot51,5)+t+str(xtot52,5)+t+str(xtot53,5)+t+str(xtot51+xtot52+xtot53,5)+t+str(xtot31+xtot41+xtot51,5)+t+str(xtot32+xtot42+xtot52,5)+t+str(xtot33+xtot43+xtot53,5)+t+str(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53,5)+lf
         else
            ? info+"|"+"TOTAL ->"+"|"+str(xtot31,5),str(xtot32,5),str(xtot33,5)+"|"+str(xtot31+xtot32+xtot33,5)+"|"+str(xtot41,5),str(xtot42,5),str(xtot43,5)+"|"+str(xtot41+xtot42+xtot43,5)+"|"+str(xtot31+xtot41+xtot51,5),str(xtot32+xtot42+xtot52,5),str(xtot33+xtot43+xtot53,5)+"|"+str(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53,5)+"|"
            ? info+"|"+"    % ->"+"|"+str(xtot31/(xtot31+xtot32+xtot33)*100,5,1)+"|"+str(xtot32/(xtot31+xtot32+xtot33)*100,5,1)+"|"+str(xtot33/(xtot31+xtot32+xtot33)*100,5,1)+"|     |"+str(xtot41/(xtot41+xtot42+xtot43)*100,5,1)+"|"+str(xtot42/(xtot41+xtot42+xtot43)*100,5,1)+"|"+str(xtot43/(xtot41+xtot42+xtot43)*100,5,1)+"|     |"+str((xtot31+xtot41+xtot51)/(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53)*100,5,1),str((xtot32+xtot42+xtot52)/(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53)*100,5,1),str((xtot33+xtot43+xtot53)/(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53)*100,5,1)+"|     |"
	    grilla+= info+t
	    if xdeta=="S"
	       grilla+= "TOTAL"+t
	    endif
	    grilla+= str(xtot31,5)+t+str(xtot32,5)+t+str(xtot33,5)+t+str(xtot31+xtot32+xtot33,5)+t+str(xtot41,5)+t+str(xtot42,5)+t+str(xtot43,5)+t+str(xtot41+xtot42+xtot43,5)+t+str(xtot31+xtot41+xtot51,5)+t+str(xtot32+xtot42+xtot52,5)+t+str(xtot33+xtot43+xtot53,5)+t+str(xtot31+xtot32+xtot33+xtot41+xtot42+xtot43+xtot51+xtot52+xtot53,5)+lf
         endif
         ? replicate("-",120)
      enddo
      ? replicate("-",120)
      if xdr=="S"
         ? "TOTAL GENERAL -->"+"|"+str(gtot31,5),str(gtot32,5),str(gtot33,5)+"|"+str(gtot31+gtot32+gtot33,5)+"|"+str(gtot41,5),str(gtot42,5),str(gtot43,5)+"|"+str(gtot41+gtot42+gtot43,5)+"|"+str(gtot51,5),str(gtot52,5),str(gtot53,5)+"|"+str(gtot51+gtot52+gtot53,5)+"|"+str(gtot31+gtot41+gtot51,5),str(gtot32+gtot42+gtot52,5),str(gtot33+gtot43+gtot53,5)+"|"+str(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53,5)+"|"
         ? "             % ->"+"|"+str(gtot31/(gtot31+gtot32+gtot33)*100,5,1)+"|"+str(gtot32/(gtot31+gtot32+gtot33)*100,5,1)+"|"+str(gtot33/(gtot31+gtot32+gtot33)*100,5,1)+"|     |"+str(gtot41/(gtot41+gtot42+gtot43)*100,5,1)+"|"+str(gtot42/(gtot41+gtot42+gtot43)*100,5,1)+"|"+str(gtot43/(gtot41+gtot42+gtot43)*100,5,1)+"|     |"+str(gtot51/(gtot51+gtot52+gtot53)*100,5,1)+"|"+str(gtot52/(gtot51+gtot52+gtot53)*100,5,1)+"|"+str(gtot53/(gtot51+gtot52+gtot53)*100,5,1)+"|     |"+str((gtot31+gtot41+gtot51)/(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53)*100,5,1),str((gtot32+gtot42+gtot52)/(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53)*100,5,1),str((gtot33+gtot43+gtot53)/(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53)*100,5,1)+"|     |"
         grilla+= "TOTAL GENERAL"+t+str(gtot31,5)+t+str(gtot32,5)+t+str(gtot33,5)+t+str(gtot31+gtot32+gtot33,5)+t+str(gtot41,5)+t+str(gtot42,5)+t+str(gtot43,5)+t+str(gtot41+gtot42+gtot43,5)+t+str(gtot51,5)+t+str(gtot52,5)+t+str(gtot53,5)+t+str(gtot51+gtot52+gtot53,5)+t+str(gtot31+gtot41+gtot51,5)+t+str(gtot32+gtot42+gtot52,5)+t+str(gtot33+gtot43+gtot53,5)+t+str(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53,5)+lf
      else
         ? "TOTAL GENERAL -->"+"|"+str(gtot31,5),str(gtot32,5),str(gtot33,5)+"|"+str(gtot31+gtot32+gtot33,5)+"|"+str(gtot41,5),str(gtot42,5),str(gtot43,5)+"|"+str(gtot41+gtot42+gtot43,5)+"|"+str(gtot31+gtot41+gtot51,5),str(gtot32+gtot42+gtot52,5),str(gtot33+gtot43+gtot53,5)+"|"+str(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53,5)+"|"
         ? "             % ->"+"|"+str(gtot31/(gtot31+gtot32+gtot33)*100,5,1)+"|"+str(gtot32/(gtot31+gtot32+gtot33)*100,5,1)+"|"+str(gtot33/(gtot31+gtot32+gtot33)*100,5,1)+"|     |"+str(gtot41/(gtot41+gtot42+gtot43)*100,5,1)+"|"+str(gtot42/(gtot41+gtot42+gtot43)*100,5,1)+"|"+str(gtot43/(gtot41+gtot42+gtot43)*100,5,1)+"|     |"+str((gtot31+gtot41+gtot51)/(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53)*100,5,1),str((gtot32+gtot42+gtot52)/(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53)*100,5,1),str((gtot33+gtot43+gtot53)/(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53)*100,5,1)+"|     |"
         grilla+= "TOTAL GENERAL"+t+str(gtot31,5)+t+str(gtot32,5)+t+str(gtot33,5)+t+str(gtot31+gtot32+gtot33,5)+t+str(gtot41,5)+t+str(gtot42,5)+t+str(gtot43,5)+t+str(gtot41+gtot42+gtot43,5)+t+str(gtot31+gtot41+gtot51,5)+t+str(gtot32+gtot42+gtot52,5)+t+str(gtot33+gtot43+gtot53,5)+t+str(gtot31+gtot32+gtot33+gtot41+gtot42+gtot43+gtot51+gtot52+gtot53,5)+lf
      endif
      ? replicate("-",120)
      setcomp(.f.)
      eject
   endfor
   memowrit('/datos/sistema/crexvend.txt',grilla)
   endprn()
enddo
return


procedure lisinco()

startprn(,1)
carinco->(dbsetorder(2))
select caj_cred
dbgotop()
while !eof()
   if propio$"S " .and. fec3 > fec2 .and. empty(cancela)
      if !carinco->(dbseek(caj_cred->(codop+str(nrocred)),.f.))
	 mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         if defunc->(dbseek(mae_cred->codsolic,.f.))
         setcomp(.t.)
         ? nNegrita(codop+" "+str(nrocred)),""
         xcuo:= mae_cred->CuotAdeu
         sc:= Round(SaldoCuota(mae_cred->cuotas-xcuo+1),2)
         mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
         if sc>mae_Cred->impcuota
            xdeuda:= mae_cred->impcuota*xcuo
         else
            xcuo--
            xdeuda:= (mae_cred->impcuota*xcuo)+sc
         endif
         _vto:= vencimcuot(mae_cred->cuotas-xcuo+1)
	 ?? nNegrita("$"+str(xdeuda,5,0)+" "+dtoc(_vto))
	 ?? "",nNegrita(str(mae_cred->codsolic)),""
	 mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
	 ?? mae_cli->nombre,alltrim(mae_cli->domicilio),alltrim(barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))),alltrim(mae_cli->localidad),alltrim(str(mae_cli->codpost))
         if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
            ? "Empresa ^___",alltrim(empresas->nombre)
            ?? "",alltrim(empresas->Domicilio)
	    ?? "",alltrim(barrios->(cmpReturn(empresas->barrio,{|| descrip },1,.f.)))
            ?? "",alltrim(empresas->localidad)
            ?? "",alltrim(str(empresas->codpost))
         else
            ? "Empresa ^___",alltrim(mae_cli->trab)
            ?? "",alltrim(mae_cli->dirt)
            ?? "",mae_cli->codt
         endif
	 if mae_cred->codgara<>0
	    ? "Garante ^___",nNegrita(str(mae_cred->codgara)),""
   	    mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
  	    ?? mae_cli->nombre,alltrim(mae_cli->domicilio),alltrim(barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))),alltrim(mae_cli->localidad),alltrim(str(mae_cli->codpost))
            if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
               ? "Empresa ^___",alltrim(empresas->nombre)
               ?? "",alltrim(empresas->Domicilio)
	       ?? "",alltrim(barrios->(cmpReturn(empresas->barrio,{|| descrip },1,.f.)))
               ?? "",alltrim(empresas->localidad)
               ?? "",alltrim(str(empresas->codpost))
            else
               ? "Empresa ^___",alltrim(mae_cli->trab)
               ?? "",alltrim(mae_cli->dirt)
               ?? "",mae_cli->codt
            endif
         endif
	 setcomp(.f.)
	 endif
      endif
   endif
   dbskip()
enddo
eject
endprn()
return

Procedure caminotti()
local h:= 1
local acheq:= {}

FACIL:= "/datos/sistema/facil/"
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")

Startprn(,1)
cheq_ter->(dbsetorder(1))
cheq_ter->(dbseek(str(11601,8),.f.))
while cheq_ter->(!eof() .and. cliente==11601)
   //ver si el cheque es devuelto
      fe:= ctod("")
      fia:= ctod("")
      sabo:= ""
      chs:= chtStatus(@fe,@sabo,@fia)
      if chs==1 .or. chs==2 .or. chs==4 .or. chs==5 .or. chs==6
	 if cheq_ter->cli2<>0 
	    xlib:= cheq_ter->cli2
	 else
	    xlib:= cheq_ter->cliente
	 endif
         fCli->(DbSeek(xlib,.F.))
         xlib:= fcli->nombre
         aAdd(acheq,{xlib,cheq_ter->(recno())})
      endif	 
   cheq_ter->(dbskip())
enddo
acheq:= aSort(acheq,,,{|x,y| x[1]<y[1]})
xlibant:= "zzzzzzzzzzz"
for i:= 1 to len(acheq)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "      FACIL S.A.               CORDOBA, 4 DE SEPTIEMBRE DE 2012  HOJA:"+STR(H++,3)
      ? "      LISTADO DE CHEQUES EN CARTERA Y DEVUELTOS"
      ? "      CLIENTE NUMERO: 11601 - CAMINOTTI LUCAS MAURICIO"
      ? "      -----------------------------------------------------------------"
      ? "      CHEQUE    OPERACION   IMPORTE  VENCIM. DEVUELTO  RECUP.   LEGALES"
      ? "      -----------------------------------------------------------------"
//             27223604BU A1-12345 123456789 12/12/12 12/12/12 12/12/12 12/12/12
   endif

   cheq_ter->(dbgoto(acheq[i,2]))
   xcomp:= left(cheq_ter->nrofactura,1)+"1-"+strzero(val(substr(cheq_ter->nrofactura,5)),5)
   
   xlib:= acheq[i,1]
   if xlib<>xlibant
      ? "      -----------------------------------------------"
      ? "      CHEQUES LIBRADOS POR:",xlib
      ? "      -----------------------------------------------"
      xlibant:= xlib
   endif      
   
   xfecrec:= ctod("")
   xfecleg:= ctod("")
   xfecrecleg:= ctod("")

      fe:= ctod("")
      fia:= ctod("")
      sabo:= ""
      chs:= chtStatus(@fe,@sabo,@fia)
      
/*  1 -> en cartera
    2 -> en transito
    3 -> egresado
    4 -> devuelto
    5 -> recuperado
    6 -> en abogado
    7 -> recuperado en abogado
*/
      
   do case
   case chs==5
      xfecrec:= fe
   case chs==6
      xfecleg:= fia
   case chs==7
      xfecleg:= fia
      xfecrecleg:= fe
   endcase
   ? "     ",cheq_ter->nrocheque,xcomp,cheq_ter->importe_ch,cheq_ter->vtocheque,cheq_ter->dev_fecin,xfecrec,xfecleg
endfor
? "      ------------------------------------------------------------------------"
eject
endprn()
Return

Procedure caminotti3()
local h:= 1
local acheq:= {}

FACIL:= "/datos/sistema/facil/"
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")

Startprn(,1)
cheq_ter->(dbsetorder(1))
cheq_ter->(dbseek(str(11601,8),.f.))
while cheq_ter->(!eof() .and. cliente==11601)
   //ver si el cheque es devuelto
   if cheq_ter->dev_che
      fe:= ctod("")
      fia:= ctod("")
      sabo:= ""
      chs:= chtStatus(@fe,@sabo,@fia)
      if chs==4 .or. chs==6
	 if cheq_ter->cli2<>0 
	    xlib:= cheq_ter->cli2
	 else
	    xlib:= cheq_ter->cliente
	 endif
         fCli->(DbSeek(xlib,.F.))
         xlib:= fcli->nombre
         aAdd(acheq,{xlib,cheq_ter->(recno())})
      endif	 
   endif
   cheq_ter->(dbskip())
enddo
acheq:= aSort(acheq,,,{|x,y| x[1]<y[1]})
xlibant:= "zzzzzzzzzzz"
for i:= 1 to len(acheq)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "      FACIL S.A.               CORDOBA, 4 DE SEPTIEMBRE DE 2012  HOJA:"+STR(H++,3)
      ? "      LISTADO DE CHEQUES DEVUELTOS SIN RECUPERAR"
      ? "      CLIENTE NUMERO: 11601 - CAMINOTTI LUCAS MAURICIO"
      ? "      -----------------------------------------------"
      ? "      DEVUELTO CHEQUE    OPERACION   IMPORTE  LEGALES"
      ? "      -----------------------------------------------"
//             12/12/12 27223604BU A1-12345 123456789 12/12/12
   endif

   cheq_ter->(dbgoto(acheq[i,2]))
   xcomp:= left(cheq_ter->nrofactura,1)+"1-"+strzero(val(substr(cheq_ter->nrofactura,5)),5)
   
   xlib:= acheq[i,1]
   if xlib<>xlibant
      ? "      -----------------------------------------------"
      ? "      CHEQUES LIBRADOS POR:",xlib
      ? "      -----------------------------------------------"
      xlibant:= xlib
   endif      
   
   xfecrec:= ctod("")
   xfecleg:= ctod("")
   xfecrecleg:= ctod("")

      fe:= ctod("")
      fia:= ctod("")
      sabo:= ""
      chs:= chtStatus(@fe,@sabo,@fia)
      
/*  1 -> en cartera
    2 -> en transito
    3 -> egresado
    4 -> devuelto
    5 -> recuperado
    6 -> en abogado
    7 -> recuperado en abogado
*/
      
   do case
   case chs==5
      xfecrec:= fe
   case chs==6
      xfecleg:= fia
   case chs==7
      xfecleg:= fia
      xfecrecleg:= fe
   endcase
   ? "     ",cheq_ter->dev_fecin,cheq_ter->nrocheque,xcomp,cheq_ter->importe_ch,xfecleg
endfor
? "      -----------------------------------------------"
eject
endprn()
Return

Procedure caminotti2()
local h:= 1
local acheq:= {}

FACIL:= "/datos/sistema/facil/"
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")

Startprn(,1)
cheq_ter->(dbsetorder(1))
cheq_ter->(dbseek(str(11601,8),.f.))
while cheq_ter->(!eof() .and. cliente==11601)
   //ver si el cheque es devuelto
   if cheq_ter->dev_che
      aAdd(acheq,{cheq_ter->dev_fecin,cheq_ter->(recno())})
   endif
   cheq_ter->(dbskip())
enddo
acheq:= aSort(acheq,,,{|x,y| x[1]<y[1]})
for i:= 1 to len(acheq)
   cheq_ter->(dbgoto(acheq[i,2]))
   xcomp:= left(cheq_ter->nrofactura,1)+"1-"+strzero(val(substr(cheq_ter->nrofactura,5)),5)
   if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
      fCli->(DbSeek(Cheq_Ter->cli2,.F.))
      xlib:= alltrim(fcli->nombre)
   else
      fCli->(DbSeek(Cheq_Ter->cliente,.F.))
      xlib:= alltrim(fcli->nombre)
   endif
   
   xlib:= left(xlib+space(15),15)
   
   xfecrec:= ctod("")
   xfecleg:= ctod("")
   xfecrecleg:= ctod("")

      fe:= ctod("")
      fia:= ctod("")
      sabo:= ""
      chs:= chtStatus(@fe,@sabo,@fia)
      
/*  1 -> en cartera
    2 -> en transito
    3 -> egresado
    4 -> devuelto
    5 -> recuperado
    6 -> en abogado
    7 -> recuperado en abogado
*/
      
   do case
   case chs==5
      xfecrec:= fe
   case chs==6
      xfecleg:= fia
   case chs==7
      xfecleg:= fia
      xfecrecleg:= fe
   endcase
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "      FACIL S.A.               CORDOBA, 4 DE SEPTIEMBRE DE 2012  HOJA:"+STR(H++,3)
      ? "      LISTADO DE CHEQUES DEVUELTOS"
      ? "      CLIENTE NUMERO: 11601 - CAMINOTTI LUCAS MAURICIO"
      ? "      ------------------------------------------------------------------------"
      ? "        FECHA  CHEQUE     LIBRADOR       OPERACION   IMPORTE  RECUP.   LEGALES"
      ? "      ------------------------------------------------------------------------"
//            12/12/12 27223604BU 123456789012345 A1-12345 123456789 12/12/12 12/12/12
   endif
   ? "     ",cheq_ter->dev_fecin,cheq_ter->nrocheque,xlib,xcomp,cheq_ter->importe_ch,xfecrec,xfecleg
endfor
? "     -------------------------------------------------------------------------"
eject
endprn()
Return



Procedure caminotti1()
local h:= 1
Startprn(,1)
cambioch->(dbsetorder(2))
cambioch->(dbgotop())
while cambioch->(!eof())
   if cambioch->cliente==11601 .and. !cambioch->anulada
      if h==1 .or. prow()>60
         if h>1
	    eject
	 endif
	 ? "          FACIL S.A.               CORDOBA, 4 DE SEPTIEMBRE DE 2012  HOJA:"+STR(H++,3)
	 ? "          LISTADO DE OPERACIONES EFECTUADAS"
	 ? "          CLIENTE NUMERO: 11601 - CAMINOTTI LUCAS MAURICIO"
	 ? "          -------------------------------------"
	 ? "            FECHA     OPERACION       PERCIBIDO"
	 ? "          -------------------------------------"
      endif
      xcomp:= left(cambioch->compr,1)+"-0001-"+strzero(val(substr(cambioch->compr,5)),8)
      ? "         ",cambioch->fecha,xcomp,str(cambioch->(capital-total),12,2)
   endif
   cambioch->(dbskip())
enddo
? "          -------------------------------------"
eject
endprn()
Return

Procedure ctrlchterc()

fec1:= fec2:= mydate()
while .t.
   nRecu(5,5,10,70)
   @ 6,6 say "Fecha desde:" Get fec1 valid !empty(fec1)
   @ 7,6 say "      hasta:" Get fec2 valid fec2>=fec1
   read
   if lastkey()==27
      exit
   endif
   xcli:= 0
   acli:= {}
   xr:= 7
   while .t.
      xr++
      @ xr,6 Say "Cliente:" Get xcli Picture "99999999"
      read
      if lastkey()==27
         exit
      endif
      aAdd(aCli,xcli)
   enddo
   if len(aCli)==0
      loop
   endif
   h:= 1
   startprn(,1)
   setcomp(.t.)
   cambioch->(dbsetorder(1))
   opago->(dbsetorder(2))
   opago->(dbseek(dtos(fec1),.t.))
   while opago->(!eof() .and. fecha<=fec2)
      do case
      case opago->codint==1
         //op por operacion a3
	 if cambioch->(dbseek(opago->compr,.f.))
	    if aScan(aCli,cambioch->cliente)>0 
	       //es una orden de pago de estos clientes
	       //ver en la base de cheques si los cheques con q se pago son
	       //cheques de ellos mismos
	       if opago->chterc>0
   	          cheq_ter->(dbsetorder(6))
	          cheq_ter->(dbseek(str(opago->id,5),.f.))
	          while cheq_ter->(!eof() .and. nro_op==opago->id)
 	             if aScan(aCli,cheq_ter->cliente)>0 .or. aScan(aCli,cheq_ter->cli2)>0 
		        titccht(@h)
		        ? opago->id,opago->compr,opago->fecha,cheq_ter->nrocheque,if(cheq_ter->dev_che,"D"," "),cheq_ter->fechacarga,cheq_ter->vtocheque,cheq_ter->importe_ch,cheq_ter->cliente,cheq_ter->cli2,cambioch->cliente
                        if !(cambioch->cliente==cheq_ter->cliente .or. cambioch->cliente==cheq_ter->cli2)
			   ?? "****"
                        endif			
		     endif		     
		     cheq_ter->(dbskip())
	          enddo
	       endif
	    endif
	 endif
      case opago->codint==5
         //egreso de cheques de terceros por varios
         cheq_ter->(dbsetorder(6))
	 cheq_ter->(dbseek(str(opago->id,5),.f.))
	 while cheq_ter->(!eof() .and. nro_op==opago->id)
 	    if left(cheq_ter->depos_cta,1)<>"8" .and. aScan(aCli,cheq_ter->cliente)>0 .or. aScan(aCli,cheq_ter->cli2)>0 
               titccht(@h)
	       ? opago->id,opago->compr,opago->fecha,cheq_ter->nrocheque,if(cheq_ter->dev_che,"D"," "),cheq_ter->fechacarga,cheq_ter->vtocheque,cheq_ter->importe_ch,cheq_ter->cliente,cheq_ter->cli2
	    endif		     
	    cheq_ter->(dbskip())
	 enddo
      endcase
      opago->(dbskip())
   enddo
   eject
   endprn()
enddo
Return

function titccht(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                                                                      Hoja:",str(h++,3)
   ? "    O.PAGO     COMPROBANTE   FECHA      CHEQUE D  F.CARGA FEC.VTO.   IMPORTE  CLIENTE LIBRADOR CLI.OPE."
    //1234567890 123456789012345 12/12/12 1234567890 1 12/12/12 12/12/12 123456789 12345678 12345678 12345678
endif
return
   
Procedure ControlDifTar()
local xdni:= 0
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Titular:" Get xdni Picture "99999999"
   read
   if lastkey()==27
      exit
   endif
   aDatos:= {}
   select cta_tarj
   dbseek(str(xdni,8),.f.)
   while !eof() .and. titular==xdni
      auxfecha:= fecmov
      xsaldo:= 0
      while !eof() .and. titular==xdni .and. fecmov==auxfecha
         xsaldo+= debe-haber
         dbskip()
      enddo
      aAdd(aDatos,{auxfecha,xsaldo,0})
   enddo
   select imputarj
   dbseek(str(xdni,8),.f.)
   while !eof() .and. titular==xdni
      auxfecha:= fecha
      xsaldo:= 0
      while !eof() .and. titular==xdni .and. fecha==auxfecha
         xsaldo+= capital+interes+gastos+sellados+punitorios-acuenta+excesos-ajustes
         dbskip()
      enddo
      xpos:= ascan(aDatos,{|x| x[1]==auxfecha})
      if xpos==0
         aAdd(aDatos,{auxfecha,0,xsaldo})
      else
         aDatos[xpos,3]:= xsaldo
      endif
   enddo
   startprn(,1)
   for xpos:= 1 to len(aDatos)
      if abs(aDatos[xpos,2]-aDatos[xpos,3])>=0.0001
         ? aDatos[xpos,1],str(aDatos[xpos,2],10,4),str(aDatos[xpos,3],10,4)
      endif	 
   endfor
   eject
   endprn()
enddo
Return

Procedure infocupxcom()
cierres->(dbsetorder(2))
cierres->(dbseek(mydate(),.t.))

xPer:= GetCAnt()
dmes:= xPer[2]
dano:= xPer[1]
xfec2:= cierres->feccierre
cierres->(dbskip(-1))
xfec1:= cierres->feccierre+1
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Desde:" Get xFec1 valid !empty(xFec1)
   @ 7,6 Say "Hasta:" Get xFec2 valid xFec2>=xFec1
   read
   if lastkey()==27
      exit
   endif
   acomerc:= {}
   startprn(,1)
   cupones->(dbsetorder(4))
   cupones->(dbseek(dtos(xfec1),.t.))
   while cupones->(!eof() .and. fecpres<=xfec2)
      if Str(cupones->Comercio,5)$"^  100^  101^  103^  106^   99^   98^ 3000^ 3001^"
         cupones->(dbskip())
	 loop
      endif
      xpos:= ascan(acomerc,{|x| x[1]==cupones->comercio})
      if xpos==0
         _rr:= 0
         _r:= ""
         com_deta->(dbseek(str(cupones->comercio),.f.))
	 while com_deta->(!eof() .and. comercio==cupones->comercio)
	    if com_tipo->(dbseek(com_deta->cod_tip,.f.))
	       if com_tipo->bcra<>6 .and. com_tipo->bcra<>0 .and. _rr==0
	          _rr:= com_tipo->bcra
	       endif
	       _r+= "/"+alltrim(com_tipo->descrip)
	    endif
	    com_deta->(dbskip())
	 enddo 
	 _r:= substr(_r,2)
	 if _rr==0
	    _rr:= 6
	 endif
         aAdd(acomerc,{cupones->comercio,1,_r,_rr})
      else
         acomerc[xpos,2]++
      endif
      cupones->(dbskip())
   enddo
   ? "                               Emitido el:",date(),time()
   ? "CUPONES POR COMERCIO, FECHA DE PRESENTACION:",xfec1,xfec2
   setcomp(.t.)
   acomerc:= asort(acomerc,,,{|x,y| str(x[4],2)+str(x[1],10)<str(y[4],2)+str(y[1],10)})
   _rr:= 0
   _can:= 0
   for i:= 1 to len(acomerc)
      if _rr<>acomerc[i,4]
         if _can<>0
  	    ? "CANT DE COMERCIO:",str(_can,10)
	    ?
	 endif    
         ? "RUBRO:",str(acomerc[i,4],2),"********************"
	 _rr:= acomerc[i,4]
	 _can:= 0
      endif
      ? acomerc[i,1],comercio->(cmpreturn(acomerc[i,1],{|| nombre},1,.f.)),str(acomerc[i,2],10),acomerc[i,3]
      _can++
   endfor
   if _can<>0
      ? "CANT DE COMERCIO:",str(_can,10)
      ?
   endif    
   setcomp(.f.)
   eject
   endprn()
enddo 
return

Procedure saldomutuos()
local fec1:= mydate()
if !n_Login()
   Return
endif
if !Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

while .t.
   if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
      fec1:= myDate()-2
   else
      fec1:= myDate()-1
   endif

   nRecu(5,5,20,70)
   @ 6,6 Say "Fecha:" Get fec1
   read
   if lastkey()==27
      return
   endif
   exit
enddo

startprn(,1)
if !PrDev()
   addproceso("SUBDIARIO SALD MUTUOS","SUBDIARIO SALDO DE MUTUOS "+dtoc(fec1))
   _xp:= procesos->(recno())
else
   _xp:= 0
endif
? nExpande(empresa)
? nNegrita("SALDO DE MUTUOS")
? nNegrita("FECHA DE EMISION: "+dtoc(date())+"   SALDO AL: "+dtoc(fec1))
?
SetComp(.t.)
? "----------------------------------------------------------------------------------------------------------------------"
? "CREDITO       DEUDOR                          ULT PAGO MON    CAPITAL    INTERES     GASTOS PUNITORIOS      TOTAL MORA"
? "----------------------------------------------------------------------------------------------------------------------"
psaldocap:= 0
psaldoint:= 0
psaldogto:= 0
psaldopun:= 0
dsaldocap:= 0
dsaldoint:= 0
dsaldogto:= 0
dsaldopun:= 0
_pv:= .t.
Select credpren
dbgotop()
while !eof()
   if fecha<=fec1 .and. abogado==0
      xultpago:= ctod("")
      xsaldocap:= 0
      xsaldoint:= 0
      xsaldogto:= 0
      xsaldopun:= 0
      xultpago:= ctod('')
      xcred:= id
      ctactecp->(dbSetOrder(1))
      ctactecp->(dbSeek(str(xcred,10),.f.))
      while ctactecp->(!eof() .and. cred_id==xcred)
	 if ctactecp->fecha<=fec1
            do case
            case ctactecp->codint=="CAPIT"
      
               xsaldocap+= ctactecp->debe-ctactecp->haber
	 
            case ctactecp->codint=="PAGOC"
      
               xsaldocap+= ctactecp->debe-ctactecp->haber
               xultpago:= ctactecp->fecha
	 
            case ctactecp->codint=="INTER"

               xsaldoint+= ctactecp->debe-ctactecp->haber

            case ctactecp->codint=="PAGOI"

               xsaldoint+= ctactecp->debe-ctactecp->haber
               xultpago:= ctactecp->fecha

            case ctactecp->codint=="GTOAD"

               xsaldogto+= ctactecp->debe-ctactecp->haber

            case ctactecp->codint=="PAGOG"

               xsaldogto+= ctactecp->debe-ctactecp->haber
               xultpago:= ctactecp->fecha

            case ctactecp->codint=="PUNIT"

               xsaldopun+= ctactecp->debe-ctactecp->haber

            case ctactecp->codint=="PAGOP"

               xsaldopun+= ctactecp->debe-ctactecp->haber
               xultpago:= ctactecp->fecha

            endcase
         endif
         ctactecp->(dbSkip())
      enddo
      if round(xsaldocap,2)<>0 .or. round(xsaldoint,2)<>0 .or. round(xsaldogto,2)<>0 .or. round(xsaldopun,2)<>0
	 if _pv
	    _pv:= .f.
	    ? nExpande(empresa)
	    ? nNegrita("SALDO DE MUTUOS")
	    ? nNegrita("FECHA DE EMISION: "+dtoc(date())+"   SALDO AL: "+dtoc(fec1))
	    ?
	    SetComp(.t.)
	    ? "----------------------------------------------------------------------------------------------------------------------"
	    ? "CREDITO       DEUDOR                          ULT PAGO MON    CAPITAL    INTERES     GASTOS PUNITORIOS      TOTAL MORA"
	    ? "----------------------------------------------------------------------------------------------------------------------"
	 endif
         ? id,deudor,deudorcp->(cmpreturn(credpren->deudor,{|| left(nombre,22)},1,.f.))
         ?? "",xultpago
         if moneda==1
            ?? "   $"
            psaldocap += xsaldocap
            psaldoint += xsaldoint
            psaldogto += xsaldogto
            psaldopun += xsaldopun
         else
            ?? " u$s"
            dsaldocap += xsaldocap
            dsaldoint += xsaldoint
            dsaldogto += xsaldogto
            dsaldopun += xsaldopun
         endif      
         ?? "",str(xsaldocap,10,2)
         ?? "",str(xsaldoint,10,2)
         ?? "",str(xsaldogto,10,2)
         ?? "",str(xsaldopun,10,2)
         ?? "",str(xsaldocap+xsaldoint+xsaldogto+xsaldopun,10,2)
         xmora:= getmoramutuo()
         ?? "",str(xmora,3)
      endif
      select credpren
   endif      
   dbskip()   
Enddo
if !_pv
    ? "TOTAL                                                    $"
    ?? "",str(psaldocap,10,2)
    ?? "",str(psaldoint,10,2)
    ?? "",str(psaldogto,10,2)
    ?? "",str(psaldopun,10,2)
    ?? "",str(psaldocap+psaldoint+psaldogto+psaldopun,10,2)
    ? "TOTAL                                                  u$s"
    ?? "",str(dsaldocap,10,2)
    ?? "",str(dsaldoint,10,2)
    ?? "",str(dsaldogto,10,2)
    ?? "",str(dsaldopun,10,2)
    ?? "",str(dsaldocap+dsaldoint+dsaldogto+dsaldopun,10,2)
    setcomp(.f.)
endif
//agregar saldo de cheques
SaldoChGJ(fec1)
eject()
endprn(,,,,,pSubdiarios)
if _xp>0
   endproceso(,_xp)
endif
Return

Procedure CtrlAdrianaBlanco()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   Startprn(,1)
   ? "                               Emitido el:",date(),time()
   ? "Cuentas gestionadas por Adriana Blanco"
   ?   
   ? "CUENTA           NOMBRE                                   FECHA       MONTO"
   ? "---------------------------------------------------------------------------"
   adriblan->(dbsetorder(1))
   adriblan->(dbseek(1,.t.))
   while adriblan->(!eof())
      xtitular:= adriblan->titular
      adriblan->(dbseek(xtitular,.f.,.t.))
      if empty(adriblan->fecout)
         mae_cli->(cmpreturn(adriblan->titular,,1,.f.))
         ? str(adriblan->titular,14),mae_cli->nombre,adriblan->fecha,adriblan->tmonto
      endif
      adriblan->(dbskip())
   enddo
   adriblan->(dbsetorder(2))
   adriblan->(dbseek("   "+str(0,10),.f.,.t.))
   if empty(adriblan->codop)
      adriblan->(dbskip())
   endif
   while adriblan->(!eof())
      xcredito:= adriblan->(codop+str(nrocred))
      mae_cli->(cmpreturn(adriblan->codsolic,,1,.f.))
      adriblan->(dbseek(xcredito,.f.,.t.))
      if empty(adriblan->fecout)
         ? adriblan->codop,adriblan->nrocred,mae_cli->nombre,adriblan->fecha,adriblan->cmonto
      endif
      adriblan->(dbskip())
   enddo
   adriblan->(dbsetorder(1))
   eject()
   endprn()
Return

Procedure ctrlgca()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
xFec1:= mydate()
xFec2:= mydate()
while .t.
    nRecu(5,5,10,70)
    @ 6,6 Say "Fecha desde:" get xFec1
    @ 7,6 Say "      hasta:" get xFec2
    read
    if lastkey()==27
	exit
    endif
    startprn(,1)
    xtot1:= xTot2:= 0
    ? "                               Emitido el:",date(),time()
    ? "Control de Anticipos de Clientes",dtoc(xFec1),dtoc(xFec2)
    ?
    rec_fac->(dbseek(dtos(xFec1),.t.))
    while rec_fac->(!eof() .and. fecha<=xFec2)
	if rec_fac->gca<>0
	    ? rec_fac->recibo,rec_fac->fecha,rec_fac->codop,rec_fac->nrocred,rec_fac->gca
	    if left(rec_Fac->recibo,2)=="B2"
		xtot1+= rec_fac->gca
	    else
		xtot2+= rec_fac->gca
	    endif
	endif
	rec_fac->(dbskip())
    enddo        
    ? "Total B2:",str(xtot1,10,2)
    ? "Total B4:",str(xtot2,10,2)
    ? "   Total:",str(xtot1+xtot2,10,2)
    eject
    endprn()
enddo    
Return

Procedure cartaseg()
return
/* filtrar todas las tarjetas activas.... que no tienen emitida la carta 
de seguro de vida
que no esten en legales (ni extrajud) y que no esten vencidas...
*/
/*
acar:= {{81271,nil},;
        {81285,nil},; */
/*	
acar:= {{81298,nil},;
	{81363,nil},;
	{81386,81542},; */
	
acar:= {{81462,81542},;	
	{81544,81560},;
	{81562,81564},;
	{81566,81796},;
	{81798,81813},;
	{81815,81822},;
	{81824,81838},;
	{81840,81856},;
	{81858,81874},;
	{81876,nil}} 
	
xcont:= 0
ctrlcart->(dbsetorder(2))
for cc:= 1 to len(aCar)
  nc1:= aCar[cc,1]
  if aCar[cc,2]==nil
     nc2:= nc1
  else
     nc2:= aCar[cc,2]
  endif    
  for nc:= nc1 to nc2    
    if ctrlcart->(dbseek(str(nc,10),.f.))
       ctrlcart->(nrlock())
       ctrlcart->fecrecep:= mydate()
       ctrlcart->entregada:= "N"
       ctrlcart->obs:= "NO SE IMPRIMIO - NI SE REENVIO"
       xgestion:= 0
       segvida->(dbsetorder(2))
       if segvida->(dbseek(ctrlcart->titular,.f.))
          segvida->(nrlock())
	  segvida->(dbdelete())
          segvida->(dbunlock())
          segvida->(dbcommit())
	  /*
          xgestion:= segvida->id
	  segvida->fecha:= mydate()
	  tarjetas->(cmpreturn(ctrlcart->titular,,1,.f.))
          mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
          param->(nrlock())
          ncarta:= param->numcarta+1
          param->numcarta:= ncarta
          param->(dbunlock())
          param->(dbcommit())
	  
             StartPrn(.f.,1)
             ?
             ?
	     ?
	     ?
             ?
             ?
             ?
	     if tarjetas->endomi
                ? nNegrita('    Domicilio:'+mae_cli->domicilio)
                ? nNegrita('              Barrio '+Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip})))
                ? nNegrita('              '+Str(mae_cli->CodPost,4)+"-"+mae_cli->Localidad)
                AddCarta(ncarta,mae_cli->codigo,"SEGURO VIDA","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","SEGURO DE VIDA")
             else
                ? nNegrita('    Domicilio:'+tarjetas->domicilio)
                ? nNegrita('              Barrio '+Barrios->(CmpReturn(tarjetas->Barrio,{||Descrip})))
                ? nNegrita('              '+Str(tarjetas->CodPost,4)+"-"+tarjetas->Localidad)
                AddCarta(ncarta,mae_cli->codigo,"SEGURO VIDA","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","SEGURO DE VIDA")
             endif
             ? nNegrita('              N§ Carta:'+AllTrim(Str(ncarta)))
             ?
             ? nNegrita('                                              CORDOBA, '+strfec)
             ?
             ? nNegrita('    Estimado Cliente de Tarjeta Facil Card.   Nro de Gestion:'+str(xgestion,8,0))
             ?
             ? nNegrita('    Se¤or/a: '+mae_Cli->nombre)
             ? nNegrita('                                              USUARIO N§ '+tarjetas->ntarj)
             ?
             ?
             ?   
             PrnPlantilla('seguro.txt')          
             EndPrn(1,.f.,,,,pLaser,.f.)	  
	     xcont++
	     if xcont>30
	        error("30 mas")
		xcont:= 0
	     endif	  
	  */     
       endif
    endif
  endfor    
endfor

Return

Procedure vcartaseg()
/* filtrar todas las tarjetas activas.... que no tienen emitida la carta 
de seguro de vida
que no esten en legales (ni extrajud) y que no esten vencidas...
*/
return
select tarjetas
dbsetorder(1)
dbgotop()
while !eof()
    if tarjetas->titular==tarjetas->dni .and. tarjetas->venc>date()
       if !en_ajt(tarjetas->titular)
          xgestion:= 0
          segvida->(dbsetorder(2))
          if !segvida->(dbseek(tarjetas->titular,.f.))
             segvida->(dbsetorder(1))   
             segvida->(dbgobottom())
             xgestion:= segvida->id+1
             segvida->(ndbappend())
             segvida->dni:= tarjetas->titular
             segvida->titular:= tarjetas->titular
             segvida->id:= xgestion
             segvida->fecha:= mydate()
             segvida->(dbunlock())
             segvida->(dbcommit())
	     mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
             param->(nrlock())
             ncarta:= param->numcarta+1
             param->numcarta:= ncarta
             param->(dbunlock())
             param->(dbcommit())
	  
             StartPrn(.f.,1)
             ?
             ?
	     ?
	     ?
             ?
             ?
             ?
	     if tarjetas->endomi
                ? nNegrita('    Domicilio:'+mae_cli->domicilio)
                ? nNegrita('              Barrio '+Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip})))
                ? nNegrita('              '+Str(mae_cli->CodPost,4)+"-"+mae_cli->Localidad)
                AddCarta(ncarta,mae_cli->codigo,"SEGURO VIDA","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","SEGURO DE VIDA")
             else
                ? nNegrita('    Domicilio:'+tarjetas->domicilio)
                ? nNegrita('              Barrio '+Barrios->(CmpReturn(tarjetas->Barrio,{||Descrip})))
                ? nNegrita('              '+Str(tarjetas->CodPost,4)+"-"+tarjetas->Localidad)
                AddCarta(ncarta,mae_cli->codigo,"SEGURO VIDA","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","SEGURO DE VIDA")
             endif
             ? nNegrita('              N§ Carta:'+AllTrim(Str(ncarta)))
             ?
             ? nNegrita('                                              CORDOBA, '+strfec)
             ?
             ? nNegrita('    Estimado Cliente de Tarjeta Facil Card.   Nro de Gestion:'+str(xgestion,8,0))
             ?
             ? nNegrita('    Se¤or/a: '+mae_Cli->nombre)
             ? nNegrita('                                              USUARIO N§ '+tarjetas->ntarj)
             ?
             ?
             ?   
             PrnPlantilla('seguro.txt')          
             EndPrn(1,.f.,,,,pLaser,.f.)	  
	  endif
       endif
    endif
    dbskip()
    work()
enddo
Return

Procedure lDeudores()
//Listado Alfabetico de Clientes
//detallando Deuda de Credito y/o Tarjeta
local lr:= cr:= ll:= 0
h:= 1
mendesde("INFORMES DE VENCIMIENTOS ALFABETICO","TARJETA Y CREDITO")
StartPrn(,1)
cierres->(dbSetOrder(2))
cierres->(dbSeek(date(),.t.))
cierres->(dbSkip(-1))
dCierreAnt:= cierres->feccierre
dVencAnt:= cierres->fecvenc
Select liquida
dbSetOrder(2)
Select mae_cli
dbSetOrder(2)
dbGoTop()
lr:= mae_cli->(LastRec())
cr:= 0
ll:= maxcol()-10
While !Eof()

   cr++
   say("["+PadR(Replicate('°',ll/lr*cr),ll,' ')+"]",20,5,"W+") 
   say(padc(mae_cli->nombre,ll),21,5,"W+")

   xdni:= mae_cli->codigo
   xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
   xpvez:= .t.
   aCred:= {}
   xucred:= "ZZZZZZZZZ"
   if xcres
      mae_Cred->(cmpreturn(xdni,,1,.f.))
      while mae_Cred->(!eof() .and. CODSOLIC==xdni)
         abonaseg:= 0
	      saldoseg:= 0
         if mae_cred->propio$"S "
            if Empty(mae_Cred->cancelado)
               enajc:= en_AJC(mae_cred->codop,mae_cred->nrocred) 	    
               for iii:= 1 to mae_cred->cuotas
                  xvtocta:= incmonth(Mae_Cred->FecVto,iii-1)
		            xxseg:= 0
		            xseg:= 0
   	            if mae_cred->seguro>0 .and. iii<mae_cred->cuotas .and. !enajc
		               xxseg:= mae_cred->seguro
                     xseg:= saldoseguro(III)
   	               if xseg>0
	                     if iii<=mae_cred->(cuotas-cuotadeu+1)
 	                        abonaseg+= xseg //el monto para pagar el seguro de la primer
                        endif
                        saldoseg+= xseg		
                     endif
                  endif
                  aAdd(aCred,{mae_cred->codop,mae_Cred->nrocred,iii,mae_cred->ImpCuota,xvtocta,ctod(''),mae_cred->ImpCuota,mae_cred->Cuotas,xxseg,xseg,0})
               endfor
               xsaldo:= 0
               xcta:= 0
               xsaldocta:= 0
               cta_cte->(dbSetOrder(1))
               cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
               while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                  xsaldocta:= mae_cred->ImpCuota
                  xcta:= cta_Cte->cuota
                  fu:= ctod('')
                  while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                     xsaldo+= cta_cte->(debe-haber)
                     xsaldocta+= cta_cte->(debe-haber)
                     if fu<cta_cte->fecmov
                        fu:= cta_Cte->fecmov
                     endif
                     cta_cte->(dbskip())
                  enddo
                  if xcta>0
                     xxxppp:= aScan(aCred,{|x| x[1]==mae_cred->codop .and. x[2]==mae_Cred->nrocred .and. x[3]==xcta})
                     aCred[xxxppp,4]:= xsaldocta //le sumo el saldo del seguro
                     aCred[xxxppp,6]:= fu
		               if xsaldocta>=0.01 .and. abonaseg>0
		                  aCred[xxxppp,4]+= abonaseg
			               aCred[xxxppp,11]:= abonaseg
		               endif
                  endif
               enddo
            endif
         endif
         mae_cred->(dbskip())
      enddo
      For iii:= 1 to len(aCred)
         if aCred[iii,4]>=0.01 // .and. aCred[iii,5]<=ctod('31/01/2000')
            xxok:= .t.
            if aj:= caj_cred->(cmpreturn(aCred[iii,1]+Str(aCred[iii,2],10),,1,.f.))
               if caj_cred->abogado==0
                  xabog:= "EXTRA JUDICIAL"
               else
                  xabog:= abogado->(cmpReturn(caj_cred->abogado,{|| Str(codigo)+' - '+nombre },1,.f.))
                  if !str(caj_cred->abogado,1)$"45"
                     xxok:= .f.
                  endif
               endif
            else
               xabog:= ""
            endif
            if xxok
               if xucred<>aCred[iii,1]+str(aCred[iii,2],10)
                  xucred:= aCred[iii,1]+str(aCred[iii,2],10)
                  mae_oper->(cmpreturn(aCred[iii,1],,1,.f.))
                  punitaux:= 0
                  TDeudores(@h)
                  if xpvez
                     ? nNegrita(left(mae_cli->nombre,34)),nNegrita(str(mae_cli->codigo))
                     xpvez:= .f.
                  else
                     ? nNegrita(space(34)),nNegrita(space(8))
                  endif
                  ?? '',aCred[iii,1],str(aCred[iii,2],10),str(aCred[iii,3],2)+"/"+str(aCred[iii,8],2),str(aCred[iii,9],5,0),Str(aCred[iii,7],8,0),aCred[iii,5],Str(aCred[iii,4]+(aCred[iii,4]*punitaux),10,0),aCred[iii,6],xabog

                  mae_cred->(cmpreturn(xucred,,3,.f.))
         		   if mae_cred->descpunt>0
		               xxx:= "Cta. Puntual:"
		               if aCred[iii,11]>0
                        xxx:= "Seg("+str(aCred[iii,11],5,0)+")CP:"
		               endif
                     ?? xxx,str(mae_cred->impcuota-round(mae_cred->impcuota*(mae_cred->descpunt/100),2),7,0)
                     ?? space(12)+"."
                  else
                     ?? space(30)+"."
                  endif
               endif
            endif
         endif
      EndFor
   endif
   //controlar tarjeta
   xliq:= .t.
   if aj:= caj_tarj->(cmpreturn(xdni,,1,.f.))
      if caj_tarj->abogado==0
         xabog:= "EXTRA JUDICIAL"
      else
         xabog:= abogado->(cmpReturn(caj_tarj->abogado,{|| Str(codigo)+' - '+nombre },1,.f.))
         xliq:= str(caj_tarj->abogado,1)$"045"
      endif
   else
      xabog:= ""
   endif
   if xliq
      liquida->(dbSeek(str(xdni+1,8),.t.))
      liquida->(dbSkip(-1))
      if liquida->titular==xdni .and. liquida->fecvenc>=dVencAnt
         IF liquida->sald_act<>0 .or. liquida->dsald_act<>0
            //saldos
            xAjuste:= 0
            xDAjuste:= 0
            xUltPago:= dCierreAnt
            xUP:= ctod('')
            xSaldo:=liquida->sald_act
            xDSaldo:=liquida->dsald_act
            xDescuAcu:= 0
            xDDescuAcu:= 0
            xInteres:= 0
            xIntCob:= 0
            xDInteres:= 0
            xDIntCob:= 0
            xCobroGast:= 0
            xOtrosGastos:= 0
            xDOtrosGastos:= 0
            dPagosAcu:= 0
            dDPagosAcu:= 0
            dTasa:= param->Tasa_Tar/30
            Cta_Tarj->(ordSetFocus(1))
            Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
            While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=Date())
                   do case
                   Case cta_tarj->codint==2 .or. cta_tarj->codint==10
                      xUP:= Cta_Tarj->FecMov
                      if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
                         xdias:= Cta_Tarj->fecmov-xUltPago
                         xInteres+= Round(xSaldo*(dTasa*xdias),2)
                         xSaldo+=Round(xSaldo*(dTasa*xDias),2)

                         xDInteres+= Round(xDSaldo*(dTasa*xdias),2)
                         xDSaldo+=Round(xDSaldo*(dTasa*xDias),2)

                         xUltPago:= Cta_Tarj->FecMov
                      else
                         xdias:= 0
                      endif
                      if Cta_Tarj->Moneda=="D"
                         dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
                         xDSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
                      else
                         dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
                         xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
                      endif
                      if Cta_Tarj->codint==10
                         xCobroGast+= Round(Cta_Tarj->(Haber-Debe),2)
                      endif
                   case Cta_Tarj->CodInt==6 // int cobrados
                      if Cta_Tarj->Moneda=="D"
                         xDIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
                      else
                         xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
                      endif
                   case Cta_Tarj->CodInt==8 // otros gastos
                      if Cta_Tarj->Moneda=="D"
                         xDOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                         xDSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                      else
                         xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                         xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                      endif
                   case Cta_Tarj->CodInt==12 // descuentos
                      if Cta_Tarj->Moneda=="D"
                         xDSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                         xDDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
                      else
                         xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                         xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
                      endif
                   case Cta_Tarj->CodInt==13 // ajuste
                      if Cta_Tarj->Moneda=="D"
                         xDAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                         xDSaldo+= Round(Cta_tarj->(Debe-Haber),2)
                      else
                         xAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                         xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
                      endif
                   EndCase
                Cta_Tarj->(dbSkip())
            EndDo
            dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
            dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xDInteres+xDOtrosGastos-xDDescuAcu+xDAjuste,2)
            IF dSaldoAlDia>0.01
               if xpvez
                  tdeudores(@h)
                  ? nNegrita(left(mae_cli->nombre,34)),nNegrita(str(mae_cli->codigo))
                  xpvez:= .f.
               else
                  ? nNegrita(space(34)),nNegrita(space(8))
               endif
               ?? '',"                         TARJETA: SALDO   $:",Str(dSaldoAlDia,10,2),xUP,xabog
               ?? space(30)+"."
            ENDIF
            IF dDSaldoAlDia>0.01
               if xpvez
                  tdeudores(@h)
                  ? nNegrita(left(mae_cli->nombre,34)),nNegrita(str(mae_cli->codigo))
                  xpvez:= .f.
               else
                  ? nNegrita(space(34)),nNegrita(space(8))
               endif
               ?? '',"                         TARJETA: SALDO U$S:",Str(dDSaldoAlDia,10,2),xUP,xabog
               ?? space(30)+"."
            endif
         endif
      endif
   endif
   dbSkip()
   work()
endDo
eject
endprn()
menhasta()
Return

******************
Function TDeudores(h)
if h==1 .or. prow()>80
   if h>1
      eject
   endif
   SetLpi()
   SetComp(.f.)
   ?? chr(27)+"&d@"
   ? "FACIL S.A.   LISTADO DE DEUDORES ",DATE(),TIME(),"     N§",Str(h++,3)
   SetComp(.t.)
   SetLpi(8)
   ? "DEUDOR                          DOCUMENTO  COD CREDITO     CTA. SEG   M.CUOTA  VENCIM. SALDO CTA. ULT.PAGO OBS"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ?? chr(27)+"&d0D"
//    12345678901234567890123456789012345678901234567890 123 1234567890 12/12 12345678 12345678 1234567890 12345678
//                                                                          TARJETA: SALDO U$S: 1234567890 12/12/12 xabog
endif
return


Procedure lstCtrlCanc()
startprn(,1)
caj_cred->(dbgotop())
while caj_cred->(!eof())
   if caj_cred->propio$"S " .and. empty(caj_cred->cancela) .and. str(caj_cred->abogado,1)$"0456"
      //ver si tiene en cero las cuotas a pagar
      mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
      if mae_cred->cuotadeu==0
         //esto es un error
	 ? mae_cred->codop,mae_cred->nrocred
      endif
   endif
   caj_cred->(dbskip())
enddo
eject
endprn()
Return

Procedure lstReactivaTarj()
local xFec1:= xFec2:= myDate()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha Desde:" Get xFec1 valid !empty(xFec1)
   @ 7,6 Say "Fecha Hasta:" Get xFec2 valid xFec2>=xFec1
   Read
   if lastkey()==27
      exit
   endif
   h:= 1
   startprn(,1)
   ? "Reactivaciones de Tarjetas Periodo:",xfec1,xfec2
   ? "Fecha de Emision:",myDate()
   haj_tarj->(dbsetorder(3))
   haj_tarj->(dbseek(dtos(xfec1),.t.))
   while haj_tarj->(!eof() .and. fecpase<=xFec2)
      mae_cli->(cmpreturn(haj_tarj->titular,,1,.f.))
      ? haj_tarj->titular,mae_cli->nombre,haj_tarj->fecpase
      haj_tarj->(dbskip())
   enddo
   eject
   endprn()
EndDo
Return

Procedure CtaRM(xxFec1,xxFec2,h)
local xfec1:= xfec2:= mydate()
local xsaldo:= 0
local tdebe:= thaber:= 0

if xxFec1==nil
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
endif
cierraRM()
while .t.
   if xxFec1==nil
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha Desde:" Get xFec1 valid !empty(xFec1)
      @ 7,6 Say "Fecha Hasta:" Get xFec2 valid xFec2>=xFec1
      Read
      if lastkey()==27
         exit
      endif
      h:= 1
      startprn(,1)
   else
      xFec1:= xxFec1
      xFec2:= xxFec2
   endif
   ctarm->(dbsetorder(1))
   ctarm->(dbgotop())
   xsaldo:= 0
   while ctarm->(!eof() .and. fecha<xFec1)
      xsaldo+= ctarm->(debe-haber)
      ctarm->(dbskip())
      work()
   enddo
   h:= 1
   tdebe:= thaber:= 0
   titCtaRM(@h,xfec1,xfec2,xxFec1<>nil)
   setcomp(.t.)
   ? xfec1,"               SALDO INICIAL                                                 ",str(xsaldo,10,2)
   setcomp(.f.)
   while ctarm->(!eof() .and. fecha<=xFec2)
      titCtaRM(@h,xfec1,xfec2,.f.)
      xsaldo+= ctarm->(debe-haber)
      setcomp(.t.)
      ? ctarm->fecha,ctarm->codop,ctarm->nrocred,ctarm->nota,ctarm->debe,ctarm->haber,str(xsaldo,10,2)
      setcomp(.f.)
      tdebe+= ctarm->debe
      thaber+= ctarm->haber
      ctarm->(dbskip())
      work()
   enddo
   setcomp(.t.)
   ? "                                                                ",str(tdebe,10,2),str(thaber,10,2),str(tdebe-thaber,10,2)
   ? "Total descubierto:",str(param->rmdispo,10,2)
   if -xsaldo > param->rmdispo
      ? "          En rojo:",str(param->rmdispo+xsaldo,10,2)
   else
      ? "       Disponible:",str(param->rmdispo+xsaldo,10,2)
   endif
   setcomp(.f.)
   if xxfec1==nil
      eject
      endprn()
   else
      exit
   endif
enddo
return

Procedure titCtaRM(h,xfec1,xfec2,forzado)
if h==1 .or. prow()>60 .or. forzado
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   setComp(.t.)
   ? "Cuenta Corriente Creditos RM. Periodo:",xfec1,xfec2,"    Hoja:",Str(h++,3)
   ? "-------------------------------------------------------------------------------------------------"
   ? "  Fecha     Credito     Detalle                                        Debe      Haber      Saldo"
   ? "-------------------------------------------------------------------------------------------------"
    //12345678 123 1234567890 1234567890123456789012345678901234567890 1234567890 1234567890 1234567890
   setComp(.f.)
endif
Return


Procedure ConfPendCred()
local xop
xop:= Confirm("Informe:",{"Resumido","Detallado"})
if xop==0
   return
endif
Startprn(,1)
? "                               Emitido el:",date(),time()
? "         ----------Casa Central---------- -------------Sucursal----------"
? "  Fecha   Pendiente  Problemas  Acumulado  Pendiente  Problemas Acumulado"
tauto:= {0,0}
tnoauto:= {0,0}
select confdat
set filter to tipoconf!="A" .and. empty(frechazo)
ConfDat->(dbsetorder(3))
ConfDat->(dbgobottom())
While ConfDat->(!bof() .and. fecha>=mydate()-30)
   xf:= ConfDat->fecha
   dauto:= {0,0}
   dnoauto:= {0,0}
   while ConfDat->(!bof() .and. fecha==xf)
      if empty(confdat->codop) .and. !"N"$confdat->(datosok+datosokemp)
         sic:= "S"
		   dic:= ""
         //ver si esta autorizado el infocome
         infocome->(dbSetOrder(1))
         if infocome->(dbSeek(confdat->dni,.f.))
            while infocome->(!Eof() .and. dni==confdat->dni)
               if infocome->(empty(codop) .and. fecha>=myDate()-30)
                  if infocome->status=="V"
				         sic:= "S"
                  else
                     if infocome->DATOSOK=="N" //nota de esta forma queda la ultima opcion
		        		      sic:= "N"
                     else
				            sic:= "S"
                     endif
					      dic+= alltrim(infocome->observ)+"-"
                  endif
               endif
               infocome->(dbSkip())
            enddo
         endif
		   //fin infocome
         if xop==2
            ? confdat->dni,confdat->nombre
         endif
		   ximpo:= 0
		   if ConfDat->garantede==0
            if ConfDat->capauto>0
               ximpo:= ConfDat->capauto
            else
		         ximpo:= ConfDat->capital
            endif
		   endif
  		   if ConfDat->sucursal==4
		      nSuc:= 2
		   else
		      nSuc:= 1
		   endif
		   if sic=="N"
            tnoauto[nSuc]+= ximpo
            dnoauto[nSuc]+= ximpo
		   else
            tauto[nSuc]+= ximpo
            dauto[nSuc]+= ximpo
		   endif
         if xop==2
		      if nSuc==1
               ?? "",str(ximpo,10,2),space(10)
		      else
               ?? "",space(10),str(ximpo,10,2)
	    	   endif
		      ?? "",sic,dic
            if mae_cli->(cmpreturn(confdat->dni,,1,.f.))
               if !empty(mae_cli->mailok)
                  ? " Mail Confirmado:",mae_cli->email,mae_cli->mailok
               endif
            endif
		   endif
      endif
      ConfDat->(dbskip(-1))
   enddo
   if dauto[1]+dnoauto[1]+dauto[2]+dnoauto[2]>0
      ? xf,str(dauto[1],10,2),str(dnoauto[1],10,2),str(tauto[1]+tnoauto[1],10,2),str(dauto[2],10,2),str(dnoauto[2],10,2),str(tauto[2]+tnoauto[2],10,2)
   endif
Enddo
select confdat
set filter to 
eject
endprn()
ConfDat->(dbsetorder(1))
Return

Procedure LstCtrlEJ()
startprn(,1)
cta_tarj->(dbsetorder(1))
Select Caj_tarj
dbgotop()
while !eof()
   xtit:= caj_tarj->titular
   xfec1:= caj_tarj->fecha
   cta_tarj->(dbseek(str(xtit,8)+dtos(xfec1+1),.t.))
   while cta_tarj->(!eof() .and. titular==xtit)
      if left(cta_tarj->nrorec,2)$"B2B4"
         ? xtit
      endif
      cta_tarj->(dbskip())
   enddo
   caj_tarj->(dbskip())
enddo
eject
endprn()
Return

Procedure LstAudiCH()
local xfec1
local xfec2
xfec1:= myDate()
xfec2:= myDate()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

While .t.
   nRecu(5,5,11,70)
   @ 7,6 Say "Fecha desde:" color ngetcolor(6) Get xFec1 valid !empty(xFec1)
   @ 8,6 Say "      hasta:" color ngetcolor(6) Get xFec2 valid xFec1<=xFec2
   read
   h:=1
   if lastkey()==27
      exit
   endif
   startprn(,1)
   audich->(dbSetOrder(2))
   audich->(dbSeek(dtos(xFec1),.t.))
   while audich->(!eof() .and. fecha<=xFec2)
      if h==1 .or. prow()>60
         if h>1
	    eject	
	 endif
         ? "                               Emitido el:",date(),time()
	 ? "Auditoria de cheques  Periodo:",xfec1,xfec2,"   Hoja:",str(h++,3)
	 SetComp(.t.)
	 ? "Fecha      Hora   Usuario    Cheque        Importe Cambios "
	 ? "----------------------------------------------------------------"
	 SetComp(.f.)
      endif
      setcomp(.t.)
      ? audich->fecha,audich->hora,left(n_whoami(audich->usuario),10),audich->nrocheque,audich->importe,audich->cambios
      setcomp(.f.)
      audich->(dbskip())
   enddo
   eject
   endprn()
   if xfec2<date()-90
      if confirm("Desea Borrar estos registros de auditoria?",{"No","Si"})==2
         audich->(ndbappend())
         audich->fecha:= date()
         audich->hora:= time()
         audich->usuario:= n_userid()
         audich->estacion:= lnetname()
         audich->cambios:= "Baja Per:"+dtoc(xfec1)+" "+dtoc(xfec2)
         audich->(dbunlock())
         audich->(dbcommit())
         audich->(dbSetOrder(2))
         audich->(dbSeek(dtos(xFec1),.t.))
         while audich->(!eof() .and. fecha<=xFec2)
            audich->(nrlock())
            audich->(dbdelete())
            audich->(dbskip())
         enddo
         audich->(dbunlockall())
         audich->(dbcommitall())     
         Error("Auditoria de cheques borrada","Periodo: "+dtoc(xfec1)+" "+dtoc(xfec2))
      endif
   endif
enddo
Return

Procedure CtrlRendDepJud()
local xfecP1
local xfecP2
local xabog
xfecP1:= fstday(myDate())
xfecP2:= myDate()
xabog:= 0
While .t.
   nRecu(5,5,11,70)
   @ 6,6 Say "Abogado:"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| xx:= AyuAbogado(@xAbog),Say(abogado->nombre,6,30),xx}
   @ 7,6 Say "Fecha desde:" color ngetcolor(6) Get xFecP1 valid !empty(xFecP1)
   @ 8,6 Say "      hasta:" color ngetcolor(6) Get xFecP2 valid xFecP1<=xFecP2
   read
   h:=1
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aReng:= {}
   select depjud
   dbSetOrder(3)
   dbSeek(dtos(xFecP1),.t.)
   While !Eof() .and. Fecha<=xFecP2
      if importe>10
         xok:= .f.
         if !empty(codop)
            xok := en_ajc(codop,nrocred) .and. caj_cred->abogado==xabog
            if xok
               mae_cred->(cmpreturn(depjud->(codop+str(nrocred)),,3,.f.))
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
               xcta:= PadR(AllTrim(codop)+"/"+AllTrim(str(nrocred)),10)
               //ver si no registra pago desde 5 dias antes de la fecha
               //sino no esta ok
               fultpago:= ctod('')
               cta_cte->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
               while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
                  if cta_cte->codint==2 ;
                     .and. left(cta_cte->recibo,2)=="B3"
                     if cta_cte->fecalt>fultpago
                        fultpago:= cta_cte->fecalt
                     endif
                  endif
                  cta_cte->(dbskip())
                  work()
               enddo
               if fultpago >= Fecha-5
                  xok:= .f.
               endif
            endif
         else
            xok := en_ajt(titular) .and. caj_tarj->abogado==xabog
            if xok
               mae_cli->(cmpreturn(depjud->titular,,1,.f.))
               xcta:= str(titular,10)
               //ver si no registra pago desde 5 dias antes de la fecha
               //sino no esta ok
               fultpago:= ctod('')
               aj_tarj->(dBSeek(str(caj_tarj->titular),.f.))
               while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
                  if aj_tarj->codint==2
                     if aj_tarj->fecmov>fultpago
                        fultpago:= aj_tarj->fecmov
                     endif
                  endif
                  aj_tarj->(dbSkip())
                  work()
               endDo
               if fultpago >= fecha-5
                  xok:= .f.
               endif
            endif
         endif
         if xok
            xpos:= aScan(aReng,{|x| x[1]==xcta .and. x[2]==ctabanc})
            if xpos==0
               aAdd(aReng,{xcta,ctabanc,MAE_CLI->NOMBRE,IMPORTE,FECHA})
            else
               aReng[xpos,4]:= importe
               aReng[xpos,5]:= fecha
            endif
         endif
      endif
      dbSkip()
   Enddo
   aReng:= aSort(aReng,,,{|x,y| dtos(x[5])+x[1]+x[2] < dtos(y[5])+y[1]+y[2]})
   xpedidoant:= ctod('')
   For xpos:= 1 to len(aReng)
      titCtrlRendDepJud(@h,xAbog)
      if xpedidoant<>aReng[xpos,5]
         ?
         ? nNegrita("Pedido: "+dtoc(aReng[xpos,5]))
         ?
         xpedidoant:= aReng[xpos,5]
      endif
      ? aReng[xpos,1],aReng[xpos,2],aReng[xpos,3],str(aReng[xpos,4],7,2)
   EndFor
   Eject
   EndPrn()
Enddo
Return

function titCtrlRendDepJud(h,xAbog)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(empresa),"                    Hoja Nø",Str(h,3)
   ?
   ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
   ?
   ? "                      Por medio de la presente le reiteramos pedido de"
   ? "retiro de fondos de las siguientes cuentas o en su defecto darnos  una"
   ? "respuesta al pedido anterior:"
   ?
   h++
endif
return

Procedure arqparcial()
if arqcaj->(dbseek(dtos(mydate()),.f.))
    //ya realizo el primer arqueo.... ver si no hay un segundo
    xcant:= 0
    while arqcaj->(!eof() .and. fecha==mydate())
	xcant++
	arqcaj->(dbskip())
    enddo
    if xcant>=2
	Error("Arqueo ya realizado "+alltrim(str(xcant))+" veces","LLamar al supervisor")
	if !n_Login()
    	    Return
	endif
	if !Autorizado({"EXTRASUP"})
    	    Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
    	    Return
	endif
	Error("Ahora ingresar la clave del cajero")
    endif
endif

if !n_Login()
   Return
endif

xxuserid:= n_userid()

_pesos:= 0
_dolares:= 0
_euros:= 0
_ce:= 0
xtotalpe:= 0
/*
xrtape:= GetTotalPE(2,mydate())
if xrtape[1,2,4]<>nil .and. xrtape[1,2,2]==mydate()
   xtotalpe:= xrtape[1,2,4]+xrtape[1,2,5]
   xhorape:= xrtape[1,2,3]
endif     
*/
_ce:= xtotalpe

paso:= 1
While .t.
   nRecu(5,5,11,70)                                 
   @ 6,6 Say "        Pesos:" Get _pesos   Picture "99999999999.99" valid _pesos>=0
   @ 7,6 Say "      Dolares:" Get _dolares Picture "99999999999.99" valid _dolares>=0
   @ 8,6 Say "        Euros:" Get _euros   Picture "99999999999.99" valid _euros>=0
   //@10,6 Say "Cobro express:" Get _ce Picture "9999999.99" valid _ce>=0
   read
   if lastkey()==27
      exit
   endif
   if paso==1
      nRecu(5,5,11,70)
      oldpesos:= _pesos
      olddolar:= _dolares
      oldeuros:= _euros
      oldce:= _ce
      _pesos:= 0
      _dolares:= 0
      _euros:= 0
      paso:=2
      Error("Ahora ingresar la clave del cajero que recibe")
      if !n_Login()
         Return
      endif
      nnuserid:= n_userid()
   else
      if _pesos<>oldpesos .or. ;
         _dolares<>olddolar .or. ;
	 _euros<>oldeuros .or. ;
	 _ce<>oldce
	 Error("Error en montos","Volver a iniciar todo")
	 return
      endif            
      _arqid:= ActRecurso(70)   
      arqcaj->(ndbappend())
      arqcaj->id:= _arqid
      arqcaj->fecha:= mydate()
      arqcaj->hora:= time()
      arqcaj->userid:= xxuserid
      arqcaj->nuserid:= nnuserid
      arqcaj->pesos:= _pesos
      arqcaj->dolares:= _dolares
      arqcaj->euros:= _euros
      arqcaj->cobroexp:= _ce
      CTRLCAJA(_ARQID,_pesos,_dolares,_euros,_ce)
      dbunlockall()
      dbcommitall()
      menDesde("Aguarde hasta que se imprima la tira")
      while file(__tiraaux)
      enddo
      
      _b2:= strzero(GetRecurso(8)[1],8)
      _b3:= strzero(GetRecurso(34)[1],8)
   
      xidp:= 0
      xidv:= 0
      xidd:= 0
      xide:= 0

      if arqcaj->DifPesos<>0
         if arqcaj->DifPesos>0
            xdeta:= "FALTANTE DE CAJA M"
            xtipo:= 20
   	    xingegr:= "E"	    
	    xcomp:= n_whoami(arqcaj->userid)
         else
            xdeta:= "SOBRANTE DE CAJA M"
            xtipo:= 21
	    xingegr:= "I"	    
	    xcomp:= n_whoami(arqcaj->userid)
         endif      	 
         xidp:= ActRecurso(42)
         movcaja->(ndbAppend())
         movcaja->ID         := xidp
         movcaja->CAJA       := 1
         movcaja->TIPOGAS    := xtipo
         movcaja->FECHA      := arqcaj->fecha
         movcaja->HORA       := arqcaj->hora
         movcaja->INGEGR     := xingegr
         movcaja->NROCOMP    := xcomp
         movcaja->DESCRIP    := xdeta
         movcaja->MONTO      := abs(arqcaj->difpesos)
         movcaja->pesos      := abs(arqcaj->difpesos)
         movcaja->dolar      := 0
         movcaja->euros      := 0
         movcaja->userid:= arqcaj->userid
         movcaja->numtira:= 0
      endif
      if arqcaj->DifDolares<>0
         if arqcaj->DifDolares>0
            xdeta:= "FALTANTE DE CAJA M"
            xtipo:= 20
   	    xingegr:= "E"	    
	    xcomp:= n_whoami(arqcaj->userid)
         else
            xdeta:= "SOBRANTE DE CAJA M"
            xtipo:= 21
	    xingegr:= "I"	    
	    xcomp:= n_whoami(arqcaj->userid)
         endif      	 
         xidd:= ActRecurso(42)
         movcaja->(ndbAppend())
         movcaja->ID         := xidd
         movcaja->CAJA       := 1
         movcaja->TIPOGAS    := xtipo
         movcaja->FECHA      := arqcaj->fecha
         movcaja->HORA       := arqcaj->hora
         movcaja->INGEGR     := xingegr
         movcaja->NROCOMP    := xcomp
         movcaja->DESCRIP    := xdeta
         movcaja->MONTO      := abs(arqcaj->difdolares)
         movcaja->dolar      := abs(arqcaj->difdolares)
         movcaja->userid:= arqcaj->userid
         movcaja->numtira:= 0
      endif
      if arqcaj->DifEuros<>0
         if arqcaj->DifEuros>0
            xdeta:= "FALTANTE DE CAJA M"
            xtipo:= 20
	    xingegr:= "E"	    
	    xcomp:= n_whoami(arqcaj->userid)
         else
            xdeta:= "SOBRANTE DE CAJA M"
            xtipo:= 21
	    xingegr:= "I"	    
	    xcomp:= n_whoami(arqcaj->userid)
         endif      	 
         xide:= ActRecurso(42)
         movcaja->(ndbAppend())
         movcaja->ID         := xide
         movcaja->CAJA       := 1
         movcaja->TIPOGAS    := xtipo
         movcaja->FECHA      := arqcaj->fecha
         movcaja->HORA       := arqcaj->hora
         movcaja->INGEGR     := xingegr
         movcaja->NROCOMP    := xcomp
         movcaja->DESCRIP    := xdeta
         movcaja->MONTO      := abs(arqcaj->difeuros)
         movcaja->euros      := abs(arqcaj->difeuros)
         movcaja->userid:= arqcaj->userid
         movcaja->numtira:= 0
      endif
   
      fh:= fCreate(__tiraaux)
      fWrite(fh,"ARQUEO PARCIAL Nø: "+Str(arqcaj->id,10)+chr(13)+chr(10))
      fWrite(fh,"Fecha:"+dtoc(arqcaj->fecha)+" "+arqcaj->hora+""+chr(13)+chr(10))
      fWrite(fh,"Arqueo  Pesos: "+Str(arqcaj->Pesos,12,2)+""+chr(13)+chr(10))
		if arqcaj->Dolares<>0
	      fWrite(fh,"      Dolares: "+Str(arqcaj->Dolares,12,2)+""+chr(13)+chr(10))
		endif
		if arqcaj->Euros<>0
	      fWrite(fh,"        Euros: "+Str(arqcaj->Euros,12,2)+""+chr(13)+chr(10))
		endif
		if arqcaj->Vales<>0
	      fWrite(fh,"        Vales: "+Str(arqcaj->Vales,12,2)+""+chr(13)+chr(10))
		endif
      //fWrite(fh,"Cobro Express: "+Str(arqcaj->Cobroexp,10,2)+""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,"Ultimo Recibo B-0002-"+_b2+""+chr(13)+chr(10))
      fWrite(fh,"Ultimo Recibo B-0003-"+_b3+""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      if arqcaj->DifPesos<>0
         xxx:= "("+alltrim(str(xidp))+")"
         if arqcaj->DifPesos>0
            xxx+= " Fal. Pesos: "
         else
            xxx+= " Sob. Pesos: "
         endif
         fWrite(fh,xxx+Str(abs(arqcaj->DifPesos),10,2)+""+chr(13)+chr(10))
      endif     
      if arqcaj->DifDolares<>0
         xxx:= "("+alltrim(str(xidd))+")"
         if arqcaj->DifDolares>0
            xxx+= " Fal. Dolares: "
         else
            xxx+= " Sob. Dolares: "
         endif
         fWrite(fh,xxx+Str(abs(arqcaj->DifDolares),12,2)+""+chr(13)+chr(10))
      endif
      if arqcaj->DifEuros<>0
         xxx:= "("+alltrim(str(xide))+")"
         if arqcaj->DifEuros>0
            xxx+= " Fal. Euros: "
         else
            xxx+= " Sob. Euros: "
         endif             
         fWrite(fh,xxx+Str(abs(arqcaj->DifEuros),12,2)+""+chr(13)+chr(10))
      endif
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,"Cargado Por: "+n_whoami(arqcaj->userid)+""+chr(13)+chr(10))
      fWrite(fh,"Firma y Aclaracion:"+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,"Recibido Por: "+n_whoami(arqcaj->nuserid)+""+chr(13)+chr(10))
      fWrite(fh,"Firma y Aclaracion del que recibe:"+chr(13)+chr(10))
      fClose(fh)
      grabatira(__tiraaux)
      __t:= spooler_tira(__tiraaux,__tira)
      menhasta()
      exit
   endif      
enddo
return


function mailsinformecaja()

      CTRLCAJA(,,,,,.t.) //por mail
return



Function CtrlCaja(_arqid,_pesos,_dolares,_euros,_ce,pormail)
Local aIng:= {}
Local si:= 0
Local aEgr:= {}
Local se:= 0
Local aIng2:= {}
Local si2:= 0
Local aEgr2:= {}
Local se2:= 0
Local ctrlabo:= {}
local pautom
ifnil(@_arqid,0)
ifnil(@pormail,.f.)
pautom:= _arqid<>0
if !pautom
   if !pormail
	   if !n_Login()
    	  Return
	   endif
	   if !Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
    	  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	      Return
	   endif
	endif
endif

While .t.

   si:= 0
   se:= 0
   aIng:= {}
   aEgr:= {}

   aIng2:= {}
   si2:= 0
   aEgr2:= {}
   se2:= 0


   ctrlAbo:= {}
   xctrlabo:= "N"
   xDetMon:= "N"
   xCaja:= 1
   fec1:= fec2:= myDate()
   if !pautom
	   if !pormail
	      nRecu(5,5,10,70)
	      @ 6,6 Say "Fecha Desde:" Get fec1 Valid !Empty(fec1)
	      @ 7,6 Say "      Hasta:" Get fec2 Valid fec2>=fec1
	      @ 8,6 Say "Ctrl. Abog.:" Get xCtrlAbo Picture "!" valid xCtrlAbo$"SN"
	      @ 9,6 Say "Det.Moneda.:" Get xDetMon Picture "!" valid xDetMon$"SN"
	      @10,6 Say "Caja N§" Get xCaja Picture "9" valid xcaja==1 .or. xcaja==2
	      read
	      if lastkey()==27
	         exit
	      endif
	   else
		  xCtrlAbo:= "S"
		  xDetMon:= "F"
		  xCaja:= 1
	   endif
   endif    
   ldisc:= xDetMon=="S"
   h:= 1
   xtotalpe:= 0
   if fec1==fec2 .and. fec1==mydate()
      xrtape:= GetTotalPE(xCaja*2,fec1)
      if xrtape[1,2,4]<>nil .and. xrtape[1,2,2]==fec1
         xtotalpe:= xrtape[1,2,4]+xrtape[1,2,5]
         xhorape:= xrtape[1,2,3]
      endif     
   endif      
   if !pautom
		if !pormail
	      startprn(,1)
    	  if ldisc
        	 SetOrientation(1)
	      endif
		else
			//inicia el pdf
			StartPrint(,1)
		endif
   endif     
   si++
   aAdd(aIng,{"Cobro CH.3§",0,0,0,0,0})
   xtot1:= 0
   xtot2:= 0
   xtot3:= 0
   xtot4:= 0
   xtot5:= 0
   xtot6:= 0
   if xcaja==1
      select opago
      dbSetOrder(3)
      dbSeek(dtos(fec1),.t.)
      while !eof() .and. fecegr<=fec2
         if !anulada
            if opago->codint==5
               xtot1+= opago->ingefec
               xtot6+= opago->ingbono
               xtot2+= opago->ingchqdev
               xtot3+= opago->ingbanco
               xtot4+= opago->ingotros
               xtot5+= opago->recgas
            endif
         endif
         dbSkip()
      enddo
   endif
   aIng[si,2]+= xtot1+xtot2+xtot6
   aIng[si,5]+= xtot6
   xRecGasCHD:= xtot5
   si++
   aAdd(aIng,{"Ingresos Varios",0,0,0,0,0})
   xing:= xegr:= 0
   xding:= xdegr:= 0
   xbing:= xbegr:= 0
   xbning:= xbnegr:= 0
   xsing:= 0
   xsding:= 0
   xsbing:= 0
   xsbning:= 0
   select movcaja
   dbSetOrder(1)
   dbSeek(dtos(fec1),.T.)
   while !Eof() .and. Fecha<=fec2
      if caja==xcaja
         if ingegr=="I"
            if !(tipogas==20 .or. tipogas==21)
               xing+= monto
               xding+= dolar
               xbing+= bonos
               xbning+= lecop
            else
               if !arqueos->(cmpreturn(dtos(movcaja->fecha),,2,.f.))
                  xsing+= monto
                  xsding+= dolar
                  xsbing+= bonos
                  xsbning+= lecop
               endif
            endif
         endif
      endif
      dbSkip()
      work()
   Enddo
   aIng[si,2]+= xIng
   aIng[si,3]+= xdIng
   aIng[si,4]+= xbIng
   aIng[si,5]+= xbnIng

   si++
   aAdd(aIng,{"Transf.Moneda",0,0,0,0,0})
   se++
   aAdd(aEgr,{"Transf.Moneda",0,0,0,0,0})
   xdifmon:= 0
   xing:= xegr:= 0
   xding:= xdegr:= 0
   xbing:= xbegr:= 0
   xbning:= xbnegr:= 0
   select transf
   dbSetOrder(1)
   dbSeek(dtos(fec1),.T.)
   while !Eof() .and. Fecha<=fec2
      xing+= ipesos+idolar+ibonos+ilecop
      xding+= idolar
      xbing+= ibonos
      xbning+= ilecop
      xegr+= epesos+edolar+ebonos+elecop
      xdegr+= edolar
      xbegr+= ebonos
      xbnegr+= elecop
      dbSkip()
      work()
   Enddo
   //xdifmon:= round(xing-xegr,2)
   aIng[si,2]+= xIng
   aIng[si,3]+= xdIng
   aIng[si,4]+= xbIng
   aIng[si,5]+= xbnIng
   aEgr[se,2]+= xEgr
   aEgr[se,3]+= xdEgr
   aEgr[se,4]+= xbEgr
   aEgr[se,5]+= xbnEgr


   si++
   aAdd(aIng,{"Ventas Promocion Efectivo",0,0,0,0,0})
   tneto:= 0
   tiva:= 0
   tdneto:= 0
   tdiva:= 0
   ventas->(dbSetOrder(1))
   ventas->(dbSeek(dtos(fec1),.t.))
   while ventas->(!Eof() .and. fecha<=fec2)
      if empty(ventas->cupon)
         tneto+= ventas->neto
         tiva+= ventas->iva
         if ventas->moneda=="D"
            tdneto+= ventas->neto
            tdiva+= ventas->iva
         endif
      endif
      ventas->(dbSkip())
   enddo
   aIng[si,2]+= tneto+tIva
   aIng[si,3]+= tdneto+tdIva

   si++
   aAdd(aIng,{"Retiro de Banco",0,0,0,0,0})
   si2++
   aAdd(aIng2,{"Retiro de Banco",0,0,0,0,0})

   xextr:= 0
   xextrd:= 0
   xextrb:= 0
   xextrbn:= 0
   xextre:= 0
   xextr2:= 0
   xextrd2:= 0
   xextrb2:= 0
   xextrbn2:= 0
   xextre2:= 0
   select depobco
   dbSetOrder(1)
   dbSeek(dtos(fec1),.t.)
   while !Eof() .and. Fecha<=fec2
      if depext=="E"
         if Fecha<ctod("28/01/2002")
            xextr+= monto
            do case
            case moneda=="D"
               xextrd+= monto
            case moneda=="B"
               xextrb+= monto
            case moneda=="N"
               xextrbn+= monto
            case moneda=="E"
               xextre+= monto
            endcase
         else
            xextr2+= monto
            do case
            case moneda=="D"
               xextrd2+= monto
            case moneda=="B"
               xextrb2+= monto
            case moneda=="N"
               xextrbn2+= monto
            case moneda=="E"
               xextre2+= monto
            endcase
         endif
      endif
      dbSkip()
      work()
   Enddo
   aIng[si,2]+= xExtr
   aIng[si,3]+= xExtrd
   aIng[si,4]+= xExtrb
   aIng[si,5]+= xExtrbn
   aIng[si,6]+= xExtre
   aIng2[si2,2]+= xExtr2
   aIng2[si2,3]+= xExtrd2
   aIng2[si2,4]+= xExtrb2
   aIng2[si2,5]+= xExtrbn2
   aIng2[si2,6]+= xExtre2

   si++
   aAdd(aIng,{"Moneda Extranjera",0,0,0,0,0})
   xdifmon:= 0
   select difmon
   dbSetOrder(1)
   dbSeek(dtos(fec1),.t.)
   while !Eof() .and. Fecha<=fec2
      xdifmon+= monto
      dbSkip()
      work()
   Enddo

   xcobdolar:= 0
   xcobbonos:= 0
   xcoblecop:= 0
   xtotbolsos:= 0
   xtotgca:= 0
   //diferencias de cotizacion
   rec_fac->(dbSetOrder(1))
   rec_Fac->(dbSeek(dtos(fec1),.t.))
   while rec_fac->(!Eof() .and. fecha<=fec2)
      if rec_fac->totp<>0 .or. rec_fac->totd<>0 .or. rec_fac->totb<>0
         if (xcaja==1 .and. left(rec_fac->recibo,2)$"B2B3") .or. (xcaja==2 .and. left(rec_fac->recibo,2)$"B4B5")
            xdifmon+= rec_fac->((bonos+lecop+pesos+dolar)-(totp+totd+totb))
            xcobdolar+= rec_fac->dolar
            xcobbonos+= rec_fac->bonos
            xcoblecop+= rec_fac->lecop
	 endif    
      endif
      if (xcaja==1 .and. left(rec_fac->recibo,2)$"B2B3") .or. (xcaja==2 .and. left(rec_fac->recibo,2)$"B4B5")
         xtotgca+= rec_Fac->gca
      endif

      rec_fac->(dbSkip())
   enddo


   aIng[si,2]+= xDifMon
   si++
   aAdd(aIng,{"Cobr. en $ y Bon.",0,xCobDolar,xCobBonos,xcoblecop,0})
   
   si++
   aAdd(aIng,{"Cobr. G.C.A.",xtotgca,0,0,0,0})

   xp:= 0
   xd:= 0
   xb:= 0
   xbn:= 0
   if rec_DOL->(cmpreturn(dtos(fec1),,1,.t.))
      while rec_dol->(!Eof() .and. fecha<=fec2)
         if (xcaja==1 .and. left(rec_dol->recibo,2)$"B2B3") .or. (xcaja==2 .and. left(rec_dol->recibo,2)$"B4B5")
            xp+= rec_dol->pesos
            xd+= rec_dol->dolar
            xb+= rec_dol->bonos
            xbn+= rec_dol->lecop
	 endif
         rec_dol->(dbSkip())
      enddo
   endif
   si++
   aAdd(aIng,{"Cobr. CTAS DOL.",xp+xd+xb+xbn,xd,xb,xbn,0})

   xtotal:= 0
   xp:= 0
   xb:= 0
   xl:= 0
   xd:= 0
   cobdolar->(dbSetOrder(2))
   cobdolar->(dbSeek(dtos(fec1),.t.))
   while cobdolar->(!Eof() .and. fecha<=fec2)
      if cobdolar->sucursal==xcaja*2
         xtotal+= cobdolar->total
         xp+= cobdolar->pesos
         xb+= cobdolar->bonos
         xl+= cobdolar->lecop
         xd+= cobdolar->dolar
      endif	
      cobdolar->(dbSkip())
   enddo
   si++
   aAdd(aIng,{"Actas Cred.Dol.",xp+xb+xl+xd,xd,xb,xl,0})

   ///
   totip:= totib:= totibn:= totid:= totie:= 0
   totep:= toteb:= totebn:= toted:= totee:= 0
   select cam_mon
   dbSeek(dtos(fec1),.t.)
   while !Eof() .and. fecha<=fec2
     if sucursal==if(xcaja==1,2,4)
      if CV==1 //compra
         do case
         case MONEDA==1     //1-dolar
            do case
            case MONPOR==1    //dolar
               totid+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totid+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totid+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totid+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totid+= IMPOR1
               totee+= IMPOR2
            endcase
         case MONEDA==2     //2-lecor
            do case
            case MONPOR==1    //dolar
               totib+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totib+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totib+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totib+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totib+= IMPOR1
               totee+= IMPOR2
            endcase
         case MONEDA==3     //3-lecop
            do case
            case MONPOR==1    //dolar
               totibn+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totibn+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totibn+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totibn+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totibn+= IMPOR1
               totee+= IMPOR2
            endcase
         case MONEDA==5     //5-euros
            do case
            case MONPOR==1    //dolar
               totie+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totie+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totie+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totie+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totie+= IMPOR1
               totee+= IMPOR2
            endcase
         endcase
      else
         do case
         case MONEDA==1     //1-dolar
            do case
            case MONPOR==1    //dolar
               toted+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               toted+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               toted+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               toted+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               toted+= IMPOR1
               totie+= IMPOR2
            endcase
         case MONEDA==2     //2-lecor
            do case
            case MONPOR==1    //dolar
               toteb+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               toteb+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               toteb+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               toteb+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               toteb+= IMPOR1
               totie+= IMPOR2
            endcase
         case MONEDA==3     //3-lecop
            do case
            case MONPOR==1    //dolar
               totebn+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               totebn+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               totebn+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               totebn+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               totebn+= IMPOR1
               totie+= IMPOR2
            endcase
         case MONEDA==5     //5-euros
            do case
            case MONPOR==1    //dolar
               totee+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               totee+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               totee+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               totee+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               totee+= IMPOR1
               totie+= IMPOR2
            endcase
         endcase
      endif
     endif
     dbskip()
   enddo
   si++
   aAdd(aIng,{"CAMBIOS DE MONEDA",totip+totib+totid+totibn+totie,totid,totib,totibn,totie})
   se++
   aAdd(aEgr,{"CAMBIOS DE MONEDA",totep+toteb+toted+totebn+totee,toted,toteb,totebn,totee})
   
   
   //alquileres
   if xcaja==1 .and. fec1>=ctod("01/08/2011")
      xalq:= 0
      nuse("ALQ/RECIBOS",{"ALQ/RECIBOS1","ALQ/RECIBOS2","ALQ/RECIBOS3"},.T.,.T.)
      recibos->(dbSetOrder(3))
      recibos->(dbSeek(dtos(fec1),.t.))
      while recibos->(!eof() .and. fecha<=fec2)
         if recibos->contrato==318
            _bn:= .f.
         else
            _bn:= recibos->bn
         endif
         if !(recibos->anulado .or. _bn)
            if recibos->fecha<ctod("29/04/2015") .or. recibos->contrato==318
               xalq+= recibos->(alquiler+impuestos+expensas+agua+luz+punitorios+gastos+acuenta-descuento)
            else
               xalq+= recibos->(alquiler+acuentaalq-desc_alq)
            endif
            //xalq+= recibos->(alquiler+impuestos+expensas+agua+luz+punitorios+gastos+acuenta-descuento)
         endif
         recibos->(dbSkip())
      enddo
      recibos->(ndbclosearea())
      si++
      aAdd(aIng,{"ALQUILERES COBR..",xalq,0,0,0,0})
   endif
   
   //fin de alquileres



   //pago de servicios
   xTotEfe:= 0
   xTotDolar:= 0
   xTotBonos:= 0
   xTotLecop:= 0
   xTotBco:= 0
   select cupones
   dbSetOrder(7)
   dbSeek(dtos(fec1),.t.)
   While cupones->(!Eof() .and. FechaConf<=Fec2)
      if (xcaja==1 .and. cupones->caja==0) .or. cupones->caja==xcaja
         if AllTrim(cupones->CuentaDeb)=="EFE"
            xtotEfe+= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
            xtotDolar+= cupones->dolar
            xtotBonos+= cupones->bonos
            xtotLecop+= cupones->lecop
         else
            xtotBco+= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
         endif
      endif
      cupones->(dbSkip())
      work()
   EndDo
   select detadeb
   dbSetOrder(3)
   dbSeek(dtos(fec1),.t.)
   While detadeb->(!Eof() .and. FechaConf<=Fec2)
      if (xcaja==1 .and. detadeb->caja==0) .or. detadeb->caja==xcaja
         if AllTrim(detadeb->CuentaDeb)=="EFE"
            xtotEfe+= round(detadeb->total,2)
            xtotDolar+= detadeb->dolar
            xtotBonos+= detadeb->bonos
            xtotLecop+= detadeb->lecop
         else
            xtotBco+= round(detadeb->total,2)
         endif
      endif
      detadeb->(dbSkip())
      work()
   EndDo
   se++
   aAdd(aEgr,{"Pago de Impuestos y Servicios",0,0,0,0,0})
   aEgr[se,2]+= xTotBco+xTotEfe
   aEgr[se,3]+= xTotDolar
   aEgr[se,4]+= xTotBonos
   aEgr[se,5]+= xTotLecop
   si++
   aAdd(aIng,{"Imp. y Serv. por banco",0,0,0,0,0})
   aIng[si,2]+= xTotBco

   if xcaja==1
      /// ver si hay cobros de mutos de rotagraf
      atotleg:= {}
      xtotcheq:= 0
      xtotcpp:= 0
      xtotcpd:= 0
      if fec1>=ctod("07/02/2006")
         select recibocp
         dbSetOrder(2)
         dbSeek(dtos(fec1),.t.)
         While recibocp->(!Eof() .and. Fecha<=Fec2)
            if recibocp->moneda==2
               xtotcpd+=  round(recibocp->(interes+capital-((pinteres+pcapital)/dolar)),2) //solo el dolar
               xtotcpp+= round(recibocp->(pinteres+pcapital)+(recibocp->(interes+capital-((pinteres+pcapital)/dolar))),2) //va el total
            else
               xtotcpp+= round(recibocp->(interes+capital),2)
	       if !empty(recibocp->cheque)
	          xtotcheq+= round(recibocp->(interes+capital),2)
	       endif	
	    endif
            if recibocp->legales<>0
               apos:= ascan(atotleg,{|x| x[1]==recibocp->abogado})
	       if apos==0
	          aAdd(atotleg,{recibocp->abogado,recibocp->legales})
	       else
	          atotleg[apos,2]+= recibocp->legales
	       endif	       
	    endif   
            recibocp->(dbSkip())
            work()
         EndDo
         for jj:= 1 to len(atotleg)
            if atotleg[jj,2]<>0
               si++
               aAdd(aIng,{"Cobranza Mutuos "+ABOGADO->(cmpreturn(atotleg[jj,1],{|| nombre },1,.f.)),atotleg[jj,2],0,0,0,0})
            endif
         endfor	 
      else
         xtotcpp:= 0
         select ctactecp
         dbSetOrder(2)
         dbSeek(dtos(fec1),.t.)
         While ctactecp->(!Eof() .and. Fecha<=Fec2)
            if ctactecp->codint$"^PAGOG^PAGOI^PAGOP^PAGOC^"
               xtotcpp+= ctactecp->(haber-debe)
            endif
            ctactecp->(dbSkip())
            work()
         EndDo
      endif
      si++
      aAdd(aIng,{"Cobros Creditos Prendarios",0,0,0,0,0})
      aIng[si,2]+= xTotCPP
      aIng[si,3]+= xTotCPD
      se++
      aAdd(aEgr,{"Cobros Creditos Prendarios CH",0,0,0,0,0})
      aEgr[se,2]+= xtotcheq
   endif


   //calculo de cobranza

   select impupago
   dbSetOrder(2)
   ttotcob:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   xtotcob:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   xcuotb1:= xcuotb2:= xcuotee:= xcuotbs:= xcuotba:= xcuotbn:= xcuotbe:= xmcuotbe:= xcuotbm:= xcuotbo:= 0
   xgastb1:= xgastb2:= xgastee:= xgastbs:= xgastba:= xgastbn:= xgastbe:= xmgastbe:= xgastbm:= xgastbo:= 0
   xpunib1:= xpunib2:= xpuniee:= xpunibs:= xpuniba:= xpunibn:= xpunibe:= xmpunibe:= xpunibm:= xpunibo:= 0
   xdescb1:= xdescb2:= xdescee:= xdescbs:= xdescba:= xdescbn:= xdescbe:= xmdescbe:= xdescbm:= xdescbo:= 0
   DBSeek(Dtos(fec1),.t.)
   While !eof() .and. Fecha<=Fec2
      if left(recibo,1)=="X"
         xrecibo:= substr(recibo,2)
      else
         xrecibo:= recibo
      endif
      do case
      case substr(xrecibo,2,1)=="4"
         if xcaja==2
            xcuotb1+= capital+interes
            xgastb1+= gastosrec
            xpunib1+= punitorios
            xdescb1+= descuentos
         endif
      case substr(xrecibo,2,1)=="2"
         if xcaja==1
            xcuotb2+= capital+interes
            xgastb2+= gastosrec
            xpunib2+= punitorios
            xdescb2+= descuentos
         endif
      case substr(xrecibo,2,1)=="3"
         if xcaja==1
            caj_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
            xabo:= caj_cred->abogado
            if xabo==0
               xabo:= 4
            endif
            //ver en que abogado estaba ese dia
            xaboact:= xabo
            xAbo:= enqueAbo(xAbo,impupago->fecha,impupago->codop,impupago->nrocred)
	    //ver incobrable...
	    incob:= .f.
	    incob->(dbseek(impupago->(codop+str(nrocred)),.f.))
	    while incob->(!eof() .and. codop==impupago->codop .and. nrocred==impupago->nrocred .and. fecha<=impupago->fecha)
	       incob:= !empty(incob->fec3)
	       incob->(dbskip())
	    enddo
	    if incob
	       xabo:= 6
	    endif
            if xaboact<>xabo
               if !(str(xaboact,1)$"0456" .and. str(xabo,1)$"0456")
                  aAdd(ctrlabo,{xaboact,xabo,impupago->recibo,capital+interes+gastosrec+punitorios-descuentos,impupago->codop+" "+str(impupago->nrocred)})
               endif
            endif
            if moracpag->(cmpreturn(dtos(impupago->fecha)+xrecibo,,3,.f.))
               if !rangos(xabo,20,40)
                  xabo:= 5
               endif
            else
               if xabo==5
                  xabo:= 4
               endif
            endif
            xtotcob[xabo]+= capital+interes+gastosrec+punitorios-descuentos
            do case
               case xabo==1 //swar
                  xcuotbs+= capital+interes
                  xgastbs+= gastosrec
                  xpunibs+= punitorios
                  xdescbs+= descuentos
               case xabo==2 //nudel
                  xcuotbn+= capital+interes
                  xgastbn+= gastosrec
                  xpunibn+= punitorios
                  xdescbn+= descuentos
               case xabo==4
                  xcuotbe+= capital+interes
                  xgastbe+= gastosrec
                  xpunibe+= punitorios
                  xdescbe+= descuentos
               case xabo==5
                  xcuotbe+= capital+interes
                  xgastbe+= gastosrec
                  xpunibe+= punitorios
                  xdescbe+= descuentos
               case xabo==3 //alberto swar cata
                  xcuotba+= capital+interes
                  xgastba+= gastosrec
                  xpuniba+= punitorios
                  xdescba+= descuentos
               otherwise //otro abogado
                  xcuotbo+= capital+interes
                  xgastbo+= gastosrec
                  xpunibo+= punitorios
                  xdescbo+= descuentos
            endcase
         endif
      case substr(xrecibo,2,1)=="5"
         if xcaja==2
            caj_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
            xabo:= caj_cred->abogado
            if xabo==0
               xabo:= 4
            endif
            //ver en que abogado estaba ese dia
            xaboact:= xabo
            xAbo:= enqueAbo(xAbo,fecha,impupago->codop,impupago->nrocred)
            if xaboact<>xabo
               if !(str(xaboact,1)$"0456" .and. str(xabo,1)$"0456")
                  aAdd(ctrlabo,{xaboact,xabo,impupago->recibo,capital+interes+gastosrec+punitorios-descuentos,impupago->codop+" "+str(impupago->nrocred)})
               endif
            endif
            if moracpag->(cmpreturn(dtos(impupago->fecha)+xrecibo,,3,.f.))
               if !rangos(xabo,20,40)
                  xabo:= 5
               endif
            else
               if xabo==5
                  xabo:= 4
               endif
            endif
            xtotcob[xabo]+= capital+interes+gastosrec+punitorios-descuentos
            do case
               case xabo==1 //swar
                  xcuotbs+= capital+interes
                  xgastbs+= gastosrec
                  xpunibs+= punitorios
                  xdescbs+= descuentos
               case xabo==2 //nudel
                  xcuotbn+= capital+interes
                  xgastbn+= gastosrec
                  xpunibn+= punitorios
                  xdescbn+= descuentos
               case xabo==4
                  xcuotbe+= capital+interes
                  xgastbe+= gastosrec
                  xpunibe+= punitorios
                  xdescbe+= descuentos
               case xabo==5
                  xcuotbe+= capital+interes
                  xgastbe+= gastosrec
                  xpunibe+= punitorios
                  xdescbe+= descuentos
               case xabo==3 //alberto swar cata
                  xcuotba+= capital+interes
                  xgastba+= gastosrec
                  xpuniba+= punitorios
                  xdescba+= descuentos
               otherwise //otro abogado
                  xcuotbo+= capital+interes
                  xgastbo+= gastosrec
                  xpunibo+= punitorios
                  xdescbo+= descuentos
            endcase
         endif
      otherwise
         if xcaja==1
            xcuotee+= capital+interes
            xgastee+= gastosrec
            xpuniee+= punitorios
            xdescee+= descuentos
         endif
      endcase
      skip
   enddo
   //tarjetas
   ttotal:= 0
   tpunit:= 0
   tgastos:= 0
   tdescuen:= 0
   scttotal:= 0
   sctpunit:= 0
   sctgastos:= 0
   sctdescuen:= 0
   swttotal:= 0
   swtpunit:= 0
   asttotal:= 0
   astpunit:= 0
   nuttotal:= 0
   nutpunit:= 0
   efttotal:= 0
   eftpunit:= 0
   mattotal:= 0
   matpunit:= 0
   otttotal:= 0
   ottpunit:= 0
   Select Cta_Tarj
   dbSetOrder(4)
   dbSeek(dtos(Fec1),.t.)
   While !eof() .and. FecAlt<=Fec2
      if !Empty(cta_tarj->nroRec)
         if xcaja==2
            if subStr(cta_Tarj->nroRec,2,1)=="4"
               do case
                  case cta_tarj->codint==2
                       ttotal   += cta_tarj->haber
                  case cta_Tarj->codint==6
                       tpunit   += cta_tarj->debe
                  case cta_tarj->codint==10
                       tgastos  += cta_tarj->haber
                       ttotal   += cta_tarj->haber
                  case cta_tarj->codint==12
                       tdescuen += cta_tarj->haber
               endCase
            endif
            if subStr(cta_Tarj->nroRec,2,1)=="5"
               caj_tarj->(dbSeek(cta_tarj->titular,.f.))
               xabo:= caj_tarj->abogado
               if cta_tarj->codint==2 .or. cta_tarj->codint==10
                  if xabo==0
                     xabo:= 4
                  endif
                  xaboact:= xabo
                  xAbo:= enqueAbo(xAbo,fecalt,,,titular)
                  if xaboact<>xabo
                     if !(str(xaboact,1)$"0456" .and. str(xabo,1)$"0456")
                        aAdd(ctrlabo,{xaboact,xabo,cta_tarj->nrorec,cta_tarj->haber,titular})
                     endif
                  endif
                  if moratpag->(cmpreturn(dtos(cta_tarj->fecalt)+cta_tarj->nrorec,,3,.f.))
                     xabo:= 5
                  else
                     if xabo==5
                        xabo:= 4
                     endif
                  endif
                  ttotcob[xabo]+= cta_tarj->haber
               endif
            endif
         endif
         if xcaja==1
            if subStr(cta_Tarj->nroRec,2,1)=="2"
               do case
                  case cta_tarj->codint==2
                       scttotal   += cta_tarj->haber
                  case cta_Tarj->codint==6
                       sctpunit   += cta_tarj->debe
                  case cta_tarj->codint==10
                       sctgastos  += cta_tarj->haber
                       scttotal   += cta_tarj->haber
                  case cta_tarj->codint==12
                       sctdescuen += cta_tarj->haber
               endCase
            endif
            if subStr(cta_Tarj->nroRec,2,1)=="3"
               caj_tarj->(dbSeek(cta_tarj->titular,.f.))
               xabo:= caj_tarj->abogado
               if cta_tarj->codint==2 .or. cta_tarj->codint==10
                  if xabo==0
                     xabo:= 4
                  endif
                  xaboact:= xabo
                  xAbo:= enqueAbo(xAbo,fecalt,,,titular)
                  if xaboact<>xabo
                     if !(str(xaboact,1)$"0456" .and. str(xabo,1)$"0456")
                        aAdd(ctrlabo,{xaboact,xabo,cta_tarj->nrorec,cta_tarj->haber,titular})
                     endif
                  endif
                  if moratpag->(cmpreturn(dtos(cta_tarj->fecalt)+cta_tarj->nrorec,,3,.f.))
                     xabo:= 5
                  else
                     if xabo==5
                        xabo:= 4
                     endif
                  endif
                  ttotcob[xabo]+= cta_tarj->haber
               endif
            endif
         endif
      endif
      skip
   endDo
   dbSetOrder(1)
      Select Aj_Tarj
      dbSetOrder(2)
      dbSeek(dtos(Fec1),.t.)
      While !eof() .and. FecMov<=Fec2
         if !Empty(aj_tarj->Recibo)
          if (aj_tarj->sucursal==5 .and. xcaja==2) .or. (aj_tarj->sucursal==3 .and. xcaja==1)
            caj_tarj->(dbSeek(aj_tarj->titular,.f.))
            xabo:= caj_tarj->abogado
            if aj_tarj->codint==2
               if xabo==0
                  xabo:= 4
               endif
               xaboact:= xabo
               xAbo:= enqueAbo(xAbo,fecmov,,,titular)
               if xaboact<>xabo
                  if !(str(xaboact,1)$"0456" .and. str(xabo,1)$"0456")
                     aAdd(ctrlabo,{xaboact,xabo,aj_tarj->recibo,aj_tarj->haber,titular})
                  endif
               endif
               ttotcob[xabo]+= aj_tarj->haber
            endif
	  endif
         endif
         skip
      endDo

   totcobcred:= xcuotb1+xgastb1+xpunib1-xdescb1
   totcobcred+= xcuotb2+xgastb2+xpunib2-xdescb2
   si++
   aAdd(aIng,{"Cobranza Creditos",totcobcred,0,0,0,0})

   totcobtarj:= ttotal+scttotal
   si++
   aAdd(aIng,{"Cobranza Tarjetas",totcobtarj,0,0,0,0})

   for jj:= 1 to len(xtotcob)
      if xtotcob[jj]<>0
         si++
         aAdd(aIng,{"Cobranza Creditos "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),xtotcob[jj],0,0,0,0})
      endif
   endfor
   for jj:= 1 to len(ttotcob)
      if ttotcob[jj]<>0
         si++
         aAdd(aIng,{"Cobranza Tarjeta "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),ttotcob[jj],0,0,0,0})
      endif
   endfor

   //fin del calculo

   //honorarios a cuenta
   ximptot:= 0
   ximptotb:= 0
   ximptotbn:= 0
   ximptotd:= 0
   xhono2:= 0
   if xcaja==1
      honocred->(dbSetOrder(2))
      honocred->(DBSeek(Dtos(fec1),.t.))
      while honocred->(!EOF() .and. fecpago<=fec2)
         ximptot+= honocred->monto
         ximptotb+= honocred->bonos
         ximptotbn+= honocred->lecop
         ximptotd+= honocred->dolar
         xhono2+= honocred->hono2
         honocred->(dbSkip())
      enddo
   endif
   si++
   aAdd(aIng,{"Honorarios a Pagar",ximptot,ximptotd,ximptotb,ximptotbn,0})
   if xhono2>0
      se++
      aAdd(aEgr,{"Comision abogado",xhono2,0,0,0,0})
   endif

   ************************************************************
   ximptot:= 0
   dimptot:= 0
   ximptotv:= 0
   if xcaja==1
      plazofij->(dbSetOrder(2))
      plazofij->(DBSeek(Dtos(fec1),.t.))
      while plazofij->(!EOF() .and. fecha<=fec2)
		if plazofij->interno==0
         if plazofij->fecha<=ctod("29/01/2004")
            ximptotv+= plazofij->importe
         else
	    if plazofij->moneda=="D"
               dimptot+= plazofij->importe
	    endif
            ximptot+= plazofij->importe
         endif
		endif
         plazofij->(dbSkip())
      enddo
   endif
   se++
   aAdd(aEgr,{"Plazos Fijos",ximptotv,0,0,0,0})
   se2++
   aAdd(aEgr2,{"Plazos Fijos",ximptot,dimptot,0,0,0})

   ximptot:= 0
   xtotret:= 0
   dimptot:= 0
   dtotret:= 0
   ximptotv:= 0
   xtotretv:= 0
   if xcaja==1
      plazofij->(dbSetOrder(3))
      plazofij->(DBSeek(Dtos(fec1),.t.))
      while plazofij->(!EOF() .and. feccob<=fec2)
		if plazofij->interno==0
         if plazofij->feccob<=ctod("29/01/2004")
            ximptotv+= plazofij->(importe+intgan)
            xtotretv+= plazofij->retgan
         else
	    if plazofij->moneda=="D"
               dimptot+= plazofij->(importe+intgan)
               dtotret+= plazofij->retgan
	    endif
            ximptot+= plazofij->(importe+intgan)
            xtotret+= plazofij->retgan
         endif
		endif
         plazofij->(dbSkip())
      enddo
   endif
   si++
   aAdd(aIng,{"Cobranza P.Fijo",ximptotv,0,0,0,0})
   se++
   aAdd(aEgr,{"Ret.Gan. Por P.Fijo",xtotretv,0,0,0,0})
   si2++
   aAdd(aIng2,{"Cobranza P.Fijo",ximptot,dimptot,0,0,0})
   se2++
   aAdd(aEgr2,{"Ret.Gan. Por P.Fijo",xtotret,dtotret,0,0,0})
   ximpoef:= 0
   ximpbonos:= 0
   ximplecop:= 0
   ximpdolar:= 0
   if xcaja==1
      pagos->(dbSetOrder(2))
      pagos->(dbseek(dtos(fec1),.t.))
      while pagos->(!Eof() .and. fpago<=fec2)
         if !pagos->anulado
            if pagos->tipo=="1"
               ximpoef+= pagos->impabona
               if pagos->numtira<>0
                  ximpbonos+= pagos->bonos
                  ximplecop+= pagos->lecop
                  ximpdolar+= pagos->dolar
               endif
            endif
	 endif
         pagos->(dbskip())
      enddo
   endif
   se++
   aAdd(aEgr,{"Pagos a Comercios",ximpoef,ximpdolar,ximpbonos,ximplecop,0})
   se++
   aAdd(aEgr,{"Operaciones A3",0,0,0,0,0})
   //Egresos
   xtotop:= 0
   xtotopcp:= 0
   xtotopct:= 0
   xtotoprg:= 0
   xpagdolar:= 0
   xpagbonos:= 0
   xpaglecop:= 0
   if xcaja==1
      select opago
      dbSetOrder(3)
      dbSeek(dtos(fec1),.t.)
      while !eof() .and. fecegr<=fec2
         if !anulada
            if opago->codint==1
               xtotop+= opago->efectivo
               xtotopcp+= opago->chprop
               xtotopct+= opago->chterc
               xtotoprg+= opago->recgas
               xpagdolar+= opago->Dolar
               xpagbonos+= opago->bonos
               xpaglecop+= opago->lecop
            endif
         endif
         dbSkip()
      enddo
   endif
   xRecGasCHD+= xtotoprg
   aEgr[se,2]+=xtotop+xtotoprg
   aEgr[se,3]+=xpagdolar
   aEgr[se,4]+=xpagbonos
   aEgr[se,5]+=xpaglecop
   se++
   aAdd(aEgr,{"Egresos Varios C/OP",0,0,0,0,0})
   xtotop:= 0
   xtotopcp:= 0
   xtotopct:= 0
   xtotoprg:= 0
   xpagdolar:= 0
   xpagbonos:= 0
   xpaglecop:= 0
   if xcaja==1
      select opago
      dbSetOrder(3)
      dbSeek(dtos(fec1),.t.)
      while !eof() .and. fecegr<=fec2
         if !anulada
            if opago->codint<>5 .and. opago->codint<>1
               xtotop+= opago->efectivo
               xtotopcp+= opago->chprop
               xtotopct+= opago->chterc
               xtotoprg+= opago->recgas
               xpagdolar+= opago->Dolar
               xpagbonos+= opago->bonos
               xpaglecop+= opago->lecop
            endif
         endif
         dbSkip()
      enddo
   endif
   xRecGasCHD+= xtotoprg
   si++
   aAdd(aIng,{"Rec. Gasto P/CH.Dev.",xRecGasCHD,0,0,0,0})
   aEgr[se,2]+=xtotop+xtotoprg
   aEgr[se,3]+=xpagdolar
   aEgr[se,4]+=xpagbonos
   aEgr[se,5]+=xpaglecop
   se++
   aAdd(aEgr,{"Egresos Varios S/OP",0,0,0,0,0})
   xing:= xegr:= 0
   xding:= xdegr:= 0
   xbing:= xbegr:= 0
   xbning:= xbnegr:= 0
   xfegr:= 0
   xfdegr:= 0
   xfbegr:= 0
   xfbnegr:= 0
      select movcaja
      dbSetOrder(1)
      dbSeek(dtos(fec1),.t.)
      while !Eof() .and. Fecha<=fec2
        if caja==xcaja
         if ingegr=="E"
            if !(tipogas==20 .or. tipogas==21)
               xegr+= monto
               xdegr+= dolar
               xbegr+= bonos
               xbnegr+= lecop
            else
               if !arqueos->(cmpreturn(dtos(movcaja->fecha),,2,.f.))
                  xfegr+= monto
                  xfdegr+= dolar
                  xfbegr+= bonos
                  xfbnegr+= lecop
               endif
            endif
         endif
	endif
        dbSkip()
        work()
      Enddo
   aEgr[se,2]+=xegr
   aEgr[se,3]+=xdegr
   aEgr[se,4]+=xbegr
   aEgr[se,5]+=xbnegr
   se++
   aAdd(aEgr,{"Depositos en Banco",0,0,0,0,0})
   se2++
   aAdd(aEgr2,{"Depositos en Banco",0,0,0,0,0})
   xdepo:= 0
   xdepod:= 0
   xdepob:= 0
   xdepobn:= 0
   xdepoe:= 0
   xdepo2:= 0
   xdepod2:= 0
   xdepob2:= 0
   xdepobn2:= 0
   xdepoe2:= 0
   if xcaja==1
      select depobco
      dbSetOrder(1)
      dbSeek(dtos(fec1),.t.)
      while !Eof() .and. Fecha<=fec2
         if depext=="D"
            if Fecha<ctod("28/01/2002")
               xdepo+= monto
               do case
               case moneda=="D"
                  xdepod+= monto
               case moneda=="B"
                  xdepob+= monto
               case moneda=="N"
                  xdepobn+= monto
               case moneda=="E"
                  xdepoe+= monto
               endcase
            else
               xdepo2+= monto
               do case
               case moneda=="D"
                  xdepod2+= monto
               case moneda=="B"
                  xdepob2+= monto
               case moneda=="N"
                  xdepobn2+= monto
               case moneda=="E"
                  xdepoe2+= monto
               endcase
            endif
         endif
         dbSkip()
         work()
      Enddo
   endif
   aEgr[se,2]+=xdepo
   aEgr[se,3]+=xdepod
   aEgr[se,4]+=xdepob
   aEgr[se,5]+=xdepobn
   aEgr[se,6]+=xdepoe
   aEgr2[se2,2]+=xdepo2
   aEgr2[se2,3]+=xdepod2
   aEgr2[se2,4]+=xdepob2
   aEgr2[se2,5]+=xdepobn2
   aEgr2[se2,6]+=xdepoe2
   se++
   aAdd(aEgr,{"Premios",0,0,0,0,0})
   xpremioamigo:= 0
   if xcaja==1
      select amigo
      dbSetOrder(1)
      dbSeek(dtos(fec1),.t.)
      while !Eof() .and. Fecha<=fec2
         xpremioamigo+= amigo->importe //pesos monto fijo
         dbSkip()
         work()
      Enddo
   endif
   aEgr[se,2]+=xPremioAmigo
   se++
   aAdd(aEgr,{"Creditos Otorgados",0,0,0,0,0})
   si++
   aAdd(aIng,{"Sellados de Creditos",0,0,0,0,0})
   xcheques:= 0
   xbonos:= 0
   xtot:= 0
   xsella:= 0
   xcargos:= 0
   xseguro:= 0
   xcapidolar:= 0
   xcapibonos:= 0
   stdolar:= 0
   stbonos:= 0
   //total de impuestos
    totdebitos:= 0
    xtotce:= 0
   mae_cred->(dbSetOrder(4))
   mae_Cred->(dbSeek(dtos(fec1),.t.))
   while mae_cred->(!Eof() .and. fecalta<=fec2)
      mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
      __xsuc:= val(substr(mae_cred->factura,2,1))
      if __xsuc==9
	__xsuc:= 2
      endif
      if (__xsuc==2 .and. xcaja==1) .or. (__xsuc==4 .and. xcaja==2)
         if left(mae_cred->codop,2)=="CE"
    	    totdebitos+= mae_cred->debitos
    	    xtotce+= mae_cred->capital
         endif
         if mae_cred->ppagado<>0 .or. mae_cred->dpagado<>0 .or. mae_cred->bpagado<>0
            if !(mae_cred->comercio<>0 .and. mae_cred->comercio<>213)
               xtot+= mae_cred->capital
               if !empty(mae_cred->cheque) .and. !("^"+alltrim(mae_cred->cheque)+"^"$"^BONOS^EFE^")
                  xcheques+= mae_cred->ppagado
                  xcapidolar+= mae_cred->dpagado+mae_cred->ddescontar
                  xcapibonos+= mae_cred->bpagado+mae_cred->bdescontar
               else
                  xcapidolar+= mae_cred->dpagado+mae_cred->ddescontar
                  xcapibonos+= mae_cred->bpagado+mae_cred->bdescontar
               endif
            endif
            xsella += mae_cred->sellado
	    if mae_cred->fecalta>=ctod("13/03/2013")
	       xseguro+= mae_cred->seguro
	    endif
	    xcargos += mae_cred->cargos
         else
            if !(mae_cred->comercio<>0 .and. mae_cred->comercio<>213)
               xtot+=mae_cred->capital
               if !empty(mae_cred->cheque)
                  if ("^"+alltrim(mae_cred->cheque)+"^"$"^BONOS^EFE^")
                     xbonos+= mae_cred->bonos
                  else
                     xcheques+= mae_cred->pagado
                  endif
               endif
               do case
               case mae_oper->moneda==1
                  if mae_cred->bdescontar>0
                     stbonos+= mae_cred->bdescontar
                  endif
                  if mae_cred->ddescontar>0
                     stdolar+= mae_cred->ddescontar
                  endif
               case mae_oper->moneda==2
                  if mae_cred->ddescontar>0
                     xcapidolar+= mae_cred->(min((capital-sellado),ddescontar))
                  endif
               case mae_oper->moneda==3
                  if mae_cred->bdescontar>0
                     xcapibonos+= mae_cred->(min((capital-sellado),bdescontar))
                  endif
               endcase
            endif
            xsella += mae_cred->sellado
	    if mae_cred->fecalta>=ctod("13/03/2013")
	       xseguro+= mae_cred->seguro
	    endif
	    xcargos += mae_cred->cargos
         endif
      endif
      work()
      mae_Cred->(dbSkip())
   enddo
   mae_cred->(dbSetOrder(1))
   aIng[si,2]+= xsella
   si++
   aAdd(aIng,{"Cred Express Debitos",totdebitos,0,0,0,0})
   si++
   aAdd(aIng,{"Cargos de Otorg.Cred",xcargos,0,0,0,0})
   si++
   aAdd(aIng,{"Seguro de Vida x Cr.",xseguro,0,0,0,0})
   si++
   aAdd(aIng,{"Creditos Por Banco",xcheques,0,0,0,0})
   aEgr[se,2]+= xtot-xtotce
   aEgr[se,3]+= xcapidolar+stdolar
   aEgr[se,4]+= xbonos+xcapibonos+stbonos
   se++
   aAdd(aEgr,{"Creditos Express",xtotce,0,0,0,0})
   se++
   aAdd(aEgr,{"Adelantos Facil Card",0,0,0,0,0})
   xtot:= 0
   xbonos:= 0
   xcheques:= 0
   descdolar:= 0
   totanti:= 0
   totanticli:= 0
   cupones->(dbSetOrder(4))
   cupones->(dbSeek(dtos(Fec1),.t.))
   While cupones->(!Eof() .and. FecPres<=fec2)
      if (xcaja==1 .and. cupones->sucursal<>4) .or. (xcaja==2 .and. cupones->sucursal==4)
         manticli:= 0
         if cupones->comercio==3000
            if !Empty(cupones->plan)
               if cupones->plan=="MAR"
                  msubtot:= cupones->total
                  mcomision:=cupones->total
                  mtotal:= 0
               else
                  if cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
                     msubtot=cupones->total
                     mtotal=msubtot/(1+cupones->comision)
                     mcomision=round((msubtot-mtotal),2)
                     manticli:= mcomision
                     if cupones->fecalt>ctod("12/11/2007")
                        mtotal:= int(cupones->total-(mcomision*0.70))
                     else   
                        mtotal:= int(cupones->total-(mcomision/2))
	             endif   
                     if cupones->fecalt>=ctod("26/09/2006")
                        //redondear el capital de 5 en 5
                        auxi:= val(substr(str(mtotal,10,2),7,1))
                        do case
                        case auxi==0
                           xsuma:= 0
                        case auxi==1
                           xsuma:= -1
                        case auxi==2
                           xsuma:= -2
                        case auxi==3
                           xsuma:= 2
                        case auxi==4
                           xsuma:= 1
                        case auxi==5
                           xsuma:= 0
                        case auxi==6
                           xsuma:= -1
                        case auxi==7
                           xsuma:= -2
                        case auxi==8
                           xsuma:= 2
                        case auxi==9
                           xsuma:= 1
                        endcase
                     else
                        xsuma:= 0
                     endif
                     mtotal+= xsuma      		
                     mcomision= round(msubtot-mtotal,2)
                     manticli:= round(manticli-mcomision,2)
                     totanticli+= manticli
                  else
                     msubtot:=cupones->total
                     mcomision:=msubtot-(msubtot/(1+cupones->comision))
                     mtotal:=msubtot-mcomision
                  endif
               endif
            else
               msubtot:=cupones->total
               mcomision:=msubtot*cupones->comision*0.01
               mtotal:=msubtot-mcomision
            endif
            xtot+= round(mtotal,2)
            if !empty(cupones->cheque)
               if alltrim(cupones->cheque)=="BONOS"
                  xbonos+= cupones->(bonos+bdescontar)
               else
                  if alltrim(cupones->cheque)<>"EFE"
                     xcheques+= mtotal-cupones->descontar
                  endif
               endif
            else
               xbonos+= cupones->(bonos+bdescontar)
            endif
            if cupones->moneda=="D"
               if cupones->ddescontar>0
                  descdolar+= cupones->(min(ddescontar,round(mtotal,2)))
               endif
            endif
         endif
         totAnti+= cupones->anticipo
      endif
      cupones->(dbSkip())
   Enddo
   aEgr[se,2]+= xtot
   aEgr[se,3]+= descdolar
   aEgr[se,4]+= xbonos
   si++
   aAdd(aIng,{"Adelantos Ef.Por Banco",xcheques,0,0,0,0})
   si++
   aAdd(aIng,{"Anticip. Imp. y Serv. ",totAnti,0,0,0,0})
   si++
   aAdd(aIng,{"Anticip. de Abogados  ",totAnticli,0,0,0,0})
   //////pases de caja
   xing:= xegr:= 0
   xding:= xdegr:= 0
   xbing:= xbegr:= 0
   xbning:= xbnegr:= 0
   xeing:= xeegr:= 0

   xSSing:= xSSegr:= 0
   xSSding:= xSSdegr:= 0
   xSSbing:= xSSbegr:= 0
   xSSbning:= xSSbnegr:= 0
   xSSeing:= xSSeegr:= 0

   xxing:= xxegr:= 0
   xxding:= xxdegr:= 0
   xxbing:= xxbegr:= 0
   xxbning:= xxbnegr:= 0
   xxeing:= xxeegr:= 0

   xx4ing:= xx4egr:= 0
   xx4ding:= xx4degr:= 0
   xx4bing:= xx4begr:= 0
   xx4bning:= xx4bnegr:= 0
   xx4eing:= xx4eegr:= 0

   select transval
   dbSetOrder(1)
   dbSeek(dtos(fec1),.T.)
   while !Eof() .and. Fecha<=fec2
    if ingegr$"CRA"
       if pesos>0
          xxEgr+= pesos
       else
          xxIng+= -pesos
       endif
       if dolar>0
          xxdEgr+= dolar
          xxEgr+= dolar
       else
          xxdIng+= -dolar
          xxIng+= -dolar
       endif
       if euros>0
          xxeEgr+= euros
          xxEgr+= euros
       else
          xxeIng+= -euros
          xxIng+= -euros
       endif
    else
      xorig:= sucursal
      if xorig==0
         xorig:= 2
      endif
      xdest:= destino
      if xdest==0
         if (xorig==2 .and. xcaja==1) .or. (xorig==4 .and. xcaja==2)
            //acumulo lo que va en origen
            if ingegr=="I"
               xing+= pesos+dolar+euros+bonos+valep+valed+valeb+cheques+lecop
               xding+= dolar+valed
               xbing+= bonos+valeb
               xbning+= lecop
	       xeing+= euros
            else
               xegr+= pesos+dolar+euros+bonos+valep+valed+valeb+cheques+lecop
               xdegr+= dolar+valed
               xbegr+= bonos+valeb
               xbnegr+= lecop
	       xeegr+= euros
            endif
	 endif
      endif
      if xdest<>0
        if (xdest==2 .and. xcaja==1) .or. (xdest==4 .and. xcaja==2)
         //acumulo lo que va en destino
         if ingegr=="E"
            xssing+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xssding+= dolar+valed
            xssbing+= bonos+valeb
            xssbning+= lecop
	    xsseing+= euros
         else
            xssegr+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xssdegr+= dolar+valed
            xssbegr+= bonos+valeb
            xssbnegr+= lecop
	    xsseegr+= euros
         endif
	endif
        if (xdest==4 .and. xcaja==1) .or. (xdest==2 .and. xcaja==2)
         //acumulo lo que va en destino
         if ingegr=="I"
            xssing+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xssding+= dolar+valed
            xssbing+= bonos+valeb
            xssbning+= lecop
	    xsseing+= euros
         else
            xssegr+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xssdegr+= dolar+valed
            xssbegr+= bonos+valeb
            xssbnegr+= lecop
	    xsseegr+= euros
         endif
	endif
      else
         if xorig==2
          if ingegr=="I"
            xxing+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xxding+= dolar+valed
            xxbing+= bonos+valeb
            xxbning+= lecop
	    xxeing+= euros
          else
            xxegr+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xxdegr+= dolar+valed
            xxbegr+= bonos+valeb
            xxbnegr+= lecop
	    xxeegr+= euros
          endif
	 else
          if ingegr=="I"
            xx4ing+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xx4ding+= dolar+valed
            xx4bing+= bonos+valeb
            xx4bning+= lecop
	    xx4eing+= euros
          else
            xx4egr+= pesos+euros+dolar+bonos+valep+valed+valeb+cheques+lecop
            xx4degr+= dolar+valed
            xx4begr+= bonos+valeb
            xx4bnegr+= lecop
	    xx4eegr+= euros
          endif
	 endif
      endif	
    endif
    dbSkip()
    work()
   Enddo

   si++
   aAdd(aIng,{"Pases de Adm.",0,0,0,0,0})
   se++
   aAdd(aEgr,{"Pases a Adm.",0,0,0,0,0})
   si2++
   aAdd(aIng2,{"Pases a Suc 2",0,0,0,0,0})
   se2++
   aAdd(aEgr2,{"Pases de suc 2",0,0,0,0,0})

   aIng[si,2]+= xIng
   aIng[si,3]+= xdIng
   aIng[si,4]+= xbIng
   aIng[si,5]+= xbnIng
   aIng[si,6]+= xeIng
   aEgr[se,2]+= xEgr
   aEgr[se,3]+= xdEgr
   aEgr[se,4]+= xbEgr
   aEgr[se,5]+= xbnEgr
   aEgr[se,6]+= xeEgr

   aIng2[si2,2]+= xxEgr
   aIng2[si2,3]+= xxdEgr
   aIng2[si2,4]+= xxbEgr
   aIng2[si2,5]+= xxbnEgr
   aIng2[si2,6]+= xxeEgr
   aEgr2[se2,2]+= xxIng
   aEgr2[se2,3]+= xxdIng
   aEgr2[se2,4]+= xxbIng
   aEgr2[se2,5]+= xxbnIng
   aEgr2[se2,6]+= xxeIng
************
   si++
   aAdd(aIng,{"Pases de Suc.",0,0,0,0,0})
   se++
   aAdd(aEgr,{"Pases a Suc.",0,0,0,0,0})
   si2++
   aAdd(aIng2,{"Pases a Suc 4",0,0,0,0,0})
   se2++
   aAdd(aEgr2,{"Pases de Suc 4",0,0,0,0,0})

   aIng[si,2]+= xSSIng
   aIng[si,3]+= xSSdIng
   aIng[si,4]+= xSSbIng
   aIng[si,5]+= xSSbnIng
   aIng[si,6]+= xSSeIng
   aEgr[se,2]+= xSSEgr
   aEgr[se,3]+= xSSdEgr
   aEgr[se,4]+= xSSbEgr
   aEgr[se,5]+= xSSbnEgr
   aEgr[se,6]+= xSSeEgr

   aIng2[si2,2]+= xx4Egr
   aIng2[si2,3]+= xx4dEgr
   aIng2[si2,4]+= xx4bEgr
   aIng2[si2,5]+= xx4bnEgr
   aIng2[si2,6]+= xx4eEgr
   aEgr2[se2,2]+= xx4Ing
   aEgr2[se2,3]+= xx4dIng
   aEgr2[se2,4]+= xx4bIng
   aEgr2[se2,5]+= xx4bnIng
   aEgr2[se2,6]+= xx4eIng


   //faltantes y sobrantes de caja
   tfal:= tsob:= 0
   tdfal:= tdsob:= 0
   tbfal:= tbsob:= 0
   tbnfal:= tbnsob:= 0
   tefal:= tesob:= 0
   tsob:= xsing
   tdsob:= xsding
   tbsob:= xsbing
   tbnsob:= xsbning
   tfal:= xfegr
   tdfal:= xfdegr
   tbfal:= xfbegr
   tbnfal:= xfbnegr
   select mcdeta
   dbSetOrder(1)
   select arqueos
   dbSetOrder(2)
   dbSeek(dtos(fec1),.t.)
   While !Eof() .and. fecha<=fec2
     if caja==xcaja
      select mcdeta
      dbSeek(arqueos->id,.f.)
      while !Eof() .and. id==arqueos->id
         if left(nota,19)=="21-SOBRANTE DE CAJA" .and. codint<50
            auxdolar:= (ddebe-dhaber)
            auxbonos:= (bdebe-bhaber)
            auxlecop:= (bndebe-bnhaber)
            auxeuros:= (edebe-ehaber)
            auxpesos:= (debe-haber)-(auxdolar+auxbonos+auxlecop+auxeuros)
            tsob+= auxpesos+auxdolar+auxbonos+auxlecop+auxeuros
            tdsob+= auxdolar
            tbsob+= auxbonos
            tbnsob+= auxlecop
	    tesob+= auxeuros
         endif
         if left(nota,19)=="20-FALTANTE DE CAJA" .and. codint<50
            auxdolar:= (dhaber -ddebe )
            auxbonos:= (bhaber -bdebe )
            auxlecop:= (bnhaber-bndebe)
            auxeuros:= (ehaber-edebe)
            auxpesos:= (haber-debe)-(auxdolar+auxbonos+auxlecop+auxeuros)
            tfal+= auxpesos+auxdolar+auxbonos+auxlecop+auxeuros
            tdfal+= auxdolar
            tbfal+= auxbonos
            tbnfal+= auxlecop
	    tefal+= auxeuros
         endif
         if codint==50
            tfal+= haber-debe
         endif
         if codint==51
            tsob+= debe-haber
         endif
         if codint==52
            tfal+= haber-debe
            tdfal+= haber-debe
         endif
         if codint==53
            tsob+= debe-haber
            tdsob+= debe-haber
         endif
         if codint==54
            tfal+= haber-debe
            tbfal+= haber-debe
         endif
         if codint==55
            tsob+= debe-haber
            tbsob+= debe-haber
         endif
         if codint==56
            tfal+= haber-debe
            tbnfal+= haber-debe
         endif
         if codint==57
            tsob+= debe-haber
            tbnsob+= debe-haber
         endif
         if codint==58
            tfal+= haber-debe
            tefal+= haber-debe
         endif
         if codint==59
            tsob+= debe-haber
            tesob+= debe-haber
         endif
         dbSkip()
      enddo
     endif
     select arqueos
     dbSkip()
   enddo
   dbsetorder(1)
   select mcdeta
   se++
   aAdd(aEgr,{"Faltantes",tfal,tdfal,tbfal,tbnfal,tefal})
   si++
   aAdd(aIng,{"Sobrantes",tsob,tdsob,tbsob,tbnsob,tesob})
   if !pautom
      ? "                               Emitido el:",date(),time()
      ? nExpande(empresa)
      ? nNegrita("PLANILLA DE CONTROL DE INGRESOS Y EGRESOS DE CAJA")
      ? nNegrita("PERIODO: "+dtoc(fec1)+" "+dtoc(fec2))
      ?
      if ldisc
         SetComp(.t.)
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄ"
         ? "INGRESOS                             PESOS³   DOLARES³     EUROS³EGRESOS                              PESOS³   DOLARES³     EUROS"
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄ"
      else
         SetComp(.t.)
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? "INGRESOS                           IMPORTE³EGRESOS                            IMPORTE"
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      endif
   endif     
   xreng:= 1
   ting:= tegr:= 0
   tping:= tpegr:= 0
   tding:= tdegr:= 0
   tbing:= tbegr:= 0
   tbning:= tbnegr:= 0
   teing:= teegr:= 0
   While xreng<=max(len(aIng),len(aEgr))
         if xreng<=len(aIng)
	    if !pautom
               if ldisc
                  ? padr(aIng[xreng,1],25),str(aIng[xreng,2]-(aIng[xreng,3]+aIng[xreng,4]+aIng[xreng,5]+aIng[xreng,6]),14,2)+"³"+str(aIng[xreng,3],12,2)+"³"+str(aIng[xreng,6],12,2)+"³"
               else
                  ? padr(aIng[xreng,1],25),str(aIng[xreng,2],14,2)+"³"
               endif
	    else 
	       //aca guardar en archivo
	       if aIng[xreng,2]-(aIng[xreng,3]+aIng[xreng,4]+aIng[xreng,5]+aIng[xreng,6])<>0 .or. ;
                  aIng[xreng,3]<>0 .or. ;
		  aIng[xreng,6]<>0
	       movarcaj->(ndbappend())
	       movarcaj->id:= _arqid
	       movarcaj->nota:= aIng[xreng,1]
	       movarcaj->dh:= "D"
	       movarcaj->pesos:= aIng[xreng,2]-(aIng[xreng,3]+aIng[xreng,4]+aIng[xreng,5]+aIng[xreng,6])
	       movarcaj->dolares:= aIng[xreng,3]
	       movarcaj->euros:= aIng[xreng,6]
	       endif
	    endif
            ting+= aIng[xreng,2]
            tping+= aIng[xreng,2]-(aIng[xreng,3]+aIng[xreng,4]+aIng[xreng,5]+aIng[xreng,6])
            tding+= aIng[xreng,3]
            tbing+= aIng[xreng,4]
            tbning+= aIng[xreng,5]
            teing+= aIng[xreng,6]
         else
	    if !pautom
               if ldisc
                  ? space(25+1+12)+"³"+space(12)+"³"
               else
                  ? space(25+1+12)+"³"
               endif
	    endif   
         endif
         if xreng<=len(aEgr)
	    if !pautom
               if ldisc
                  ?? padr(aEgr[xreng,1],25),str(aEgr[xreng,2]-(aEgr[xreng,3]+aEgr[xreng,4]+aEgr[xreng,5]+aEgr[xreng,6]),14,2)+"³"+str(aEgr[xreng,3],12,2)+"³"+str(aEgr[xreng,6],12,2)
               else
                  ?? padr(aEgr[xreng,1],25),str(aEgr[xreng,2],14,2)
               endif
	    else
	       //aca guardar en archivo
	       if aEgr[xreng,2]-(aEgr[xreng,3]+aEgr[xreng,4]+aEgr[xreng,5]+aEgr[xreng,6])<>0 .or. ;
                  aEgr[xreng,3]<>0 .or. ;
		  aEgr[xreng,6]<>0
	       movarcaj->(ndbappend())
	       movarcaj->id:= _arqid
	       movarcaj->nota:= aEgr[xreng,1]
	       movarcaj->dh:= "H"
	       movarcaj->pesos:= aEgr[xreng,2]-(aEgr[xreng,3]+aEgr[xreng,4]+aEgr[xreng,5]+aEgr[xreng,6])
	       movarcaj->dolares:= aEgr[xreng,3]
	       movarcaj->euros:= aEgr[xreng,6]
	       endif
	    endif   
            tegr+= aEgr[xreng,2]
            tpegr+= aegr[xreng,2]-(aegr[xreng,3]+aegr[xreng,4]+aegr[xreng,5]+aegr[xreng,6])
            tdegr+= aegr[xreng,3]
            tbegr+= aegr[xreng,4]
            tbnegr+= aegr[xreng,5]
            teegr+= aegr[xreng,6]
         endif
      xreng++
   EndDo
   SetComp(.f.)
   select arqueos
   dbsetorder(1)
   select salCaj
   dbSetOrder(1)
   set relation to id into arqueos
   set filter to arqueos->caja==xcaja
   if salCaj->(dbSeek(dtos(fec1),.t.))
      if fec1==fec2
         xcobexp:= arqueos->cobexp
      else
         xcobexp:= 0
      endif		 
   else
      xcobexp:= 0
   endif          
   salCaj->(dbSkip(-1))
   tsalant:= salCaj->Saldo
   tsalact:= tsalant+ting-tegr
   if !pautom
      ? padl("Total Ingresos:",25),str(ting,14,2)+"³"
      ?? padl("Total Egresos:",25),str(tegr,14,2)
      ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
      ?? padl("Saldo Actual:",25),str(tsalact,14,2)
   else
   endif      
   tsalant:= salCaj->PSaldo
   tsalact:= tsalant+tPing-tPegr
   if !pautom
      ? "                    ********** PESOS ***********"
      ? padl("Total Ingresos:",25),str(tPing,14,2)+"³"
      ?? padl("Total Egresos:",25),str(tPegr,14,2)
      ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
      ?? padl("Saldo Actual:",25),str(tsalact,14,2)
   else
   endif          
  //mostrar los vales del dia
   xtotvales:= 0
   movvales->(dbsetorder(3))
   movvales->(dbseek(str(xcaja,1),.t.))
   while movvales->(!eof() .and. caja==xcaja .and. empty(fecrend))
      if empty(movvales->cajerorend) .and. movvales->fecha<=fec2
         if !pautom
            ? movvales->fecha,movvales->hora,padr(n_whoami(movvales->cajero),23),movvales->cadete,str(-movvales->importe,14,2)
		else
            movarcaj->(ndbappend())
			movarcaj->id:= _arqid
			movarcaj->nota:= movvales->hora+" "+padr(n_whoami(movvales->cajero),23)+" "+movvales->cadete
            movarcaj->dh:= "H"
            movarcaj->pesos:= movvales->importe 
            movarcaj->dolares:= 0
            movarcaj->euros:= 0	 
		endif    
		xtotvales+= movvales->importe
      endif
      movvales->(dbskip())
   enddo
   if !pautom
      movvales->(dbseek(str(xcaja,1)+dtos(fec2+1),.t.))
      while movvales->(!eof() .and. caja==xcaja)
         if movvales->fecha<=fec2
            ? movvales->fecha,movvales->hora,padr(n_whoami(movvales->cajero),23),movvales->cadete,str(-movvales->importe,14,2)
			xtotvales+= movvales->importe
         endif
         movvales->(dbskip())
      enddo
   endif
   movvales->(dbsetorder(1))
   if !pautom   
      if xtotvales<>0
         ? Space(62),str(tsalact-xtotvales,14,2)
      endif
   else
      arqcaj->vales:= xtotvales
      if tsalact-xtotvales<>_pesos-_ce
		arqcaj->difpesos:= (tsalact-xtotvales)-(_pesos-_ce)
      endif         
   endif      

   xsuma:= 0
   if pautom
      if _ce<>0
      movarcaj->(ndbappend())
      movarcaj->id:= _arqid
      movarcaj->nota:= "COBRO EXPRESS"
      movarcaj->dh:= "I"
      movarcaj->pesos:= _ce
      movarcaj->dolares:= 0
      movarcaj->euros:= 0	 
      endif
   else
      if xcobexp<>0
         ? padr("Cobro Express ",62),str(xcobexp,14,2)
         ? Space(62),str(tsalact+xcobexp-xtotvales,14,2)
         xsuma:= xcobexp
      else
         if xtotalpe<>0
            ? padr("Cobro Express "+xhorape,62),str(xtotalpe,14,2)
            ? Space(62),str(tsalact+xtotalpe-xtotvales,14,2)
	    xsuma:= xtotalpe
         endif      
      endif
   endif
   

   tsalant:= salCaj->DSaldo
   tsalact:= tsalant+tDing-tDegr
   if !pautom
      ? "                    ********** DOLAR ***********"
      ? padl("Total Ingresos:",25),str(tDing,14,2)+"³"
      ?? padl("Total Egresos:",25),str(tDegr,14,2)
      ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
      ?? padl("Saldo Actual:",25),str(tsalact,14,2)
   else
      if tsalact<>_dolares
	 arqcaj->difdolares:= tsalact-_dolares
      endif         
   endif      
   tsalant:= salCaj->ESaldo
   tsalact:= tsalant+tEing-tEegr
   if !pautom
      ? "                    ********** EUROS ***********"
      ? padl("Total Ingresos:",25),str(tEing,14,2)+"³"
      ?? padl("Total Egresos:",25),str(tEegr,14,2)
      ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
      ?? padl("Saldo Actual:",25),str(tsalact,14,2)
   else
      if tsalact<>_euros
		arqcaj->difeuros:= tsalact-_euros
      endif         
   endif      

   tsalant:= salCaj->BSaldo
   tsalact:= tsalant+tBing-tBegr
   tsalant:= salCaj->BNSaldo
   tsalact:= tsalant+tBNing-tBNegr
   set filter to
   set relation to

   //

   if xcaja==1
      //////////////////
      if !pautom
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? nNegrita("CAJA ADMINISTRACION")
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? "INGRESOS                           IMPORTE³EGRESOS                         IMPORTE"
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      endif	 
      xreng:= 1
      ting:= tegr:= 0
      tping:= tpegr:= 0
      tding:= tdegr:= 0
      tbing:= tbegr:= 0
      tbNing:= tbNegr:= 0
      teing:= teegr:= 0
      While xreng<=max(len(aIng2),len(aEgr2))
         if xreng<=len(aIng2)
			if !pautom
               ? padr(aIng2[xreng,1],25),str(aIng2[xreng,2],14,2)+"³"
			endif   
            ting+= aIng2[xreng,2]
            tping+= aIng2[xreng,2]-(aIng2[xreng,3]+aIng2[xreng,4]+aIng2[xreng,5]+aIng2[xreng,6])
            tding+= aIng2[xreng,3]
            tbing+= aIng2[xreng,4]
            tbNing+= aIng2[xreng,5]
            teing+= aIng2[xreng,6]
         else
            if !pautom
                  ? space(25+1+14)+"³"
            endif   
         endif
         if xreng<=len(aEgr2)
            if !pautom
                  ?? padr(aEgr2[xreng,1],25),str(aEgr2[xreng,2],14,2)
            endif   
            tegr+= aEgr2[xreng,2]
            tpegr+= aegr2[xreng,2]-(aegr2[xreng,3]+aegr2[xreng,4]+aegr2[xreng,5]+aegr2[xreng,6])
            tdegr+= aegr2[xreng,3]
            tbegr+= aegr2[xreng,4]
            tbNegr+= aegr2[xreng,5]
            teegr+= aegr2[xreng,6]
         endif
         xreng++
      EndDo
      select salAdm
      salAdm->(dbSetOrder(1))
      salAdm->(dbSeek(dtos(fec1),.t.))
      salAdm->(dbSkip(-1))
      tsalant:= salAdm->Saldo
      tsalact:= tsalant+ting-tegr
      if !pautom
         ? padl("Total Ingresos:",25),str(ting,14,2)+"³"
         ?? padl("Total Egresos:",25),str(tegr,14,2)
         ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
         ?? padl("Saldo Actual:",25),str(tsalact,14,2)
      endif	 
      tsalant:= salAdm->PSaldo
      tsalact:= tsalant+tPing-tPegr
      if !pautom
         ? "                    ********** PESOS ***********"
         ? padl("Total Ingresos:",25),str(tPing,14,2)+"³"
         ?? padl("Total Egresos:",25),str(tPegr,14,2)
         ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
         ?? padl("Saldo Actual:",25),str(tsalact,14,2)
      endif	 
      tsalant:= salAdm->DSaldo
      tsalact:= tsalant+tDing-tDegr
      if !pautom
         ? "                    ********** DOLAR ***********"
         ? padl("Total Ingresos:",25),str(tDing,14,2)+"³"
         ?? padl("Total Egresos:",25),str(tDegr,14,2)
         ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
         ?? padl("Saldo Actual:",25),str(tsalact,14,2)
      endif	 
      tsalant:= salAdm->ESaldo
      tsalact:= tsalant+teing-teegr
      if !pautom
         ? "                    ********** EUROS ***********"
         ? padl("Total Ingresos:",25),str(teing,14,2)+"³"
         ?? padl("Total Egresos:",25),str(teegr,14,2)
         ? padl("Saldo Anterior:",25),str(tsalant,14,2)+"³"
         ?? padl("Saldo Actual:",25),str(tsalact,14,2)
      endif	 
      tsalant:= salAdm->BSaldo
      tsalact:= tsalant+tBing-tBegr
      tsalant:= salAdm->BNSaldo
      tsalact:= tsalant+tBNing-tBNegr
      if xctrlabo=="S"
         if len(ctrlabo)>0
            ?
            ? "abo.act.   abo.ant.   recibo      importe        cuenta"
            For i:= 1 to len(ctrlabo)
               ? left(ABOGADO->(cmpreturn(ctrlabo[i,1],{|| nombre },1,.f.)),10),;
                 left(ABOGADO->(cmpreturn(ctrlabo[i,2],{|| nombre },1,.f.)),10),;
                 ctrlabo[i,3],ctrlabo[i,4],ctrlabo[i,5]
            EndFor
         endif
      endif
   endif
   if !pautom
		if !pormail
      		eject
	        endprn()
		else
			EndPrint(,,"pc"+dtos(date())+".pdf")
			if file('/srv/sistema/pc'+dtos(date())+'.pdf')
		 	   __run("chmod 777 /srv/sistema/pc"+dtos(date())+".pdf")
		 	   __run("cp /srv/sistema/pc"+dtos(date())+".pdf /srv/sistema/pc_last.pdf")
	    		__run('php -f /var/www/phpmailer/mailcaja.php')
			endif
			exit
		endif
   else
      exit
   endif      
EndDo
Return

Procedure lstEmpPub()
local xxop,xxop2,scr:= saveScreen(),xdni:= 0
While .t.
   @ 5,5 Say "DNI desde:" get xdni Picture "99999999"
   read
   if lastkey()==27
      exit
   endif
   xxop:= confirm("Seleccione",{"sin seven ni leg.","2 seven s/leg. y SM"})
   if xxop==0
      exit
   endif
   xxop2:= confirm("Seleccione",{"listado","sobre","etiqueta"})
   if xxop2==0
      exit
   endif
   xxsobres:= 21
   if xxop2==1
      startprn(,1)
   endif
   h:= 1
   Select mae_cred
   Select Caj_cred
   dbSetOrder(1)
   Select btarjeta
   dbSetOrder(4) //garante
   Select tarjetas
   dbSetOrder(4) //garante
   Select caj_Tarj
   dbSetOrder(1)
   Select bcaj_tar
   dbSetOrder(1)
   Select moroso
   dbSetOrder(1)
   Select empresas
   dbSetOrder(1)
   set filter to emppub="A" //"S"
   dbGoTop()
   aCli:= {}
   Select mae_cli
   dbSetOrder(1)
   dbGoTop()
   if xdni > 0
      dbSeek(xdni,.t.)
   endif
   While !Eof()
      if empty(fecdef)
         if emprecod==0
            empresas->(dbSetOrder(2))
            xok:= empresas->(dbSeek(mae_cli->trab,.f.))
            empresas->(dbSetOrder(1))
         else
            xok:= empresas->(dbSeek(mae_cli->emprecod,.f.))
         endif
         if xok
            //verificar seven
            xcs:= 0
            xsm:= .f.
            if moroso->(dbSeek(rdni(mae_cli->codigo),.f.))
               //esta en seven
               if xxop==1
                  xok:= .f.
               else
                  while moroso->(!eof() .and. doc==rdni(mae_cli->codigo))
                     xcs++
                     moroso->(dbSkip())
                  enddo
               endif
               if xcs>2
                  xok:= .f.
               endif
            else
               if xxop==2
                  xok:= .f.
               endif
            endif
         endif
         if xok
            //verificar abogado
            //verifico tarjetas blue card y facil card como solicitante
            xok:= !bcaj_tar->(dbSeek(mae_cli->codigo,.f.))
            if xok
               xok:= !caj_tarj->(dbSeek(mae_cli->codigo,.f.))
            endif
            //verifico tarjetas blue card y facil card como solicitante como garante
            //estan ordenadas previamente en order 4 (garante)
            if btarjeta->(dbSeek(mae_cli->codigo,.f.))
               xok:= !bcaj_tar->(dbSeek(btarjeta->titular,.f.))
            endif
            if xok
               if tarjetas->(dbSeek(mae_cli->codigo,.f.))
                  xok:= !caj_tarj->(dbSeek(tarjetas->titular,.f.))
               endif
            endif
            if xok
               //verifico creditos
               //solicitante
               mae_cred->(dbSetOrder(1))
               if mae_cred->(dbSeek(mae_cli->codigo,.f.))
                  while mae_Cred->(!Eof() .and. codsolic==mae_cli->codigo)
                     if xxop==2
                        if mae_cred->codop<>"SM "
                           if caj_cred->(dbSeek(mae_Cred->(codop+str(nrocred)),.f.))
                              xok:= .f.
                              exit
                           endif
                        else
                           xsm:= .t.
                        endif
                     else
                        if caj_cred->(dbSeek(mae_Cred->(codop+str(nrocred)),.f.))
                           xok:= .f.
                           exit
                        endif
                     endif
                     mae_cred->(dbSkip())
                  enddo
               endif
               if xok
                  //garante
                  mae_cred->(dbSetOrder(2))
                  if mae_cred->(dbSeek(mae_cli->codigo,.f.))
                     while mae_Cred->(!Eof() .and. codgara==mae_cli->codigo)
                        if xxop==2
                           if mae_cred->codop<>"SM "
                              if caj_cred->(dbSeek(mae_Cred->(codop+str(nrocred)),.f.))
                                 xok:= .f.
                                 exit
                              endif
                           else
                              xsm:= .t.
                           endif
                        else
                           if caj_cred->(dbSeek(mae_Cred->(codop+str(nrocred)),.f.))
                              xok:= .f.
                              exit
                           endif
                        endif
                        mae_cred->(dbSkip())
                     enddo
                  endif
               endif
            endif
         endif
         if xok
            //listar
            if xxop2==1
               if h==1 .or. prow()>60
                  if h>1
                     eject
                  endif
                  ? "                               Emitido el:",date(),time()
                  ? nExpande(empresa)
                  ? nNegrita("Listado de empleados publicos ("+str(xxop,1)+")        Hoja: "+str(h++,3))
                  if xxop==1
                     ? nComprime("SIN SEVEN/SIN LEGALES")
                  else
                     ? nComprime("HASTA 2 SEVEN/SIN LEGALES (EXCEPTO COD. SM)")
                  endif
                  if xxop==1
                     setcomp(.t.)
                     ? "----------------------------------------------------------------------------------"
                     ? "*      DNI NOMBRE                                   EMPRESA                       "
                     ? "----------------------------------------------------------------------------------"
                     setcomp(.f.)
                      //1 12345678 1234567890123456789012345678901234567890 123456789012345678901234567890
                  else
                     setcomp(.t.)
                     ? "-----------------------------------------------------------------------------------------"
                     ? "*      DNI NOMBRE                                   EMPRESA                        SEV SM"
                     ? "-----------------------------------------------------------------------------------------"
                     setcomp(.f.)
                      //1 12345678 1234567890123456789012345678901234567890 123456789012345678901234567890 123 12
                  endif
               endif
               setcomp(.t.)
               ? if(nomandardo,"*"," "),codigo,nombre,empresas->nombre
               if xxop==2
                  ?? "",str(xcs,3),if(xsm,"SM","  ")
               endif
               setcomp(.f.)
            else
               if !nomandardo
                  if xxop2==2
                     //sobre
                     if xxsobres>20
                        Error("INGRESE 20 SOBRES")
                        xxsobres:= 0
                     endif
                     xxsobres++
                     startprint(pChorroTinta,1)
                     SetOrientation(1)
                     marg:= space(50)
                     ?
                     ?
                     ? marg+nNegrita("Se¤ores:")
                     ? marg+nNegrita(nombre)
                     ?
                     ? marg+domicilio
                     if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
                     ? marg+"Barrio",barrios->descrip
                     endif
                     ? marg+"("+alltrim(str(codpost))+")",localidad
                     SetOrientation(0)
                     endprint()
                     sobres->(ndbAppend())
                     sobres->dni:= mae_cli->codigo
                     sobres->fecha:= myDate()
                     sobres->hora:= time()
                     sobres->tiposobre:= 1
                     sobres->codsob:= 50
                  else
                     aAdd(aCli,mae_cli->(recno()))
                  endif
               endif
            endif
         endif
      endif
      dbSkip()
      say(str(codigo),24,1)
   EndDo
   if xxop2==1
      eject
      endprn()
   endif
   if xxop2==3
      //imprimo etiquetas
      startprn(.f.,1)
      xcol:= 1
      xFila:= 1
      aHoja:= {}
      For i:= 1 to len(acli)
         mae_cli->(dbGoto(aCli[i]))
         sobres->(ndbAppend())
         sobres->dni:= mae_cli->codigo
         sobres->fecha:= myDate()
         sobres->hora:= time()
         sobres->tiposobre:= 1
         sobres->codsob:= 67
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
         xStr:= padr(mae_cli->domicilio,43)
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
      endprn(,,,,,pChorroTinta)
   endif
enddo
restore Screen from scr
Return

Procedure lstMujCasadas()
local xxop,xxop2,scr:= saveScreen(),xdni:= 0
While .t.
   if lastkey()==27
      exit
   endif
   Select mae_cred
   Select Caj_cred
   dbSetOrder(1)
   Select btarjeta
   dbSetOrder(4) //garante
   Select tarjetas
   dbSetOrder(4) //garante
   Select caj_Tarj
   dbSetOrder(1)
   Select bcaj_tar
   dbSetOrder(1)
   Select moroso
   dbSetOrder(1)
   aCli:= {}
   Select mae_cli
   dbSetOrder(1)
   dbGoTop()
   While !Eof()
      if empty(fecdef) .and. estciv==2 .and. sexo=="F"
         xok:= .t.
         //verificar abogado
         //verifico tarjetas blue card y facil card como solicitante
         xok:= !bcaj_tar->(dbSeek(mae_cli->codigo,.f.))
         if xok
            xok:= !caj_tarj->(dbSeek(mae_cli->codigo,.f.))
         endif
         //verifico tarjetas blue card y facil card como solicitante como garante
         //estan ordenadas previamente en order 4 (garante)
         if btarjeta->(dbSeek(mae_cli->codigo,.f.))
            xok:= !bcaj_tar->(dbSeek(btarjeta->titular,.f.))
         endif
         if xok
            if tarjetas->(dbSeek(mae_cli->codigo,.f.))
               xok:= !caj_tarj->(dbSeek(tarjetas->titular,.f.))
            endif
         endif
         if xok
            //verifico creditos
            //solicitante
            mae_cred->(dbSetOrder(1))
            if mae_cred->(dbSeek(mae_cli->codigo,.f.))
               while mae_Cred->(!Eof() .and. codsolic==mae_cli->codigo)
                  if caj_cred->(dbSeek(mae_Cred->(codop+str(nrocred)),.f.))
                     xok:= .f.
                     exit
                  endif
                  mae_cred->(dbSkip())
               enddo
            endif
            if xok
               //garante
               mae_cred->(dbSetOrder(2))
               if mae_cred->(dbSeek(mae_cli->codigo,.f.))
                  while mae_Cred->(!Eof() .and. codgara==mae_cli->codigo)
                     if caj_cred->(dbSeek(mae_Cred->(codop+str(nrocred)),.f.))
                        xok:= .f.
                        exit
                     endif
                     mae_cred->(dbSkip())
                  enddo
               endif
            endif
         endif
         if xok
            //listar
            if !nomandardo
               aAdd(aCli,mae_cli->(recno()))
            endif
         endif
      endif
      dbSkip()
      say(str(codigo),24,1)
   EndDo
   //imprimo etiquetas
   startprn(.f.,1)
   xcol:= 1
   xFila:= 1
   aHoja:= {}
   For i:= 1 to len(acli)
      mae_cli->(dbGoto(aCli[i]))
      sobres->(ndbAppend())
      sobres->dni:= mae_cli->codigo
      sobres->fecha:= myDate()
      sobres->hora:= time()
      sobres->tiposobre:= 1
      sobres->codsob:= 69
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
      xStr:= padr(mae_cli->domicilio,43)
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
   endprn(,,,,,pChorroTinta)
enddo
restore Screen from scr
Return


function cuadro_anual(modo)
local scr:= saveScreen(),cod:= '   ',ano1:=ano2:= year(myDate())
local hoja:= 1,K
aCod:= {}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

uFec:= ctod('03/10/95') //FECHA EN QUE SE DEJO DE USAR EL SERVER VIEJO
Operador:= Space(20)
nRecu(10,10,20,70)
if modo
   @ 12,12 Say ">>> TODOS LOS CODIGOS <<<"
else
   xxop:= confirm("Seleccionar Codigo",{"Si","Pesos","Dolares","Bonos"})
   if xxop==0
      return
   else
      if xxop==1
         @ 12,12 Say "C¢digo:" color ngetcolor(6) get cod picture "@!" valid {|| xx:= ayuCodOper(COD),Say(MAE_OPER->DESCRIP,12,31),xx}
      endif
   endif
endif
@ 14,12 Say "A¤o desde:" color ngetcolor(6) get ano1 picture "9999"
@ 16,12 Say "A¤o hasta:" color ngetcolor(6) get ano2 picture "9999" valid ano2>=ano1
//@ 17,12 Say "Operador :" color nGetColor(6) get Operador Picture "@!" valid Empty(Operador) .or. VerOper(Operador)
read
private datan:={},mv:={0,0,0},contar:=0
anores:=0
nusernue:= nuservie:= "ZZZ"
if !empty(Operador)
   nusernue:= Operad->Usuario
   nuservie:= Operad->UsuarioAnt
else
   Operador:= ""
endif
If lastkey()!=27
    aStru:= {}
    aAdd(aStru,{"CODOP","C",3,0})
    aAdd(aStru,{"MES","N",2,0})
    aAdd(aStru,{"ANO","N",4,0})
    aAdd(aStru,{"ACOBRAR","N",12,2})
    aAdd(aStru,{"COBROCUOTA","N",12,2})
    aAdd(aStru,{"COBROLEGAL","N",12,2})
    aAdd(aStru,{"COBROLEGA2","N",12,2})
    aAdd(aStru,{"TRASPASADO","N",12,2})
    aAdd(aStru,{"INCOBRABLE","N",12,2})
    aAdd(aStru,{"EXTRAJUD","N",12,2})
    tmp:= GetNomDbfAux("est")
    dbCreate(tmp,aStru)
    nUse(tmp,{},.f.,.t.,,"estadist")
    StartPrn(,1)
    if modo
        index on Str(ano)+Str(mes) to (left(tmp,8))
        //listado para todos los codigos
        impupago->(ordSetFocus(1))
        mae_cred->(dbSetOrder(3))
        mae_Cred->(dbgoTop())
        while mae_Cred->(!Eof())
            if !(mae_cred->Propio$NOPROPIO)
                xCred:= mae_Cred->(Codop+Str(nroCred))
                mesvto:= month(mae_cred->fecvto)
                anovto:= year(mae_Cred->fecvto)
                aVto:= {}
                for i:= 1 to mae_cred->Cuotas
                    if !estadist->(dbSeek(Str(anovto,4)+Str(mesvto,2),.f.))
                        estadist->(dbAppend())
                        Replace estadist->mes with mesvto
                        Replace estadist->ano with anovto
                    endif
                    Replace estadist->acobrar with estadist->acobrar+mae_Cred->ImpCuota
                    if !Empty(mae_Cred->cancelado)
                        Replace estadist->COBROCUOTA with estadist->COBROCUOTA+mae_Cred->ImpCuota
                    endif
                    aAdd(aVto,{anovto,mesvto,0,0,mae_cred->impcuota})
                    mesvto++
                    if mesvto>12
                        mesvto:= 1
                        anovto++
                    endif
                endfor
                if Empty(mae_Cred->cancelado)
                    xtotcob:= 0
                    ImpuPago->(dbSeek(xCred,.f.))
                    while impupago->(!Eof() .and. xCred == Codop+Str(nroCred))
                        XCuota:= ImpuPago->Cuota
                        if Rangos(xCuota,1,Len(aVto))
                    	    xCobro:= 0
                    	    xCobroLeg:= 0
                    	    while ImpuPago->(!Eof() .and. xCred == Codop+Str(nroCred) .and. Cuota=xCuota)
								if "3-"$impupago->recibo .or. "5-"$impupago->recibo
									//cobro en legales
									xCobroleg+= ImpuPago->(Capital+Interes)
								else
									//cobro en cartera activa
									xCobro+= ImpuPago->(Capital+Interes)
									xtotCob+= ImpuPago->(Capital+Interes)
								endif
								ImpuPago->(dbSkip())
                    	    enddo
                    	    if !estadist->(dbSeek(Str(aVto[xCuota,1],4)+Str(aVto[xCuota,2],2),.f.))
								Error(xCred)
                    	    else
								Replace estadist->COBROCUOTA with estadist->COBROCUOTA+xCobro
								Replace estadist->COBROLEGAL with estadist->COBROLEGAL+xCobroleg
								aVto[xcuota,3]+= xCobroleg
								aVto[xcuota,5]-= xCobro
                    	    endif
                        else
                    	    ImpuPago->(dbSkip())
                        endif
                    enddo
                    //si el credito esta en legales
                    //hay que actualizar todo lo que no se cobro en cartera activa como pasado a legales
                    if caj_cred->(dbSeek(xcred,.f.))
						//agregado el 6/2/2019
                        xtotAdeu:= mae_cred->(impcuota*cuotas)-xtotcob
                        if xtotAdeu>0
						    for i:= mae_Cred->cuotas to 1 step -1
								if aVto[i,5] > 0
									if xtotAdeu > mae_cred->impcuota
										xtrascta:= mae_cred->impcuota
										xtotAdeu-= xtrascta
										if !estadist->(dbSeek(Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
											Error(xCred)
										else
											Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
											aVto[i,4]+= xTrasCta
										endif
									else
										xtrascta:= xtotAdeu
										xtotAdeu:= 0
										if !estadist->(dbSeek(Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
											Error(xCred)
										else
											Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
											aVto[i,4]+= xTrasCta
										endif
										exit
									endif
								endif
                    	    endfor
							for i:= 1 to len(aVto)
								if aVto[i,4]-aVto[i,3]>0
									//esto es lo que esta pendiente
									//si esta cancelado... ya no hay pendiente
									//aumentar el monto cobrado
									if !empty(caj_cred->cancela)
										Replace estadist->COBROLEGA2 with estadist->COBROLEGA2+(aVto[i,4]-aVto[i,3])
										if aVto[i,4]-aVto[i,3]>10
											//error(xcred+" - "+str(i),str(aVto[i,4]),str(aVto[i,3]))
										endif
									else
										if !empty(caj_cred->fec3)
											//el saldo esta en incobrable
											Replace estadist->INCOBRABLE with estadist->INCOBRABLE+(aVto[i,4]-aVto[i,3])
										else
											if str(caj_cred->abogado,1)$"045"
												//el saldo esta en extrajud
												Replace estadist->EXTRAJUD with estadist->EXTRAJUD+(aVto[i,4]-aVto[i,3])
											endif
										endif
									endif
								endif
							endfor
                        endif
                    
                    
                        /* quitado el 6/2/2019
                        desde la ultima cuota hacia atras ir poniendo como traspasado el capital+interes adeudado
                        (mae_cred->montocuota*totcuotas)-xtotcob es el total adeudado en cartera activa
                        xtotAdeu:= mae_cred->(impcuota*cuotas)-xtotcob
                        if xtotAdeu>0
						    for i:= mae_Cred->cuotas to 1 step -1
								if xtotAdeu > mae_cred->impcuota
                            	    xtrascta:= mae_cred->impcuota
                            	    xtotAdeu-= xtrascta
                            	    if !estadist->(dbSeek(Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
										Error(xCred)
                            	    else
										Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
										aVto[i,4]+= xTrasCta
                            	    endif
								else
                            	    xtrascta:= xtotAdeu
                            	    xtotAdeu:= 0
                            	    if !estadist->(dbSeek(Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
										Error(xCred)
                            	    else
										Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
										aVto[i,4]+= xTrasCta
                            	    endif
                            	    exit
								endif
                    	    endfor
							for i:= 1 to len(aVto)
								if aVto[i,4]-aVto[i,3]>0
									//esto es lo que esta pendiente
									//si esta cancelado... ya no hay pendiente
									//aumentar el monto cobrado
									if !empty(caj_cred->cancela)
										Replace estadist->COBROLEGA2 with estadist->COBROLEGA2+(aVto[i,4]-aVto[i,3])
										if aVto[i,4]-aVto[i,3]>10
											error(xcred+" - "+str(i),str(aVto[i,4]),str(aVto[i,3]))
										endif
									else
										if !empty(caj_cred->fec3)
											//el saldo esta en incobrable
											Replace estadist->INCOBRABLE with estadist->INCOBRABLE+(aVto[i,4]-aVto[i,3])
										else
											if str(caj_cred->abogado,1)$"04"
												//el saldo esta en extrajud
												Replace estadist->EXTRAJUD with estadist->EXTRAJUD+(aVto[i,4]-aVto[i,3])
											endif
										endif
									endif
								endif
							endfor
                        endif
                        */
                    endif
                endif
            endif
            SAY(mae_cred->(codop+str(nrocred)),1,1)
            mae_cred->(dbSkip())
        enddo
        estadist->(ordSetFocus(1))
        estadist->(dbSeek(Str(ano1,4),.t.))
        anores:= 0
        mesres:= 0
        contar:=0
        tAcobrar:= tCobroCuota:= 0
        tTraspasado:= tCobLeg:= 0
        tIncobrable:= 0
		tExtraJud:= 0
		salto:= 0
        while estadist->(!eof() .and. ano<=ano2)
            if salto>1 //pRow()>(80)
				salto:= 0
				eject
            endif
			salto++
			setorientation(1)
            setlpi()
            ? nExpande("ESTADISTICAS DEL A¥O: "+STR(estadist->ano)),nNegrita("   Emitido el "+dtoc(myDate()))
            if !empty(Operador)
				? nNegrita("Operador:"+Operador)
            endif
            setlpi(12)
            SetComp(.t.)
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
            ? '|PER.|  LIQUIDADO |  PERCIBIDO |  PENDIENTE |%PERCIB| %PEND.| %TRAS.| TRASPASADO |  PERCIBIDO |  PENDIENTE |EXTRAJUDI.|   ABOGADO|INCOBRABLE|%PERCIB| %PEND.|%EXTRA.|%ABOGA.| %INCOB|%PEN.II|'
            ? '|----+------------+------------+------------+-------+-------+-------+------------+------------+------------+----------+----------+----------+-------+-------+-------+-------+-------+-------|'
	                                                                                                                                                       
            SetComp(.f.)
            anoRes:= estadist->ano
            aadd(datan,{anoRes,mv,mv,mv,mv,mv,mv,mv,mv,mv,mv,mv,mv})
            contar++
            aAcobrar:= aCobroCuota:= 0
            aTraspasado:= aCobLeg:= 0
			aIncobrable:= 0
			aExtraJud:= 0
            while estadist->(!eof() .and. ano==anoRes)
				mesRes:= estadist->mes
				mAcobrar:= mCobroCuota:= 0
				mTraspasado:= mCobLeg:= 0
				mIncobrable:= 0
				mExtraJud:= 0
				SetComp(.t.)                                                                                                                        
				? '|    |            |            |            |       |       |       |            |            |            |          |          |          |       |       |       |       |       |       |'
				? '|'+Left(tMes(mesRes),4)
				while estadist->(!eof() .and. ano==anoRes .and. mes==mesRes)
            	    mAcobrar+=    estadist->acobrar
					mCobroCuota+= estadist->CobroCuota
            	    mCobLeg+= estadist->CobroLegal
            	    mTraspasado+= estadist->Traspasado
					mIncobrable+= estadist->Incobrable
					mExtraJud+= estadist->extrajud
            	    estadist->(dbskip())
				enddo
				?? '|'+Str(mAcobrar,12,2)
				aux:= mCobroCuota
				aux1:= (mTraspasado/(mAcobrar))*100
				?? '|'+Str(aux,12,2)
				?? '|'+Str(mAcobrar-aux-mTraspasado,12,2)
				?? '|'+Str(100*aux/mAcobrar,6,2)+'%'
				?? '|'+Str(100*(mAcobrar-aux-mTraspasado)/mAcobrar,6,2)+'%'
				?? '|'+Str((mTraspasado/(mAcobrar))*100,6,2)+'%'

				?? '|'+Str(mTraspasado,12,2)
		
				auxLeg:= mCobLeg
				auxxI:= 100*mIncobrable/(mTraspasado-auxLeg)
		
				auxPend:= mAcobrar-mCobroCuota-mCobLeg //-mIncobrable
				pend2:= 100/mAcobrar*auxpend

				auxxE:= 100*mExtraJud/(mTraspasado-auxLeg)
				auxxA:= 100-auxxI-auxxE

		
				?? '|'+Str(auxLeg,12,2)
				?? '|'+Str(mTraspasado-auxLeg,12,2)
				?? '|'+Str(mExtraJud,10,2)
				?? '|'+Str(mTraspasado-auxLeg-mExtraJud-mIncobrable,10,2) //lo que queda en abogado
				?? '|'+Str(mIncobrable,10,2)
				?? '|'+Str(100*auxLeg/mTraspasado,6,2)+'%'
				?? '|'+Str(100*(mTraspasado-auxLeg)/mTraspasado,6,2)+'%'
				?? '|'+Str(auxxE,6,2)+'%'
				?? '|'+Str(auxxA,6,2)+'%'
				?? '|'+Str(auxxI,6,2)+'%'
				?? '|'+Str(pend2,6,2)+'%|' //antes auxx1
				SetComp(.f.)

				datan[contar,mesRes+1]:={mAcobrar,aux,100*Aux/mACobrar,mTraspasado,auxLeg,100*AuxLeg/mTraspasado}
				aAcobrar+=mAcobrar
				aCobroCuota+=mCobroCuota
				aTraspasado+= mTraspasado
				aCobLeg+= mCobLeg
				aIncobrable+= mIncobrable
				aExtraJud+= mExtraJud

            enddo
            SetComp(.t.)
            ? '|    |            |            |            |       |       |       |            |            |            |          |          |          |       |       |       |       |       |       |'
            ? '|----+------------+------------+------------+-------+-------+-------+------------+------------+------------+----------+----------+----------+-------+-------+-------+-------+-------+-------|'
    	    ? "|"+Str(anores,4)
            ?? '|'+Str(aAcobrar,12,2)
            aux:= aCobroCuota
            aux1:= (aTraspasado/(aAcobrar))*100
            ?? '|'+Str(aux,12,2)
            ?? '|'+Str(aAcobrar-aux-aTraspasado,12,2)
            ?? '|'+Str(100*aux/aAcobrar,6,2)+'%'
            ?? '|'+Str(100*(aAcobrar-aux-aTraspasado)/aAcobrar,6,2)+'%'
            ?? '|'+Str((aTraspasado/(aAcobrar))*100,6,2)+'%'

            ?? '|'+Str(aTraspasado,12,2)
            auxleg:= aCobLeg
			auxxI:= 100*aIncobrable/aTraspasado
	    
			auxPend:= aAcobrar-aCobroCuota-aCobLeg //-aIncobrable
			pend2:= 100/aAcobrar*auxpend
	    
			auxxE:= 100*aExtraJud/(aTraspasado-auxLeg)
			auxxA:= 100-auxxI-auxxE

		
    	    ?? '|'+Str(auxLeg,12,2)
    	    ?? '|'+Str(aTraspasado-auxLeg,12,2)
			?? '|'+Str(aExtraJud,10,2)
			?? '|'+Str(aTraspasado-auxLeg-aExtraJud-aIncobrable,10,2) //lo que queda en abogado
			?? '|'+Str(aIncobrable,10,2)
    	    ?? '|'+Str(100*auxLeg/aTraspasado,6,2)+'%'
    	    ?? '|'+Str(100*(aTraspasado-auxLeg)/aTraspasado,6,2)+'%'
    	    ?? '|'+Str(auxxE,6,2)+'%'
    	    ?? '|'+Str(auxxA,6,2)+'%'
    	    ?? '|'+Str(auxxI,6,2)+'%'
    	    ?? '|'+Str(pend2,6,2)+'%|' //antes auxx1
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
            SetComp(.f.)
            tAcobrar+=aAcobrar
            tCobroCuota+=aCobroCuota
            tTraspasado+= aTraspasado
            tCobLeg+= aCobLeg
			tIncobrable+= aIncobrable
			tExtraJud+= aExtraJud
        enddo
        if anores>0
            SetComp(.t.)
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
            ? '|TOT.'
            ?? '|'+Str(tAcobrar,12,2)
            aux:= tCobroCuota
            aux1:= (tTraspasado/(tAcobrar))*100
            ?? '|'+Str(aux,12,2)
            ?? '|'+Str(tAcobrar-aux-tTraspasado,12,2)
            ?? '|'+Str(100*aux/tAcobrar,6,2)+'%'
            ?? '|'+Str(100*(tAcobrar-aux-tTraspasado)/tAcobrar,6,2)+'%'
            ?? '|'+Str((tTraspasado/(tAcobrar))*100,6,2)+'%'

            ?? '|'+Str(tTraspasado,12,2)
            auxLeg:= tCobLeg
			auxxI:= 100*tIncobrable/tTraspasado
	    
			auxPend:= tAcobrar-tCobroCuota-tCobLeg //-tIncobrable
			pend2:= 100/tAcobrar*auxpend

			auxxE:= 100*tExtraJud/(tTraspasado-auxLeg)
			auxxA:= 100-auxxI-auxxE

		
    	    ?? '|'+Str(auxLeg,12,2)
    	    ?? '|'+Str(tTraspasado-auxLeg,12,2)
			?? '|'+Str(tExtraJud,10,2)
			?? '|'+Str(tTraspasado-auxLeg-tExtraJud-tIncobrable,10,2) //lo que queda en abogado
			?? '|'+Str(tIncobrable,10,2)
    	    ?? '|'+Str(100*auxLeg/tTraspasado,6,2)+'%'
    	    ?? '|'+Str(100*(tTraspasado-auxLeg)/tTraspasado,6,2)+'%'
    	    ?? '|'+Str(auxxE,6,2)+'%'
    	    ?? '|'+Str(auxxA,6,2)+'%'
    	    ?? '|'+Str(auxxI,6,2)+'%'
    	    ?? '|'+Str(pend2,6,2)+'%|' //antes auxx1
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
            SetComp(.f.)
        endif
    else
		//listado para codigo cod
		index on Str(ano)+Str(mes) to (left(tmp,8))
		//listado para todos los codigos
		if xxop==1
			aAdd(aCod,cod)
		else
    	    mae_oper->(dbSetOrder(1))
            mae_oper->(dbGoTop())
            while mae_oper->(!eof())
				if mae_oper->moneda==xxop-1
            	    aAdd(aCod,mae_oper->codop)
				endif
				mae_oper->(dbskip())
            enddo
        endif
		for xi:= 1 to len(aCod)
    	    cod:= aCod[xi]
			impupago->(ordSetFocus(1))
			mae_cred->(dbSetOrder(3))
			mae_cred->(dbSeek(Cod,.f.))
			while mae_cred->(!Eof() .and. CodOp==Cod)
				if !(mae_cred->Propio$NOPROPIO)
            	    if empty(operador) .or. mae_cred->userid==if(mae_cred->fecalta>ufec,nusernue,nuservie)
						xCred:= mae_Cred->(Codop+Str(nroCred))
						mesvto:= month(mae_cred->fecvto)
						anovto:= year(mae_Cred->fecvto)
						aVto:= {}
						For i:= 1 to mae_cred->Cuotas
                    	    if !estadist->(dbSeek(Str(anovto,4)+Str(mesvto,2),.f.))
								estadist->(dbAppend())
								Replace estadist->mes with mesvto
								Replace estadist->ano with anovto
                    	    endif
                    	    Replace estadist->acobrar with estadist->acobrar+mae_Cred->ImpCuota
                    	    if !Empty(mae_Cred->cancelado)
								Replace estadist->COBROCUOTA with estadist->COBROCUOTA+mae_Cred->ImpCuota
                    	    endif
                    	    aAdd(aVto,{anovto,mesvto,0,0})
                    	    mesvto++
                    	    if mesvto>12
								mesvto:= 1
								anovto++
                    	    endif
						endfor
						If Empty(mae_cred->cancelado)
							xTotCob:= 0
							ImpuPago->(dbSeek(xCred,.f.))
							while ImpuPago->(!Eof() .and. xCred == Codop+Str(nroCred))
								XCuota:= ImpuPago->Cuota
								if Rangos(xCuota,1,Len(aVto))
									xCobro:= 0
									xCobroLeg:= 0
									while ImpuPago->(!Eof() .and. xCred == Codop+Str(nroCred) .and. Cuota=xCuota)
										if "3-"$impupago->recibo .or. "5-"$impupago->recibo
											//cobro en legales
											xCobroleg+= ImpuPago->(Capital+Interes)
										else
											//cobro en cartera activa
											xCobro+= ImpuPago->(Capital+Interes)
											xtotCob+= ImpuPago->(Capital+Interes)
										endif
										ImpuPago->(dbSkip())
									enddo
									if !estadist->(dbSeek(Str(aVto[xCuota,1],4)+Str(aVto[xCuota,2],2),.f.))
										Error(xCred)
									else
										Replace estadist->COBROCUOTA with estadist->COBROCUOTA+xCobro
										Replace estadist->COBROLEGAL with estadist->COBROLEGAL+xCobroleg
										aVto[xcuota,3]+=+xCobroleg
									endif
								else
									ImpuPago->(dbSkip())
								endif
							enddo
							//si el credito esta en legales
							//hay que actualizar todo lo que no se cobro en cartera activa como pasado a legales
							if caj_cred->(dbSeek(xcred,.f.))
								/*
								desde la ultima cuota hacia atras ir poniendo como traspasado el capital+interes adeudado
								(mae_cred->montocuota*totcuotas)-xtotcob es el total adeudado en cartera activa
								*/
								xtotAdeu:= mae_cred->(impcuota*cuotas)-xtotcob
								if xtotAdeu>0
									for i:= mae_Cred->cuotas to 1 step -1
										if xtotAdeu > mae_cred->impcuota
											xtrascta:= mae_cred->impcuota
											xtotAdeu-= xtrascta
											if !estadist->(dbSeek(Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
												Error(xCred)
											else
												Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
												aVto[i,4]+= xTrasCta
											endif
										else
											xtrascta:= xtotAdeu
											xtotAdeu:= 0
											if !estadist->(dbSeek(Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
												Error(xCred)
											else
												Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
												aVto[i,4]+= xTrasCta
											endif
											exit
										endif
									endfor
									for i:= 1 to len(aVto)
										if aVto[i,4]-aVto[i,3]>0
											//si esta cancelado... ya no hay pendiente
											//aumentar el monto cobrado
											if !empty(caj_cred->cancela)
												Replace estadist->COBROLEGAL with estadist->COBROLEGAL+(aVto[i,4]-aVto[i,3])
											else
												if !empty(caj_cred->fec3)
													//el saldo esta en incobrable
													Replace estadist->INCOBRABLE with estadist->INCOBRABLE+(aVto[i,4]-aVto[i,3])
												else
													if str(caj_cred->abogado,1)$"04"
														//el saldo esta en extrajud
														Replace estadist->EXTRAJUD with estadist->EXTRAJUD+(aVto[i,4]-aVto[i,3])
													endif
												endif
											endif
										endif
									endfor
								endif
							endif
						endif
					endif
				endif
				mae_cred->(dbSkip())
    	    enddo
    	endfor
        estadist->(ordSetFocus(1))
        estadist->(dbSeek(Str(ano1,4),.t.))
        anores:= 0
        mesres:= 0
        tAcobrar:= tCobroCuota:= 0
        tTraspasado:= tCobLeg:= 0
		tIncobrable:= 0
		tExtraJud:= 0
        contar:=0
		salto:= 0
        while estadist->(!eof() .and. ano<=ano2)
            if salto>1 //pRow()>(80)
				salto:= 0
				eject
            endif
			salto++
			setorientation(1)
            setlpi()
            ? nExpande("ESTADISTICAS DEL A¥O: "+STR(estadist->ano)),nNegrita("   Emitido el "+dtoc(myDate()))
            do case
            case xxop==1
				? nNegrita("CODIGO:"+cod+'-'+codoper(cod))
            case xxop==2
				? nNegrita("CODIGOS EN PESOS")
    	    case xxop==3
				? nNegrita("CODIGOS EN DOLARES")
            case xxop==4
				? nNegrita("CODIGOS EN BONOS")
            endcase
            if !empty(Operador)
				?? nNegrita(" Operador:"+Operador)
            endif
            setlpi(12)
            SetComp(.t.)
                                                                                                                                         
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
            ? '|PER.|  LIQUIDADO |  PERCIBIDO |  PENDIENTE |%PERCIB| %PEND.| %TRAS.| TRASPASADO |  PERCIBIDO |  PENDIENTE |EXTRAJUDI.|   ABOGADO|INCOBRABLE|%PERCIB| %PEND.|%EXTRA.|%ABOGA.| %INCOB|%PEN.II|'
            ? '|----+------------+------------+------------+-------+-------+-------+------------+------------+------------+----------+----------+----------+-------+-------+-------+-------+-------+-------|'
            SetComp(.f.)
            anoRes:= estadist->ano
            aAcobrar:= aCobroCuota:= 0
            aTraspasado:= aCobLeg:= 0
			aIncobrable:= 0
			aExtraJud:= 0
            aadd(datan,{anoRes,mv,mv,mv,mv,mv,mv,mv,mv,mv,mv,mv,mv})
            contar++
            while estadist->(!eof() .and. ano==anoRes)
				mesRes:= estadist->mes
				mAcobrar:= mCobroCuota:= 0
				mTraspasado:= mCobLeg:= 0
				mIncobrable:= 0
				mExtraJud:= 0
				SetComp(.t.)             
                ? '|    |            |            |            |       |       |       |            |            |            |          |          |          |       |       |       |       |       |       |'
				? '|'+Left(tMes(mesRes),4)
				while estadist->(!eof() .and. ano==anoRes .and. mes==mesRes)
            	    mAcobrar+=    estadist->acobrar
            	    mCobroCuota+= estadist->CobroCuota
            	    mCobLeg+= estadist->CobroLegal
            	    mTraspasado+= estadist->Traspasado
					mIncobrable+= estadist->Incobrable
					mExtraJud+= estadist->ExtraJud
            	    estadist->(dbskip())
				enddo
				?? '|'+Str(mAcobrar,12,2)
				aux:= mCobroCuota
				aux1:= (mTraspasado/(mAcobrar))*100
				?? '|'+Str(aux,12,2)
				?? '|'+Str(mAcobrar-aux-mTraspasado,12,2)
				?? '|'+Str(100*aux/mAcobrar,6,2)+'%'
				?? '|'+Str(100*(mAcobrar-aux-mTraspasado)/mAcobrar,6,2)+'%'
				?? '|'+Str((mTraspasado/(mAcobrar))*100,6,2)+'%'

				?? '|'+Str(mTraspasado,12,2)
				auxLeg:= mCobLeg
				auxxI:= 100*mIncobrable/mTraspasado

				auxPend:= mAcobrar-mCobroCuota-mCobLeg //-mIncobrable
				pend2:= 100/mAcobrar*auxpend

				auxxE:= 100*mExtraJud/(mTraspasado-auxLeg)
				auxxA:= 100-auxxI-auxxE

		
				?? '|'+Str(auxLeg,12,2)
				?? '|'+Str(mTraspasado-auxLeg,12,2)
				?? '|'+Str(mExtraJud,10,2)
				?? '|'+Str(mTraspasado-auxLeg-mExtraJud-mIncobrable,10,2) //lo que queda en abogado
				?? '|'+Str(mIncobrable,10,2)
				?? '|'+Str(100*auxLeg/mTraspasado,6,2)+'%'
				?? '|'+Str(100*(mTraspasado-auxLeg)/mTraspasado,6,2)+'%'
				?? '|'+Str(auxxE,6,2)+'%'
				?? '|'+Str(auxxA,6,2)+'%'
				?? '|'+Str(auxxI,6,2)+'%'
				?? '|'+Str(pend2,6,2)+'%|' //antes auxx1
				SetComp(.f.)

				datan[contar,mesRes+1]:={mAcobrar,aux,100*Aux/mACobrar,mTraspasado,auxLeg,100*AuxLeg/mTraspasado}
				aAcobrar+=mAcobrar
				aCobroCuota+=mCobroCuota
				aTraspasado+= mTraspasado
				aCobLeg+= mCobLeg
				aIncobrable+= mIncobrable
				aExtraJud+= mExtraJud

            enddo
            SetComp(.t.)                                                                                                                        
            ? '|----+------------+------------+------------+-------+-------+-------+------------+------------+------------+----------+----------+----------+-------+-------+-------+-------+-------+-------|'
            ? "|"+Str(anores,4)
            ?? '|'+Str(aAcobrar,12,2)
            aux:= aCobroCuota
            aux1:= (aTraspasado/(aAcobrar))*100
            ?? '|'+Str(aux,12,2)
            ?? '|'+Str(aAcobrar-aux-aTraspasado,12,2)
            ?? '|'+Str(100*aux/aAcobrar,6,2)+'%'
            ?? '|'+Str(100*(aAcobrar-aux-aTraspasado)/aAcobrar,6,2)+'%'
            ?? '|'+Str((aTraspasado/(aAcobrar))*100,6,2)+'%'

            ?? '|'+Str(aTraspasado,12,2)
            auxleg:= aCobLeg
			auxxI:= 100*aIncobrable/aTraspasado

            auxPend:= aAcobrar-aCobroCuota-aCobLeg //-aIncobrable
			pend2:= 100/aAcobrar*auxpend

			auxxE:= 100*aExtraJud/(aTraspasado-auxLeg)
			auxxA:= 100-auxxI-auxxE

		
    	    ?? '|'+Str(auxLeg,12,2)
    	    ?? '|'+Str(aTraspasado-auxLeg,12,2)
			?? '|'+Str(aExtraJud,10,2)
			?? '|'+Str(aTraspasado-auxLeg-aExtraJud-aIncobrable,10,2) //lo que queda en abogado
			?? '|'+Str(aIncobrable,10,2)
    	    ?? '|'+Str(100*auxLeg/aTraspasado,6,2)+'%'
    	    ?? '|'+Str(100*(aTraspasado-auxLeg)/aTraspasado,6,2)+'%'
    	    ?? '|'+Str(auxxE,6,2)+'%'
    	    ?? '|'+Str(auxxA,6,2)+'%'
    	    ?? '|'+Str(auxxI,6,2)+'%'
    	    ?? '|'+Str(pend2,6,2)+'%|' //antes auxx1
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
			SetComp(.f.)
            tAcobrar+=aAcobrar
            tCobroCuota+=aCobroCuota
            tTraspasado+= aTraspasado
            tCobLeg+= aCobLeg
			tIncobrable+= aIncobrable
			tExtraJud+= aExtraJud
        enddo
        if anores>0
            SetComp(.t.)                                                                                                                                                 
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
            ? '|TOT.'
            ?? '|'+Str(tAcobrar,12,2)
            aux:= tCobroCuota
            aux1:= (tTraspasado/(tAcobrar))*100
            ?? '|'+Str(aux,12,2)
            ?? '|'+Str(tAcobrar-aux-tTraspasado,12,2)
            ?? '|'+Str(100*aux/tAcobrar,6,2)+'%'
            ?? '|'+Str(100*(tAcobrar-aux-tTraspasado)/tAcobrar,6,2)+'%'
            ?? '|'+Str((tTraspasado/(tAcobrar))*100,6,2)+'%'

            ?? '|'+Str(tTraspasado,12,2)
            auxLeg:= tCobLeg
			auxxI:= 100*tIncobrable/tTraspasado

            auxPend:= tAcobrar-tCobroCuota-tCobLeg //-tIncobrable
			pend2:= 100/tAcobrar*auxpend

			auxxE:= 100*tExtraJud/(tTraspasado-auxLeg)
			auxxA:= 100-auxxI-auxxE

		
    	    ?? '|'+Str(auxLeg,12,2)
    	    ?? '|'+Str(tTraspasado-auxLeg,12,2)
			?? '|'+Str(tExtraJud,10,2)
			?? '|'+Str(tTraspasado-auxLeg-tExtraJud-tIncobrable,10,2) //lo que queda en abogado
			?? '|'+Str(tIncobrable,10,2)
    	    ?? '|'+Str(100*auxLeg/tTraspasado,6,2)+'%'
    	    ?? '|'+Str(100*(tTraspasado-auxLeg)/tTraspasado,6,2)+'%'
    	    ?? '|'+Str(auxxE,6,2)+'%'
    	    ?? '|'+Str(auxxA,6,2)+'%'
    	    ?? '|'+Str(auxxI,6,2)+'%'
    	    ?? '|'+Str(pend2,6,2)+'%|' //antes auxx1
            ? '+-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------+'
            SetComp(.f.)
        endif
    endif
    setlpi()
    eject
    EndPrn(,,,,,,.t.)
    estadist->(nuse())
    fErase(tmp)
    fErase(left(tmp,8)+'.ntx')
endif
restore screen from scr
return nil

Function VerOper(Operador)
local rta:= .f.
if Empty(Operador)
   Rta:= .t.
else
   Rta:= Operad->(dbSeek(Operador,.f.))
endif
Return rta

Function CIva_Ventas2()
Local Pant:=SaveScreen()
local aTD3419:= {89,90,96,00,94,99}
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
dMes2:= dMes
dAno2:= dAno
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese periodo:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   @ 9,11 Say '  Hasta periodo:' Get dmes2 Picture '99' Range 1,12
   @ 9,31 Say '/' Get dano2 Picture '9999' Valid dano2>1990
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
   xxop:= 1 //Confirm("Formato ASCII Resol.3419?",{"No","Si"})
      StartPrn(,1)
   ?'Tarjeta             Cliente                             Cupon           Vence      Interes   Iva Int.       Total'
   while strzero(dano,4)+strzero(dmes,2)<=strzero(dano2,4)+strzero(dmes2,2)
      faj->(dbseek(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)),.f.))
      faj:= faj->faj
   Select Cupones
   ordSetFocus(2) // Por nrocupon
   Select Cup_item
   ordSetFocus(1) // Por str(ano)+str(mes)
   dbSeek(str(dano,4)+str(dmes,2))
   tmpntx:= getnomdbfaux("CUP",".NTX")
   auxi:= alltrim(str(dano))
   auxi2:= alltrim(str(dmes))
   index on str(nrocupon) to (tmpntx) while ano==&auxi. .and. mes==&auxi2.
   TInteres:=TCapCuo:=0
   While !Eof() .and. mes==dmes .and. ano==dano
      If !En_AJT(cup_item->titular) .or. CAj_Tarj->Fecha>fAJ
         if cupones->(dbSeek(cup_item->nrocupon,.f.)) .and. (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^" .or. cupones->(total-montobase)>0)
            ncuo:= cup_item->cuota
            if cupones->coddev==1
               //ver aca
               if !empty(cupones->plan)
                  if (cupones->comercio==3000 .or. cupones->comercio==3001) .and. cupones->plan<>"MAR" .and. cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
                      msubtot=cupones->total
                      xCapital=msubtot/(1+cupones->comision)
                      xInteres:=round((msubtot-xCapital),2)
                      xCapital:= int(cupones->total-(xInteres/2))
                      if cupones->fecalt>ctod("12/11/2007")
                         xCapital:= int(cupones->total-(xInteres*0.70))
	              else   
                         xCapital:= int(cupones->total-(xInteres/2))
	              endif   
                      if cupones->fecalt>=ctod("26/09/2006")
                         //redondear el capital de 5 en 5
                         auxi:= val(substr(str(xcapital,10,2),7,1))
                         do case
                         case auxi==0
                            xsuma:= 0
                         case auxi==1
                            xsuma:= -1
                         case auxi==2
                            xsuma:= -2
                         case auxi==3
                            xsuma:= 2
                         case auxi==4
                            xsuma:= 1
                         case auxi==5
                            xsuma:= 0
                         case auxi==6
                            xsuma:= -1
                         case auxi==7
                            xsuma:= -2
                         case auxi==8
                            xsuma:= 2
                         case auxi==9
                            xsuma:= 1
                         endcase
                      else
                         xsuma:= 0
                      endif
                      xcapital+= xsuma      		     		
                  else
                      xCapital:= round(cupones->(total/(1+comision)),2)
                  endif
                  xInteres:= round(cupones->total-xCapital,2)
                  xaux:= xCapital
                  For xcta:= 1 to ncuo
                     if xaux>=cupones->impcuota
                        CapCuo:= cupones->impcuota
                     else
                        CapCuo:= xAux
                     endif
                     Interes:= (cupones->impcuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:= cupones->impcuota-(CapCuo+Interes)
                     xAux-= CapCuo
                  EndFor
               else
                  if "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^"
                     xCapital:= round(cupones->(total/(1+(comision/100))),2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to ncuo
                        if xaux>=cupones->impcuota
                           CapCuo:= cupones->impcuota
                        else
                           CapCuo:= xAux
                        endif
                        Interes:= (cupones->impcuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                        IvaInt:= cupones->impcuota-(CapCuo+Interes)
                        xAux-= CapCuo
                     EndFor
                  else
                     xCapital:= round(cupones->montobase,2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to ncuo
                        if xaux>=cupones->impcuota
                           CapCuo:= cupones->impcuota
                        else
                           CapCuo:= xAux
                        endif
                        Interes:= (cupones->impcuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                        IvaInt:= cupones->impcuota-(CapCuo+Interes)
                        xAux-= CapCuo
                     EndFor
                  endif
               endif
            else
               if !empty(cupones->plan)
                  if (cupones->comercio==3000 .or. cupones->comercio==3001) .and. cupones->plan<>"MAR" .and. cupones->fecalt>ctod("21/01/2005")  .and. cupones->fecalt<=ctod("31/01/2012")

                     xCapital=cupones->total/(1+cupones->comision)
                     xInteres:=round((cupones->total-xCapital),2)
                     if cupones->fecalt>ctod("12/11/2007")
                        xCapital:= int(cupones->total-(xInteres*0.70))
	             else   
                        xCapital:= int(cupones->total-(xInteres/2))
	             endif   
                     if cupones->fecalt>=ctod("26/09/2006")
                        //redondear el capital de 5 en 5
                        auxi:= val(substr(str(mtotal,10,2),7,1))
                        do case
                        case auxi==0
                           xsuma:= 0
                        case auxi==1
                           xsuma:= -1
                        case auxi==2
                           xsuma:= -2
                        case auxi==3
                           xsuma:= 2
                        case auxi==4
                           xsuma:= 1
                        case auxi==5
                           xsuma:= 0
                        case auxi==6
                           xsuma:= -1
                        case auxi==7
                           xsuma:= -2
                        case auxi==8
                           xsuma:= 2
                        case auxi==9
                           xsuma:= 1
                        endcase
                     else
	                xsuma:= 0
                     endif
	             xcapital+= xsuma
		
                     xInteres:= round(cupones->total-xcapital,2)

                     CapCuo:= round(xCapital/cupones->cuotas,2) //cupones->(impcuota/(1+comision))
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  else
                     CapCuo:=cupones->(impcuota/(1+comision))
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  endif
               else
                  if "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^"
                     //comercio 98/99/100/101/106
                     CapCuo:=cupones->(impcuota/(1+(comision/100)))
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  else
                     CapCuo:=Round(cupones->(MONTOBASE/CUOTAS),2)
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  endif
               endif
            endif
            if round(IvaInt,2)<>0
                  xFactura:= Str(cupones->nrocupon,15)
                  ?cupones->ntarj,Left(GetSolic(cupones->titular),26)+' C.Final',xFactura,atod({10,dmes,dano}),;
                  Transform(Interes,'@E 999,999.99'),;
                  Transform(IvaInt,'@E 999,999.99'),;
                  Transform(Interes+IvaInt,'@E 999,999.99')
               TCapCuo+=CapCuo
               TInteres+=Interes
            Endif
         EndIf
      EndIf
      DbSkip()
   EndDo
   cup_item->(nuse())
   fErase(tmpntx)
      ?Space(72)+'Totales ->',;
      Transform(TInteres,'@E 999,999.99'),;
      Transform(TInteres*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),'@E 999,999.99'),;
      Transform(TInteres+TInteres*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),'@E 999,999.99')
      dMes++
      if dMes>12
         dMes:= 1
	 dAno++
      endif
   enddo      
      EndPrn(,,,,,'./ivacupones.txt') //"LPT2")
EndDo

**********

Function CIva_Ventas()
Local Pant:=SaveScreen()
local aTD3419:= {89,90,96,00,94,99}
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese periodo:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   @11,11 Say 'Fecha tope A.J.:' Get fAj
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
   xxop:= Confirm("Formato ASCII Resol.3419?",{"No","Si"})
   if xxop==0
      Loop
   endif
   if xxop==1
      StartPrn(,1)
   else
      xcanreg:= 0
      Set Console Off
      Set Print On
      Set Print to ("IV"+right(str(dAno,4),2)+left(tmes(dMes),3)+".CUP")
      Set Device To Printer
      ?? '001';
         +right(str(dAno,4),2)+strzero(dMes,2);
         +right(str(dAno,4),2)+strzero(dMes,2);
         +'30694291674';
         +'FACIL S.A.                    ';
         +'0000';
         +SPACE(164)
   endif
   Select Cupones
   ordSetFocus(2) // Por nrocupon
   Select Cup_item
   ordSetFocus(1) // Por str(ano)+str(mes)
   dbSeek(str(dano,4)+str(dmes,2))
   tmpntx:= getnomdbfaux("CUP",".NTX")
   auxi:= alltrim(str(dano))
   auxi2:= alltrim(str(dmes))
   index on str(nrocupon) to (tmpntx) while ano==&auxi. .and. mes==&auxi2.
   if xxop==1
      CTit_LibIva()
   endif
   TInteres:=TCapCuo:=0
   While !Eof() .and. mes==dmes .and. ano==dano
      If !En_AJT(cup_item->titular) .or. CAj_Tarj->Fecha>fAJ
         if cupones->(dbSeek(cup_item->nrocupon,.f.)) .and. (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^" .or. cupones->(total-montobase)>0)
            if xxop==1
               If Prow()>55
                  Eject
                  CTit_LibIva()
               EndIf
            endif
            ncuo:= cup_item->cuota
            if cupones->coddev==1
               //ver aca
               if !empty(cupones->plan)
                  if (cupones->comercio==3000 .or. cupones->comercio==3001) .and. cupones->plan<>"MAR" .and. cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
                      msubtot=cupones->total
                      xCapital=msubtot/(1+cupones->comision)
                      xInteres:=round((msubtot-xCapital),2)
                      xCapital:= int(cupones->total-(xInteres/2))
                      if cupones->fecalt>ctod("12/11/2007")
                         xCapital:= int(cupones->total-(xInteres*0.70))
	              else   
                         xCapital:= int(cupones->total-(xInteres/2))
	              endif   
                      if cupones->fecalt>=ctod("26/09/2006")
                         //redondear el capital de 5 en 5
                         auxi:= val(substr(str(xcapital,10,2),7,1))
                         do case
                         case auxi==0
                            xsuma:= 0
                         case auxi==1
                            xsuma:= -1
                         case auxi==2
                            xsuma:= -2
                         case auxi==3
                            xsuma:= 2
                         case auxi==4
                            xsuma:= 1
                         case auxi==5
                            xsuma:= 0
                         case auxi==6
                            xsuma:= -1
                         case auxi==7
                            xsuma:= -2
                         case auxi==8
                            xsuma:= 2
                         case auxi==9
                            xsuma:= 1
                         endcase
                      else
                         xsuma:= 0
                      endif
                      xcapital+= xsuma      		     		
                  else
                      xCapital:= round(cupones->(total/(1+comision)),2)
                  endif
                  xInteres:= round(cupones->total-xCapital,2)
                  xaux:= xCapital
                  For xcta:= 1 to ncuo
                     if xaux>=cupones->impcuota
                        CapCuo:= cupones->impcuota
                     else
                        CapCuo:= xAux
                     endif
                     Interes:= (cupones->impcuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:= cupones->impcuota-(CapCuo+Interes)
                     xAux-= CapCuo
                  EndFor
               else
                  if "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^"
                     xCapital:= round(cupones->(total/(1+(comision/100))),2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to ncuo
                        if xaux>=cupones->impcuota
                           CapCuo:= cupones->impcuota
                        else
                           CapCuo:= xAux
                        endif
                        Interes:= (cupones->impcuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                        IvaInt:= cupones->impcuota-(CapCuo+Interes)
                        xAux-= CapCuo
                     EndFor
                  else
                     xCapital:= round(cupones->montobase,2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to ncuo
                        if xaux>=cupones->impcuota
                           CapCuo:= cupones->impcuota
                        else
                           CapCuo:= xAux
                        endif
                        Interes:= (cupones->impcuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                        IvaInt:= cupones->impcuota-(CapCuo+Interes)
                        xAux-= CapCuo
                     EndFor
                  endif
               endif
            else
               if !empty(cupones->plan)
                  if (cupones->comercio==3000 .or. cupones->comercio==3001) .and. cupones->plan<>"MAR" .and. cupones->fecalt>ctod("21/01/2005")  .and. cupones->fecalt<=ctod("31/01/2012")

                     xCapital=cupones->total/(1+cupones->comision)
                     xInteres:=round((cupones->total-xCapital),2)
                     if cupones->fecalt>ctod("12/11/2007")
                        xCapital:= int(cupones->total-(xInteres*0.70))
	             else   
                        xCapital:= int(cupones->total-(xInteres/2))
	             endif   
                     if cupones->fecalt>=ctod("26/09/2006")
                        //redondear el capital de 5 en 5
                        auxi:= val(substr(str(mtotal,10,2),7,1))
                        do case
                        case auxi==0
                           xsuma:= 0
                        case auxi==1
                           xsuma:= -1
                        case auxi==2
                           xsuma:= -2
                        case auxi==3
                           xsuma:= 2
                        case auxi==4
                           xsuma:= 1
                        case auxi==5
                           xsuma:= 0
                        case auxi==6
                           xsuma:= -1
                        case auxi==7
                           xsuma:= -2
                        case auxi==8
                           xsuma:= 2
                        case auxi==9
                           xsuma:= 1
                        endcase
                     else
	                xsuma:= 0
                     endif
	             xcapital+= xsuma
		
                     xInteres:= round(cupones->total-xcapital,2)

                     CapCuo:= round(xCapital/cupones->cuotas,2) //cupones->(impcuota/(1+comision))
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  else
                     CapCuo:=cupones->(impcuota/(1+comision))
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  endif
               else
                  if "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^"
                     //comercio 98/99/100/101/106
                     CapCuo:=cupones->(impcuota/(1+(comision/100)))
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  else
                     CapCuo:=Round(cupones->(MONTOBASE/CUOTAS),2)
                     Interes:=(cupones->ImpCuota-CapCuo)/(1+nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))))
                     IvaInt:=Interes*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))
                  endif
               endif
            endif
            if round(IvaInt,2)<>0
               if xxop==1
                  SetComp(.t.)
                  xFactura:= Str(cupones->nrocupon,15)
                  ?cupones->ntarj,Left(GetSolic(cupones->titular),26)+' C.Final',xFactura,atod({10,dmes,dano}),;
                  Transform(Interes,'@E 999,999.99'),;
                  Transform(IvaInt,'@E 999,999.99'),;
                  Transform(Interes+IvaInt,'@E 999,999.99')
                  SetComp(.f.)
               else
                  xCanReg++
                  xFactura:= StrZero(cupones->nrocupon,8)
                  ? '002';
                   +Right(dtos(atod({10,dmes,dano})),6);
                   +'39';
                   +'0000'+xFactura;
                   +'001';
                   +Left(GetSolic(cupones->titular),30);
                   +strZero(iIf(mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6,aTD3419[mae_cli->tipodoc],96),2);
                   +StrZero(cupones->titular,11);
                   +StrZero((CapCuo+Interes+IvaInt)*100,18);
                   +StrZero((CapCuo)*100,18);
                   +StrZero(Interes*100,18);
                   +StrZero((nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))*100)*100,4);
                   +StrZero((IvaInt)*100,18);
                   +StrZero(0,18);
                   +StrZero(0,18);
                   +StrZero(0,18);
                   +'05';
                   +'01';
                   +StrZero(10000,10);
                   +' ';
                   +Iif(IvaInt==0,'E',' ');
                   +Space(5)
               endif
               TCapCuo+=CapCuo
               TInteres+=Interes
            Endif
         EndIf
      EndIf
      DbSkip()
      Work()
   EndDo
   cup_item->(nuse())
   fErase(tmpntx)
   if xxop==1
      SetComp(.t.)
      ?Replicate('-',130)
      ?Space(72)+'Totales ->',;
      Transform(TInteres,'@E 999,999.99'),;
      Transform(TInteres*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),'@E 999,999.99'),;
      Transform(TInteres+TInteres*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),'@E 999,999.99')
      ?Replicate('-',130)
      SetComp(.f.)
      Eject
      //Captura("CONTINUOS","2")
      EndPrn(,,,,,pContinuos) //"LPT2")
      //EndCap("2")
   else
      ? '003';
        +right(str(dAno,4),2)+strzero(dMes,2);
        +right(str(dAno,4),2)+strzero(dMes,2);
        +strzero(xcanreg,18);
        +space(191)
      ?
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
      //EndPrint()
      Set Console Off
      Set Print On
      Set Print to ("TO"+right(str(dAno,4),2)+left(tmes(dMes),3)+".CUP")
      Set Device To Printer
      ?Replicate('-',130)
      ?Space(72)+'Totales ->',Transform(TCapCuo,'@E 999,999.99'),;
      Transform(TInteres,'@E 999,999.99'),;
      Transform(TInteres*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),'@E 999,999.99'),;
      Transform(TCapCuo+TInteres+TInteres*nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),'@E 999,999.99')
      ?Replicate('-',130)
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
   endif
EndDo

**********

Procedure CTit_LibIva()
?nExpande('LIBRO IVA VENTAS (CUPONES/PLAN FINANC.)')
?nNegrita(Empresa)
?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
?'Correspondiente al mes '+Str(dmes,2)+' del a¤o '+Str(dano,4)+Space(5)+'Hoja:'+Str(Hoja++,8)
SetComp(.t.)
?Replicate('-',130)
?'Tarjeta             Cliente                             Cupon           Vence      Interes   Iva Int.       Total'
?Replicate('-',130)
SetComp(.f.)
Return

Function PunixGto()
xsuma:= 0
cta_cte->(dbSetOrder(3))
cta_cte->(dbSeek(impupago->recibo,.f.))
while cta_cte->(!Eof() .and. recibo==impupago->recibo)
   if cta_cte->codop==impupago->codop .and. cta_cte->nrocred==impupago->nrocred .and. cta_cte->codint==3
      xsuma+= cta_cte->debe
   endif
   cta_cte->(dbskip())
enddo
? "---------->",codop,nrocred,xsuma,punitorios,xsuma-punitorios
Return

*********

Function LDIva_Ventas()
Local Pant:=SaveScreen()
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   dFecha:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Fecha:' Get dfecha
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
    /*
   xfa:= .t.
   if dFecha<ctod("01/09/2007")
      __id:= 1
   else
      if dFecha<ctod("01/02/2013")
         __id:= _id
      else
         __id:= _id2
	 xfa:= .f.
      endif
   endif
    */
    xfa:= .t.
    __id:= id2(dfecha,@xfa)

   StartPrn(,1)
   ? empresa
   ? "Detalle de IVA Ventas de Cobranza en Dep.Legales:",dFecha
   ?
   setComp(.t.)
   ? "RECIBO     CREDITO"
   @ prow(),40 Say "Punito."
   @ prow(),50 Say "Descue."
   @ prow(),60 Say "Gastos."
   @ prow(),70 Say "Interes"
   @ prow(),80 Say "  Total"
   Select ImpuPago
   ordSetFocus(2) // Por fecha de movimiento
   DbSeek(DtoS(dfecha),.t.)
   ttot:= 0
   Tot_Puni:=Tot_Gasto:=0
   mae_Cred->(dbSetOrder(3))
   While !Eof() .and. Fecha==dFecha
      if left(Recibo,1)=='X'
         xrecibo:= subStr(Recibo,2)
      else
         xrecibo:= Recibo
      endif
      if subStr(xrecibo,2,1)$"35" //ojo antes solo 3 
         mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
         CAJ_Cred->(cmpReturn(impupago->(codop+str(nrocred)),,1,.f.))
         //ver si esta en juicio
         tot:= 0
         ok:= .f.
         if punitorios<>0
            ok:= .t.
         endif
         if Descuentos<>0
            ok:= .t.
         endif
         if str(year(dFecha),4)+str(month(dFecha),2)<xPuniMax
            if empty(caj_cred->fec2) .or. caj_cred->fec2>Fecha
               if GastosRec<>0
                  ok:= .t.
               endif
            endif
         endif
         // falta ver si no entro en libro iva normal
         okint:= .f.
         if Interes<>0
            aFec:= {Caj_Cred->Fecha,Caj_Cred->Fec1,Caj_Cred->Fec2,Caj_Cred->Fec3,Caj_Cred->Fec4,Caj_Cred->Cancela}
            aFec:= aSort(aFec)
            xFec:= ctod('')
            For ii:= 1 to len(aFec)
               xFec:= aFec[ii]
               if !empty(aFec[ii])
                  exit
               endif
            endFor
	    xFec:= caj_cred->fecha
	    
            //if dfecha<=ctod('31/10/2000')
            //   xbl:= {|| fstDay(VencimCuot(Cuota))+13 > xFec }
            //else
               xbl:= {|| lstDay(VencimCuot(Cuota))+14 > xFec .or. year(VencimCuot(Cuota))>=2005 }
            //endif
            if eval(xbl)
               ok:= .t.
               okint:= .t.
            endif
         endif
         if ok
            ? recibo,mae_cred->codop,mae_cred->nrocred
            if xfa 
	        ___id:= 1
    	    else
        	___id:= __id
            endif	

            if punitorios<>0
               @ prow(),40 Say Str(Punitorios*___id,7,2)
               tot+= Punitorios*___id
            endif
            if Descuentos<>0
               @ prow(),50 Say  Str(Descuentos,7,2)
               tot-= Descuentos
            endif
            if str(year(dFecha),4)+str(month(dFecha),2)<xPuniMax
               if empty(caj_cred->fec2) .or. caj_cred->fec2>Fecha
                  if GastosRec<>0
                     @ prow(),60 Say  Str(GastosRec,7,2)
                     tot+= GastosRec
                  endif
               endif
            endif
            // falta ver si no entro en libro iva normal
            if Interes<>0 .and. okint
	       _ab:= enqueabo(caj_cred->abogado,lstDay(dfecha),impupago->codop,impupago->nrocred)
	       if !xfa
                  ___id:= __id
	       else
    	          if str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
	             ___id:= 1
  	          else
	             ___id:= __id
	          endif	
	       endif
	       /*
	       if xfa .and. str(caj_cred->abogado,2)$"^ 4^ 5^ 6^ 7^16^11^30^"
	          ___id:= 1
	       else
	          ___id:= __id
	       endif	
	       */
               @ prow(),70 Say  Str(Interes*___id,7,2)
               tot+= Interes*___id
            endif
            @ prow(),80 Say Str(tot,7,2)
            ttot+= tot
         endif
      endif
      Work()
      DbSkip()
   EndDo

   // esto es para ver si el numero de recibo de tarjetas es menor o mayor
   // que los recibos de creditos
   Select aj_Tarj
   ordSetFocus(3) // Por fecha de movimiento + recibo
   DbSeek(DtoS(dFecha),.t.)
   While !Eof() .and. FecMov==dFecha
      if recibo>0 //solo sumo lo que sale por recibo
         en_ajt(aj_tarj->titular)
         //sumar punitorios,descuentos y/o gastos
         _recibo:= padr("B"+str(sucursal,1)+"-"+alltrim(str(recibo)),14)
         do case
            case aj_tarj->codint==2
               // pagos
            case aj_tarj->codint==3
               if str(year(dFecha),4)+str(month(dFecha),2)<xPuniMax
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos judi
                     if abs(aj_tarj->(debe-haber))<>0
                        ? _recibo,aj_tarj->titular
                        @ prow(),60 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                        @ prow(),80 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                        ttot+= abs(aj_tarj->(debe-haber))
                     endif
                  endif
               endif
            case aj_tarj->codint==4
               // descuentos
               if abs(aj_tarj->(debe-haber))<>0
                  ? _recibo,aj_tarj->titular
                  @ prow(),50 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                  @ prow(),80 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                  ttot-= abs(aj_tarj->(debe-haber))
               endif
            case aj_tarj->codint==5
               if str(year(dFecha),4)+str(month(dFecha),2)<xPuniMax
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // recargos
                     if abs(aj_tarj->(debe-haber))<>0
                        ? _recibo,aj_tarj->titular
                        @ prow(),40 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                        @ prow(),80 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                        ttot+= abs(aj_tarj->(debe-haber))
                     endif
                  endif
               endif
            case aj_tarj->codint==7
               // intereses
               if abs(aj_tarj->(debe-haber))<>0
                  ? _recibo,aj_tarj->titular
                  @ prow(),40 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                  @ prow(),80 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                  ttot+= abs(aj_tarj->(debe-haber))
               endif
            case aj_tarj->codint==9
               if str(year(dFecha),4)+str(month(dFecha),2)<xPuniMax
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos
                     if abs(aj_tarj->(debe-haber))<>0
                        ? _recibo,aj_tarj->titular
                        @ prow(),60 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                        @ prow(),80 Say  Str(abs(aj_tarj->(debe-haber)),7,2)
                        ttot+= abs(aj_tarj->(debe-haber))
                     endif
                  endif
               endif
         endcase
      endif
      Work()
      DbSkip()
   EndDo
   Select impuinte
   ordSetFocus(2) // Por fecha de movimiento + recibo
   DbSeek(DtoS(dFecha),.t.)
   While !Eof() .and. Fecha<=dFecha
      en_ajt(impuinte->titular)
      if xfa .and. str(caj_tarj->abogado,2)$"^ 4^ 5^ 6^ 7^16^11^30^"
         ___id:= 1
      else
         ___id:= __id
      endif	   
      ? recibo,titular
      @ prow(),70 Say  Str(monto*___id,7,2)
      @ prow(),80 Say Str(monto*___id,7,2)
      ttot+= monto*___id
      Work()
      DbSkip()
   EndDo
   ? "total:",ttot
   setComp(.f.)
   Eject
   EndPrn()
EndDo
Return

**********

Function En_Acc_Jud(Cod,Cred)
Return En_Ajc(cod,Cred)

**********

Function Cuota_Mes(M,A)
Local v1:= 0,v2:= 0
Local vCuota:=0
v1:= VencimCuot(1)
v2:= VencimCuot(Cuotas)
If Rangos(Str(A,4)+Str(M,2),Str(year(v1),4)+Str(month(v1),2),Str(year(v2),4)+Str(month(v2),2))
   difa:= a-year(v1)
   difm:= (m+(difa*12))-month(v1)
   vCuota:= difm+1
EndIf
Return vCuota


********************************
* Listado de Creditos Cancelados
********************************
Procedure Cred_Cance()
// modificado el 3/nov/95 para que valide la fecha de cancelacion de legales
// y se ordenen por credito
local narea
local scr:= saveScreen()
conhoj:= 0
ante:= ""
xCS:=' '
fec1:=fec2:=myDate()
nrecu(4,10,6,70)
@ 5,12 say " LISTADO DE CREDITOS CANCELADOS EN UN PERIODO"
nrecu(10,18,14,70)
@ 11,20 say "Ingrese fecha comienzo de Periodo    : " get fec1  valid !empty(fec1)
@ 12,20 say "Ingrese fecha finalizacion de Periodo: " get fec2  valid (fec2>=fec1)
@ 13,20 say "Controla seven (S/N) ?...............: " get xCS Picture '!' Valid xCS$'SN'
Read
if lastkey()<>27
    startprn(,1)
    aStru:= {}
    aadd(astru, {"status","N",1,0}) //1 activo $ - 2 ex jud $ - 3 activo u$s - 4 ex.jud u$s - 5 abogado
    aadd(astru, {"codop" ,"C",3,0})
    aadd(astru, {"nrocred","N",10,0})
    aadd(astru, {"codsolic","N",8,0})
    aadd(astru, {"seven","C",2,0})
    tmp:=getnomdbfaux("tran")
    dbcreate(tmp,astru)
    nuse(tmp,{},.f.,.t.)
    nArea:= Select()
    tmpntx:=getnomdbfaux("tran",".NTX")
    index on str(status)+codop+str(nrocred,10)+str(codsolic,8) to (tmpntx)
    select cta_cte
    ordSetFocus(2)
    dbSeek(dtos(fec1),.t.)
    conhoj=0
    //tit_canc()
    do while !eof() .and. fecmov<=fec2
      /*
      if prow()>67
          tit_canc()
      endif
      */
      mae_oper->(cmpreturn(cta_cte->codop,,1,.f.))
      if (codint=2 .or. codint=4)
         sele mae_cred
         set order to 3
         dbseek(cta_cte->(codop+str(nrocred)),.f.)
	 auxok:= .f.
         if cuotadeu=0 .and. cuotas==cta_cte->cuota
	    auxok:= .t.
	    //ver si tiene movimientos en la cuenta corriente posteriores a la fecha fec2
	    xxxrrr:= cta_cte->(recno())
	    cta_cte->(dbsetorder(1))
	    while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)) .and. cuota==mae_cred->cuotas)
               if cta_cte->fecmov>fec2
	          auxok:= .f.
		  exit
	       endif	       
	       cta_cte->(dbskip())
	    enddo
	    cta_cte->(dbsetorder(2))
	    cta_cte->(dbgoto(xxxrrr))
	 endif
	 if auxok
            if En_ajc(cta_cte->codop,cta_cte->nrocred)
               //sale en el siguiente control
               ok:= .f.
            else
               fup:= ctod("")
               stacta:= statusacta(0,@fup)
               if stacta==0 .or. (stacta==3 .and. (fup<cta_cte->fecmov))
                  //sin acta o con acta cancelada con anterioridad al credito
                  ok:= .t.
               else
                  ok:= .f.
               endif
               xej:= 3
            endif
            if ok
               If xCS='S'
                  If EstaEnSeven(CodSolic,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                     xSeven:='SI'
                  Else
                     xSeven:='NO'
                  EndIf
               Else
                  xSeven:='  '
               EndIf
               mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
               do case
               case xej==1
                  if mae_oper->moneda==2
                     xstatus:= 4
                  else
                     xstatus:= 2
                  endif
               case xej==2
                  xstatus:= 5
               otherwise
                  if mae_oper->moneda==2
                     xstatus:= 3
                  else
                     xstatus:= 1
                  endif
               endcase
               ante=alias()
               select (narea)
               seek str(xstatus,1)+mae_cred->(codop+str(nrocred)+str(codsolic,8))
               if !found()
                   appe blank
                   replace status with xstatus
                   replace codop with mae_cred->codop
                   replace nrocred with mae_Cred->nrocred
                   replace codsolic with mae_cred->codsolic
                   replace Seven with xSeven
               endif
            endif
         endif
      endif
      sele cta_cte
      Work()
      skip
    enddo
    ////actas
    select cobdolar
    ordSetFocus(2)
    dbSeek(dtos(fec1),.t.)
    while !eof() .and. fecha<=fec2
       recant:= recno()
       sele mae_cred
       set order to 3
       if dbseek(cobdolar->(codop+str(nrocred)),.f.)
          if cuotadeu=0
            if En_ajc(mae_cred->codop,mae_cred->nrocred)
               //sale en el siguiente control
               ok:= .f.
            else
               select cta_cte
               ordSetFocus(1)
               dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.)
               fup:= ctod("")
               stacta:= statusacta(0,@fup)
               if (stacta==3 .and. (fup>cta_cte->fecmov))
                  //con acta cancelada con posterioridad al credito
                  ok:= .t.
               else
                  ok:= .f.
               endif
               xej:= 3
            endif
            if ok
               If xCS='S'
                  If EstaEnSeven(CodSolic,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                     xSeven:='SI'
                  Else
                     xSeven:='NO'
                  EndIf
               Else
                  xSeven:='  '
               EndIf
               mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
               do case
               case xej==1
                  if mae_oper->moneda==2
                     xstatus:= 4
                  else
                     xstatus:= 2
                  endif
               case xej==2
                  xstatus:= 5
               otherwise
                  if mae_oper->moneda==2
                     xstatus:= 3
                  else
                     xstatus:= 1
                  endif
               endcase
               ante=alias()
               select (narea)
               seek str(xstatus,1)+mae_cred->(codop+str(nrocred)+str(codsolic,8))
               if !found()
                   appe blank
                   replace status with xstatus
                   replace codop with mae_cred->codop
                   replace nrocred with mae_Cred->nrocred
                   replace codsolic with mae_cred->codsolic
                   replace Seven with xSeven
               endif
            endif
          endif
       endif
       select cobdolar
       ordSetFocus(2)
       dbGoto(recant)
       dbSkip()
    enddo
    ////legales
    select caj_cred
    ordSetFocus(1)
    dbGoTop()
    do while !eof()
      mae_oper->(cmpreturn(caj_cred->codop,,1,.f.))
      if (cancela>=memvar->fec1 .and. cancela<=memvar->fec2)
         sele mae_cred
         set order to 3
         dbseek(caj_cred->(codop+str(nrocred)),.f.)
         if cuotadeu=0
            if str(caj_cred->abogado,1)$"0456" .or. caj_cred->abogado==30
               xej:= 1
            else
               xej:= 2
            endif
            If xCS='S'
               If EstaEnSeven(CodSolic,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                  xSeven:='SI'
               Else
                  xSeven:='NO'
               EndIf
            Else
               xSeven:='  '
            EndIf
            mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
            do case
            case xej==1
               if mae_oper->moneda==2
                  xstatus:= 4
               else
                  xstatus:= 2
               endif
            case xej==2
               xstatus:= 5
            otherwise
               if mae_oper->moneda==2
                  xstatus:= 3
               else
                  xstatus:= 1
               endif
            endcase
            ante=alias()
            select (narea)
            seek str(xstatus,1)+mae_cred->(codop+str(nrocred)+str(codsolic,8))
            if !found()
                appe blank
                replace status with xstatus
                replace codop with mae_cred->codop
                replace nrocred with mae_Cred->nrocred
                replace codsolic with mae_cred->codsolic
                replace Seven with xSeven
            endif
         endif
      endif
      sele caj_cred
      Work()
      skip
    enddo
    //impresion
    Select (narea)
    Go Top
    tit_canc()
    While !Eof()
       xstatus:= status
       do case
       case xstatus==1
         ? "CREDITOS ACTIVOS $"
       case xstatus==2
         ? "CREDITOS EX.JUD. $"
       case xstatus==3
         ? "CREDITOS ACTIV.U$S"
       case xstatus==4
         ? "CREDITOS EX.J. U$S"
       case xstatus==5
         ? "CREDITOS ABOGADO  "
       endcase
       while !Eof() .and. status==xstatus
          if prow()>60
             tit_canc()
          endif
          sele Mae_Cred
          set order to 3
          seek (narea)->(codop+str(nrocred)+str(codsolic,8))
          ? ncomprime("  "+codop+"   "+str(nrocred,10)+"     "+dtoc(fecalta)+"     "+str(codsolic,8)+"    "+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))+;
            " "+str(impcuota*cuotas,10,2))
          if !empty((nArea)->Seven)
             if (nArea)->Seven=="SI"
  	        ?? ncomprime("    SI")
	     else
  	        ?? ncomprime("    NO")
	     endif
          else
             ?? ncomprime("      ")
	  endif
          if ctrlpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
	     ?? ncomprime("      ")
	  else     
	     ?? ncomprime("     N")
	  endif
          Select (narea)
          Skip
       enddo
    EndDo
    eject
    endprn()
    Select (narea)
    nuse()
    ferase(tmp)
    ferase(tmpntx)
endif
restore screen from scr
Return 

procedure tit_canc(destrupag)
conhoj=conhoj+1
if conhoj>1
   eject
endif
? "                               Emitido el:",date(),time()
ifnil(@destrupag,.f.)
if destrupag
   ? nexpande("CREDITOS CANCELADOS - Para destruccion de pagares.")
else
   ? nexpande(" C R E D I T O S    C A N C E L A D O S")
ENDIF
? nnegrita(empresa)+"                                                    HOJA: "+str(conhoj,3)
? "         Creditos Cancelados en el Periodo: "+dtoc(fec1)+" al "+dtoc(fec2)
? " "
? Replicate('-',80)
SetComp(.t.)
?" CodOp.    NroCred.     FecAlta        DNI                  Nombre                            Total  Seven "
SetComp(.f.)
? Replicate('-',80)
return


********************************
* Listado de Tarjetas Vencidas
********************************
Procedure Tarj_Venc()
private pan1,fec1,fec2,conhoj
fec1=myDate()
fec2=myDate()
save screen to pan1
nrecu(4,10,6,70)
@ 5,12 say " LISTADO DE TARJETAS CON VENCIMIENTOS EN UN PERIODO"
nrecu(10,18,13,70)
@ 11,20 say "Ingrese Fecha comienzo de Periodo    : " get fec1
@ 12,20 say "Ingrese Fecha finalizacion de Periodo: " get fec2  valid (fec2>=fec1)
read
if lastkey()<>27
   startprn(,1)
   sele tarjetas
   go top
   conhoj=0
   tit_tarj()
   do while !eof()
      if prow()>55
          tit_tarj()
      endif
      if venc>=fec1 .and. venc<=fec2 .and. !(en_ajt(titular))
         xcraj:= ""
         cred_enaj(titular,@xcraj)
         SetComp(.t.)
         ? ""+ntarj+"  "+str(titular,8)+"  "+left(mae_cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.)),33)+" "+iif(titular==dni,dtoc(venc),"        "),str(TARJETAS->NROSOL,6)
         xmot:= ""
         tenb(titular,ntarj,@xmot)
         ?? "",xmot
         if cta_tarj->(dbSeek(str(tarjetas->titular),.f.,.t.))
            ?? "",cta_tarj->fecmov
         else
            ?? "","        "
         endif
         ?? "",padr(xcraj,6)
         if sol_anu->(cmpreturn(TARJETAS->NROSOL,,1,.f.))
            ?? " SOLICITUD ANULADA    "
         else
            xrn:= 0
            ultcod:= 0
            if sol_Tarj->(dbSeek(str(TARJETAS->NROSOL,10),.f.))
               if TARJETAS->titular==TARJETAS->dni
                  while sol_Tarj->(!Eof() .and. nsolic==TARJETAS->NROSOL)
                     if (empty(sol_Tarj->adicional) .or. sol_Tarj->titular==sol_Tarj->adicional)  .and. tarjetas->venc < sol_tarj->venc .and. sol_Tarj->(recno())>xrn
                        ultcod:= sol_Tarj->codint
                        xrn:= sol_Tarj->(recno())
                     endif
                     sol_Tarj->(dbskip())
                  enddo
               else
                  while sol_Tarj->(!Eof() .and. nsolic==TARJETAS->NROSOL)
                     if TARJETAS->dni==sol_Tarj->adicional .and. tarjetas->venc < sol_tarj->venc .and. sol_Tarj->(recno())>xrn
                        ultcod:= sol_Tarj->codint
                        xrn:= sol_Tarj->(recno())
                     endif
                     sol_Tarj->(dbskip())
                  enddo
               endif
            endif
            if ultcod<>0
               ?? "",stcodtar(ultcod)
            else
               ?? " ---------------------"
            endif
         endif
         if titular<>dni
            ?"     Adicional de -+ "+str(dni,8)+"  "+mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.))+" "+dtoc(venc)
         endif
         SetComp(.f.)
      endif
      skip
   enddo
   eject
   endprn()
endif
restore screen from pan1
Return

procedure tit_tarj()
conhoj=conhoj+1
if conhoj>1
   eject
endif
? "                               Emitido el:",date(),time()
? nexpande(" T A R J E T A S      V E N C I D A S")
? nnegrita(empresa)+"                                                    HOJA: "+str(conhoj,3)
? "         Tarjetas Vencidas en el Periodo: "+dtoc(fec1)+" al "+dtoc(fec2)
? Replicate('-',80)
SetComp(.t.)
? " Nro. Tarjeta        Titular/Adicional      Nombre            Vencimiento solicitud Boletin     Ult.Mov.  Cred AJ Obs."
SetComp(.f.)
? Replicate('-',80)
return

Function tenb(xtit,xtarj,xmot)
local rta:= .f.
xmot:= space(15)
boletin->(dbSetOrder(2))
boletin->(dbSeek(xtit,.f.))
while boletin->(!eof() .and. titular==xtit)
   //4 extravio no va
   if boletin->ntarj==xtarj
      xmot:= mot_bole->(cmpreturn(boletin->codigo,{|| descrip},1,.f.))
      rta:= .t.
      exit
   endif
   boletin->(dbSkip())
enddo
boletin->(dbSetOrder(1))
Return rta

Function cred_enaj(xtit,xcr)
local rta:= .f.
xcr:= ""
mae_cred->(dbSetOrder(1))
mae_cred->(dbSeek(xtit,.f.))
while mae_cred->(!eof() .and. codsolic==xtit)
   if !mae_cred->Propio$NOPROPIO
      if en_ajc(mae_cred->codop,mae_cred->nrocred)
         if empty(caj_cred->cancela)
	    xcr:= mae_cred->(alltrim(codop)+alltrim(str(nrocred)))
            rta:= .t.
            exit
         else
            if !str(caj_cred->abogado,1)$"045"
  	       xcr:= mae_cred->(alltrim(codop)+alltrim(str(nrocred)))
               rta:= .t.
               exit
            endif
         endif
      endif
   endif
   mae_cred->(dbSkip())
enddo
if !rta
   mae_cred->(dbSetOrder(2))
   mae_cred->(dbSeek(xtit,.f.))
   while mae_cred->(!eof() .and. codgara==xtit)
      if !mae_cred->Propio$NOPROPIO
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if empty(caj_cred->cancela)
  	       xcr:= mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
               rta:= .t.
               exit
            else
               if !str(caj_cred->abogado,1)$"045"
 	          xcr:= mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
                  rta:= .t.
                  exit
               endif
            endif
         endif
      endif
      mae_cred->(dbSkip())
   enddo
endif
mae_cred->(dbSetOrder(1))
Return rta



********************************
* Listado de Incobrables que no figurn en Seven
********************************
Procedure inco_nosev()
private pan1,conhoj,pone1,pone2
pone1=" "
pone2=" "
save screen to pan1
nrecu(4,10,6,70)
@ 5,12 say " LISTADO DE INCOBRABLES QUE NO FIGUREN EN SEVEN"
if lastkey()<>27
   startprn(,1)
   sele caj_cred
   go top
   conhoj=0
   tit_inco()
   do while !eof()
      if prow()>60
          tit_inco()
      endif
      if tipo=3
          sele mae_cred
          set order to 3
          dbseek(caj_cred->(codop+str(nrocred)),.f.)
          If !EstaEnSeven(CodSolic,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                 pone1=" NO SEVEN"
          endif
          If !EstaEnSeven(CodGara,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                 pone2=" NO SEVEN"
          endif
          If pone1=" NO SEVEN" .or. pone2=" NO SEVEN"
               ? ""+codop+" "+str(nrocred,10)+" "+str(codsolic,8)+"  "+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))+" "+dtoc(caj_cred->cancela)+pone1
               if codgara<>0
                     ? "               "+str(codgara,8)+"  "+mae_cli->(cmpreturn(mae_cred->codgara,{|| nombre},1,.f.))+"         "+pone2
               endif
          endif
      endif
      sele caj_cred
      skip
   enddo
eject
endprn()
endif
restore screen from pan1
Return

procedure tit_inco()
conhoj=conhoj+1
if conhoj>1
   eject
endif
? "                               Emitido el:",date(),time()
? nexpande(" INCOBRABLES SIN FIGURAR EN SEVEN")
? nnegrita(empresa)+"                                                     HOJA: "+str(conhoj,3)
? Replicate('-',80)
? " Nro. Tarjeta        Titular/Adicional      Nombre                   Vencimiento  "
? Replicate('-',80)
return

procedure titsaltj(f,conhoja,deta,subtit)
if conhoja==1 .or. prow()>60
   if conhoja>1
      eject
   endif
   ? nexpande(" SALDOS DE TARJETAS "+DTOC(f))
   ? nnegrita(empresa)+"                                                     HOJA: "+str(conhoja,3)
   ? nNegrita("Fecha de emision: "+dtoc(myDate()))
   if deta
      ? subtit
      ? "-----------------------------------------------------------------------------------------------------------"
      ? "DNI        CTA.CTE.    CAPITAL    INTERES     GASTOS PUNITORIOS   SELLADOS    EXCESOS    ACUENTA    AJUSTES"
      ? "-----------------------------------------------------------------------------------------------------------"
//       12345678 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890
   endif
   conhoja++
endif
return


********************************
* Listado de Saldos de Tarjetas
********************************
Procedure listsald()
local aStru:= {}
Local h:= 1

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

aPEJ:= {}
aPJU:= {}
aPJU2:= {}
aREAC:= {}
xDetalla:= "N"
if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
   fec1:= myDate()-2
else
   fec1:= myDate()-1
endif
nRecu(5,5,8,40)
@ 6,6 Say "Fecha:" Get Fec1 Valid !Empty(Fec1)
@ 7,6 Say "Detallado:" Get xDetalla Picture "!" Valid xDetalla$"SN"
read
if lastkey()==27
   return
endif

aAdd(aStru,{"titular","N", 8,0})
aAdd(aStru,{"d2"  ,"N",10,4})
aAdd(aStru,{"d3"  ,"N",10,4})
aAdd(aStru,{"d4"  ,"L", 1,0})
aAdd(aStru,{"d5"  ,"L", 1,0})
aAdd(aStru,{"d6"  ,"L", 1,0})
aAdd(aStru,{"d7"  ,"L", 1,0})
aAdd(aStru,{"d8"  ,"N",11,4})
aAdd(aStru,{"d9"  ,"N",11,4})
aAdd(aStru,{"d10"  ,"N",11,4})
aAdd(aStru,{"d11"  ,"N",11,4})
aAdd(aStru,{"d12"  ,"N",11,4})
aAdd(aStru,{"d13"  ,"N",11,4})
aAdd(aStru,{"d14"  ,"N",11,4})
aAdd(aStru,{"d15"  ,"N",11,4})
aAdd(aStru,{"d16"  ,"N",11,4})
aAdd(aStru,{"d17"  ,"N",11,4})
aAdd(aStru,{"d18"  ,"N",11,4})
aAdd(aStru,{"d19"  ,"N",11,4})
aAdd(aStru,{"d20"  ,"N",11,4})
aAdd(aStru,{"d21"  ,"N",11,4})
aAdd(aStru,{"d22"  ,"N",11,4})
aAdd(aStru,{"d23"  ,"N",11,4})
aAdd(aStru,{"d24"  ,"N",11,4})
aAdd(aStru,{"d25"  ,"N",11,4})
aAdd(aStru,{"d26"  ,"N",11,4})
aAdd(aStru,{"d27"  ,"N",11,4})
aAdd(aStru,{"d28"  ,"N",11,4})
aAdd(aStru,{"d29"  ,"N",11,4})
aAdd(aStru,{"d30"  ,"L", 1,0})
aAdd(aStru,{"d31"  ,"N",11,4})
tmpdbf:= getnomdbfaux("Sald",".DBF")
dbCreate(tmpdbf,aStru)
nUse(tmpdbf,,.t.,.t.,,"TEMPO")
tmpntx:= getnomdbfaux("Sald",".NTX")
select tempo
index on titular to (tmpntx)

aMovDia:= {}
FecAnt:= Fec1-1
StartPrn(,1)
if !PrDev()
   addproceso("SUBDIARIO SALD TARJ","SUBDIARIO SALDO DE TARJETAS "+dtoc(fec1)+" Modo:"+xDetalla)
   _xp:= procesos->(recno())
else
   _xp:= 0
endif
titsaltj(Fec1,@h,.f.)
aSaldos:= {}
cam_abo->(dbSetOrder(1))

select cta_tarj
set order to 1

lr:= cta_tarj->(LastRec())
ll:= maxcol()-10
cr:= 0


While !Eof()
   xSay("["+PadR(Replicate('°',ll/lr*cr),ll,' ')+"]",10,05)
   xSay(Padc("Fase 1:"+str(titular),ll),11,06)
   xtitu:= titular
   xaj:= En_ajt(titular,nil,tarjetas->(cmpreturn(xtitu,{|| ntarj},1,.f.)))
   xpase:= .f.
   xjuicio:= .f.
   xjpase:= .f.
   xreactiva:= .f.
   xsaldoreact:= 0
   if xaj
      if !empty(caj_Tarj->fec2)
         if caj_tarj->Fec2 <= fec1
            xjuicio:= .t.
         endif
         if caj_tarj->fec2==fec1
            xjpase:= .t.
         endif
      else
         if !str(caj_tarj->abogado,1)$"045"
            //buscar en que fecha paso a abogado
            //str(titular)+dtos(fecha)
            if cam_abo->(dbSeek(str(caj_tarj->titular),.f.))
	       urn:= 0
               while cam_abo->(!eof() .and. titular==caj_tarj->titular)
                   if str(cam_abo->abogant,1)$"045" .and. !str(cam_abo->abognue,1)$"045"
	              urn:= cam_abo->(recno())
                   endif
                   cam_abo->(dbskip())
               enddo
	       if urn<>0
		  cam_abo->(dbgoto(urn))
                  if cam_abo->fecha <= fec1
                      xjuicio := .t.
                  endif
                  if cam_abo->fecha == fec1
                      xjpase:= .t.
                  endif
			   
  	       endif
            else
               if caj_tarj->fecabog <= fec1
                  xjuicio := .t.
               endif
               if caj_tarj->fecabog  == fec1
                  xjpase:= .t.
               endif
            endif
         endif
      endif
      if caj_tarj->fecha>fec1
         xaj:= .f.
      endif
      if caj_tarj->fecha==fec1
         xpase:= .t.
         if xjpase
            aAdd(aPJU,{xtitu,caj_tarj->deuda})
         else
            aAdd(aPEJ,{xtitu,caj_tarj->deuda})
         endif
      else
         if xjpase
            aAdd(aPJU2,{xtitu,caj_tarj->deuda})
         endif
      endif
   else
      //ver si no es alguien que volvio de EXJud
      if haj_tarj->(dbseek(xtitu,.f.,.t.))
         if haj_tarj->fecpase==fec1
	    //es un pase de extrajudicial a activo
	    xreactiva:= .t.
            xsaldoreact:= haj_tarj->saldo
         else
            if haj_tarj->fecpase>fec1
               //es una reactivacion pero futura
               xaj:= .t.
               if !empty(haj_Tarj->fec2)
                  if haj_tarj->Fec2 <= fec1
                     xjuicio:= .t.
                  endif
                  if haj_tarj->fec2==fec1
                     xjpase:= .t.
                  endif
               else
                  if !str(haj_tarj->abogado,1)$"045"
                     //buscar en que fecha paso a abogado
                     //str(titular)+dtos(fecha)
                     if cam_abo->(dbSeek(str(haj_tarj->titular),.f.))
		        urn:= 0
                        while cam_abo->(!eof() .and. titular==haj_tarj->titular)
                           if str(cam_abo->abogant,1)$"045" .and. !str(cam_abo->abognue,1)$"045"
			      urn:= cam_abo->(recno())
                           endif
                           cam_abo->(dbskip())
                        enddo
			if urn<>0
			   cam_abo->(dbgoto(urn))
                           if cam_abo->fecha <= fec1
                              xjuicio := .t.
                           endif
                           if cam_abo->fecha == fec1
                              xjpase:= .t.
                           endif
			   
			endif
                     else
                        if haj_tarj->fecabog <= fec1
                           xjuicio := .t.
                        endif
                        if haj_tarj->fecabog  == fec1
                           xjpase:= .t.
                        endif
                     endif
                  endif
               endif
               if haj_tarj->fecha>fec1
                  xaj:= .f.
               endif
               if haj_tarj->fecha==fec1
                  xpase:= .t.
                  if xjpase
                     aAdd(aPJU,{xtitu,haj_tarj->deuda})
                  else
                     aAdd(aPEJ,{xtitu,haj_tarj->deuda})
                  endif
               else
                  if xjpase
                     aAdd(aPJU2,{xtitu,haj_tarj->deuda})
                  endif
               endif
            endif
	 endif
      endif
   endif
   xsaldo:= 0
   xsaldo11:= 0
   xsaldoant:= 0
   xsaldo11ant:= 0
   xmdoc:= 0
   xmdoc2:= 0
   while !Eof() .and. titular==xtitu
      if FecMov==Fec1
         if !empty(nrorec)
            if substr(nrorec,2,1)$"^3^5^"
               xmovaj:= .t.
            else
               xmovaj:= .f.
            endif
         else
            xmovaj:= xaj
         endif
         xxxppp:= ascan(amovdia,{|x| x[1]==codint .and. x[3]==xmovaj})
         if xxxppp==0
            aAdd(aMovDia,{codint,debe-haber,xmovaj})
         else
            aMovDia[xxxppp,2]+= debe-haber
         endif
         if xaj .and. !xmovaj
            xmdoc+= haber-debe
         endif
         if !xaj .and. xmovaj
            xmdoc2+= haber-debe
         endif
      endif
      if FecMov<=Fec1
         if codint<>11
            xsaldo+= debe-haber
         else
            xsaldo11+= debe-haber
         endif
      endif
      if FecMov<=FecAnt
         if codint<>11
            xsaldoant+= debe-haber
         else
            xsaldo11ant+= debe-haber
         endif
      endif
      work()
	cr++
      dbSkip()
   enddo
   //               1     2   3  4     5      6     7             8         9     10    ...   16    17        18      19         25 26 27 28  29
   //aAdd(aSaldos,{xtitu,xsaldo,0,xaj,xjuicio,xpase,xjpase,caj_tarj->deuda,xsaldo11,0,0,0,0,0,0,0,xsaldoant,xsaldo11ant,0,0,0,0,0,0,0,0 ,0  ,0,xmdoc})
   tempo->(ndbappend())
   tempo->titular:= xtitu
   tempo->d2 := xsaldo
   tempo->d3 := 0
   tempo->d4 := xaj
   tempo->d5 := xjuicio
   tempo->d6 := xpase
   tempo->d7 := xjpase
   tempo->d8 := caj_tarj->deuda
   tempo->d9 := xsaldo11
   tempo->d10:= 0
   tempo->d11:= 0
   tempo->d12:= 0
   tempo->d13:= 0
   tempo->d14:= 0
   tempo->d15:= 0
   tempo->d16:= 0
   tempo->d17:= xsaldoant
   tempo->d18:= xsaldo11ant
   tempo->d19:= 0
   tempo->d20:= 0
   tempo->d21:= 0
   tempo->d22:= 0
   tempo->d23:= 0
   tempo->d24:= 0
   tempo->d25:= 0
   tempo->d26:= 0
   tempo->d27:= 0
   tempo->d28:= 0
   tempo->d29:= xmdoc
   tempo->d30:= xreactiva
   tempo->d31:= xmdoc2
   if xreactiva
      aAdd(aReac,{xtitu,xsaldoant-xmdoc2})
   endif
enddo

select imputarj
set order to 1
lr:= LastRec()
ll:= maxcol()-10
cr:= 0

While !Eof()
   xSay("["+PadR(Replicate('°',ll/lr*cr),ll,' ')+"]",12,05)
   xSay(Padc("Fase 2:"+str(titular),ll),13,06)
   if Fecha<=Fec1
      xtitu:= titular
      if !tempo->(dbSeek(xtitu,.f.))
         //error en xtitu
         Error("Error en tarjeta",str(xtitu,8))
         tempo->(nuse())
         ferase(tmpdbf)
         ferase(tmpntx)
         return
      endif
      tempo->(nrlock())
      //xpos:= aScan(aSaldos,{|x| x[1]==xtitu})
      xsaldo:= 0
      xsaldoant:= 0
      while !Eof() .and. titular==xtitu
         if Fecha<=Fec1
            //if xpos==0
               //error en xtitu
            //   Error("Error en tarjeta",str(xtitu,8))
            //   return
            //endif
            xsaldo+= capital+interes+gastos+punitorios+sellados-acuenta-ajustes+excesos
            tempo->d10+= capital
            tempo->d11+= interes
            tempo->d12+= gastos
            tempo->d13+= punitorios
            tempo->d14+= sellados
            tempo->d15+= acuenta
            tempo->d16+= ajustes
            tempo->d27+= excesos
         endif
         if Fecha<=FecAnt
            //if xpos==0
               //error en xtitu
            //   Error("Error en tarjeta",str(xtitu,8))
            //   return
            //endif
            xsaldoant+= capital+interes+gastos+punitorios+sellados-acuenta-ajustes+excesos
            tempo->d19+= capital
            tempo->d20+= interes
            tempo->d21+= gastos
            tempo->d22+= punitorios
            tempo->d23+= sellados
            tempo->d24+= acuenta
            tempo->d25+= ajustes
            tempo->d28+= excesos
         endif
	 cr++
         dbSkip()
         work()
      enddo
      //if xpos>0
         tempo->d3:= xsaldo
         tempo->d26:= xsaldoant
      //endif
   else
      cr++
      dbSkip()
      work()
   endif
enddo

//activos
xcapi:= xinteres:= xgastos:= xpunitorios:= xsellados:= xacuenta:= xajustes:= xsaldo:= xexcesos:= 0
xsaldoant:= xpaseej:= xpaseju:= 0
xreactiva:= 0

tempo->(dbGoTop())
while tempo->(!eof())
   if !tempo->d4
      if tempo->d2<>tempo->d3
         ? "ERROR",tempo->titular,tempo->d2,tempo->d3
      endif
      xcapi+= tempo->d10
      xinteres+= tempo->d11
      xgastos+= tempo->d12
      xpunitorios+= tempo->d13
      xsellados+= tempo->d14
      xacuenta+= tempo->d15
      xajustes+= tempo->d16
      xexcesos+= tempo->d27
      xsaldo+= tempo->d2
      xsaldoant+= tempo->d17
      if tempo->d30
         //si es un pase restar del saldo anterior
	 xsaldoant-= tempo->d17
         xreactiva+= tempo->(d17-d31)
      endif
   else
      //esta en ex judic. o judic
      //si fue un pase sumar el saldo anterior
      if tempo->d7
         //es un pase a juicio
         if tempo->d6
            //ayer estaba en activos
            xsaldoant+= tempo->d17
            xpaseju+= tempo->d17-tempo->d29  //aca modif.
         endif
      else
         if tempo->d6
            //es un pase a ex judi
            xsaldoant+= tempo->d17
            xpaseej+= tempo->d17-tempo->d29  //aca modif.
         endif
      endif
   endif
   work()
   tempo->(dbskip())
enddo
?
? "Saldos de Activos:"
? "Saldos Anterior",str(xsaldoant,12,2)
? "Pases a EX.JUD.",str(-xpaseej,12,2)
? "Pases a JUDIC..",str(-xpaseju,12,2)
? "Reactivacion...",str(xreactiva,12,2)
//poner los movimientos del dia
For iii:= 1 to len(aMovDia)
   if aMovDia[iii,1]<>11
      if !aMovDia[iii,3]
         //cartera activa
         ? padr(alltrim(con_Tarj->(cmpreturn(aMovDia[iii,1],{|| descrip},1,.f.))),15,'.'),str(aMovDia[iii,2],12,2)
      endif
   endif
endfor
? "Saldos.........",str(xsaldo,12,2)
?
? "Capital........",str(xcapi,12,2)
? "Interes........",str(xinteres,12,2)
? "Gastos.........",str(xgastos,12,2)
? "Punitorios.....",str(xpunitorios,12,2)
? "Sellados.......",str(xsellados,12,2)
? "Excesos........",str(xExcesos,12,2)
? "A Cuenta.......",str(xacuenta,12,2)
? "Ajustes........",str(xajustes,12,2)
? "Total..........",str(xcapi+xinteres+xgastos+xpunitorios+xsellados+xExcesos-xacuenta-xajustes,12,2)
?

//extra judic
xcapi:= xinteres:= xgastos:= xpunitorios:= xsellados:= xexcesos:= xacuenta:= xajustes:= xsaldo:= 0
xsaldoant:= xpaseej:= xpaseju:= 0
xreactiva:= 0

tempo->(dbgotop())
while tempo->(!eof())
   if tempo->d4
      if !tempo->d5
         if round(tempo->d2,2)<>round(tempo->d3,2)
            ? tempo->titular,tempo->d2,tempo->d3
         endif
         xcapi+= tempo->d10
         xinteres+= tempo->d11
         xgastos+= tempo->d12
         xpunitorios+= tempo->d13
         xsellados+= tempo->d14
         xacuenta+= tempo->d15
         xajustes+= tempo->d16
         xexcesos+= tempo->d27
         xsaldo+= tempo->d2
         //si fue un pase
         if tempo->d6
            //es un pase a ej
            xpaseej+= tempo->d17-tempo->d29  //aca modif.
         else
            //esta en ex jud y ayer tambien (no fue un pase)
            xsaldoant+= tempo->d17
         endif
      else
         //esta en judic.
         //si fue un pase sumar el saldo anterior
         if tempo->d6
            //ayer estaba en activos
            //y paso directamente a juicio
         else
            if tempo->d7
               //ayer estaba en extra jud
               //es un pase a juicio
               xsaldoant+= tempo->d17
               xpaseju+= tempo->d17-tempo->d29  //aca modif.
            endif
         endif
      endif
   else
      if tempo->d30
         //es alguien que se reactivo
	 xsaldoant+= tempo->d17
	 xreactiva+= tempo->(d17-d31)
      endif
   endif
   work()
   tempo->(dbskip())
enddo

? "Saldos de ExtraJudiciales:"
? "Saldos Anterior",str(xsaldoant,12,2)
? "Pases a JUDIC..",str(-xpaseju,12,2)
? "Pases de ACTIV.",str(xpaseej,12,2)
? "Reactivaciones.",str(-xreactiva,12,2)
//poner los movimientos del dia
For iii:= 1 to len(aMovDia)
   if aMovDia[iii,1]<>11
      if aMovDia[iii,3] //.and. aMovDia[iii,4]
         //movimiento en legales
         ? padr(alltrim(con_Tarj->(cmpreturn(aMovDia[iii,1],{|| descrip},1,.f.))),15,'.'),str(aMovDia[iii,2],12,2)
      endif
   endif
endfor
? "Saldos.........",str(xsaldo,12,2)
?
? "Capital........",str(xcapi,12,2)
? "Interes........",str(xinteres,12,2)
? "Gastos.........",str(xgastos,12,2)
? "Punitorios.....",str(xpunitorios,12,2)
? "Sellados.......",str(xsellados,12,2)
? "Excesos........",str(xExcesos,12,2)
? "A Cuenta.......",str(xacuenta,12,2)
? "Ajustes........",str(xajustes,12,2)
? "Total..........",str(xcapi+xinteres+xgastos+xpunitorios+xsellados+xExcesos-xacuenta-xajustes,12,2)
?
titsaltj(Fec1,@h,.f.)
xtej:= 0
? "DETALLE DE SALDOS DE CART.ACT. BAJADOS EN EL DIA POR PASE A EX.JUD."
For xPEJ:= 1 to len(aPEJ)
   titsaltj(Fec1,@h,.f.)
   ? aPej[xPej,1],Mae_cli->(cmpreturn(aPej[xPej,1],{|| nombre},1,.f.))  //,Str(aPej[xPej,2],10,2)
   if tempo->(dbSeek(aPej[xPej,1],.f.))
   //xxxppp:= aScan(aSaldos,{|x| x[1]==aPej[xPej,1]})
   //if xxxppp>0
      ?? "",Str(tempo->d17-tempo->d29,10,2)
      xtej+= tempo->d17-tempo->d29
   endif
endfor
? "Total:                                              ",str(xtej,10,2)
?
titsaltj(Fec1,@h,.f.)
xtej:= 0
? "DETALLE DE SALDOS DE CART.ACT. BAJADOS EN EL DIA POR PASE A LEGALES"
For xPEJ:= 1 to len(aPJU)
   titsaltj(Fec1,@h,.f.)
   ? aPJU[xPej,1],Mae_cli->(cmpreturn(aPJU[xPej,1],{|| nombre},1,.f.)) //,Str(aPJU[xPej,2],10,2)
   //xxxppp:= aScan(aSaldos,{|x| x[1]==aPJU[xPej,1]})
   if tempo->(dbSeek(aPJU[xPej,1],.f.))
      ?? "",Str(tempo->d17-tempo->d29,10,2)
      xtej+= tempo->d17-tempo->d29
   endif
endfor
? "Total:                                              ",str(xtej,10,2)
?
titsaltj(Fec1,@h,.f.)
xtej:= 0
? "DETALLE DE SALDOS DE EX.JUD. BAJADOS EN EL DIA POR PASE A LEGALES"
For xPEJ:= 1 to len(aPJU2)
   titsaltj(Fec1,@h,.f.)
   ? aPJU2[xPej,1],Mae_cli->(cmpreturn(aPJU2[xPej,1],{|| nombre},1,.f.)) //,Str(aPJU2[xPej,2],10,2)
   //xxxppp:= aScan(aSaldos,{|x| x[1]==aPJU2[xPej,1]})
   if tempo->(dbSeek(aPJU2[xPej,1],.f.))
      ?? "",Str(tempo->d17-tempo->d29,10,2)
      xtej+= tempo->d17-tempo->d29
   endif
endfor
? "Total:                                              ",str(xtej,10,2)
?
titsaltj(Fec1,@h,.f.)
xtej:= 0
? "DETALLE DE SALDOS DE EX.JUD. BAJADOS EN EL DIA POR REACTIVACION"
For xReac:= 1 to len(aReac)
   titsaltj(Fec1,@h,.f.)
   ? aReac[xReac,1],Mae_cli->(cmpreturn(aReac[xReac,1],{|| nombre},1,.f.))
   ?? "",Str(aReac[xReac,2],10,2)
   xtej+= aReac[xReac,2]
endfor
? "Total:                                              ",str(xtej,10,2)
eject
h:= 1
if xDetalla=="S"
   xtot1:= 0
   xtot2:= 0
   xtot3:= 0
   xtot4:= 0
   xtot5:= 0
   xtot6:= 0
   xtot7:= 0
   xtot8:= 0
   xtot9:= 0
   titsaltj(Fec1,@h,.t.,"TARJETAS ACTIVAS")
   tempo->(dbgotop())
   while tempo->(!eof())
      if !tempo->d4
         ? Str(tempo->titular,8),;
           Str(tempo->d2,10,2),;
           Str(tempo->d10,10,2),;
           Str(tempo->d11,10,2),;
           Str(tempo->d12,10,2),;
           Str(tempo->d13,10,2),;
           Str(tempo->d14,10,2),;
           Str(tempo->d27,10,2),;
           Str(tempo->d15,10,2),;
           Str(tempo->d16,10,2)
           xtot1+= tempo->d2
           xtot2+= tempo->d10
           xtot3+= tempo->d11
           xtot4+= tempo->d12
           xtot5+= tempo->d13
           xtot6+= tempo->d14
           xtot7+= tempo->d15
           xtot8+= tempo->d16
           xtot9+= tempo->d27
      endif
      tempo->(dbskip())
   enddo

    /*
   For i:= 1 to len(aSaldos)
      if !aSaldos[i,4]
         titsaltj(Fec1,@h,.t.,"TARJETAS ACTIVAS")
         ? Str(aSaldos[i,1],8),;
           Str(aSaldos[i,2],10,2),;
           Str(aSaldos[i,10],10,2),;
           Str(aSaldos[i,11],10,2),;
           Str(aSaldos[i,12],10,2),;
           Str(aSaldos[i,13],10,2),;
           Str(aSaldos[i,14],10,2),;
           Str(aSaldos[i,27],10,2),;
           Str(aSaldos[i,15],10,2),;
           Str(aSaldos[i,16],10,2)
         xtot1+= aSaldos[i,2]
         xtot2+= aSaldos[i,10]
         xtot3+= aSaldos[i,11]
         xtot4+= aSaldos[i,12]
         xtot5+= aSaldos[i,13]
         xtot6+= aSaldos[i,14]
         xtot7+= aSaldos[i,15]
         xtot8+= aSaldos[i,16]
         xtot9+= aSaldos[i,27]
      endif
   EndFor
    */
   ? "TOTAL...",;
     Str(xTot1,10,2),;
     Str(xTot2,10,2),;
     Str(xTot3,10,2),;
     Str(xTot4,10,2),;
     Str(xTot5,10,2),;
     Str(xTot6,10,2),;
     Str(xTot9,10,2),;
     Str(xTot7,10,2),;
     Str(xTot8,10,2)
   eject
endif
h:= 1
if xDetalla=="S"
   xtot1:= 0
   xtot2:= 0
   xtot3:= 0
   xtot4:= 0
   xtot5:= 0
   xtot6:= 0
   xtot7:= 0
   xtot8:= 0
   xtot9:= 0
   titsaltj(Fec1,@h,.t.,"TARJETAS EN EXTRAJUDICIALES")
   tempo->(dbgotop())
   while tempo->(!eof())
      if tempo->d4 .and. !tempo->d5
         ? Str(tempo->titular,8),;
           Str(tempo->d2,10,2),;
           Str(tempo->d10,10,2),;
           Str(tempo->d11,10,2),;
           Str(tempo->d12,10,2),;
           Str(tempo->d13,10,2),;
           Str(tempo->d14,10,2),;
           Str(tempo->d27,10,2),;
           Str(tempo->d15,10,2),;
           Str(tempo->d16,10,2)
           xtot1+= tempo->d2
           xtot2+= tempo->d10
           xtot3+= tempo->d11
           xtot4+= tempo->d12
           xtot5+= tempo->d13
           xtot6+= tempo->d14
           xtot7+= tempo->d15
           xtot8+= tempo->d16
           xtot9+= tempo->d27
      endif
      tempo->(dbskip())
   enddo
   ? "TOTAL...",;
     Str(xTot1,10,2),;
     Str(xTot2,10,2),;
     Str(xTot3,10,2),;
     Str(xTot4,10,2),;
     Str(xTot5,10,2),;
     Str(xTot6,10,2),;
     Str(xTot9,10,2),;
     Str(xTot7,10,2),;
     Str(xTot8,10,2)
   eject
endif
endprn(,,,,,pSubdiarios)
if _xp>0
   endproceso(,_xp)
endif
tempo->(nuse())
ferase(tmpdbf)
ferase(tmpntx)
return


procedure tit_salt(fec2)
conhoj=conhoj+1
? nexpande(" SALDOS DE TARJETAS "+DTOC(fec2))
? nnegrita(empresa)+"                                                     HOJA: "+str(conhoj,3)
? nNegrita("Fecha de emision: "+dtoc(myDate()))
? Replicate('-',80)
? " Codigo                         Nombre                        Importe"
? Replicate('-',80)
return


Procedure InvDepLeg()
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
   startprn(,1)
   SetOrientation(1)
   ? "Listado de Inventarios del Dep.Leg. y Moratorias. Al",xfecha
   ? "Fecha de Emision:",Date(),time()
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
      xpos:= aScan(aDatos,{|x| x[1]==codint .and. x[2]==xabog .and. x[3]==aj_tarj->titular})
      if xpos==0
         aAdd(aDatos,{codint,xabog,aj_tarj->titular,0,0})
         xpos:= len(aDatos)
      endif
      aDatos[xpos,4]+= debe
      aDatos[xpos,5]+= haber
      dbskip()
      work()
   enddo
   xlarg:= 0
   xll:= 0
   h:= 1
   aDatos:= aSort(aDatos,,,{|x,y| str(x[2],5)+str(x[3],8)+str(x[1],5) < str(y[2],5)+str(y[3],8)+str(y[1],5)})
   xpos:= 1
   while xpos<=len(aDatos)
      tinvdepl(@h)
      aTot:= {0,0,0,0,0,0,0,0,0,0,0,0,0}
      xabog:= aDatos[xpos,2]
      ? "Abogado:",xabog,abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
      while xpos<=len(aDatos) .and. xabog == aDatos[xpos,2]
          tinvdepl(@h)
          xsald:= 0
          xtitu:= aDatos[xpos,3]
          // deuda iniciacion de juicio
          xsdi:= .t.
          xdeudaini:= 0
          caj_tarj->(cmpreturn(xtitu,,1,.f.))
          if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
             xdeudaini:= caj_tarj->deudajudi
             xsdi:= .f.
          else
	    cuentas->(dbsetorder(2))
            if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
               xdeudaini:= cuentas->saldo
	       xsdi:= .f.
            endif
	    cuentas->(dbsetorder(1))
          endif
          //
          SetComp(.t.)
          ? str(xtitu,8),mae_cli->(cmpreturn(xtitu,{|| nombre},1,.f.))
          xl:= pcol()+1
          xll:= xl-1
          xr:= prow()
          while xpos<=len(aDatos) .and. xabog == aDatos[xpos,2] .and. xtitu==aDatos[xpos,3]
             xcol:= ((aDatos[xpos,1]-1)*10)+xl
             if aDatos[xpos,1]==1
                if xsdi
                   @ xr,xcol Say str(aDatos[xpos,4] - aDatos[xpos,5],9,2)
                   aTot[aDatos[xpos,1]]+= aDatos[xpos,4] - aDatos[xpos,5]
                   xsald+= aDatos[xpos,4] - aDatos[xpos,5]
                else
                   @ xr,xcol Say str(xdeudaini,9,2)
                   aTot[aDatos[xpos,1]]+= xdeudaini
                   xsald+= xdeudaini
                endif
             else
                @ xr,xcol Say str(aDatos[xpos,4] - aDatos[xpos,5],9,2)
                aTot[aDatos[xpos,1]]+= aDatos[xpos,4] - aDatos[xpos,5]
                xsald+= aDatos[xpos,4] - aDatos[xpos,5]
             endif
             xpos++
          enddo
          xcol:= ((12-1)*10)+xl
          @ xr,xcol Say str(xsald,9,2)
          setComp(.f.)
      enddo
      xsald:= 0
      ? replicate("-",xlarg)
      setComp(.t.)
      ? space(xll)
      for i:= 1 to 11
         ?? "",str(atot[i],9,2)
         xsald+= atot[i]
      endfor
      ?? "",str(xsald,9,2)
      setComp(.f.)
   enddo
   eject
   endprn()
enddo

Return

Procedure tinvdepl(h)
if h==1 .or. prow()>40
   if h>1
      eject
   endif
   ? "INVENTARIO DE TARJETAS EN LEGALES       HOJA:",Str(h++,3)
   ?
   setComp(.t.)
   ? "DNI      NOMBRE                                  "
   ajt_con->(dbSetOrder(1))
   ajt_con->(dbGoTop())
   while ajt_con->(!Eof())
      ?? "",left(ajt_con->nombre,9)
      ajt_con->(dbSkip())
   enddo
   ?? " SALDO"
   xlarg:= pcol()
   ? replicate("-",xlarg)
   setComp(.f.)
endif
return

Procedure auxsaldoseg()
startprn()
mc->(dbgotop())
while mc->(!eof())
    cc->(dbseek(mc->(codop+str(nrocred)),.f.))
    ultcta:= 0
    xsaldo:= 0
    while cc->(!eof() .and. codop==mc->codop .and. nrocred==mc->nrocred)
       if ultcta<>cc->cuota
          ultcta:= cc->cuota
	  xsaldo:= mc->seguro
       endif
       xsaldo-= cc->haber
       cc->(dbskip())
    enddo 
    if xsaldo>0 .and. xsaldo<=0.02
       ? mc->codop,mc->nrocred,ultcta,xsaldo
    endif
    mc->(dbskip())
enddo
endprn()
return

Procedure xsaldoseguro()
startprn(,1)
? "FECHA    SEG X CRED  SEG.COBR.      SALDO"
xfec1:= ctod("03/07/2009")
xfec2:= ctod("11/08/2009")
mae_cred->(dbsetorder(3))
xsaldoseg:= 0
select cta_cte
dbsetorder(2)
dbseek(dtos(xfec1),.f.)
while !eof() .and. fecalt<=xfec2
   auxfec:= fecalt
   xcred:= 0
   xcob:= 0
   while !eof() .and. fecalt<=auxfec
                  do case
                  case codint == 1
                     mae_cred->(dbSeek(cta_cte->codop+str(cta_cte->nrocred),.f.))
		     xsaldoseg+= mae_cred->(seguro*(cuotas-1))
		     xcred+= mae_cred->(seguro*(cuotas-1))
                  case codint == 5
		     if alltrim(userid)=="SEG"
			xsaldoseg-= (debe-haber)
			xcob+= (debe-haber)
		     endif
                  endcase
		  dbskip()
   enddo
   ? auxfec,str(xcred,10,2),str(xcob,10,2),str(xsaldoseg,10,2)
enddo	
eject
endprn()
return	  


function enDolares2(_cod,_num)
if _cod=="HD "
   return .t.
else
   if _cod=="C  "
      if _num>=413
         return .t.
      endif
   endif
endif
return .f.
*
*
********************************
* Listado de Saldos de Creditos
********************************
Procedure listsaldcre()
local xModo
local saldoant:= 0
local segsaldoant:= 0
local credant:= ""
private pan1,conhoj,acudebe,acuhabe,cod,saldo,saldotot,desc,cant,i,enc
enc=0
desc=" "
cod=0
d=0
h=0
xModo:= " "
saldotot=0
totdia=0
lsaldotot=0
ltotdia=0
xsaldotot=0
isaldotot=0
xtotdia=0
itotdia:= 0
private tabla:={}
private dtabla:={}
private amontodoc:= 0
private lmontodoc:= 0
private tamontodoc:= 0
private tlmontodoc:= 0
private lotros:= aotros:= 0
private lpagos:= apagos:= 0
private lpunit:= apunit:= 0
private ldescu:= adescu:= 0
private lgasto:= agasto:= 0
private itablaf:= {0,0,0,0,0,0}
private itablal:= {0,0,0,0,0,0}
private tablaf:= {0,0,0,0,0,0}
private tablal:= {0,0,0,0,0,0}
private tablai:= {0,0,0,0,0,0}
private ditablaf:= {0,0,0,0,0,0}
private ditablal:= {0,0,0,0,0,0}
private dtablaf:= {0,0,0,0,0,0}
private dtablal:= {0,0,0,0,0,0}
private dtablai:= {0,0,0,0,0,0}
save screen to pan1
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
   fec:= myDate()-2
else
   fec:= myDate()-1
endif
fec1:= fec
nrecu(4,10,9,70)
@ 5,12 say " LISTADO DE SALDOS DE CREDITOS"
@ 6,12 Say "[F]acil,Accion [J]udicial,[A]mbos:" Get xModo Picture "!" Valid xModo$"FJA"
@ 7,12 Say "Fecha desde:" Get fec1 Valid !Empty(fec1)
@ 8,12 Say "Fecha tope.:" Get fec  Valid fec>=fec1
Read
if lastkey()<>27
   startprn(,1)
   if !PrDev()
      addproceso("SUBDIARIO SALD CRE","SUBDIARIO SALDO DE CREDITOS "+dtoc(fec1)+"-"+dtoc(fec)+" Modo:"+xModo)
      _xp:= procesos->(recno())
   else
      _xp:= 0
   endif
   lsuma:= .f.

   /// a¤adir cobranza por primer cuota del credito
   dsegcred:= 0
   segcred:= 0
   mae_cred->(dbsetorder(4))
   mae_cred->(dbseek(dtos(max(fec1,ctod("13/03/2013"))),.t.))
   while mae_cred->(!eof() .and. fecalta<=fec)
      segcred+= mae_cred->seguro
      mae_cred->(dbskip())
   enddo
   ///

   mae_cred->(dbSetOrder(3))
   impupago->(dbSetOrder(1))

   //aca error esto tiene que ser del dia anterior
   cta_cte->(dbsetorder(2))      
   cta_cte->(dbseek(dtos(fec),.t.))
   cta_cte->(dbskip(-1))
   fecant:= cta_cte->fecalt
   
   tga_capital:= 0
   tga_interes:= 0
   tga_punitorios:= 0
   tga_gastos:= 0
   tga_seguro:= 0
   tga_descuentos:= 0
   tgj_capital:= 0
   tgj_interes:= 0
   tgj_punitorios:= 0
   tgj_gastos:= 0
   tgj_seguro:= 0
   tgj_descuentos:= 0
   tin_capital:= 0
   tin_interes:= 0
   tin_punitorios:= 0
   tin_gastos:= 0
   tin_seguro:= 0
   tin_descuentos:= 0

   dtga_capital:= 0
   dtga_interes:= 0
   dtga_punitorios:= 0
   dtga_gastos:= 0
   dtga_seguro:= 0
   dtga_descuentos:= 0
   dtgj_capital:= 0
   dtgj_interes:= 0
   dtgj_punitorios:= 0
   dtgj_gastos:= 0
   dtgj_seguro:= 0
   tgj_descuentos:= 0
   dtin_capital:= 0
   dtin_interes:= 0
   dtin_punitorios:= 0
   dtin_gastos:= 0
   dtin_seguro:= 0
   dtin_descuentos:= 0

   tia_seguro:= 0
   tij_seguro:= 0
   tii_seguro:= 0
   dtia_seguro:= 0
   dtij_seguro:= 0
   dtii_seguro:= 0

   mr:= maxrow()

   sele cta_cte
   set order to 1
   CANTREC:= cta_cte->(LASTREC())
   CONTREC:= 0
   credant:= ""
   codcredant:= ""
   nrocredant:= 0
   saldoant:= 0
   segsaldoant:= 0
   tpaseactincob:= 0
   tpaselegincob:= 0
   tpaseactleg:= 0
   tpaseincobleg:= 0
   dtpaseactincob:= 0
   dtpaselegincob:= 0
   dtpaseactleg:= 0
   dtpaseincobleg:= 0
   stpaseactincob:= 0
   stpaselegincob:= 0
   stpaseactleg:= 0
   stpaseincobleg:= 0
   sdtpaseactincob:= 0
   sdtpaselegincob:= 0
   sdtpaseactleg:= 0
   sdtpaseincobleg:= 0

	go top
	conhoj=0
	while !eof()
		if !cta_cte->Propio$NOPROPIO
			xaux:= 0
			if cta_cte->fecmov<=fec
				if credant<>cta_cte->(codop+str(nrocred))
					if !empty(credant)
                  ld:= enDolares2(cta_cte->codop,cta_cte->nrocred)
						//ld:= codcredant$"^HD ^C  ^"
						//ver si el saldoant tenia algun valor
						//y si este cambio de estado
						if saldoant<>0
							//ver en que situacion estaba la persona antes de hoy
							//y en que situacion esta hoy
							enajc:= En_ajc(codcredant,nrocredant)
							if caj_cred->fecha>fec
								enajc:= .f.
							endif
							if enajc
								//ver la situacion de incobrable antes de hoy
								aincob:= .f.
								hincob:= 0 //0 no paso nada 1 entro 2 salio
								if incob->(dbseek(codcredant+str(nrocredant,10),.f.))
									while incob->(!eof() .and. codop==codcredant .and. nrocred==nrocredant)
										if incob->fecha<fec
											aincob:= !empty(incob->fec3)
										endif
										if incob->fecha==fec
											hincob:= if(!empty(incob->fec3),1,2)
										endif
										incob->(dbskip())
									enddo
								endif
								do case
								case caj_cred->fecha==fec1
									//hoy entro en legales
									//ayer estaba en activos
									//es un pase de activos a legales
									do case
									case hincob==1 //caj_cred->fec3==fec1
										//en realidad paso derecho de activo a incobrables
										if ld
											dtpaseactincob+= saldoant
											sdtpaseactincob+= segsaldoant
										else	 
											tpaseactincob+= saldoant
											stpaseactincob+= segsaldoant
										endif
									otherwise
										//es un pase de activos a legales
										if ld
											dtpaseactleg+= saldoant
											sdtpaseactleg+= segsaldoant
										else
											tpaseactleg+= saldoant
											stpaseactleg+= segsaldoant
											//? codcredant,nrocredant,saldoant,tpaseactleg
										endif
									endcase
								case caj_cred->fecha<fec1
									//antes ya estaba en legales
									do case
									case aincob .and. hincob==2 //empty(caj_cred->fec3)
										//antes estaba en incobrables y hoy ya no
										//es un pase de incob a legales
										if ld
											dtpaseincobleg+= saldoant
											sdtpaseincobleg+= segsaldoant
										else    
											tpaseincobleg+= saldoant
											stpaseincobleg+= segsaldoant
										endif			   
									case !aincob .and. hincob==1 //caj_cred->fec3==fec1
										//hoy entra en incobrables 
										//es un pase de legales a incob
										if ld
											dtpaselegincob+= saldoant
											sdtpaselegincob+= segsaldoant
										else
											tpaselegincob+= saldoant
											stpaselegincob+= segsaldoant
										endif
									endcase
								endcase
							endif
						endif		
					endif
					saldoant:= 0
					segsaldoant:= 0
					credant:= cta_cte->(codop+str(nrocred))
					codcredant:= cta_cte->codop
					nrocredant:= cta_cte->nrocred
					//aca comienza un credito nuevo
					//poner algunas variables por unica vez
					//ld:= cta_cte->codop$"^HD ^C  ^" //es dolar
               ld:= enDolares2(cta_cte->codop,cta_cte->nrocred)
					enajc:= En_ajc(cta_cte->codop,cta_cte->nrocred)
					if enajc
						if caj_cred->fecha>fec
							enajc:= .f.
						endif
					endif
					if enajc
						incob:= !empty(caj_cred->fec3) .and. caj_cred->fec3<=fec
						if !incob
							if incob->(dbseek(caj_cred->codop+str(caj_cred->nrocred),.f.))
								while incob->(!eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
									if incob->fecha<=fec
										incob:= !empty(incob->fec3)
									endif
									incob->(dbskip())
								enddo
							endif
						endif	       
					else
						incob:= .f.
					endif
				endif
				if cta_cte->fecmov<fec1
					saldoant+= cta_cte->(debe-haber)
					if cta_cte->codint==1
						mae_cred->(dbSeek(cta_cte->codop+str(cta_cte->nrocred),.f.))
						if mae_cred->seguro<>0
							saldoant+= mae_cred->(seguro*(cuotas-1))
							segsaldoant+= mae_cred->(seguro*(cuotas-1))
						endif
					endif	       
					if cta_cte->codint==5 .and. alltrim(userid)=="SEG"
						saldoant-= cta_cte->(debe-haber)
						segsaldoant-= cta_cte->(debe-haber)
					endif
				endif
				if enajc
					if incob
						xAux:= 8
					else
						xAux:= 4
					endif
				else
					xAux:= 0
				endif
				if enajc
					if incob
						do case
						case codint == 1
							mae_cred->(dbSeek(cta_cte->codop+str(cta_cte->nrocred),.f.))
							if ld
								dtin_capital+= mae_cred->capital
								dtin_interes+= (debe-haber)-mae_cred->capital
								dtin_seguro+= mae_cred->(seguro*(cuotas-1))
							else
								tin_capital+= mae_cred->capital
								tin_interes+= (debe-haber)-mae_cred->capital
								tin_seguro+= mae_cred->(seguro*(cuotas-1))
							endif
						case codint == 3
							if ld
								dtin_punitorios+= debe-haber
							else
								tin_punitorios+= debe-haber
							endif	
						case codint == 5
							if alltrim(userid)=="SEG"
								if ld
									dtii_seguro+= debe-haber
								else		
									tii_seguro+= debe-haber
								endif
							else
								if ld
									dtin_gastos+= debe-haber
								else		
									tin_gastos+= debe-haber
								endif
							endif	
						case codint == 8 //diferencia tasa variable
							if ld
								dtin_interes+= debe-haber
							else
								tin_interes+= debe-haber
							endif  	
						endcase
					else
						do case
						case codint == 1
							mae_cred->(dbSeek(cta_cte->codop+str(cta_cte->nrocred),.f.))
							if ld
								dtgj_capital+= mae_cred->capital
								dtgj_interes+= (debe-haber)-mae_cred->capital
								dtgj_seguro+= mae_cred->(seguro*(cuotas-1))
							else	
								tgj_capital+= mae_cred->capital
								tgj_interes+= (debe-haber)-mae_cred->capital
								tgj_seguro+= mae_cred->(seguro*(cuotas-1))
							endif
						case codint == 3
							if ld
								dtgj_punitorios+= debe-haber
							else	
								tgj_punitorios+= debe-haber
							endif
						case codint == 5
							if alltrim(userid)=="SEG"
								if ld
									dtij_seguro+= debe-haber
								else	
									tij_seguro+= debe-haber
								endif
							else
								if ld
									dtgj_gastos+= debe-haber
								else	
									tgj_gastos+= debe-haber
								endif
							endif
						case codint == 8 //diferencia tasa variable
							if ld
								dtgj_interes+= debe-haber
							else	
								tgj_interes+= debe-haber
							endif
						endcase
					endif
				else
					do case
					case codint == 1
						mae_cred->(dbSeek(cta_cte->codop+str(cta_cte->nrocred),.f.))
						if ld
							dtga_capital+= mae_cred->capital
							dtga_interes+= (debe-haber)-mae_cred->capital
							dtga_seguro+= mae_cred->(seguro*(cuotas-1))
						else	
							tga_capital+= mae_cred->capital
							tga_interes+= (debe-haber)-mae_cred->capital
							tga_seguro+= mae_cred->(seguro*(cuotas-1))
						endif	
					case codint == 3
						if ld
							dtga_punitorios+= debe-haber
						else	
							tga_punitorios+= debe-haber
						endif
					case codint == 5
						if alltrim(userid)=="SEG"
							if ld
								dtia_seguro+= debe-haber
							else	
								tia_seguro+= debe-haber
							endif
						else
							if ld
								dtga_gastos+= debe-haber
							else	
								tga_gastos+= debe-haber
							endif
						endif
					case codint == 8 //diferencia tasa variable
						if ld
							dtga_interes+= debe-haber
						else	
							tga_interes+= debe-haber
						endif
					endcase
				endif
				xxxooo:= .t.
				xcodint:= codint
				if xcodint == 5
					if alltrim(userid)=="SEG"
						xxxooo:= .f.
					endif
				endif
				if xcodint == 2
					if alltrim(userid)=="SEG"
						xcodint:= 9 //pago de seguro
						if enajc
							xxxooo:= .f.
						endif
					endif
				endif
				if xxxooo
					if ld
						enc=(ascan(dtabla,{|x| x[1]==xcodint}))
						if enc=0
							aadd(dTABLA,{xcodint,left(con_res->(cmpreturn(xcodint,{|| descrip},1,.f.)),23),0,0,0,0,0,0,0,0,0,0,0,0})
							dtabla[len(dtabla),3+xAux]:= cta_cte->debe
							dtabla[len(dtabla),4+xAux]:= cta_cte->haber
							if cta_cte->fecmov>=fec1
								dtabla[len(dtabla),5+xAux]:= cta_cte->debe
								dtabla[len(dtabla),6+xAux]:= cta_cte->haber
							endif
						else
							dtabla[enc,3+xAux]=dtabla[enc,3+xAux]+debe
							dtabla[enc,4+xAux]=dtabla[enc,4+xAux]+haber
							if cta_cte->fecmov>=fec1
								dtabla[enc,5+xAux]+= cta_cte->debe
								dtabla[enc,6+xAux]+= cta_cte->haber
							endif
						endif
					else
						enc=(ascan(tabla,{|x| x[1]==xcodint}))
						if enc=0
							aadd(TABLA,{xcodint,left(con_res->(cmpreturn(xcodint,{|| descrip},1,.f.)),23),0,0,0,0,0,0,0,0,0,0,0,0})
							tabla[len(tabla),3+xAux]:= cta_cte->debe
							tabla[len(tabla),4+xAux]:= cta_cte->haber
							if cta_cte->fecmov>=fec1
								tabla[len(tabla),5+xAux]:= cta_cte->debe
								tabla[len(tabla),6+xAux]:= cta_cte->haber
							endif
						else
							tabla[enc,3+xAux]=tabla[enc,3+xAux]+debe
							tabla[enc,4+xAux]=tabla[enc,4+xAux]+haber
							if cta_cte->fecmov>=fec1
								tabla[enc,5+xAux]+= cta_cte->debe
								tabla[enc,6+xAux]+= cta_cte->haber
							endif
						endif
					endif
					if xcodint==1 .and. mae_cred->seguro>0 .and. !enajc
						auxseguro:= mae_cred->(seguro*(cuotas-1))
						xcodint:= 10
						if ld
							enc=(ascan(dtabla,{|x| x[1]==xcodint}))
							if enc=0
								aadd(dTABLA,{xcodint,left(con_res->(cmpreturn(xcodint,{|| descrip},1,.f.)),23),0,0,0,0,0,0,0,0,0,0,0,0})
								dtabla[len(dtabla),3+xAux]:= auxseguro
								dtabla[len(dtabla),4+xAux]:= 0
								if cta_cte->fecmov>=fec1
									dtabla[len(dtabla),5+xAux]:= auxseguro
									dtabla[len(dtabla),6+xAux]:= 0
								endif
                 else
                    dtabla[enc,3+xAux]=dtabla[enc,3+xAux]+auxseguro
                    dtabla[enc,4+xAux]=dtabla[enc,4+xAux]+0
                    if cta_cte->fecmov>=fec1
                       dtabla[enc,5+xAux]+= auxseguro
                       dtabla[enc,6+xAux]+= 0
                    endif
                 endif
               else
                 enc=(ascan(tabla,{|x| x[1]==xcodint}))
                 if enc=0
                    aadd(TABLA,{xcodint,left(con_res->(cmpreturn(xcodint,{|| descrip},1,.f.)),23),0,0,0,0,0,0,0,0,0,0,0,0})
                    tabla[len(tabla),3+xAux]:= auxseguro
                    tabla[len(tabla),4+xAux]:= 0
                    if cta_cte->fecmov>=fec1
                       tabla[len(tabla),5+xAux]:= auxseguro
                       tabla[len(tabla),6+xAux]:= 0
                    endif
                 else
                    tabla[enc,3+xAux]=tabla[enc,3+xAux]+auxseguro
                    tabla[enc,4+xAux]=tabla[enc,4+xAux]+0
                    if cta_cte->fecmov>=fec1
                       tabla[enc,5+xAux]+= auxseguro
                       tabla[enc,6+xAux]+= 0
                    endif
                 endif
               endif
	     endif 
	    endif
         endif
      endif
      skip
      contrec++
      if contrec%100=0
         say("Saldo de Cuenta Cte.: "+Str(contrec/cantrec*100,10,2)+"%",mr,0)
      endif
   enddo
   // calcular saldo por imputaciones

   tia_capital:= 0
   tia_interes:= 0
   tia_punitorios:= 0
   tia_gastos:= -tia_seguro
   tij_capital:= 0
   tij_interes:= 0
   tij_punitorios:= 0
   tij_gastos:= -tij_seguro
   tii_capital:= 0
   tii_interes:= 0
   tii_punitorios:= 0
   tii_gastos:= -tii_seguro

   dtia_capital:= 0
   dtia_interes:= 0
   dtia_punitorios:= 0
   dtia_gastos:= -dtia_seguro
   dtij_capital:= 0
   dtij_interes:= 0
   dtij_punitorios:= 0
   dtij_gastos:= -dtij_seguro
   dtii_capital:= 0
   dtii_interes:= 0
   dtii_punitorios:= 0
   dtii_gastos:= -dtii_seguro
   CANTREC:= impupago->(LASTREC())
   CONTREC:= 0
   credant:= ""
   ImpuPago->(dbSetOrder(2))
   impupago->(dbGotop())
   While ImpuPago->(!Eof() .and. Fecha<=Fec)
      if !ImpuPago->PROPIO$NOPROPIO
         if credant<>impupago->(codop+str(nrocred))
	         credant:= impupago->(codop+str(nrocred))
            ld:= enDolares2(impupago->codop,impupago->nrocred)
            //ld:= impupago->codop$"^HD ^C  ^"
            enajc:= En_ajc(impupago->codop,impupago->nrocred)
            if enajc
               if caj_cred->fecha>fec
                  enajc:= .f.
               endif
            endif
            if enajc
               incob:= !empty(caj_cred->fec3) .and. caj_cred->fec3<=fec
               if !incob
                  if incob->(dbseek(caj_cred->codop+str(caj_cred->nrocred),.f.))
       	             while incob->(!eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
	   	        if incob->fecha<=fec
	   	           incob:= !empty(incob->fec3)
		        endif
		        incob->(dbskip())
		     enddo
	          endif
	       endif	       
            else
               incob:= .f.
            endif
	 endif    
	 if ld
            if enajc
               if incob
                  dtii_capital += impuPago->capital
                  dtii_interes += impuPago->interes
                  dtii_punitorios += impuPago->punitorios
                  dtii_gastos += impuPago->gastosRec
               else
                  dtij_capital += impuPago->capital
                  dtij_interes += impuPago->interes
                  dtij_punitorios += impuPago->punitorios
                  dtij_gastos += impuPago->gastosRec
               endif
            else
               dtia_capital += impuPago->capital
               dtia_interes += impuPago->interes
               dtia_punitorios += impuPago->punitorios
               dtia_gastos += impuPago->gastosRec
            endif
         else
            if enajc
               if incob
                  tii_capital += impuPago->capital
                  tii_interes += impuPago->interes
                  tii_punitorios += impuPago->punitorios
                  tii_gastos += impuPago->gastosRec
               else
                  tij_capital += impuPago->capital
                  tij_interes += impuPago->interes
                  tij_punitorios += impuPago->punitorios
                  tij_gastos += impuPago->gastosRec
               endif
            else
               tia_capital += impuPago->capital
               tia_interes += impuPago->interes
               tia_punitorios += impuPago->punitorios
               tia_gastos += impuPago->gastosRec
            endif
	 endif
      endif
      ImpuPago->(dbSkip())
      contrec++
      if contrec%100=0
         say("Composicion de Saldo: "+Str(contrec/cantrec*100,10,2)+"%",mr,0)
      endif
   EndDo

   //fin calculo de imputaciones
   ImpuPago->(dbSetOrder(2))
   ImpuPago->(dbSeek(dtos(Fec1),.t.))
   While ImpuPago->(!Eof() .and. Fecha<=Fec)
      if !ImpuPago->PROPIO$NOPROPIO
         ld:= enDolares2(impupago->codop,impupago->nrocred)
         //ld:= impupago->codop$"^HD ^C  ^" // cambiado 29 de mayo 2026 pero es retroactivo al 7/4
         if left(impupago->Recibo,1)=='X'
            xrecibo:= subStr(impupago->Recibo,2)
         else
            xrecibo:= impupago->Recibo
         endif
	      if ld
            if subStr(xRecibo,2,1)="3"
               enajc:= En_ajc(impupago->codop,impupago->nrocred)
               if enajc
                  if caj_cred->fecha>fec
                     enajc:= .f.
                  endif
               endif
               if enajc
                  incob:= !empty(caj_cred->fec3) .and. caj_cred->fec3<=fec
                  if !incob
                     if incob->(dbseek(caj_cred->codop+str(caj_cred->nrocred),.f.))
       	                while incob->(!eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
	   	           if incob->fecha<=fec
	   	              incob:= !empty(incob->fec3)
		           endif
		           incob->(dbskip())
		        enddo
	             endif
	          endif	       
               else
                  incob:= .f.
               endif

               if incob
                  dTABLAI[1]+= impuPago->capital
                  dTABLAI[2]+= impuPago->interes
                  dTABLAI[3]+= impuPago->punitorios
                  dTABLAI[4]+= impuPago->gastosRec
                  dTABLAI[5]+= impuPago->descuentos
               else
                  dTABLAL[1]+= impuPago->capital
                  dTABLAL[2]+= impuPago->interes
                  dTABLAL[3]+= impuPago->punitorios
                  dTABLAL[4]+= impuPago->gastosRec
                  dTABLAL[5]+= impuPago->descuentos
               endif
            else
               dTABLAF[1]+= impuPago->capital
               dTABLAF[2]+= impuPago->interes
               dTABLAF[3]+= impuPago->punitorios
               dTABLAF[4]+= impuPago->gastosRec
               dTABLAF[5]+= impuPago->descuentos
            endif
	 else
            if subStr(xRecibo,2,1)="3"
               enajc:= En_ajc(impupago->codop,impupago->nrocred)
               if enajc
                  if caj_cred->fecha>fec
                     enajc:= .f.
                  endif
               endif
               if enajc
                  incob:= !empty(caj_cred->fec3) .and. caj_cred->fec3<=fec
                  if !incob
                     if incob->(dbseek(caj_cred->codop+str(caj_cred->nrocred),.f.))
       	                while incob->(!eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
	   	           if incob->fecha<=fec
	   	              incob:= !empty(incob->fec3)
		           endif
		           incob->(dbskip())
		        enddo
	             endif
	          endif	       
               else
                  incob:= .f.
               endif
               if incob
                  TABLAI[1]+= impuPago->capital
                  TABLAI[2]+= impuPago->interes
                  TABLAI[3]+= impuPago->punitorios
                  TABLAI[4]+= impuPago->gastosRec
                  TABLAI[5]+= impuPago->descuentos
               else
                  TABLAL[1]+= impuPago->capital
                  TABLAL[2]+= impuPago->interes
                  TABLAL[3]+= impuPago->punitorios
                  TABLAL[4]+= impuPago->gastosRec
                  TABLAL[5]+= impuPago->descuentos
               endif
            else
               TABLAF[1]+= impuPago->capital
               TABLAF[2]+= impuPago->interes
               TABLAF[3]+= impuPago->punitorios
               TABLAF[4]+= impuPago->gastosRec
               TABLAF[5]+= impuPago->descuentos
            endif
	 endif
      endif
      ImpuPago->(dbSkip())
   EndDo
   if xModo!="A"
      for i=1 to  len(tabla)
          saldotot=saldotot+(tabla[i,3]-tabla[i,4])
          totdia=totdia+(tabla[i,5]-tabla[i,6])
      next
      tit_salcre(fec,xModo)
      ? "                             Saldo dia "+dtoc(fec1-1)+" : "+transform(saldotot-totdia,"999999999.99")
      for i=1 to  len(tabla)
          xseg:= 0
	  if xmodo=="F"
             do case
   	     case tabla[i,1]==10
                xseg:= segcred
   	     case tabla[i,1]==9
                xseg:= -segcred
  	     endcase
	  endif	        
          ? "   "+str(tabla[i,1],2)+"      "+tabla[i,2]+"          "+transform(tabla[i,5]-tabla[i,6]+xseg,"999999999.99")
      next
      ? "                               Saldo dia "+dtoc(fec )+" : "+transform(saldotot,"999999999.99")
      saldotot:= 0
      totdia:= 0
      ? "EN DOLARES"
      for i=1 to  len(dtabla)
          saldotot=saldotot+(dtabla[i,3]-dtabla[i,4])
          totdia=totdia+(dtabla[i,5]-dtabla[i,6])
      next
      //tit_salcre(fec,xModo)
      ? "                             Saldo dia "+dtoc(fec1-1)+" : "+transform(saldotot-totdia,"999999999.99")
      for i=1 to  len(dtabla)
          xseg:= 0
	  if xmodo=="F"
             do case
   	     case dtabla[i,1]==10
                xseg:= dsegcred
   	     case dtabla[i,1]==9
                xseg:= -dsegcred
  	     endcase
	  endif	        
          ? "   "+str(dtabla[i,1],2)+"      "+dtabla[i,2]+"          "+transform(dtabla[i,5]-dtabla[i,6]+xseg,"999999999.99")
      next
      ? "                               Saldo dia "+dtoc(fec )+" : "+transform(saldotot,"999999999.99")
   else
      for i=1 to  len(tabla)
          saldotot=saldotot+(tabla[i,3]-tabla[i,4])
          totdia=totdia+(tabla[i,5]-tabla[i,6])
          xsaldotot=xsaldotot+(tabla[i,7]-tabla[i,8])
          xtotdia=xtotdia+(tabla[i,9]-tabla[i,10])
          isaldotot=isaldotot+(tabla[i,11]-tabla[i,12])
          itotdia=itotdia+(tabla[i,13]-tabla[i,14])
      next
      Atit_salcre(fec)
      ? "      Saldo dia "+dtoc(fec1-1)+" : "+;
        transform((saldotot-totdia)+tpaseactincob+tpaseactleg,"999999999.99")+" "+;
	transform((xsaldotot-xtotdia)+tpaselegincob-tpaseactleg-tpaseincobleg+stpaseactleg,"999999999.99")+" "+;
	transform((isaldotot-itotdia)+tpaseincobleg-tpaseactincob-tpaselegincob+stpaseactincob,"999999999.99")+" "+;
	transform((saldotot+xsaldotot+isaldotot)-(totdia+xtotdia+itotdia)+(stpaseactincob+stpaseactleg),"999999999.99")
      ? "         Pases de Cartera: "+;
        transform(-(tpaseactincob+tpaseactleg),"999999999.99")+" "+;
	transform(-tpaselegincob+tpaseactleg+tpaseincobleg,"999999999.99")+" "+;
	transform(-tpaseincobleg+tpaseactincob+tpaselegincob,"999999999.99")
      ? "Seguros Anulados por Pase: "+;
        transform(0,"999999999.99")+" "+;
	transform(-stpaseactleg,"999999999.99")+" "+;
	transform(-stpaseactincob,"999999999.99")+" "+;
        transform(-(stpaseactincob+stpaseactleg),"999999999.99")
      for i=1 to  len(tabla)
          xseg:= 0
          do case
	  case tabla[i,1]==10
             xseg:= segcred
	  case tabla[i,1]==9
             xseg:= -segcred
	  endcase
          ? str(tabla[i,1],2)+" "+tabla[i,2]+" "+transform(tabla[i,5]-tabla[i,6]+xseg,"999999999.99")+" "+transform(tabla[i,9]-tabla[i,10],"999999999.99")+" "+transform(tabla[i,13]-tabla[i,14],"999999999.99")+" "+transform((tabla[i,5]+tabla[i,9]+tabla[i,13])-(tabla[i,6]+tabla[i,10]+tabla[i,14])+xseg,"999999999.99")
      next
      ? "      Saldo dia "+dtoc(fec )+" : "+transform(saldotot,"999999999.99")+" "+transform(xsaldotot,"999999999.99")+" "+transform(isaldotot,"999999999.99")+" "+transform(saldotot+xsaldotot+isaldotot,"999999999.99")
      saldotot:= 0
      totdia:= 0
      xsaldotot:= 0
      xtotdia:= 0
      isaldotot:= 0
      itotdia:= 0
      ? "EN DOLARES"
      for i=1 to  len(dtabla)
          saldotot=saldotot+(dtabla[i,3]-dtabla[i,4])
          totdia=totdia+(dtabla[i,5]-dtabla[i,6])
          xsaldotot=xsaldotot+(dtabla[i,7]-dtabla[i,8])
          xtotdia=xtotdia+(dtabla[i,9]-dtabla[i,10])
          isaldotot=isaldotot+(dtabla[i,11]-dtabla[i,12])
          itotdia=itotdia+(dtabla[i,13]-dtabla[i,14])
      next
      //Atit_salcre(fec)
      ? "      Saldo dia "+dtoc(fec1-1)+" : "+;
        transform((saldotot-totdia)+dtpaseactincob+dtpaseactleg,"999999999.99")+" "+;
	transform((xsaldotot-xtotdia)+dtpaselegincob-dtpaseactleg-dtpaseincobleg+sdtpaseactleg,"999999999.99")+" "+;
	transform((isaldotot-itotdia)+dtpaseincobleg-dtpaseactincob-dtpaselegincob+sdtpaseactincob,"999999999.99")+" "+;
	transform((saldotot+xsaldotot+isaldotot)-(totdia+xtotdia+itotdia)+(sdtpaseactleg+sdtpaseactincob),"999999999.99")
      ? "         Pases de Cartera: "+;
        transform(-(dtpaseactincob+dtpaseactleg),"999999999.99")+" "+;
	transform(-dtpaselegincob+dtpaseactleg+dtpaseincobleg,"999999999.99")+" "+;
	transform(-dtpaseincobleg+dtpaseactincob+dtpaselegincob,"999999999.99")
      ? "Seguros Anulados por Pase: "+;
        transform(0,"999999999.99")+" "+;
	transform(-sdtpaseactleg,"999999999.99")+" "+;
	transform(-sdtpaseactincob,"999999999.99")+" "+;
        transform(-(sdtpaseactincob+sdtpaseactleg),"999999999.99")

      for i=1 to  len(dtabla)
          xseg:= 0
          do case
	  case dtabla[i,1]==10
             xseg:= dsegcred
	  case dtabla[i,1]==9
             xseg:= -dsegcred
	  endcase
          ? str(dtabla[i,1],2)+" "+dtabla[i,2]+" "+transform(dtabla[i,5]-dtabla[i,6]+xseg,"999999999.99")+" "+transform(dtabla[i,9]-dtabla[i,10],"999999999.99")+" "+transform(dtabla[i,13]-dtabla[i,14],"999999999.99")+" "+transform((dtabla[i,5]+dtabla[i,9]+dtabla[i,13])-(dtabla[i,6]+dtabla[i,10]+dtabla[i,14])+xseg,"999999999.99")
      next
      ? "      Saldo dia "+dtoc(fec )+" : "+transform(saldotot,"999999999.99")+" "+transform(xsaldotot,"999999999.99")+" "+transform(isaldotot,"999999999.99")+" "+transform(saldotot+xsaldotot+isaldotot,"999999999.99")
   endif


   tia_total:= tia_capital+tia_interes+tia_punitorios+tia_gastos+tia_seguro
   tij_total:= tij_capital+tij_interes+tij_punitorios+tij_gastos //+tij_seguro
   tii_total:= tii_capital+tii_interes+tii_punitorios+tii_gastos //+tii_seguro

   tga_total:= tga_capital+tga_interes+tga_punitorios+tga_gastos+tga_seguro
   tgj_total:= tgj_capital+tgj_interes+tgj_punitorios+tgj_gastos //+tgj_seguro
   tin_total:= tin_capital+tin_interes+tin_punitorios+tin_gastos //+tin_seguro

   dtia_total:= dtia_capital+dtia_interes+dtia_punitorios+dtia_gastos+dtia_seguro
   dtij_total:= dtij_capital+dtij_interes+dtij_punitorios+dtij_gastos //+dtij_seguro
   dtii_total:= dtii_capital+dtii_interes+dtii_punitorios+dtii_gastos //+dtii_seguro

   dtga_total:= dtga_capital+dtga_interes+dtga_punitorios+dtga_gastos+dtga_seguro
   dtgj_total:= dtgj_capital+dtgj_interes+dtgj_punitorios+dtgj_gastos //+dtgj_seguro
   dtin_total:= dtin_capital+dtin_interes+dtin_punitorios+dtin_gastos //+dtin_seguro

   ?
   ? "COMPOSICION DE SALDOS"
   ? "                  ACTIVOS      LEGALES       INCOBR.         TOTAL"
   ? "CAPITAL     ",Str(tga_capital-tia_capital,12,2)      ,Str(tgj_capital-tij_capital,12,2)      ,Str(tin_capital-tii_capital,12,2)      ,Str((tga_capital+tgj_capital+tin_capital)-(tia_capital+tij_capital+tii_capital),12,2)
   ? "INTERES     ",Str(tga_interes-tia_interes,12,2)      ,Str(tgj_interes-tij_interes,12,2)      ,Str(tin_interes-tii_interes,12,2)      ,Str((tga_interes+tgj_interes+tin_interes)-(tia_interes+tij_interes+tii_interes),12,2)
   ? "PUNITORIOS  ",Str(tga_punitorios-tia_punitorios,12,2),Str(tgj_punitorios-tij_punitorios,12,2),Str(tin_punitorios-tii_punitorios,12,2),Str((tga_punitorios+tgj_punitorios+tin_punitorios)-(tia_punitorios+tij_punitorios+tii_punitorios),12,2)
   ? "GASTOS      ",Str(tga_gastos-tia_gastos,12,2)        ,Str(tgj_gastos-tij_gastos,12,2)        ,Str(tin_gastos-tii_gastos,12,2)        ,Str((tga_gastos+tgj_gastos+tin_gastos)-(tia_gastos+tij_gastos+tii_gastos),12,2)
//   ? "SEGURO      ",Str(tga_seguro-tia_seguro,12,2)        ,Str(tgj_seguro-tij_seguro,12,2)        ,Str(tin_seguro-tii_seguro,12,2)        ,Str((tga_seguro+tgj_seguro+tin_seguro)-(tia_seguro+tij_seguro+tii_seguro),12,2)
   ? "SEGURO      ",Str(tga_seguro-tia_seguro,12,2)        ,Str(0,12,2)        ,Str(0,12,2)        ,Str((tga_seguro)-(tia_seguro),12,2)
   ? "TOTAL       ",Str(tga_total-tia_total,12,2)          ,Str(tgj_total-tij_total,12,2)          ,Str(tin_total-tii_total,12,2)          ,Str((tga_total+tgj_total+tin_total)-(tia_total+tij_total+tii_total),12,2)
   ?
   For I:= 1 to 4
      tablaF[6]+= tablaF[i]
      tablaL[6]+= tablaL[i]
      tablaI[6]+= tablaI[i]
   EndFor
   tablaF[6]-= tablaF[5]
   tablaL[6]-= tablaL[5]
   tablaI[6]-= tablaI[5]
   ? "IMPUTACION DE LOS PAGOS:  ACT.    LEGALES      INCOBR.      AMBOS"
   ? "CAPITAL...........:",Str(tablaF[1],10,2),Str(tablaL[1],10,2),Str(tablaI[1],10,2),Str(tablaF[1]+tablaL[1]+tablaI[1],10,2)
   ? "INTERES...........:",Str(tablaF[2],10,2),Str(tablaL[2],10,2),Str(tablaI[2],10,2),Str(tablaF[2]+tablaL[2]+tablaI[2],10,2)
   ? "PUNITORIOS........:",Str(tablaF[3],10,2),Str(tablaL[3],10,2),Str(tablaI[3],10,2),Str(tablaF[3]+tablaL[3]+tablaI[3],10,2)
   ? "GASTOS RECUPERADOS:",Str(tablaF[4]+segcred,10,2),Str(tablaL[4],10,2),Str(tablaI[4],10,2),Str(tablaF[4]+tablaL[4]+tablaI[4]+segcred,10,2)
   ? "DESCUENTOS........:",Str(tablaF[5],10,2),Str(tablaL[5],10,2),Str(tablaI[5],10,2),Str(tablaF[5]+tablaL[5]+tablaI[5],10,2)
   ? "TOTAL PAGOS ......:",Str(tablaF[6]+segcred,10,2),Str(tablaL[6],10,2),Str(tablaI[6],10,2),Str(tablaF[6]+tablaL[6]+tablaI[6]+segcred,10,2)
   ?
   ? "COMPOSICION DE SALDOS DOLARES"
   ? "                  ACTIVOS      LEGALES       INCOBR.         TOTAL"
   ? "CAPITAL     ",Str(dtga_capital-dtia_capital,12,2)      ,Str(dtgj_capital-dtij_capital,12,2)      ,Str(dtin_capital-dtii_capital,12,2)      ,Str((dtga_capital+dtgj_capital+dtin_capital)-(dtia_capital+dtij_capital+dtii_capital),12,2)
   ? "INTERES     ",Str(dtga_interes-dtia_interes,12,2)      ,Str(dtgj_interes-dtij_interes,12,2)      ,Str(dtin_interes-dtii_interes,12,2)      ,Str((dtga_interes+dtgj_interes+dtin_interes)-(dtia_interes+dtij_interes+dtii_interes),12,2)
   ? "PUNITORIOS  ",Str(dtga_punitorios-dtia_punitorios,12,2),Str(dtgj_punitorios-dtij_punitorios,12,2),Str(dtin_punitorios-dtii_punitorios,12,2),Str((dtga_punitorios+dtgj_punitorios+dtin_punitorios)-(dtia_punitorios+dtij_punitorios+dtii_punitorios),12,2)
   ? "GASTOS      ",Str(dtga_gastos-dtia_gastos,12,2)        ,Str(dtgj_gastos-dtij_gastos,12,2)        ,Str(dtin_gastos-dtii_gastos,12,2)        ,Str((dtga_gastos+dtgj_gastos+dtin_gastos)-(dtia_gastos+dtij_gastos+dtii_gastos),12,2)
//   ? "SEGURO      ",Str(dtga_seguro-dtia_seguro,12,2)        ,Str(dtgj_seguro-dtij_seguro,12,2)        ,Str(dtin_seguro-dtii_seguro,12,2)        ,Str((dtga_seguro+dtgj_seguro+dtin_seguro)-(dtia_seguro+dtij_seguro+dtii_seguro),12,2)
   ? "SEGURO      ",Str(dtga_seguro-dtia_seguro,12,2)        ,Str(0,12,2)        ,Str(0,12,2)        ,Str((dtga_seguro)-(dtia_seguro),12,2)
   ? "TOTAL       ",Str(dtga_total-dtia_total,12,2)          ,Str(dtgj_total-dtij_total,12,2)          ,Str(dtin_total-dtii_total,12,2)          ,Str((dtga_total+dtgj_total+dtin_total)-(dtia_total+dtij_total+dtii_total),12,2)
   ?
   For I:= 1 to 4
      dtablaF[6]+= dtablaF[i]
      dtablaL[6]+= dtablaL[i]
      dtablaI[6]+= dtablaI[i]
   EndFor
   dtablaF[6]-= dtablaF[5]
   dtablaL[6]-= dtablaL[5]
   dtablaI[6]-= dtablaI[5]
   ? "IMPUTACION DE LOS PAGOS:  ACT.    LEGALES      INCOBR.      AMBOS"
   ? "CAPITAL...........:",Str(dtablaF[1],10,2),Str(dtablaL[1],10,2),Str(dtablaI[1],10,2),Str(dtablaF[1]+dtablaL[1]+dtablaI[1],10,2)
   ? "INTERES...........:",Str(dtablaF[2],10,2),Str(dtablaL[2],10,2),Str(dtablaI[2],10,2),Str(dtablaF[2]+dtablaL[2]+dtablaI[2],10,2)
   ? "PUNITORIOS........:",Str(dtablaF[3],10,2),Str(dtablaL[3],10,2),Str(dtablaI[3],10,2),Str(dtablaF[3]+dtablaL[3]+dtablaI[3],10,2)
   ? "GASTOS RECUPERADOS:",Str(dtablaF[4]+dsegcred,10,2),Str(dtablaL[4],10,2),Str(dtablaI[4],10,2),Str(dtablaF[4]+dtablaL[4]+dtablaI[4]+dsegcred,10,2)
   ? "DESCUENTOS........:",Str(dtablaF[5],10,2),Str(dtablaL[5],10,2),Str(dtablaI[5],10,2),Str(dtablaF[5]+dtablaL[5]+dtablaI[5],10,2)
   ? "TOTAL PAGOS ......:",Str(dtablaF[6]+dsegcred,10,2),Str(dtablaL[6],10,2),Str(dtablaI[6],10,2),Str(dtablaF[6]+dtablaL[6]+dtablaI[6]+dsegcred,10,2)
   /*
   ?
   ? nNegrita("SALDO DE ACTAS DE DOLARES")
   totActaSF:= 0
   totActaFI:= 0
   totActaCA:= 0
   diaActaSF:= 0
   diaActaFI:= 0
   diaActaCA:= 0
   totDeuda:= 0
   diaDeuda:= 0
   totcob:= 0
   diacob:= 0
   cardolar->(dbSetOrder(2))
   cardolar->(dbGotop())
   while cardolar->(!Eof() .and. Fecha<=Fec)
      if cardolar->deuda==0
         if cardolar->Fecha<Fec1
            totActaSF++
         else
            diaActaSF++
         endif
      else
         if cardolar->FecActa<Fec1
            totActaFI++
            totDeuda+= cardolar->deuda
         else
            if cardolar->FecActa>=Fec1 .and. cardolar->FecActa<=Fec
               diaActaFI++
               diaDeuda+= cardolar->deuda
            endif
         endif
      endif
      cardolar->(dbSkip())
   enddo
   cardolar->(dbSetOrder(1))
   cobdolar->(dbSetOrder(1))
   cobdolar->(dbGoTop())
   while cobdolar->(!eof())
      xcre:= cobdolar->(codop+str(nrocred))
      cardolar->(dbSeek(xcre,.f.,.t.))
      auxtotcob:= 0
      auxdiacob:= 0
      while cobdolar->(!eof() .and. codop+str(nrocred)==xcre)
         if cobdolar->Fecha<Fec1
            totcob+= cobdolar->total
            auxtotcob+= cobdolar->total
         else
            if cobdolar->Fecha>=fec1 .and. cobdolar->Fecha<=fec
               diacob+= cobdolar->total
               auxdiacob+= cobdolar->total
            endif
         endif
         cobdolar->(dbSkip())
      enddo
      if cardolar->deuda-(auxtotcob+auxdiacob)<=0
         if auxdiacob==0
            totActaCA++
         else
            diaActaCA++
         endif
      endif
   enddo
   ? "                             Firmadas Sin Firmar      Total Canceladas"
   ? "Total de Actas al",fec1-1,Str(totActaFI,10,2),Str(totActaSF,10,2),Str(totActaSF+totActaFI,10,2),Str(totActaCA,10,2)
   ? "         Actas el",fec,Str(diaActaFI,10,2),Str(diaActaSF,10,2),Str(diaActaSF+diaActaFI,10,2),Str(diaActaCA,10,2)
   ? "                 ","Total   ",Str(totActaFI+diaActaFI,10,2),Str(totActaSF+diaActaSF,10,2),Str((totActaSF+totActaFI+diaActaSF+diaActaFI),10,2),Str(totActaCA+diaActaCA,10,2)
   ?
   ? "Saldo de Actas al",fec1-1,":",Str(totDeuda-totCob,10,2),"(Deudas:",AllTrim(Str(totDeuda,10,2)),"Cobr.:",AllTrim(Str(totCob,10,2))+")"
   ? "             Firma de Actas:",Str(diaDeuda,10,2)
   ? "          Cobranza de Actas:",Str(diacob,10,2)
   ? "Saldo de Actas al",fec,":",Str((totDeuda+diadeuda)-(totCob+diacob),10,2)
   */
   /*
   bucle para ver los gastos
   tg:= 0
   gto->(dbgotop())
   while gto->(!eof())
      if gto->gastod>gto->gastoi
         ? gto->codop,gto->nrocred,gto->gastod,gto->gastoi,gto->(gastod-gastoi)
	 tg+= gto->(gastod-gastoi)
      endif
      gto->(dbskip())
   enddo
   ? tg
   ? "----------------"
   */
   /*
   ? "CREDITO       SEGURO DEV. SEGURO COB.     SALDO"
   ? "-----------------------------------------------"
   tg:= 0
   gto->(dbgotop())
   while gto->(!eof())
      if gto->segurod>0
         ? gto->codop,gto->nrocred,gto->segurod,gto->seguroi,gto->(segurod-seguroi)
	 tg+= gto->(segurod-seguroi)
      endif
      gto->(dbskip())
   enddo
   ? tg
   */
   eject
   endprn(,,,,,pSubdiarios)
   if _xp>0
      endproceso(,_xp)
   endif
endif
restore screen from pan1
Return

procedure tit_salcre(fec,xModo)
conhoj=conhoj+1
if conhoj>1
   eject
endif
?? nexpande(" SALDOS DE CREDITOS "+DTOC(fec))
if xModo=="F"
   ?? nNegrita("CREDITOS EN CAR.ACT.")
else
   ?? nNegrita("CREDITOS EN LEGALES")
endif
? nnegrita(empresa)+"                                                     HOJA: "+str(conhoj,3)
? nNegrita("Fecha de emision: "+dtoc(Date()))
? Replicate('-',80)
? " Codigo                         Nombre                        Importe"
? Replicate('-',80)
return

procedure Atit_salcre(fec)
conhoj=conhoj+1
if conhoj>1
   eject
endif
?? nexpande(" SALDOS DE CREDITOS "+DTOC(fec))
? nnegrita(empresa)+"                                                     HOJA: "+str(conhoj,3)
? nNegrita("Fecha de emision: "+dtoc(Date()))
? Replicate('-',80)
? " Codigo                          Act.      Legales     Incobr.       Total"
? Replicate('-',80)
return

**********

Procedure Lis_Motivos
Local Pant:=SaveScreen(),Tot_Pagos:=Tot_Compras:=0,xPer:= {}
xCod:= 0
nRecu(5,5,7,70)
@ 6,6 Say "Codigo (-1 -> Todos):" Get xCod Picture "99" Valid xCod==-1 .or. ayudamot(xCod)
Read
If lastkey()==K_ENTER .and. Confirm('¿Confirma emision?',{'NO','SI'})=2
   xPer:= GetCAct()
   if empty(xPer)
      Error("cierres con error")
      Return
   endif
   dano:= xPer[1]
   dmes:= xPer[2]
   ddMes:= dmes+1
   ddAno:= dAno
   if ddMes>12
      ddMes:= 1
      ddAno++
   endif
   if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      Error("cierres con error")
      Return
   endif
   dCierreAct:= cierres->fecCierre
   dCierreAct:= if(myDate()>dCierreAct,dCierreAct,myDate())
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
   endif
   xMotNtx:=GetNomDbfAux('Mot',OrdBagExt())
   Select Mae_Cred
   ordSetFocus(1)
   Select Boletin
   if xcod==-1
      auxi:= "codigo"
   else
      auxi:= alltrim(str(xcod))
   endif
   Index on str(Codigo)+str(titular) To (xMotNtx) for codigo==&auxi.
   DbGoTop()
   StartPrn(,1)
   Tit_Lis_Motivos()
   While !Eof()
      If pRow()>62
         Eject
         Tit_Lis_Motivos()
      EndIf
      xPagos:= PagosTarj(Titular,dCierreAct,dCierreAnt)
      xEnSeven:=If(Moroso->(CmpReturn(rdni(Boletin->Titular),,1,.f.)),'   SI  ','   NO  ')
      xCompras:=ComprasTar(Boletin->Titular,ddmes,ddano)
      ajt:= en_ajt(boletin->titular)
      Mae_Cred->(DbSeek(Boletin->Titular+1,.f.))
      Mae_Cred->(DbSkip(-1))
      If Boletin->Titular=Mae_Cred->CodSolic.and.!Empty(Mae_Cred->CuotAdeu)
         xUltCred:=Mae_Cred->CodOp+Str(Mae_Cred->NroCred)
      Else
         xUltCred:=Space(13)
      EndIf
      ?nTarj,mot_BOLE->(cmpReturn(boletin->codigo,{|| descrip},1,.f.)),TransForm(xPagos,'@E 999,999.99'),xEnSeven,TransForm(xCompras,'@E 999,999.99'),xUltCred
      if ajt
         ?? str(caj_tarj->abogado,2),caj_tarj->cancela
      endif
      Tot_Pagos+=xPagos
      Tot_Compras+=xCompras
      DbSkip()
   EndDo
   ?Replicate('-',71)
   ?'             Totales -> '+TransForm(Tot_Pagos,'@E 999,999,999.99')+Space(5)+Transform(Tot_Compras,'@E 999,999,999.99')
  // xxxxxxxxxxxxxxxxxxx xxxxxxx 999.999,99 xxxxxxx 999.999,99 xxxxxxxxxxxxx
   Eject
   EndPrn()
   DbCloseAll()
   fErase(xMotNtx)
EndIf
Restore Screen From Pant
Return

**********

Procedure Tit_Lis_Motivos()
?nExpande('Tarjetas en boletin x motivo')
? "Emitido el ",Date(),"a la hora",time()
if xcod==-1
   ?? " Todos los motivos"
else
   ?? " El motivo",mot_BOLE->(cmpReturn(xcod,{|| descrip},1,.f.))
endif
?Replicate('-',71)
?'Tarjeta             Motivo       Pagos   Seven    Compras   Ult.Credito'
?Replicate('-',71)
Return

**********

Function No_Liq()
/* control de los importes no liquidados por extrajudi o
   por no tener intereses,gastos,saldo,descu,compras */
local ca:= select(),PrintOk
local dmes,dano
local scr:= saveScreen()
local lpt,xPer,h
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xmes:= month(myDate())
xano:= year(myDate())
nRecu(3,10,6,50)
@ 04,11 Say "Mes:" Color nGetColor(6) Get xMes  Picture "99" valid Rangos(xMes,1,12)
@ 05,11 Say "A¤o:" Color nGetColor(6) Get xAno  Picture "9999" valid Rangos(xAno,1900,2999)
Read
If LastKey()==27
   Restore Screen From Scr
   Return
EndIf
ames:= xmes-1
aano:= xano
if ames==0
   ames:= 12
   aano--
endif
StartPrn(,1)
xSaldoLiq:= 0
liquida->(dbSetorder(2))
tarjetas->(dbSetOrder(2))
tarjetas->(dbGoTop())
While tarjetas->(!Eof())
   if tarjetas->titular==tarjetas->dni
      //es un titular
      if !liquida->(dbSeek(str(tarjetas->titular)+str(xano,4)+str(xmes,2),.f.))
         // no liquidada
         if liquida->(dbSeek(str(tarjetas->titular)+str(aano,4)+str(ames,2),.f.))
            // liquidada el mes anterior
            //sumo el saldo liquidado
            xsaldoLiq+= Liquida->(Sald_Act+dSald_Act)
            ? Tarjetas->titular,tarjetas->ntarj,Liquida->(Sald_Act+dSald_Act)
         endif
      endif
   endif
   tarjetas->(dbSkip())
EndDo
?
? "Total ->",Str(xSaldoLiq,10,2)
Eject
EndPrn()
Return


***************
Function Control_Liq()
/* Para Controlar los saldos de tarjetas con la ultima liquidacion */
local ca:= select(),PrintOk
local dmes,dano
local scr:= saveScreen()
local lpt,xPer,h
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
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
nRecu(3,10,6,50)
xDeta:= "N"
@ 04,11 Say "Mes:" Color nGetColor(6) Get xMes  Picture "99" valid Rangos(xMes,1,12)
@ 05,11 Say "A¤o:" Color nGetColor(6) Get xAno  Picture "9999" valid Rangos(xAno,1900,2999)
Read
If LastKey()==27
   Restore Screen From Scr
   Return
EndIf
dmes:= xMes
dAno:= xAno
xMes--
if xMes==0
   xMes:= 12
   xAno--
Endif
xAno1:= dAno
xMes1:= dMes+1
if xMes1>12
   xMes1:=1
   xAno1++
EndIf
cam_abo->(dbSetOrder(1))
cierres->(ordSetFocus(1))
cierres->(cmpReturn(str(xano,4)+str(xmes,2),,1,.f.))
if !cierres->cerrado
   Error("periodo anterior no cerrado")
   Restore Screen From scr
   Return
endif
cierres->(dbSkip(-1))
if cierres->(!bof())
   dCierreAnt:= cierres->FECCIERRE
   dVencAnt:=   cierres->FECVENC
   cierres->(dbSkip())
else
   dCierreAnt:= ctod('')
   dVencAnt:=   ctod('')
endif
cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
if cierres->cerrado
   Error("periodo cerrado")
   Restore Screen From scr
   Return
endif
cierres->(dbSkip(-1))
if cierres->(!bof())
   dCierreAct:= cierres->FECCIERRE
   cierres->(dbSkip())
else
   dCierreAct:= ctod('')
endif
tSaldo:= 0
tDSaldo:= 0
tSaldoRes:= 0
tDSaldoRes:= 0
tComprasfut:= 0
tDComprasfut:= 0
jtSaldo:= 0
jtDSaldo:= 0
jtSaldoRes:= 0
jtDSaldoRes:= 0
jtComprasfut:= 0
jtDComprasfut:= 0
//nuse("PRI3",{"PRI3"},.T.,.T.)
StartPrn(,1)
? "Listado de Control de Cuentas Corrientes de FACIL CARD",Date(),time()
? "Periodo:",str(dmes,2)+"/"+str(dano,4)
? "----------------------------------------------------------------"
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbGotop())
While cta_Tarj->(!Eof())
   xok:= .t.
   xTitu:= cta_tarj->titular
   xDebe:= xHaber:= 0
   dxDebe:= dxHaber:= 0
   xaj:= En_ajt(xtitu,nil,tarjetas->(cmpreturn(xtitu,{|| ntarj},1,.f.)))
   if xaj
      if caj_tarj->fecha>dCierreAct
         xaj:= .f.
      endif
   endif
   if xaj
      if !empty(caj_Tarj->fec2)
         if caj_tarj->Fec2 <= dCierreAct
            xok:= .f.
         endif
      else
         if !str(caj_tarj->abogado,1)$"045"
            //ver en que fecha paso
            if cam_abo->(dbSeek(str(caj_tarj->titular),.f.))
               while cam_abo->(!eof() .and. titular==caj_tarj->titular)
                  if str(cam_abo->abogant,1)$"045" .and. !str(cam_abo->abognue,1)$"045"
                     if cam_abo->fecha <= dCierreAct
                        xok:= .f.
                     endif
                     exit
                  endif
                  cam_abo->(dbskip())
               enddo
            else
               if caj_tarj->fecabog <= dCierreAct
                  xok := .f.
               endif
            endif
         endif
      endif
   else
      //ver si no es alguien que volvio de EXJud
      if haj_tarj->(dbseek(xtitu,.f.,.t.))
         if haj_tarj->fecpase>dCierreAct
	    //es un pase de extrajudicial a activo
	    if haj_tarj->fecha<=dCierreAct
	       //esta persona paso a exjud antes de este periodo
  	       xaj:= .t.
	    endif
	 endif
      endif
   endif
   if xok
      While cta_Tarj->(!Eof() .and. titular==xTitu .and. FecMov<=dCierreAct)
         if cta_tarj->moneda=="D"
            dxDebe+=  Cta_tarj->debe
            dxHaber+= Cta_tarj->haber
         else
            xDebe+=  Cta_tarj->debe
            xHaber+= Cta_tarj->haber
         endif
         Cta_Tarj->(dbSkip())
      EndDo
      cta_tarj->(dbSeek(Str(xTitu+1,8),.t.))
      saldo_cta:= Round(xDebe-xHaber,2)
      dsaldo_cta:= Round(dxDebe-dxHaber,2)
      if xaj
         jtSaldo+= Saldo_cta
         jtDSaldo+= dSaldo_cta
      else
         tSaldo+= Saldo_cta
         tDSaldo+= dSaldo_cta
      endif
      saldo_res:= 0
      dsaldo_res:= 0
      ajusto:= .f.
      liquida->(dbSetOrder(2))
      if liquida->(dbSeek(Str(xTitu,8)+Str(dano,4)+Str(dmes,2),.f.))
         saldo_res:= liquida->sald_act
         dsaldo_res:= liquida->dsald_act
         ajusto:= .t.
         if xaj
            jtSaldoRes+= saldo_res
            jtDSaldoRes+= dsaldo_res
         else
            tSaldoRes+= saldo_res
            tDSaldoRes+= dsaldo_res
         endif
      endif
      compras_proy:= 0
      dcompras_proy:= 0
      Cup_Item->(cmpReturn(Str(xtitu,8)+Str(xano1,4)+Str(xmes1,2),,3,.t.))
      if Cup_Item->titular==xtitu
         Cup_Item->(ordSetFocus(3))
         tcontCup:= ttotImp:= 0
         dtcontCup:= dttotImp:= 0
         while Cup_Item->(!Eof() .and. titular==xtitu)
	    qok:= .f.
	    if cup_item->mesliq==0
	       qok:= .t.
	    else
	       if cup_item->(str(anoliq,4)+str(mesliq,2))>Str(dano,4)+Str(dmes,2)
	          qok:= .t.
	       endif
	    endif
	    if qok
               if left(cup_item->nroliq,2)<>"TJ"
                  if cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.)) .and. cupones->fecPres<=dCierreAct
                     if cupones->moneda=="D"
                        dttotImp+= cupones->ImpCuota
                     else
                        ttotImp+= cupones->ImpCuota
                     endif
                  endif
               else
                  if ctod(alltrim(substr(cup_item->nroliq,3)))>dCierreAct
                     if cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.)) .and. cupones->fecPres<=dCierreAct
                        if cupones->moneda=="D"
                           dttotImp+= cupones->ImpCuota
                        else
                           ttotImp+= cupones->ImpCuota
                        endif
                     endif
                  endif
               endif
	    endif
            cup_Item->(dbSkip())
         endDo
         Cup_Item->(ordSetFocus(1))
         compras_proy:= ttotimp
         dcompras_proy:= dttotimp
         if xaj
            jtComprasfut+= ttotimp
            jtDComprasfut+= dttotimp
         else
            tComprasfut+= ttotimp
            tDComprasfut+= dttotimp
         endif
      endif
      /*
      if xaj
         if pri3->(dbSeek(xtitu,.f.))
            pri3->(nrlock())
            pri3->ctrl := Saldo_Cta+dSaldo_Cta
         else
            if round(Saldo_Cta+dSaldo_Cta,2)<>0
               ? "Error",xtitu
            endif
         endif
      endif
      */
      if Abs(Round((Saldo_res+dSaldo_res)+(Compras_proy+dCompras_proy)-(Saldo_Cta+dSaldo_Cta),2))>=1
         ? "Diferencia en DNI:",Str(xTitu,8),Str(Saldo_Res,10,2),Str(Compras_Proy,10,2),Str(Saldo_Cta,10,2),Str(Saldo_res+Compras_proy-Saldo_Cta,10,2) ,;
                                             Str(dSaldo_Res,10,2),Str(dCompras_Proy,10,2),Str(dSaldo_Cta,10,2),Str(dSaldo_res+dCompras_proy-dSaldo_Cta,10,2)
      elseif Abs(Round(Saldo_res+Compras_proy-Saldo_Cta,2))>0 .and. ajusto
         //pongo un ajuste por la diferencia
         Liquida->(nRLock())
         tSaldoRes-= (Saldo_res+Compras_proy-Saldo_Cta)
         Replace Liquida->Sald_Act with Liquida->Sald_Act-(Saldo_res+Compras_proy-Saldo_Cta)
         Replace Liquida->Ajuste with Liquida->Ajuste-(Saldo_res+Compras_proy-Saldo_Cta)
         Liquida->(ndbunlock())
         Liquida->(dbCommit())
         //
      EndIf
   else
      cta_tarj->(dbSeek(Str(xTitu+1,8),.t.))
   endif
   Work()
EndDo
? "----------------------------------------------------"
? "         Totales    Pesos" //     Dolares"
? "     Activos"
? "    Liquidacion:",str(tSaldoRes,10,2) //,str(tDSaldoRes,10,2)
? "Compras Futuras:",str(tComprasfut,10,2) //,str(tDComprasfut,10,2)
? " Saldo Cta.Cte.:",str(tSaldo,10,2) //,str(tDSaldo,10,2)
? "    Diferencias:",str(tSaldoRes+tComprasfut-tSaldo,10,2) //,str(tDSaldoRes+tDComprasfut-tDSaldo,10,2)
? "     ExtraJud"
? "    Liquidacion:",str(jtSaldoRes,10,2) //,str(jtDSaldoRes,10,2)
? "Compras Futuras:",str(jtComprasfut,10,2) //,str(jtDComprasfut,10,2)
? " Saldo Cta.Cte.:",str(jtSaldo,10,2) //,str(jtDSaldo,10,2)
? "    Diferencias:",str(jtSaldoRes+jtComprasfut-jtSaldo,10,2) //,str(jtDSaldoRes+jtDComprasfut-jtDSaldo,10,2)
? "Fin del listado"
Eject
EndPrn()
Return

**********************************
* listado de morosos de blue Card
*
Function LisMoraBlue()
local scr:= saveScreen(),h,xsaldo:= tsaldo:= 0,aStru:= {},tmp,narea
While .t.
   h:= 1
   xMora:= 0
   xMensa:= "T"
   xmendesde:= myDate()
   nRecu(10,10,20,70)
   @ 11,11 Say "MORA DESDE:" get xMora Picture "99" Valid xMora>=0
   @ 12,11 Say "mensajes/promesas (SNT):" Get xmensa Picture "!" valid xmensa$"SNT"
   @ 13,11 Say "            desde:" Get xmendesde when xmensa<>"T"
   Read
   if lastKey()==27
      exit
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
   StartPrn(,1)
   SetOrientation(1)
   aAdd(aStru,{"mora","n",4,0})
   aAdd(aStru,{"titular","n",8,0})
   aAdd(aStru,{"ntarj","c",19,0})
   aAdd(aStru,{"nombre","c",30,0})
   aAdd(aStru,{"saldo","n",12,2})
   aAdd(aStru,{"pagos1","n",12,2})
   aAdd(aStru,{"pagos2","n",12,2})
   aAdd(aStru,{"pagos3","n",12,2})
   aAdd(aStru,{"resum1","n",12,2})
   aAdd(aStru,{"resum2","n",12,2})
   aAdd(aStru,{"resum3","n",12,2})
   aAdd(aStru,{"telefono","c",15,2})
   aAdd(aStru,{"telempre","c",15,2})
   tmp:= left(getnomdbfaux("sal"),8)
   dbcreate(tmp,aStru)
   nUse(tmp,{},.f.,.t.)
   nArea:= select()
   index on mora to (tmp)
   xfec1:= ncierre(myDate(),-1)
   xfec2:= ncierre(myDate(),-2)
   xfec3:= ncierre(myDate(),-3)
   mes1:= left(cmonth(incmonth(fstday(xfec1),1)),3)+"/"+right(str(year(incmonth(fstday(xfec1),1)),4),2)
   mes2:= left(cmonth(xfec1),3)+"/"+right(str(year(xfec1),4),2)
   mes3:= left(cmonth(xfec2),3)+"/"+right(str(year(xfec2),4),2)
   liquida->(dbSetOrder(2))
   cta_Tarj->(dbSetOrder(1))
   tarjetas->(dbSetOrder(2))
   tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if tarjetas->titular==tarjetas->dni .and. !En_ajt(tarjetas->titular,nil,tarjetas->ntarj)
         xmensaok:= .t.
         if xmensa$"SN"
            xtienemens:= .f.
            xtienepago:= .f.
            mensajes->(dbSetOrder(1))
            mensajes->(dbSeek(str(tarjetas->titular,8)+dtos(xmendesde),.t.))
            if mensajes->codigo==tarjetas->titular
               //tiene mensaje
               xtienemens:= .t.
            else
               //ver promesa
               promesas->(dbSetOrder(1))
               if promesas->(dbSeek(Str(tarjetas->titular,8),.f.))
                  while promesas->(!eof() .and. codigo==tarjetas->titular)
                     if promesas->fecha >= xmendesde
                        xtienemens:= .t.
                        exit
                     endif
                     promesas->(dbSkip())
                  enddo
               endif
            endif
            if xmensa=="N" .and. !xtienemens
               //veo si tiene pagos registrados en el mes
               cta_tarj->(dbSeek(str(tarjetas->titular)+dtos(xmendesde),.t.))
               while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                  if cta_tarj->codint==2 .or. cta_tarj->codint==10
                     xtienepago:= .t.
                     exit
                  endif
                  cta_tarj->(dbSkip())
               endDo
               if !xtienepago
                  aj_tarj->(dbSeek(str(tarjetas->titular)+dtos(xmendesde),.t.))
                  while aj_tarj->(!Eof() .and. titular==tarjetas->titular)
                     if aj_tarj->codint==2
                        xtienepago:= .t.
                        exit
                     endif
                     aj_tarj->(dbSkip())
                  endDo
               endif
            endif
            if xmensa=="S"
               xmensaok:= xtienemens
            else
               xmensaok:= !xtienemens .and. !xtienepago
            endif
         endif
         if xmensaok
            mMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.f.)
            if mMora>=xMora
               (nArea)->(ndbAppend())
               replace (nArea)->mora with mMora
               replace (nArea)->ntarj with tarjetas->ntarj
               replace (nArea)->titular with tarjetas->titular
               replace (nArea)->nombre with mae_cli->(cmpReturn(tarjetas->titular,{|| nombre },1,.f.))
               replace (nArea)->telefono with mae_cli->telefono
               empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
               replace (nArea)->telempre with empresas->telefono
               xSaldo:= 0
               xpagos1:= 0
               xpagos2:= 0
               xpagos3:= 0
               xresum1:= 0
               xresum2:= 0
               xresum3:= 0
               cta_tarj->(dbSeek(str(tarjetas->titular),.f.))
               while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                  xSaldo+= cta_tarj->(debe-haber)
                  if cta_tarj->codint==2 .or. cta_tarj->codint==10
                     do case
                     case Cta_Tarj->fecMov>xfec1
                        xPagos1+= Round(Cta_Tarj->(Haber-Debe),2)
                     case Cta_Tarj->fecMov>xfec2
                        xPagos2+= Round(Cta_Tarj->(Haber-Debe),2)
                     case Cta_Tarj->fecMov>xfec3
                        xPagos3+= Round(Cta_Tarj->(Haber-Debe),2)
                     endcase
                  endif
                  cta_tarj->(dbSkip())
                  work()
               endDo
               xm:= month(lstday(xfec1)+1)
               xa:= year(lstday(xfec1)+1)
               liquida->(dbSeek(STR(tarjetas->titular,8)+STR(xA,4)+STR(xM,2),.f.))
               xresum1:= liquida->(sald_act+dSald_Act)
               xm:= month(xfec1)
               xa:= year(xfec1)
               liquida->(dbSeek(STR(tarjetas->titular,8)+STR(xA,4)+STR(xM,2),.f.))
               xresum2:= liquida->(sald_act+dSald_Act)
               xm:= month(fstday(xfec1)-1)
               xa:= year(fstday(xfec1)-1)
               liquida->(dbSeek(STR(tarjetas->titular,8)+STR(xA,4)+STR(xM,2),.f.))
               xresum3:= liquida->(sald_act+dSald_Act)
               replace (nArea)->saldo with xSaldo
               replace (nArea)->pagos1 with xpagos1
               replace (nArea)->pagos2 with xpagos2
               replace (nArea)->pagos3 with xpagos3
               replace (nArea)->resum1 with xresum1
               replace (nArea)->resum2 with xresum2
               replace (nArea)->resum3 with xresum3
               tSaldo+= xSaldo
            endif
         endif
      endif
      say(str(tarjetas->titular),maxrow(),1)
      tarjetas->(dbSkip())
   endDo
   (nArea)->(dbGoTop())
   moraaux:= (nArea)->mora
   tmora:= 0
   while (narea)->(!Eof())
      if moraaux!=(nArea)->mora
         ?
         ? "total de mora ",Str(moraAux,4)," -> ",Str(tmora,12,2)
         ?
         tmora:= 0
         moraAux:= (nArea)->mora
      endif
      titu_moraT(@h)
      setcomp(.t.)
      ? Str((nArea)->Mora,4),(nArea)->ntarj,(nArea)->nombre,(narea)->telefono,(narea)->telempre,(nArea)->saldo,""
      ?? Str((narea)->resum1,8,2),""
      ?? Str((narea)->pagos1,8,2),""
      ?? Str((narea)->resum2,8,2),""
      ?? Str((narea)->pagos2,8,2),""
      ?? Str((narea)->resum3,8,2),""
      ?? Str((narea)->pagos3,8,2),""
      setcomp(.f.)
      if xmensa=="S"
         if mensajes->(cmpreturn(Str((narea)->titular,8),,1,.f.))
            mensajes->(dbSetOrder(1))
            mensajes->(dbSeek(str((narea)->titular,8)+dtos(xmendesde),.t.))
            while mensajes->(!eof() .and. codigo==(narea)->titular)
               smb:= ""
               fm:= mensajes->fecha
               while mensajes->(!eof() .and. codigo==(narea)->titular .and. fm==mensajes->fecha)
                  smb:= alltrim(mensajes->mensaje)+" "+smb
                  mensajes->(dbSkip())
               enddo
               titu_moraT(@h)
               SetComp(.t.)
               ? "  +---",fm,smb
               SetComp(.f.)
            enddo
         endif
         promesas->(dbSetOrder(1))
         if promesas->(dbSeek(Str((narea)->titular,8),.f.))
            while promesas->(!eof() .and. codigo==(narea)->titular)
               if promesas->fecha >= xmendesde
                  titu_moraT(@h)
                  SetComp(.t.)
                  if promesas->(empty(recibo))
                     ? "  +--- PROMETIO VENIR EL "+DTOC(promesas->FECPAGO)
                  else
                     ? "  +--- PROMESA CUMPLIDA EL "+DTOC(promesas->FECRECIBO)
                  endif
                  SetComp(.f.)
               endif
               promesas->(dbSkip())
            enddo
         endif
      endif
      setcomp(.t.)
      ? "----------------------------------------------------------------------------------------------------------------------------------------------------------"
      setcomp(.f.)
      tmora+= (nArea)->saldo
      (nArea)->(dbSkip())
   enddo
   ?
   ? "total de mora ",Str(moraAux,4)," -> ",Str(tmora,12,2)
   ?
   ? "total general        -> ",Str(tSaldo,12,2)
   eject
   EndPrn()
   (nArea)->(nuse())
   fErase(tmp+".dbf")
   fErase(tmp+".ntx")
EndDo
Restore Screen From Scr
Return

Function titu_moraT(h)
if h==1 .or. (prow()>40 .and. !PrDev())
   if h>1
      eject
   endif
   ? nExpande("LISTADO DE TARJETAS EN MORA (TARJETAS EN CAR.ACT.)")
   do case
   case xmensa=="S"
      ? "Con Mensajes/Promesas desde:",xmendesde
   case xmensa=="N"
      ? "Sin Mensajes/Promesas desde:",xmendesde
   case xmensa=="T"
      ?
   endcase
   ? nNegrita("DESDE MORA:"+Str(xMora,2)+"       Hoja:"+Str(h,3))
   ? nNegrita("FECHA DE EMISION:"+DTOC(Date())+" - "+Time())
   setcomp(.t.)
   ? "----------------------------------------------------------------------------------------------------------------------------------------------------------"
   ? "Mora Tarjeta             Titular                        Telefono        Tel.Trabajo     Saldo C.Cte.  "+mes1+"   Pagos    "+mes2+"   Pagos    "+mes3+"   Pagos  "
   ? "----------------------------------------------------------------------------------------------------------------------------------------------------------"
   setcomp(.f.)
   h++
endif
Return

Function LisJMoraBlue()
local scr:= saveScreen(),h,xsaldo:= tsaldo:= 0,aStru:= {},tmp,narea,xinco:= " "
Local xmodo:=" ",dCierreAct,dCierreAnt,dCierreNext
h:= 1
nRecu(5,5,10,50)
@ 6,6 Say "[A]BOGADO/[E]X.JUD.:" get xmodo Picture "!" valid xmodo$"AE"
@ 7,6 Say "INCLUYE INCOBRABLES:" get xinco Picture "!" valid xinco$"SN"
Read
if lastkey()==27
   restore Screen From Scr
   Return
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
StartPrn(,1)
aAdd(aStru,{"mora","n",4,0})
aAdd(aStru,{"abogado","n",3,0})
aAdd(aStru,{"titular","n",8,0})
aAdd(aStru,{"ntarj","c",19,0})
aAdd(aStru,{"nombre","c",30,0})
aAdd(aStru,{"telefono","c",15,0})
aAdd(aStru,{"telempre","c",15,0})
aAdd(aStru,{"saldo","n",10,2})
aAdd(aStru,{"fultpago","d",8,0})
aAdd(aStru,{"montopag","N",10,2})
tmp:= left(getnomdbfaux("sal"),8)
dbcreate(tmp,aStru)
nUse(tmp,{},.f.,.t.)
nArea:= select()
index on str(abogado)+Str(mora) to (tmp)
aj_Tarj->(dbSetOrder(1))
caj_Tarj->(dbSetOrder(1))
tarjetas->(dbSetOrder(2))
Caj_tarj->(dbGoTop())
While Caj_Tarj->(!Eof())
   ok:= empty(caj_tarj->cancela)
   if ok .and. xinco=="N"
      ok:= empty(caj_tarj->fec3)
   endif
   if ok
      if xmodo=="A"
         ok:= !str(caj_tarj->abogado,1)$"045"
      else
         ok:= str(caj_tarj->abogado,1)$"045"
      endif
   endif
   if ok
      tarjetas->(dbSeek(caj_tarj->titular,.f.))
      if str(caj_tarj->abogado,1)$"04"
         mMora:= GetMoraTarj(caj_tarj->titular,dCierreNext,dCierreAct)
      else
         mMora:= GetJMoraTarj(caj_tarj->titular)
      endif
      (nArea)->(ndbAppend())
      replace (nArea)->mora with mMora
      replace (nArea)->ntarj with tarjetas->ntarj
      replace (nArea)->titular with caj_tarj->titular
      replace (nArea)->nombre with mae_cli->(cmpReturn(caj_tarj->titular,{|| nombre },1,.f.))
      replace (nArea)->telefono with mae_cli->telefono
      empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      replace (nArea)->telempre with empresas->telefono
      xSaldo:= 0
      fup:= ctod('')
      mup:= 0
      if str(caj_tarj->abogado,1)$"04"
         cta_tarj->(dbSetOrder(1))
         cta_tarj->(dbSeek(str(caj_tarj->titular),.f.))
         while cta_tarj->(!Eof() .and. titular==caj_tarj->titular)
            if cta_tarj->codint==2 .or. cta_tarj->codint==10
               if Cta_Tarj->fecMov>fup
                  fup:= Cta_Tarj->fecMov
                  mup:= 0
               endif
               mup+= Round(Cta_Tarj->(Haber-Debe),2)
            endif
            xSaldo+= cta_tarj->(debe-haber)
            cta_tarj->(dbSkip())
            work()
         endDo
      else
         aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
         while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
            if aj_tarj->codint==2
               if aj_Tarj->fecmov>fup
                  fup:= aj_Tarj->fecmov
                  mup:= 0
               endif
               mup+= Round(aj_Tarj->(Haber-Debe),2)
            endif
            xSaldo+= aj_tarj->(debe-haber)
            aj_tarj->(dbSkip())
            work()
         endDo
      endif
      replace (nArea)->saldo with xSaldo
      replace (nArea)->fultpago with fup
      replace (nArea)->montopag with mup
      replace (nArea)->Abogado with if(caj_Tarj->Abogado==0,4,caj_tarj->abogado)
      tSaldo+= xSaldo
   endif
   say(str(caj_tarj->titular),maxrow(),1)
   caj_tarj->(dbSkip())
endDo
(nArea)->(dbGoTop())
moraaux:= (nArea)->(str(abogado)+Str(mora))
aboaux:= (nArea)->Abogado
moraux:= (nArea)->Mora
tmora:= 0
tabo:= 0
while (narea)->(!Eof())
   if moraaux!=(nArea)->(str(abogado)+Str(mora))
      ?
      ? "total de mora ",Str(morAux,4)," -> ",Str(tmora,12,2)
      ?
      if aboAux!=(nArea)->Abogado
         ?
         ? "total de abogado ",abogado->(cmpReturn(aboAux,{|| left(nombre,10) },1,.f.))," -> ",Str(tabo,12,2)
         ?
         tabo:=0
      endif
      tmora:= 0
      moraaux:= (nArea)->(str(abogado)+Str(mora))
      moraux:= (nArea)->Mora
      aboaux:= (nArea)->Abogado
   endif
   titu_jmoraT(@h)
   setcomp(.t.)
   ? abogado->(cmpReturn((nArea)->Abogado,{|| left(nombre,10) },1,.f.)),Str((nArea)->Mora,4),(nArea)->ntarj,(nArea)->nombre,(narea)->telefono,(narea)->telempre,(nArea)->saldo,(narea)->fultpago,(narea)->montopag
   setcomp(.f.)
   tmora+= (nArea)->saldo
   tabo+= (nArea)->saldo
   (nArea)->(dbSkip())
enddo
?
? "total de mora ",Str(morAux,4)," -> ",Str(tmora,12,2)
?
?
? "total de abogado ",abogado->(cmpReturn(aboAux,{|| left(nombre,10) },1,.f.))," -> ",Str(tabo,12,2)
?
? "total general        -> ",Str(tSaldo,12,2)
eject
EndPrn()
(nArea)->(nuse())
fErase(tmp+".dbf")
fErase(tmp+".ntx")
Restore Screen From Scr
Return

Function titu_jmoraT(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande("LISTADO DE TARJETAS EN MORA (TARJETAS EN LEGALES/EXTRAJUDI)")
   ?
   ? nNegrita("                                          Hoja:"+Str(h,3))
   ? nNegrita("FECHA DE EMISION:"+DTOC(Date()))
   SetComp(.t.)
   ? "----------------------------------------------------------------------------------------------------------------------------------"
   ? "ABOGADO    MORA TARJETA              NOMBRE                         TELEFONO        TELEF.EMPLEO         SALDO F.U.PAGO MONTO PAGO"
   ? "----------------------------------------------------------------------------------------------------------------------------------"
   SetComp(.f.)
//    1234567890 1234 12345678901234567890 123456789012345678901234567890 123456789012345 123451234567890 1234567890 12345678 1234567890
   h++
endif
Return

