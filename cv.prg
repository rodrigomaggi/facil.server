procedure citiventas()
local xdesde:= fstday(fstday(date())-1)
local xhasta:= fstday(date())-1
local xPeriodo:= substr(dtoc(xdesde),4)
local aAlic:= ''
local aVent:= ''
local aXLS:= ''
local t:= chr(9)
ifnil(@xmodo,.t.)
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

	aXLS+= dtos(librovta->fecha)+t+strzero(xtipo,3)+t+strzero(xpunto,5)+t+strzero(xcompr,8)+t+strzero(xcompr,8)+t+str(xtipodoc,2)+t+strzero(val(librovta->cuit),20)+t+;
		Librovta->(Padr(caracterespecial(Alltrim(Nombre)),30))+t+;
		str((_exento+_neto+_iva),15,2)+t+;
		str(_exento,15,2)+t+;
		str(_neto,15,2)+t+;
		str(_iva,15,2)+lf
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

    if file('/srv/iva/alic'+xarch+'.txt') .and. file('/srv/iva/vent'+xarch+'.txt') .and. file('/srv/iva/xls'+xarch+'.csv')

	__run('chmod 777 /srv/iva/alic'+xarch+'.txt')
	__run('chmod 777 /srv/iva/vent'+xarch+'.txt')
	__run('chmod 777 /srv/iva/xls'+xarch+'.csv')

	//__run('php -f /var/www/phpmailer/mailciti.php '+alltrim(str(tExento,15,2))+' '+alltrim(str(tNeto,15,2))+' '+alltrim(str(tIva,15,2))+' '+xarch+' '+alltrim(str(aExento,15,2))+' '+alltrim(str(aNeto,15,2))+' '+alltrim(str(aIva,15,2))+' '+alltrim(str(iExento,15,2))+' '+alltrim(str(iNeto,15,2))+' '+alltrim(str(iIva,15,2)))

	error("Mail Citi Ventas enviado a Estudio Contable")
    else
	Error("No existen los archivos")
    endif


enddo
return
