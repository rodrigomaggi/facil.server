#include "print.ch"
#include "inkey.ch"

function ctrldeudas()
	xdesde:= ctod("22/12/2021")-90
	xhasta:= ctod("22/12/2021")
	select descauto
	set filter to fecalta>=xdesde .and. fecalta<=xhasta
	dbgotop()
	aCred:= {}
	while !eof()
		xpos:= ascan(aCred,{|x| x[1]==codop .and. x[2]==nrocred })
		if xpos==0
			aAdd(aCred,{codop,nrocred,importe,fecalta,"M"})
		else
			aCred[xpos,3]:=importe
			aCred[xpos,4]:=fecalta
		endif
		dbskip()
	enddo
	select mmmm
	dbgotop()
	while !eof()
		xpos:= ascan(aCred,{|x| x[1]==codop .and. x[2]==nrocred })
		if xpos==0
			aAdd(aCred,{codop,nrocred,monto,fechamens,"E"})
		else
			if aCred[xpos,4] < fechamens
				aCred[xpos,3]:= monto
				aCred[xpos,4]:=fechamens
				aCred[xpos,5]:="E"
			endif
		endif
		dbskip()
	enddo
	startprn()
	? date(),"SOBRE 90 DIAS ATRAS",xdesde,xhasta
	? "CREDITO            DEUDA CALCULADA   DEUDA INFORMADA FECHA"
	for x:= 1 to len(aCred)
		mae_cred->(cmpreturn(aCred[x,1]+str(aCred[x,2],10),,3,.f.))
		Cod:= mae_cred->codop
		cre:= mae_cred->nrocred
		Mae_Oper->(cmpReturn(cod,,1,.f.))
		if en_AJC(cod,cre) .and. empty(caj_cred->cancela)
			nnPagos:= nnGastos:= nnDeudaIni:= 0
			xda:= 0
			xfda:= ctod("")
			xuda:= ""
			xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
			if empty(xfda)
				xfda:= aCred[x,4]
				xda:= aCred[x,3]
			endif
			if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
				? cod,str(cre),str(nnDeudaIni+nnGastos+xPuniJ-nnPagos,15,2),str(xda,15,2),xfda
				?? "",aCred[x,5]
			endif
		endif
	endfor
	eject
	endprn()
return

function ayu_depositos(xdni,_monto,_bco)
local ca:= select()
local rta:= .f.

select auto_bco
set filter to empty(completado) .and. dni<>0 .and. !empty(autorizado)
dbgotop()
if !eof()
	if Ayuda2("  DNI   |APELIDO Y NOMBR|BCO|     IMPORTE|       SALDO","STR(DNI)+'³'+NOMB()+'|'+BCO+'|'+STR(IMPORTE,12,2)+'|'+STR(IMPORTE-TOMADO,12,2)",,"AUTO_BCO",{{"DNI:",2}})
		xdni:= auto_bco->dni
		_UltDni:= auto_bco->dni
		_monto:= importe-tomado
		_bco:= bco
	endif
endif
select auto_bco
set filter to

select (ca)

if xdni == -1
	xdni:= 0
endif

return rta

function planilla_depositos()
local scr:= savescreen()
xfecha:= date()
if !n_Login()
   Return
endif
while .t.
	nrecu(5,5,10,70)
	@ 6,6 Say "Fecha:" Get xFecha valid !empty(xfecha)
	read
	if lastkey()==27
		exit
	endif
	tError:= 0
	t810:= 0
	t840:= 0
	t870:= 0
	startprn()
	? "Planilla de Depositos y Transferencias        Fecha:",xfecha
	? "--------------------------------------------------------------------------------------"
	? "RECIBO         BANCO       IMPORTE REFERENCIA"
	imp_bco->(dbsetorder(3)) //dtos(fecha)+recibo
	imp_bco->(dbseek(dtos(xFecha),.f.))
	while imp_bco->(!eof() .and. fecha==xfecha)
		if empty(imp_bco->anulado)
			if auto_bco->(cmpreturn(imp_bco->autobco_id,,1,.f.))
				xbco:= auto_bco->bco
				? imp_bco->recibo,auto_bco->bco,imp_bco->importe,nomb(),n_whoami(imp_bco->userid)
				if xbco=="810"
					t810+= imp_bco->importe
				endif
				if xbco=="840"
					t840+= imp_bco->importe
				endif
				if xbco=="870"
					t870+= imp_bco->importe
				endif
			else
				? imp_bco->recibo,"ERROR",imp_bco->importe,n_whoami(imp_bco->userid)
				tError+= imp_bco->importe
			endif
		endif
		imp_bco->(dbskip())
	enddo
	? "-----------------------------------------------------------------------"
	? "Total Banco Macro:",str(t810,15,2)
	? "Total Banco Roela:",str(t840,15,2)
	? "Total MercadoPago:",str(t870,15,2)
	if tError<>0
		? "Total con Error..:",str(tError,15,2)
	endif
	imp_bco->(dbsetorder(1)) //autobco_id
	select auto_bco
	set filter to bco=="810" .and. empty(completado)
	dbgotop()
	if !eof()
		? "-----------------------------------------------------------------------"
		? "Pendientes Macro"
		? " Transf.         Importe Nombre          Autorizado Ref"
		while !eof()
			? fec_transf,importe,nomb(),v_autorizar(),alltrim(alltrim(ref)+" "+alltrim(conc)+" "+alltrim(obs))
			if imp_bco->(dbseek(auto_bco->id,.f.))
				while imp_bco->(!eof() .and. autobco_id==auto_bco->id)
					if empty(imp_bco->anulado)
						? "   \--->",imp_bco->recibo,imp_bco->importe,n_whoami(imp_bco->userid)
					endif
					imp_bco->(dbskip())
				enddo
				? "             Saldo pendiente:",str(importe-tomado,15,2)
			endif
			dbskip()
		enddo
	endif
	set filter to bco=="840" .and. empty(completado)
	dbgotop()
	if !eof()
		? "-----------------------------------------------------------------------"
		? "Pendientes Roela"
		? " Transf.         Importe Nombre          Autorizado Ref"
		while !eof()
			? fec_transf,importe,nomb(),v_autorizar(),alltrim(alltrim(ref)+" "+alltrim(conc)+" "+alltrim(obs))
			if imp_bco->(dbseek(auto_bco->id,.f.))
				while imp_bco->(!eof() .and. autobco_id==auto_bco->id)
					if empty(imp_bco->anulado)
						? "   \--->",imp_bco->recibo,imp_bco->importe,n_whoami(imp_bco->userid)
					endif
					imp_bco->(dbskip())
				enddo
				? "             Saldo pendiente:",str(importe-tomado,15,2)
			endif
			dbskip()
		enddo
	endif
	set filter to bco=="870" .and. empty(completado)
	dbgotop()
	if !eof()
		? "-----------------------------------------------------------------------"
		? "Pendientes MercadoPago"
		? " Transf.         Importe Nombre          Autorizado Ref"
		while !eof()
			? fec_transf,importe,nomb(),v_autorizar(),alltrim(alltrim(ref)+" "+alltrim(conc)+" "+alltrim(obs))
			if imp_bco->(dbseek(auto_bco->id,.f.))
				while imp_bco->(!eof() .and. autobco_id==auto_bco->id)
					if empty(imp_bco->anulado)
						? "   \--->",imp_bco->recibo,imp_bco->importe,n_whoami(imp_bco->userid)
					endif
					imp_bco->(dbskip())
				enddo
				? "             Saldo pendiente:",str(importe-tomado,15,2)
			endif
			dbskip()
		enddo
	endif
	set filter to
	if n_whoami()$"^RODRIGO^MATILDE^"
		select auto_bco
		set filter to !empty(baja_user) .and. completado==xfecha
		dbgotop()
		if !eof()
			? "-----------------------------------------------------------------------"
			? "Bajas"
			? "Bco  Transf.         Importe Nombre          Autorizado Ref"
			while !eof()
				? bco,fec_transf,importe,nomb(),v_autorizar(),
				?? " Motivo:",alltrim(bajapor),n_whoami(baja_user)
				?? "",alltrim(alltrim(ref)+" "+alltrim(conc)+" "+alltrim(obs))
				dbskip()
			enddo
		endif
		set filter to
	endif
	eject
	endprn()
enddo
restore screen from scr
return

function grilla_depositos()
Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif

if Autorizado("EXTRASUP") .or. alltrim(n_whoami())=="CESAR"
	_superv:= .t.
else
	_superv:= .f.
endif

xformapago:= confirm("Banco:",{"Macro","Roela","M.P."})
if xformapago==0
	return
endif
if _superv
	_soloautorizar:= confirm("Solo autorizar",{"Si","No"})==1
else
	_soloautorizar:= .f.
endif
select auto_bco
if xformapago==1
	set filter to bco=="810" .and. empty(completado)
else
	if xformapago==2
		set filter to bco=="840" .and. empty(completado)
	else
		set filter to bco=="870" .and. empty(completado)
	endif
endif

aAdd(aDatos,{"ID","V","ID" ,"999999",".T.",".T.",Nil   })
aAdd(aDatos,{"FEC.TRANSF","M","FEC_TRANSF" ,"","wauto()",".T.",Nil   })
aAdd(aDatos,{"DNI","M","DNI" ,"99999999999","wauto()","vdni()",Nil   })
aAdd(aDatos,{"ABOG","M","ABOG" ,"9999","wauto()","vabo()",Nil   })
aAdd(aDatos,{"NOMB","V","nomb()" ,"@!",".T.",".T.",Nil   })
aAdd(aDatos,{"IMPORTE","M","IMPORTE" ,"999999999999.99","wimporte()","vimporte()",Nil   })
if _superv
	aAdd(aDatos,{"AUTORIZAR","F","fautorizar()" ,"@!","wautorizar()",".T.",Nil   })
else
	aAdd(aDatos,{"AUTORIZADO","V","v_autorizar()" ,"@!",".T.",".T.",Nil   })
endif
if _superv
	aAdd(aDatos,{"TOMADO","F","fcancelar()" ,"@!","wcancelar()",".T.",Nil   })
else
	aAdd(aDatos,{"TOMADO","V","TOMADO" ,"9999999.99",".T.",".T.",Nil   })
endif
aAdd(aDatos,{"REF","M","REF" ,"@!",".T.",".T.",Nil   })
aAdd(aDatos,{"CONC","M","CONC" ,"@!",".T.",".T.",Nil   })
aAdd(aDatos,{"OBS","M","OBS" ,"@!",".T.",".T.",Nil   })

aAdd(aIndices,{"ID:",1,'',.f.,.f.})
aAdd(aIndices,{"DNI+FECHA:",2,'',.f.,.f.})

auto_bco->(abmTabla(,,,,aDatos,2,{|| .f.},aIndices,{|oB| Alta_Depo(oB)}))

select auto_bco
set filter to

return

function v_autorizar()
if !empty(autorizado) .and. !empty(dni+abog)
	return "OK "+left(n_whoami(autorizado)+space(6),6)
else
	return "   "+left(n_whoami(autorizado)+space(6),6)
endif

function fcancelar()
Return str(Tomado)
	
function wcancelar()
	local xop
	if !n_WhoAmI()$"^MATILDE^RODRIGO^"
		Error("NO AUTORIZADO")
		Return .f.
	endif
	if auto_bco->tomado>0 .and. auto_bco->tomado<auto_bco->importe .and. auto_bco->(dni+abog)<>0
		_auxop:= confirm("Saldo Pendiente "+alltrim(str(auto_bco->(importe-tomado))),{"Dejar Pendiente","Tomar"})
		if _auxop==2
			saldo_pend:= auto_bco->(importe-tomado)

			if auto_bco->abog<>0
				_aju:= left(abogado->(cmpreturn(auto_bco->abog,{|| nombre },1,.f.)),8)
			else
				_aju= str(auto_bco->dni,8)
			endif
			
			xformapago:= 4 //roela
			if auto_bco->bco=="810"
				xformapago:= 3 //macro
			endif
			if auto_bco->bco=="870"
				xformapago:= 5 //mp
			endif
			grabarbanco(xformapago, "AJ"+_aju, auto_bco->dni, saldo_pend, auto_bco->abog)

			xid:= ActRecurso(42)
			movcaja->(ndbAppend())
			movcaja->ID         := xid
			movcaja->CAJA       := 1
			movcaja->TIPOGAS    := 423 
			movcaja->FECHA      := myDate()
			movcaja->HORA       := time()
			movcaja->INGEGR     := "I"
			movcaja->NROCOMP    := "AJ"+_aju
			movcaja->DESCRIP    := "AJ"+_aju
			movcaja->MONTO      := saldo_pend
			movcaja->pesos := saldo_pend
			movcaja->dolar := 0
			movcaja->bonos := 0
			movcaja->lecop := 0
			movcaja->userid:= n_userid()
			movcaja->(dbunlock())
			movcaja->(dbcommit())
		endif
	else
		if auto_bco->tomado==0 .and. auto_bco->importe>0 .and. auto_bco->(dni+abog)<>0
			_auxop:= confirm("Seleccione",{"Dejar Pendiente","Dar de baja"})
			if _auxop==2
				xBaja:= space(40)
				nRecu(4,4,6,80)
				@ 5,5 Say "Motivo de la baja" Get xBaja Picture "@!" valid !empty(xBaja)
				read
				if lastkey()==13
					auto_bco->(nrlock())
					auto_bco->completado:= mydate()
					auto_bco->bajapor:= alltrim(xBaja)
					auto_bco->baja_user:= n_userid()
					auto_bco->(dbunlock())
					auto_bco->(dbcommit())
					Error("Movimiento dado de baja")
				endif
			endif
		endif
	endif

	return .f.
	

function fautorizar()
if empty(autorizado)
	return space(9)
else
	if !empty(dni+abog)
		return "OK "+left(n_whoami(autorizado)+space(6),6)
	else
		return "   "+left(n_whoami(autorizado)+space(6),6)
	endif
endif

function wautorizar()
local xop
if empty(auto_bco->autorizado)
	if n_whoami()$"^MATILDE^RODRIGO^"
		xop:= confirm("Autoriza este deposito",{"No","Si","Eliminar","Dar de Baja"})
	else
		xop:= confirm("Autoriza este deposito",{"No","Si","Eliminar"})
	endif
	if xop==2
		auto_bco->(nrlock())
		auto_bco->autorizado:= n_userid()
		auto_bco->fec_auto:= mydate()
		auto_bco->hora_auto:= time()
		auto_bco->(dbunlock())
		auto_bco->(dbcommit())
	endif
	if xop==3
		auto_bco->(nrlock())
		auto_bco->(dbdelete())
		auto_bco->(dbunlock())
		auto_bco->(dbcommit())
	endif
	if xop==4
		xBaja:= space(40)
		nRecu(4,4,6,80)
		@ 5,5 Say "Motivo de la baja" Get xBaja Picture "@!" valid !empty(xBaja)
		read
		if lastkey()==13
			auto_bco->(nrlock())
			auto_bco->autorizado:= n_userid()
			auto_bco->fec_auto:= mydate()
			auto_bco->hora_auto:= time()
			auto_bco->completado:= mydate()
			auto_bco->bajapor:= alltrim(xBaja)
			auto_bco->baja_user:= n_userid()
			auto_bco->(dbunlock())
			auto_bco->(dbcommit())
			Error("Movimiento dado de baja")
		endif
	endif
else
	if auto_bco->tomado==0
		if confirm("Anula Autorizacion",{"No","Si"})==2
			auto_bco->(nrlock())
			auto_bco->autorizado:= ""
			auto_bco->fec_auto:= ctod("")
			auto_bco->hora_auto:= ""
			auto_bco->(dbunlock())
			auto_bco->(dbcommit())
		endif
	endif
endif
return .f.

function vdni()
local rta:= .f.
local xdni:= auto_bco->dni
if AyuCli(@xdni)
	rta:= .t.
	auto_bco->(nrlock())
	auto_bco->dni:= xdni
	if xdni<>0
		auto_bco->abog:= 0
	endif
	auto_bco->(dbunlock())
	auto_bco->(dbcommit())
else
	rta:= _superv
endif
return rta

function vabo()
local rta:= .f.
if auto_bco->abog>0
	rta:= .t.
	auto_bco->(nrlock())
	auto_bco->dni:= 0
	auto_bco->(dbunlock())
	auto_bco->(dbcommit())
else
	rta:= _superv
endif
return rta

function nomb()
if auto_bco->abog>0
	abogado->(cmpreturn(auto_bco->abog))
	return left(abogado->nombre,15)
else
	mae_cli->(cmpreturn(auto_bco->dni))
	return left(mae_cli->nombre,15)
endif

function vimporte()
local rta:= .f.
if auto_bco->importe<=0
	rta:= .f.
else
	if auto_bco->importe>=auto_bco->tomado
		rta:= .t.
		if auto_bco->importe==auto_bco->tomado .and. auto_bco->tomado>0
			//poner que esta completado
			auto_bco->(nrlock())
			auto_bco->completado:= mydate()
			//aqui hay que hacer el asiento de pase de 940 a banco
			if auto_bco->interno==0
				//mover de la 940 al banco auto_bco->bco
				if auto_bco->abog>0
					abogado->(cmpreturn(auto_bco->abog))
					__nota:= "DEP.EF. "+left(abogado->nombre,8)+" AJUSTE"
				else
					__nota:= "DEP.EF. "+str(auto_bco->dni,8)+" AJUSTE"
				endif
				xint:= asiTempoBco(__nota,auto_bco->bco,mydate(),auto_bco->importe)
				auto_bco->interno := xint
			endif
			auto_bco->(dbunlock())
			auto_bco->(dbcommit())
		endif
	endif
endif
return rta

function wauto()
local rta:= .t.
if empty(auto_bco->autorizado)
	if auto_bco->userid==n_userid()
		rta:= .t.
	endif
else
	rta:= _superv
endif
return rta

function wimporte()
loca rta:= .f.
if auto_bco->importe==0
	rta:= .t.
else
	if empty(auto_bco->autorizado)
		//si no esta aun autorizado
		//puedo editar el importe y si soy el que lo cargo
		if auto_bco->userid==n_userid()
			rta:= .t.
		else
			error("Lo tiene que modificar",n_whoami(auto_bco->userid))
		endif
	else
		rta:= _superv
	endif
endif
return rta

function getbco(b)
do case
case b=="810"
	return "MACRO"
case b=="840"
	return "ROELA"
case b=="870"
	return "M.P."
end case
return "     "

function alta_depo(oB)
local scr:=SaveScreen()
local alta
local ximporte:= 0
local xabo:= 0
local xdni:= 0
local xFec_transf:= ctod("")
local rn
local rraux
local rraux2
local auxbco:= ""
local xauto:= " "
if xformapago==1
	auxbco:= "810"
else
	if xformapago==2
		auxbco:= "840"
	else
		auxbco:= "870"
	endif
endif

nRecu(5,5,11,70)
if !_soloautorizar
	@ 6,6 Say "Abogado:" Get xAbo Picture "9999" valid {|| rta:= xabo>=0, say(if(rta,abogado->(cmpreturn(xabo,{|| nombre},1,.f.)),space(30)),6,25),rta}
	@ 7,6 Say "DNI" Get xDni  when xabo==0 Valid {|| rta:= AyuCli(@xdni), Say(if(rta,mae_cli->nombre,space(30)),7,25),rta .or. _superv} Picture "99999999"
else
	xabo:= 0
	xdni:= 0
endif
@ 8,6 Say "Importe:" Get ximporte Picture "999999999999.99" valid xImporte>0
if !_soloautorizar
	@ 9,6 Say "Fecha Transf:" Get xFec_transf valid xFec_transf<=mydate() .and. xFec_transf>=myDate()-30
else
	xFec_transf:= mydate()
endif
if _superv
	xAuto:= "S"
	if !_soloautorizar
		@ 10,6 Say "Autorizar:" Get xAuto Picture "!" valid xAuto$"SN" when {|| _rta:= xabo+xdni<>0, xauto:= if(_rta,xauto,"S"), _rta}
	endif
else
	xAuto:= "N"
endif
read
if lastkey()==13
	//controlar si ya hay otro deposito para ese banco... con ese importe y en esa fecha
	select auto_bco
	rraux:= 0
	rraux2:= 0
	rraux3:= 0
	rraux4:= 0
	rn:= recno()
	set filter to importe==ximporte .and. fec_transf>=xFec_transf-1 .and. fec_transf<=xFec_transf+4
	aStr:= {"  Fecha |  Hora  |Banco|Cliente/Abogado|Autoriz|Cargado|Fec.Tran|  Imputado"}
		//   12/12/12 12:12:12 macro 123456789012345 a:12345 c:12345|12/12/12 1234567890
	dbgotop()
	while !eof()
		aAdd(aStr,dtoc(fecha)+"|"+hora+"|"+getbco(bco)+"|"+nomb()+"|"+left(n_whoami(autorizado)+space(7),7)+"|"+left(n_whoami(userid)+space(7),7)+"|"+dtoc(fec_transf)+"|"+str(tomado,10,2))
		//si ya esta cargado un deposito y coincide banco e importe y esta autorizado y no esta
		//asignado a nadie... debo asignar el dni o abogado a este deposito
		if (xdni<>0 .or. xabo<>0) .and. (dni==0 .and. abog==0 .and. !empty(autorizado) .and. bco==auxbco) .and. rraux==0 .and. tomado==0 .and. empty(completado)
			rraux:= recno()
		endif
		//si estoy cargando autorizaciones y encuentro algo sin autorizar
		if _superv .and. xauto=="S" .and. empty(autorizado) .and. tomado==0 .and. empty(completado) .and. bco==auxbco
			if xdni<>0 .or. xabo<>0
				if (dni==xdni .or. abog==xabo)
					if rraux2==0
						rraux2:= recno() //dni o abog coincide
					endif
				else
					if (dni==0 .and. abog==0)
						if rraux3==0
							rraux3:= recno() //dni o abog sin asignar
						endif
					endif
				endif
			else
				if rraux4==0
					rraux4:= recno()
				endif
			endif
		endif
		dbskip()
	enddo
	if xformapago==1
		set filter to bco=="810" .and. empty(completado)
	else
		if xformapago==2
			set filter to bco=="840" .and. empty(completado)
		else
			set filter to bco=="870" .and. empty(completado)
		endif
	endif
	dbgoto(rn)
	if rraux>0 .or. rraux2>0 .or. rraux3>0 .or. rraux4>0
		if rraux>0
			//esta para asignar el dni a un deposito autorizado
			auto_bco->(dbgoto(rraux))
			auto_bco->(nrlock())
			auto_bco->userid:= n_userid()
			if xabo>0
				auto_bco->abog:= xabo
			else
				auto_bco->dni:= xdni
			endif
			auto_bco->(dbunlock())
			auto_bco->(dbcommit())
			Error("Se autoriza este deposito a nombre de",nomb(),"Se debe proceder a confeccionar el recibo")
			alta:= .f.
		endif
		if rraux2>0
			//solo autorizar
			auto_bco->(dbgoto(rraux2))
			auto_bco->(nrlock())
			auto_bco->autorizado:= n_userid()
			auto_bco->fec_auto:= mydate()
			auto_bco->hora_auto:= time()
			auto_bco->(dbunlock())
			auto_bco->(dbcommit())
			Error("Se autoriza este deposito a nombre de",nomb(),"Se debe proceder a confeccionar el recibo")
			alta:= .f.
		else
			if rraux3>0
				//autorizar y asignar dni o abog
				auto_bco->(dbgoto(rraux3))
				auto_bco->(nrlock())
				if xabo>0
					auto_bco->abog:= xabo
				else
					auto_bco->dni:= xdni
				endif
				auto_bco->autorizado:= n_userid()
				auto_bco->fec_auto:= mydate()
				auto_bco->hora_auto:= time()
				auto_bco->(dbunlock())
				auto_bco->(dbcommit())
				Error("Se autoriza este deposito a nombre de",nomb(),"Se debe proceder a confeccionar el recibo")
				alta:= .f.
			else
				if rraux4>0
					//autorizar
					auto_bco->(dbgoto(rraux4))
					auto_bco->(nrlock())
					auto_bco->autorizado:= n_userid()
					auto_bco->fec_auto:= mydate()
					auto_bco->hora_auto:= time()
					auto_bco->(dbunlock())
					auto_bco->(dbcommit())
					Error("Se autorizo el Deposito","Aun no se sabe de quien es")
					alta:= .f.
				endif
			endif
		endif
	else
		if len(astr)>1
			confirm("Dep. ya cargado, verifique",astr,11,5,"M")
			alta:= Confirm("CONFIRMA ALTA:",{"NO","SI"})==2
		else
			alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1
		endif
	endif
else
	alta:= .f.
endif
if alta
	select auto_bco
	set filter to
	dbsetorder(1)
	dbgobottom()
	xid:= auto_bco->id+1
	auto_bco->(nDBAppend())
	auto_bco->id:= xid
	if xformapago==1
		auto_bco->bco := "810"
	else
		if xformapago==2
			auto_bco->bco := "840"
		else
			auto_bco->bco := "870"
		endif
	endif
	auto_bco->fecha:= mydate()
	auto_bco->hora:= time()
	auto_bco->fec_transf:= xfec_transf
	auto_bco->userid:= n_userid()
	auto_bco->importe:= ximporte
	if xabo>0
		auto_bco->abog:= xabo
	else
		auto_bco->dni:= xdni
	endif
	if _superv .and. xauto=="S"
		auto_bco->autorizado:= n_userid()
		auto_bco->fec_auto:= mydate()
		auto_bco->hora_auto:= time()
	endif
	auto_bco->(dbunlock())
	auto_bco->(dbcommit())
	if xformapago==1
		set filter to bco=="810" .and. empty(completado)
	else
		if xformapago==2
			set filter to bco=="840" .and. empty(completado)
		else
			set filter to bco=="870" .and. empty(completado)
		endif
	endif
endif
Restore Screen From Scr
Return .f.

function get_saldo_depos(xdni,xabo,xbco)
local xsaldo:= 0
auto_bco->(dbsetorder(5)) //dtos(completado)+str(dni,8)+str(abog,4)
if xabo==0
	auto_bco->(dbseek(dtos(ctod(""))+str(xdni,8)+str(0,4),.f.))
else
	auto_bco->(dbseek(dtos(ctod(""))+str(0,8)+str(xabo,4),.f.))
endif
while auto_bco->(!eof() .and. dni==xdni .and. abog==xabo .and. empty(completado))
	if !empty(auto_bco->autorizado) .and. auto_bco->tomado<auto_bco->importe .and. auto_bco->bco==xbco
		//voy tomando cada deposito autorizado
		//veo el saldo que falta tomar
		xsaldo+= round(auto_bco->(importe-tomado),2)
	endif
	auto_bco->(dbskip())
enddo
return round(xsaldo,2)

function vinc_pago_deposito(xdni,xabo,xbco,ximporte,xrecibo)
local xtotalpago:= round(ximporte,2)
local xsaldo:= 0
local arec:= {}
local rr:= 0
auto_bco->(dbsetorder(5)) //dtos(completado)+str(dni,8)+str(abog,4)
if xabo==0
	auto_bco->(dbseek(dtos(ctod(""))+str(xdni,8)+str(0,4),.f.))
else
	auto_bco->(dbseek(dtos(ctod(""))+str(0,8)+str(xabo,4),.f.))
endif
while auto_bco->(!eof() .and. dni==xdni .and. abog==xabo .and. empty(completado))
	if !empty(auto_bco->autorizado) .and. auto_bco->tomado<auto_bco->importe .and. auto_bco->bco==xbco
		aAdd(arec,auto_bco->(recno()))
	endif
	auto_bco->(dbskip())
enddo

for rr:= 1 to len(aRec)
	auto_bco->(dbgoto(aRec[rr]))
	//voy tomando cada deposito autorizado
	//veo el saldo que falta tomar
	xsaldo:= round(auto_bco->(importe-tomado),2)
	if xtotalpago>=xsaldo
		auto_bco->(nrlock())
		auto_bco->completado:= mydate()
		auto_bco->tomado:= auto_bco->importe //auto_bco->tomado+xsaldo

		imp_bco->(ndbappend())
		imp_bco->autobco_id:= auto_bco->id
		imp_bco->fecha:= mydate()
		imp_bco->hora:= time()
		imp_bco->importe:= xsaldo
		imp_bco->recibo:= xrecibo
		imp_bco->userid:= n_userid()
		imp_bco->(dbunlock())
		imp_bco->(dbcommit())

		if auto_bco->interno==0
			//mover de la 940 al banco auto_bco->bco
			if auto_bco->abog>0
				abogado->(cmpreturn(auto_bco->abog))
				__nota:= "DEP.EF. "+left(abogado->nombre,8)+" "+alltrim(xrecibo)
			else
				__nota:= "DEP.EF. "+str(auto_bco->dni,8)+" "+alltrim(xrecibo)
			endif
			xint:= asiTempoBco(__nota,auto_bco->bco,mydate(),auto_bco->importe)
			auto_bco->interno := xint
		endif

		auto_bco->(dbunlock())
		auto_bco->(dbcommit())

		xtotalpago-= round(xsaldo,2)
	else
		auto_bco->(nrlock())
		auto_bco->tomado:= round(auto_bco->tomado+xtotalpago,2)
		if auto_bco->tomado==auto_bco->importe
			auto_bco->completado:= mydate()
		endif

		imp_bco->(ndbappend())
		imp_bco->autobco_id:= auto_bco->id
		imp_bco->fecha:= mydate()
		imp_bco->hora:= time()
		imp_bco->importe:= xtotalpago
		imp_bco->recibo:= xrecibo
		imp_bco->userid:= n_userid()
		imp_bco->(dbunlock())
		imp_bco->(dbcommit())

		if auto_bco->tomado==auto_bco->importe .and. auto_bco->interno==0
			//mover de la 940 al banco auto_bco->bco
			if auto_bco->abog>0
				abogado->(cmpreturn(auto_bco->abog))
				__nota:= "DEP.EF. "+left(abogado->nombre,8)+" "+alltrim(xrecibo)
			else
				__nota:= "DEP.EF. "+str(auto_bco->dni,8)+" "+alltrim(xrecibo)
			endif
			xint:= asiTempoBco(__nota,auto_bco->bco,mydate(),auto_bco->importe)
			auto_bco->interno := xint
		endif

		auto_bco->(dbunlock())
		auto_bco->(dbcommit())

		xtotalpago:= 0
	endif
	if round(xtotalpago,2)<=0
		exit
	endif
endfor
if xtotalpago>0
	Error("Error en pago por banco","Monto cobrado por banco no autorizado: "+Str(xtotalpago))
endif
return xtotalpago

function ctrlchar(x)
return strtran(x,'"',"'")

Function tarjaldia(xfalta)
local rta:= .t.
local xper
xfalta:= 0
//ver que la tarjeta este al dia con el pago minimo
//si no esta al dia con el pago minimo pierde el beneficio
//agregado por matilde el 11/03/2015. 
//busco en el ultimo resumen a ver si esta al dia
//tengo que buscar el resumen para el mes actual
//hoy tenemos 2015/4 y estamos entre el 22/03 y el 21/4
xper:= GetCAct()
//si el periodo es abril y estoy todavia en marzo (22 al 31 de marzo)
//tengo que seguir con el periodo anterior
if atod({1,xper[2],xper[1]})>mydate()
    xper[2]--
    if xper[2]==0
	xper[2]:= 12
	xper[1]--
    endif
endif
liquida->(dbSetOrder(2))
if liquida->(dbSeek(str(mae_cred->codsolic)+str(xper[1],4)+str(xper[2],2),.f.,.t.))
    if liquida->(sald_act+dsald_act)>0
	xpt:= 0
        cta_tarj->(dbSetOrder(1))
        cta_tarj->(dbSeek(str(liquida->titular)+dtos(liquida->feccierre+1),.t.))
        while cta_tarj->(!Eof() .and. titular==liquida->titular .and. fecmov<=mydate())
	    if cta_tarj->codint==2 .or. cta_tarj->codint==10 .or. cta_tarj->codint==13 .or. cta_tarj->codint==12
        	xpt+= cta_tarj->(haber-debe)
            endif
            cta_tarj->(dbSkip())
        enddo
        if round(liquida->((sald_act+dsald_act)*(pagomin/100)),2) > round(xpt,2)
	    xfalta:= round(liquida->((sald_act+dsald_act)*(pagomin/100)),2) - round(xpt,2)
	    rta:= .f.
        endif
    endif
endif
liquida->(dbSetOrder(1))
return rta

Function Mensajescr()
local scr:= savescreen()
local getlist:= {}
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
xmen1:= xmen2:= xmen3:= xmen4:= space(70)
menscr->(dbsetorder(1))
if menscr->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
   startprn(,1)
   while menscr->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      ? menscr->fecha,menscr->hora,n_whoami(menscr->userid)
      if !empty(menscr->mens1)
         ? menscr->mens1
      endif
      if !empty(menscr->mens2)
         ? menscr->mens2
      endif
      if !empty(menscr->mens3)
         ? menscr->mens3
      endif
      if !empty(menscr->mens4)
         ? menscr->mens4
      endif
      ? "--------------------------------------------------------------------------"
      menscr->(dbskip())
   enddo
   eject
   endprn()
endif
nRecu(3,5,10,78,"MENSAJE")
@ 6,6 Get xMen1 Picture "@!" valid !empty(xMen1)
@ 7,6 Get xMen2 Picture "@!"
@ 8,6 Get xMen3 Picture "@!"
@ 9,6 Get xMen4 Picture "@!"
read
if lastkey()==K_ENTER
   if confirm("Graba Mensaje",{"Si","No"})==1
      menscr->(ndbappend())
      menscr->fecha:= mydate()
      menscr->hora:= time()
      menscr->codop:= mae_cred->codop
      menscr->nrocred:= mae_cred->nrocred
      menscr->userid:= n_UserId()
      menscr->mens1:= xMen1
      menscr->mens2:= xMen2
      menscr->mens3:= xMen3
      menscr->mens4:= xMen4
      menscr->(dbunlock())
      menscr->(dbcommit())
   endif
endif
restore screen from scr
Return

Procedure CerCanc(pRec,xTotRec,xTotGas)
StartPrint(pFacturas,1)
?
?
? nExpande(empresa)
? nNegrita("Prestamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
?
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
? nExpande("CERTIFICADO DE CANCELACION")
?
? nNegrita("CREDITO: "+mae_cred->(codop+" "+str(nrocred))+"   RECIBO REF:"+pRec)
? 
? nNegrita("CLIENTE: "+mae_cli->nombre+" DNI:"+str(mae_cli->codigo))
?
? "Por la presente certificamos que en el dia de la fecha el Sr(a)"
?
? padr(alltrim(mae_cli->nombre),50,"_"),"ha cancelado"
?
? "en su totalidad el credito de referencia, no  adeudandose  suma"
?
? "alguna bajo ningun concepto.-"
?
? 
?
?
?
?
? "                                       -----------------------"
? "                                       Sello y firma de Cajero"
?
?
?
?
?
?
? "---------------------------------------------------------------"
? 
? nNegrita("CREDITO: "+mae_cred->(codop+" "+str(nrocred))+"   FECHA:"+dtoc(mydate()))
? 
? "Composicion de Cancelacion:                     Para Caja"
?
? "Por Recibo Nro:",pRec,"$",Str(xTotRec,10,2)
?
? "            Gastos Cancelacion $",Str(xTotGas,10,2)
?
? "                Total a Abonar $",nNegrita(Str(xTotGas+xTotRec,10,2))
Eject()
EndPrint()
Return

Procedure ImpuPagoaCta()
Local Scr:= SaveScreen()
Local I,ADatos:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= carta:= saldCuot:= 0

   aDatos:= {}
   Cod:= mae_cred->codop
   cre:= mae_cred->nrocred
   Mae_Oper->(cmpReturn(cod,,1,.f.))
   en_AJC(cod,cre)
   xCER:= GetCER()
   MontoCER:= 0 //round(mae_cred->impcuota*xCER,2)
   xCVS:= GetCVS(myDate())
   MontoCVS:= mae_cred->impcuota*xCVS
   xgastos:= mae_cred->gastos
   //Agarro cuota por cuota
   aPagos:= {}
   rec_dol->(dbSetOrder(2))
   rec_dol->(dbSeek(cod+str(cre,10),.f.))
   while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
      if rec_dol->(total-tomado)>0
                            //  1              2                3             4                         5      6
         aAdd(aPagos,{rec_dol->(recno()),rec_dol->total,rec_dol->tomado,rec_dol->fecha,rec_dol->(total-tomado),{}})
      endif
      rec_dol->(dbSkip())
   enddo
   if len(aPagos)>0
      aCuotas:= {}
      ultcanc:= 0
      For I:= 1 to mae_cred->cuotas
          saldoCuot:= SaldoCuota(I)
          if saldocuot>0
             aAdd(aCuotas,{I,saldoCuot+MontoCER+montocvs+xGastos,UltPago(I),vencimcuot(I),{},xGastos})
             xGastos:= 0
             subind:= len(aCuotas)
             xcancela:= .f.
             For p:= 1 to len(aPagos)
                sintomar:= round(aPagos[p,5],2)
                if sintomar>0
                   dp:= 0
                   xpuni:= 0
                   auxvto:= max(aCuotas[subind,3],aCuotas[subind,4])
                   xfecha:= aPagos[p,4]
                   if auxvto<xfecha
                      dp:= xfecha-auxvto
                      xtasa:= mae_oper->TasaInt/30*dp
                      xpuni:= round((aCuotas[subind,2]-aCuotas[subind,6])*xtasa,2)
                   endif
                   aCuotas[subind,2]+= xpuni
                   aCuotas[subind,3]+= xfecha
                   if round(aCuotas[subind,2],2)>sintomar
                      tomar:= sintomar
                   else
                      tomar:= round(aCuotas[subind,2],2)
                   endif
                   aCuotas[subind,2]-= tomar
                   aAdd(aCuotas[subind,5],{p,xpuni,tomar,aCuotas[subind,6]})
                   aCuotas[subind,6]:= 0
                   aPagos[p,5]-= tomar
                endif
                if round(aCuotas[subind,2],2)<=0
                   //la cuota quedo cancelada
                   xcancela:= .t.
                   ultcanc:= I
                   exit
                endif
             EndFor
             if !xcancela
                exit
             endif
          else
             ultcanc:= I
          endif
      endFor
      For subind:= 1 to len(aCuotas)
         //error(str(subind),str(acuotas[subind,2]),"1111")
         if round(aCuotas[subind,2],2)<=0
            //es una cuota cancelada
            i:= aCuotas[subind,1]
            subpag:= len(aCuotas[subind,5])
            p:= aCuotas[subind,5,subpag,1]
            rec_dol->(dbGoto(aPagos[p,1]))
            xuf:= aPagos[p,4]
            xur:= rec_dol->recibo
            For subpag:= 1 to len(aCuotas[subind,5])
                p:= aCuotas[subind,5,subpag,1]
                rec_dol->(dbGoto(aPagos[p,1]))
                xpuni  := aCuotas[subind,5,subpag,2]
                xpagos := aCuotas[subind,5,subpag,3]
                xgastos:= aCuotas[subind,5,subpag,4]
                xFecha := xuf
                xrecibo:= xur
                xFecha2:= aPagos[p,4]
                xrecibo2:= strtran(rec_dol->recibo,"."," ")
                //////
                rec_dol->(nrlock())
                porc_tomado:= xpagos/rec_dol->total
                rec_dol->tomado:= rec_dol->tomado+xpagos
                xp:= rec_dol->pesos*porc_tomado
                xd:= rec_dol->dolar*porc_tomado
                xb:= rec_dol->bonos*porc_tomado
                tp:= rec_dol->totp*porc_tomado
                td:= rec_dol->totd*porc_tomado
                tb:= rec_dol->totb*porc_tomado
                rec_dol->(ndbAppend())
                replace rec_dol->codop   with mae_cred->codop
                replace rec_dol->nrocred with mae_cred->nrocred
                replace rec_dol->recibo  with alltrim(xrecibo)
                replace rec_dol->fecha   with mydate() //xfecha
                replace rec_dol->recibo2  with alltrim(xrecibo2)
                replace rec_dol->fecha2   with xfecha2
                replace rec_dol->total   with -xpagos
                replace rec_dol->tomado  with -xpagos
                replace rec_dol->totp    with -tp
                replace rec_dol->totd    with -td
                replace rec_dol->totb    with -tb
                replace rec_dol->pesos   with -xp
                replace rec_dol->dolar   with -xd
                replace rec_dol->bonos   with -xb
                rec_fac->(ndbAppend())
                replace rec_fac->codop   with mae_cred->codop
                replace rec_fac->nrocred with mae_cred->nrocred
                replace rec_fac->recibo  with xrecibo
                replace rec_fac->fecha   with mydate() //xfecha
                replace rec_fac->recibo2  with xrecibo2
                replace rec_fac->fecha2   with xfecha2
                replace rec_fac->total   with xpagos
                replace rec_fac->totp    with tp
                replace rec_fac->totd    with td
                replace rec_fac->totb    with tb
                replace rec_fac->pesos   with xp
                replace rec_fac->dolar   with xd
                replace rec_fac->bonos   with xb
				if enDolares(mae_cred->codop)
					replace rec_fac->cotiza  with coti->vd
				endif
                /////
                //agregar punitorios
                if xpuni<>0
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xpuni
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with mydate() //xfecha
                   replace cta_cte->FECMOV  with mydate() //xfecha
                   replace cta_cte->CODINT  with 3
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xgastos<>0
                   //gastos cta. devengado
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xgastos
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with mydate() //xfecha
                   replace cta_cte->FECMOV  with mydate() //xfecha
                   replace cta_cte->CODINT  with 5
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xpagos>0
                   //pago de cuota
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with 0
                   replace cta_cte->HABER   with xpagos
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with mydate() //xfecha
                   replace cta_cte->FECMOV  with mydate() //xfecha
                   replace cta_cte->CODINT  with 2
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if subpag == len(aCuotas[subind,5])
                   if MontoCVS>0
                      //cargo el CVS
                      cta_cte->(ndbAppend())
                      replace cta_cte->CODIGO  with mae_cred->codsolic
                      replace cta_cte->DEBE    with MontoCVS
                      replace cta_cte->HABER   with 0
                      replace cta_cte->CODOP   with mae_Cred->codop
                      replace cta_cte->NROCRED with mae_cred->nrocred
                      replace cta_cte->CUOTA   with I
                      replace cta_cte->FECALT  with mydate() //xfecha
                      replace cta_cte->FECMOV  with mydate() //xfecha
                      replace cta_cte->CODINT  with 5
                      replace cta_cte->RECIBO  with xRecibo
                      replace cta_cte->RECIBO2 with xRecibo2
                      replace cta_cte->FECHA2  with xFecha2
                      replace cta_cte->USERID  with "CVS" //parche para decir que este monto es el recargo por CER
                      cta_cte->(ndbunlock())
                      aDR:= cta_cte->(getafield2())
                      imp_dol->(putafield2(aDR,1))
                      gastoscr->(ndbAppend())
                      gastoscr->CODOP   := mae_cred->codop
                      gastoscr->NROCRED := mae_cred->nrocred
                      gastoscr->MONTO   := montoCVS
                      gastoscr->FECHA   := mydate() //xfecha
                      gastoscr->CODIGO  := 12
                      gastoscr->GXIJ    := .f.
                   endif
                endif
                ImputaPagos(xRecibo,.f.,I,mydate()) //xFecha)
            EndFor
            mae_cred->(nrlock())
            mae_cred->gastos:= 0
            mae_cred->cuotadeu:= mae_cred->cuotadeu-1
         EndIf
      EndFor
   endif
return


Procedure CambioTasa()
   if !n_Login()
      return
   endif
   if !Autorizado("EXTRASUP")
       Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
       return
   endif
   xxt:= cpparam->bcra
   xxtm:= cpparam->bcram
   nRecu(5,5,10,70)
   @ 6,6 Say "Tasa BCRA.:" get xxt  Picture "9999.9999"
   @ 7,6 Say "Tasa Mutuo:" get xxtm Picture "9999.9999"
   read
   if lastkey()<>27
      cpparam->(nrlock())
      cpparam->bcra:= xxt
      cpparam->bcram:= xxtm
      cpparam->(dbunlock())
      cpparam->(dbcommit())
   endif
return

Function Consulta(pCre,conCobro,f2dni)
Local Scr:= SaveScreen(),Cod:= '   ',Cre:= 0,oldColor:= SetColor(nGetColor(6))
Local I,ADatos:= {},aStr:= {},aColor:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= tSaldoPPC:= carta:= saldCuot:= 0
Local aSeguro:= {},abonaseg:= 0,saldoseg:= 0,pnv:= .t.
Local tarje:= 0,dtarje:= 0,rechono:= phono:= thono:= 0,abona:= 0,descu:= 0,gasto:= 0,descuTarj:= gastotarj:=0,_numrec,xMarti:= ImpreJu:= " ",totalAux,gastoAux,descuAux,abonaAux,aAux,xCancela:= " ",xPuniJ:= 0
Local nDS3:= 0, xdescds3:= 0
local oldkey2,oldkey3,oldkey5,oldkeya5,oldkey6,oldkey7,oldkey8,okaf8,oldkey9,oldkey10,oldkeyas,oldkeyat,fin:= .f.,wTarje,xInteres,xSalGast,xIntCob,xNroLiq,xCartas
local capiant:= inteant:= 0,xmodo:= 0,smora:= .t.,pvez:= .t.,stmora:= 0,rtamorato:= {.f.}
Local xDInteres,xDIntCob,wDTarje
Local dCierreAnt
Local __Recibo
Local cobdni
Local GetList:= {}
local f
local gastosjudi:= 0
local gsuc:= ""
local amsg
local auxmsg:= {}
local mp
local descauto:= 0
Local aNaipes:= {}
Local aTeams:= {}
Local gascanant:= 0
Local autorizaxca:= .f.
local tienetarjeta:= .f.

ifnil(@concobro,.f.)
While .t.
	aTeams:= {}
	aNaipes:= {}
	concer:= .t.
	lsalida:= .f.
	__Recibo:= ""
	auddescu:= .f.
	xSalGast:= 0
	if fin
		exit
	else
		if pcre!=nil
			fin:= .t.
		endif
	endif
	xLetra:= "B"
	gascanant:= 0
	autorizaxca:= .f.
	tDias:= tPunit:= tSaldo:= tSaldoPPC:= 0
	tarje:= 0
	nDS3:= 0
	dtarje:= 0
	xDInteres:= 0
	xDIntCob:= 0
	xInteres:= 0
	xIntCob:= 0
	xInteresF:= 0
	xIntCobF:= 0
	xInteresP:= 0
	xIntCobP:= 0
	abona:= 0
	rechono:= 0
	phono:= 0
	thono:= 0
	descu:= 0
	descauto:= 0
	auddescu:= .f.
	gasto:= 0
	gastosjudi:= 0
	gastoTarj:= 0
	descuTarj:= 0
	xCartas:= 0
	carta:= 0
	aDatos:= {}
	aSeguro:= {}
	pnv:= .t.
	abonaseg:= 0
	saldoseg:= 0
	sumar:= 0
	sumarseg:= 0
	sinseguro:= .f.
	tienetarjeta:= .f.
	aStr:= {}
	aFP:= {}
	aColor:= {}
	SetPos(0,0)
Text
 ÚDNI:            Ä[-1 VER DEPOSITOS]ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿                 
 ³CODIGO:    CREDITO:                 DESCRIPCION:                               ³                 
 ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´                 
 ³SOLICITANTE:                                         TE:                       ³                 
 ³GARANTE....:                                         TE:                       ³                 
 ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄ´                 
 ³Fecha Liquidacion:             ³CT³ VENCIM.³ULT.PAGO³ SEG. ³ PUNITO.³   SALDO  ³                 
 ³Monto Cuota......:             ³  ³        ³        ³      ³        ³          ³                 
 ³Cuotas...........:             ³  ³        ³        ³      ³        ³          ³                 
 ³Cuotas adeudadas.:             ³  ³        ³        ³      ³        ³          ³                 
 ³1er Vencimiento..:             ³  ³        ³        ³      ³        ³          ³                 
 ³Mora.............:             ³  ³        ³        ³      ³        ³          ³                 
 ³Gastos...........:             ³  ³        ³        ³      ³        ³          ³                 
 ³Capital..........:             ³  ³        ³        ³      ³        ³          ³                 
 ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´  ³        ³        ³      ³        ³          ³                 
 ³ ³ IMPORTE ABONADO:            ³  ³        ³        ³      ³        ³          ³                 
 ³ ³ GASTOS:          SEG:       ³  ³        ³        ³      ³        ³          ³                 
 ³ ³ DESCUENTO......:            ³  ³        ³        ³      ³        ³          ³                 
 ³ ³ TARJ.: $         USD        ³  ³        ³        ³      ³        ³          ³                 
 ³ ³         CARTAS.:            ³  ³        ³        ³      ³        ³          ³                 
 ³ ³       DESCUENTO:            ³  ³        ³        ³      ³        ³          ³                 
 ÃÄÙ TOTAL GENERAL  :            ÀÄÄÁÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄ´                 
 ³                                               TOTAL³      ³        ³          ³                 
 À                                                    ÀÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÙ                 
EndText
	_montobco:= 0
	_bco:= ''
	if pCre==Nil
		xdni:= _UltDni
		@ 1,10 Get xDni  Valid {|| if(xdni==-1,ayu_depositos(@xdni,@_montobco,@_bco),.t.), AyuCli(@xdni), verCredito(xDni,@Cre,@Cod), .t. } Picture "99999999"
		@ 2,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
		@ 2,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
		Read
		if LastKey()<>13
			exit
		endif
		if !empty(cod)
			_UltDni:= mae_cred->codsolic
			if xdni==mae_cred->codgara .and. mae_cred->codgara<>0
				_UltDni:= mae_cred->codgara
			endif
		endif
		if _montobco<>0
			@ 1,20 Say "Bco: "+_bco+" "+alltrim(str(_montobco,15,2))
			if enDolares(cod)
				@ 0,20 Say "en U$S: "+alltrim(str(_montobco/coti->vd,15,2))
			endif
		endif
	else
		Cre:= Val(SubStr(pCre,4))
		Cod:= Left(pCre,3)
		if !mae_cred->(cmpreturn(pCre,,3,.f.))
			exit
		endif
		if concobro==.t.
			pCre:= nil
		endif
	endif

	impreju:= "S"
	Cod:= mae_cred->codop
	@ 2,10 Say Cod Picture "@!"
	@ 2,22 Say Cre Picture "9999999999"
	@ 2,51 Say Mae_oper->(cmpReturn(Cod,{|| descrip },1,.f.)) Picture "@!"
	if mae_cred->comercio>0
		@ 3,30 Say " COMERCIO: "+Comercio->(cmpReturn(mae_cred->comercio,{|| nombre },1,.f.))
	endif
	if ctrlpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
		@ 3,02 Say "*PS*"
	endif
	if menscr->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
		@ 3,06 Say "*MENS*"
	endif
	if statpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
		do case
		case statpag->codint==1
			@ 3,7 Say "Pag. Entr."+dtoc(statpag->fecha)+" "+alltrim(statpag->obs)+" "+alltrim(n_whoami(statpag->userid))
		case statpag->codint==2
			@ 3,7 Say "Pag. Destr. "+dtoc(statpag->fecha)+" "+alltrim(statpag->obs)+" "+alltrim(n_whoami(statpag->userid))
		endcase
	endif   
	@ 4,15 Say Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
	@ 4,59 Say Mae_Cli->Telefono
	@ 5,15 Say Mae_Cli->(cmpreturn(Mae_cred->codgara ,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
	@ 5,59 Say Mae_Cli->Telefono


    if f2dni<>nil
		cobdni:= f2dni
    else
		if pCre==Nil
    	    if mae_cred->codgara<>0 .and. mae_cred->codgara==xdni
				cobdni:= mae_cred->codgara
    	    else
				cobdni:= mae_cred->codsolic
    	    endif
		else
    	    cobdni:= mae_cred->codsolic
		endif
    endif

	if carinco->(cmpreturn(mae_cred->(codop+str(nrocred)),,2,.f.,,,.t.))
		if year(carinco->fecha)==year(mydate()) .and. mydate()<=ctod("15/12/2013")
			Error("Credito en incobrable con carta para cancelar","Monto para cancelar:"+str(carinco->deuda))
		endif
	endif
	xvariacion:= 0
	xtasaorig:= mae_cred->tasabcra //2.75
	xtasavar:= xtasaorig>0 //(mae_cred->codop=="AC " .and. mae_cred->nrocred>=3) .or. (mae_cred->codop=="NP " .and. mae_cred->nrocred==26)
	if xtasavar
		Error("Tasa Actual del BCRA:"+alltrim(str(cpparam->bcra,10,6)),;
				"Tasa Original del BCRA:"+alltrim(str(xtasaorig,10,6)))
		if cpparam->bcra > xtasaorig
			xtanual:= mae_cred->tasaanual
			if cpparam->bcra>xtasaorig
				xtanual+= cpparam->bcra
			else
				xtanual+= xtasaorig
			endif
			xtanual:= (xtanual*1.21)/12
			xcuotanue:= calsf(mae_cred->capital,mae_cred->cuotas,xtanual)
			xvariacion := xcuotanue - mae_cred->impcuota
		endif
	endif

	xcarmora:= .f.

	if mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))

		if pcre==nil
			xcarta := buscoCarta(mae_cred->codsolic,"GASTOS D","   ",0,mae_cred->codsolic,,.t.)
			if xcarta > 0
				Error("Carta de Gastos de Resumen N§"+str(xcarta,8))
			endif
			verSolTarj(mae_cred->codsolic)
			VerCheques(mae_cred->codsolic)
			//VerMensajes(mae_cred->codsolic)
			ActualizaMail()
		endif

	endif
	if mae_cred->codgara<>0 .and. mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))

		if pcre==nil
			verSolTarj(mae_cred->codgara)
			VerCheques(mae_cred->codgara)
			Actualizamail()
		endif
	endif
   
	xsegurook:= .f.
	//aca ver el tema del seguro... fijarse si el credito tiene seguro
	defunc->(dbsetorder(1))
	if defunc->(dbseek(mae_cred->codsolic,.f.))
		if defunc->codop==mae_cred->codop .and. defunc->nrocred==mae_cred->nrocred
			__saldo:= 0
			cta_cte->(dbSetOrder(1))
			if cta_cte->(dbSeek(defunc->(codop+str(nrocred,10)),.f.))
				while cta_cte->(!Eof() .and. codop==defunc->codop .and. nrocred==defunc->nrocred)
					__saldo += cta_cte->(debe-haber)
					cta_cte->(dbSkip())
				enddo
			endif
			if round(__saldo,2)>0
				Error("El cliente tiene seguro de vida para este credito","Confeccionar recibo con descuento del total adeudado","Total Adeudado:"+str(__saldo,10,2))
			endif    
			xsegurook:= .t.
		else
			Error("El cliente ha fallecido pero no se cubre el seguro")	 
		endif
	endif
   
	aMsg:= {}
	mp:= 0
	AddMsg(@aMsg,pcre)
	//agregar ver acta
	verActaCred(2,@aMsg)
	//fin de ver acta
	if en_AJC(cod,cre)
		xmmm:= if(!Empty(Caj_cred->Cancela),"Canc. "+dtoc(caj_Cred->Cancela),"")
		xmmm+= if(!Empty(Caj_cred->Fec1)," Ex.J. "+dtoc(caj_Cred->Fec1),"")
		xmmm+= if(!Empty(Caj_cred->Fec3)," Inc. "+dtoc(caj_Cred->Fec3),"")
		xmmm+= if(!Empty(Caj_cred->Fec2)," Jud. "+dtoc(caj_Cred->Fec2),"")
		aAdd(aMsg,{"ATENCION CREDITO EN LEGALES",;
					"ABOGADO:"+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.)),;
					xmmm})
		//agregar los cambios de abogado
		cam_abo->(dbSetOrder(2))
		if cam_abo->(dbSeek(cod+str(cre,10),.f.))
			auxMSG:= {"CAMBIOS DE ABOGADO"}
			while cam_abo->(!eof() .and. codop==cod .and. nrocred==cre)
				aAdd(auxMSG,"ABOGADO:"+Abogado->(cmpReturn(cam_abo->abognue,{|| Nombre},1,.f.))+" "+dtoc(cam_abo->fecha))
				cam_abo->(dbSkip())
			enddo
			if len(auxMSG)>2
				aAdd(aMsg,aClone(auxmsg))
			endif
			auxMSG:= {}
		endif
		//agregar cobranza de honorarios
		if caj_cred->abogado>0 //rangos(caj_cred->abogado,20,40)
			saldoh:= getHono(cod,cre) //caj_cred->hono
			for ha:= 1 to len(saldoh)
				auxMsg:= {"HONORARIOS CARGADOS: "+str(saldoh[ha,1],3,0)}
				Cta_Hono->(dbSetOrder(2))
				Cta_Hono->(dbSeek(COD+STR(CRE,10),.f.))
				While Cta_Hono->(!Eof() .and. codop==cod .and. nrocred==cre)
					if Cta_Hono->Abogado==saldoh[ha,1]
						aAdd(auxMsg,dtoc(Cta_Hono->fecha)+" "+tiphono->(cmpreturn(Cta_Hono->codint,{|| descrip},1,.f.))+" $"+AllTrim(Str(Cta_Hono->Monto)))
					endif
					Cta_Hono->(dbSkip())
				enddo
				Cta_Hono->(dbSetOrder(1))
				HonoCred->(dbSetOrder(1))
				HonoCred->(dbSeek(COD+STR(CRE,10),.f.))
				While HonoCred->(!Eof() .and. codop==cod .and. nrocred==cre)
					if HonoCred->Abogado==saldoh[ha,1]
						aAdd(auxMsg,dtoc(honocred->fecpago)+" "+Str(honocred->reciboh)+" $"+Str(honocred->Monto,8,2)+" Desc. "+Str(honocred->Descu,6,2)+" Obs:"+AllTrim(honocred->obs))
					endif
					HonoCred->(dbSkip())
				enddo
				aAdd(auxMsg,"Saldo de Honorarios: "+str(saldoh[ha,5],10,2))
				aAdd(aMsg,aClone(auxmsg))
			endfor
		endif
		auxmsg:= {}
		@ 6,02 Say "EN LEGALES" color nGetColor(14)
		xbuscar:= space(19)+cod+str(cre,10)
		//veo si tiene tarjeta y si tiene saldo
		if tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.))
			if en_ajt(tarjetas->titular)
				if empty(caj_tarj->cancela)
					if str(caj_tarj->abogado,1)$"045"
						std:= 0
						stp:= saldo_tarj(tarjetas->titular,0,0,0,0,0,,,,,0,.t.,0,0,@std)
						if stp<>0 .or. std<>0
							aAdd(aMsg,{"TARJETA DE CREDITO EN EX.JUD. CON SALDO $ "+alltrim(str(stp,10,2))+" U$S "+alltrim(str(std,10,2))})
						else
							aAdd(aMsg,{"TARJETA DE CREDITO EN EX.JUD."})
						endif
					else
						aAdd(aMsg,{"TARJETA DE CREDITO EN ABOGADO "+Abogado->(cmpReturn(caj_tarj->abogado,{|| Nombre},1,.f.))})
					endif
				else
					aAdd(aMsg,{"TARJETA DE CREDITO EN LEGALES CANCELADA EL "+dtoc(caj_tarj->cancela)})
				endif
			else
				std:= 0
				stp:= saldo_tarj(tarjetas->titular,0,0,0,0,0,,,,,0,,0,0,@std)
				if stp<>0 .or. std<>0
					aAdd(aMsg,{"TARJETA DE CREDITO CON SALDO $"+alltrim(str(stp,10,2))+" U$S"+alltrim(str(std,10,2))})
				else
					aAdd(aMsg,{"TARJETA DE CREDITO SIN SALDO"})
				endif
			endif
		endif
		//fin tarjeta
		//veo cuentas bancarias
		ctajud->(dbSetOrder(2))
		if ctajud->(dbSeek(cod+str(cre,10),.f.))
			auxMsg:= {"CTA.BANC.DEP.JUDICIALES:"}
			while ctajud->(!Eof() .and. codop==cod .and. nrocred==cre)
				aAdd(auxMsg,"CTA:"+alltrim(ctajud->ctabanc)+" Fec.Alta:"+dtoc(ctajud->fecha))
				ctajud->(dbSkip())
			enddo
			depjud->(dbSetOrder(1))
			if depjud->(dbSeek(cod+str(cre,10),.f.))
				while depjud->(!Eof() .and. codop==cod .and. nrocred==cre)
					aAdd(auxMsg,"SALDO AL:"+dtoc(depjud->fecha)+" "+alltrim(depjud->ctabanc)+" "+str(depjud->importe,10,2))
					xfecant:= depjud->fecha
					xfectop:= myDate()
					depjud->(dbSkip())
					xmostrar:= .f.
					if depjud->(!Eof() .and. codop==cod .and. nrocred==cre)
						if depjud->fecha <> xfecant
							//mostrar pagos entre fechas
							xfectop:= depjud->fecha-1
							xmostrar:= .t.
						endif
					else
						xmostrar:= .t.
					endif
					if xmostrar
						xpagos:= 0
						cta_cte->(dbSetOrder(1))
						if cta_cte->(dbSeek(cod+str(cre,10),.f.))
							while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
								if cta_cte->codint==2
									if cta_cte->fecalt >= xfecant .and. cta_cte->fecalt <= xfectop
										//sumo los pagos
										xpagos += cta_cte->(haber-debe)
									endif
								endif
								cta_cte->(dbSkip())
							enddo
						endif
						aAdd(auxMsg," *** PAGOS:"+str(xpagos,10,2))
					endif
				enddo
			endif
			aAdd(aMsg,aClone(auxmsg))
		endif
	endif
	//agregar gastos
	Gastoscr->(dbSetOrder(2))
	if Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
		auxmsg:= {"CONTROL DE GASTOS"}
		While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
			aAdd(auxMsg,DTOC(Gastoscr->fecha)+" "+Str(gastoscr->monto,10,2)+" "+mot_gast->(cmpreturn(gastoscr->codigo,{|| descrip },1,.f.)))
			Gastoscr->(dbSkip())
		EndDo
		aAdd(aMsg,aClone(auxmsg))
	endif
	//fin agregar gastos
	vermsgcred(aMsg)
	//
	__cancelacon:= nil
	auxren:= 10
	if descauto->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
		__cancelacon:= 0
		__cc:= 0
		__ccft:= ctod("")
		__ccint:= 0
		while descauto->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)    
			@ auxren,82 Say "CANC.CON: "+alltrim(str(descauto->importe))
			__cc:= descauto->importe
			auxren++
			@ auxren,82 Say dtoc(descauto->fecalta)+" "+n_whoami(descauto->userid)
			auxren++
			__ccft:= descauto->fecha+10
			ultfecha:= descauto->fecalta
			ultb2:= descauto->b2
			ultb3:= descauto->b3
			ultb4:= descauto->b4
			ultb5:= descauto->b5
			descauto->(dbskip())
		enddo
		//cargar intereses mensuales //agrego matilde el 30/10/14
		__cancelacon:= __cc
		if mydate()>__ccft
			__ccint:= CalcPuniJud(__cc,mydate(),ultfecha)
			/*
			__ccdias:= mydate()-ultfecha
			__ccint:= round(__cc*(mae_oper->tasajint/30*__ccdias),2)
			*/
			@ auxren,82 Say "Int: "+alltrim(str(__ccint,10,2))
			auxren++
			@ auxren,82 Say "Tot: "+alltrim(str(__cc+__ccint,10,2))
			auxren++
			__cancelacon:= __cc+__ccint
		endif
		xp1:= 0
		cta_cte->(dbseek(mae_cred->(codop+str(nrocred)),.f.)) 
		while cta_cte->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)    
			if cta_cte->codint==2
				if ultfecha <= cta_cte->fecalt
					if ultb2>0 .and. ultfecha==cta_cte->fecalt
						do case
						case cta_cte->recibo="B2"
							ok_:= ultb2<val(substr(cta_cte->recibo,4))
						case cta_cte->recibo="B3"
							ok_:= ultb3<val(substr(cta_cte->recibo,4))
						case cta_cte->recibo="B4"
							ok_:= ultb4<val(substr(cta_cte->recibo,4))
						case cta_cte->recibo="B5"
							ok_:= ultb5<val(substr(cta_cte->recibo,4))
						otherwise
							ok_:= .t.
						endcase
					else
						ok_:= .t.
					endif
					if ok_
						xp1+= cta_cte->(haber-debe)
					endif
				endif
			endif	    
			cta_cte->(dbskip())
		enddo
		if xp1>0
			@ auxren,82 Say "PAGOS: "+alltrim(str(xp1,10,2))
			auxren++
			@ auxren,82 Say "SALDO: "+alltrim(str(max(__cc+__ccint-xp1,0),10,2))
			auxren++
			__cancelacon:= max(__cc+__ccint-xp1,0)
		endif
    endif
   
	//
	//ConsRec(cod,cre,,.t.)
	if en_AJC(cod,cre)
		lstInformeAbo(xbuscar,Mae_cred->codsolic,0,.t.)
		Mae_oper->(cmpReturn(Cod,,1,.f.))
		//calcular el monto para cancelar
		if empty(caj_cred->cancela) .and. !rangos(caj_cred->abogado,20,40) .and. !str(caj_cred->abogado,1)$"0456" .and. caj_cred->abogado<>11 .and. !empty(caj_cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
			nnPagos:= nnGastos:= nnDeudaIni:= 0
			xda:= 0
			xfda:= ctod("")
			xuda:= ""
			xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
			if __cancelacon<>nil
				_mc:= __cancelacon 
			else
				if !empty(xfda) 
					if (xfda>=ctod("22/12/2021")-90 .and. xfda<=ctod("22/12/2021")) .or. xfda>=mydate()
						_mc:= xda
						@ 6,82 Say "CAN.:"+Str(_mc,10,2)
						@ 7,82 Say n_whoami(xuda)
						Error("Monto para cancelar: "+str(xda,10,2),"Autorizado por: "+n_whoami(xuda))
					else
						if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
							_mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
						else
							_mc:= xda
							@ 6,82 Say "CAN.:"+Str(_mc,10,2)
							@ 7,82 Say n_whoami(xuda)
							Error("Monto para cancelar: "+str(xda,10,2),"Autorizado por: "+n_whoami(xuda))
						endif
					endif   
				else
					_mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
				endif	    	 
			endif
			if _mc<mae_cred->gastos
				Error("Monto para cancelar inferior a los gastos sin cobrar","Gastos:"+str(mae_cred->gastos,10,2),"monto para cancelar:"+str(_mc,10,2))
				_mc:= mae_cred->gastos
			endif
			//Error("Credito en Abogado:"+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.)),"Monto para cancelar "+AllTrim(Str(_mc,10,2)))
			@ 1,82 Say "D.I.:"+Str(nnDeudaIni,10,2)
			@ 2,82 Say "PUN.:"+Str(xPuniJ,10,2)
			@ 3,82 Say "GTO.:"+Str(nnGastos,10,2)
			@ 4,82 Say "PAGO:"+Str(nnPagos,10,2)
			@ 5,82 Say "SALDO:"+Str(nnDeudaIni+xPuniJ+nnGastos-nnPagos,10,2)
			if (nnDeudaIni+xPuniJ+nnGastos-nnPagos)-_mc>1000
				Error("Deuda calculada: "+alltrim(str(nnDeudaIni+xPuniJ+nnGastos-nnPagos,15,0)),"Es mayor que la autorizada: "+alltrim(str(_mc,15,0)))
			endif
			Error("Deuda Inicial: "+AllTrim(Str(nnDeudaIni,10,2)),;
					"Punitorios: "+AllTrim(Str(xPuniJ,10,2))+" Gastos: "+AllTrim(Str(nnGastos,10,2)),;
					"Pagos: "+AllTrim(Str(nnPagos,10,2))+" Saldo:"+alltrim(str(nnDeudaIni+nnGastos+xPuniJ-nnPagos,15,2))+" Monto Canc: "+AllTrim(Str(_mc,10,2)))
		endif
	endif
	Mae_oper->(cmpReturn(Cod,,1,.f.))
	if mae_cred->propio$NOPROPIO
		f:= feciniact
	else
		f:= myDate()
	endif

	topeb:= 0
	do case
	case mae_oper->moneda==1
		if empty(mae_cred->cheque)
			topeb:= 0.50
		else
			IF AllTrim(mae_cred->cheque)<>"BONOS"
				topeb:= 0
			else
				topeb:= 1
			EndIf
		endif
	case mae_oper->moneda==2
		topeb:= 0
	case mae_oper->moneda==3
		topeb:= 1
	endcase
	//@ 1,60 Say "Bonos: %"+Str(topeb*100,3)
	@ 7,21 Say DToC(Mae_Cred->FecAlta)
	@ 8,21 Say Mae_Cred->ImpCuota Picture "9999999.99"
	@ 9,21 Say Mae_Cred->Cuotas   Picture "99"
	@10,21 Say Mae_Cred->CuotAdeu Picture "99"
	@11,21 Say Mae_Cred->FecVto
	@12,21 Say GetMora() Picture "999"
	@13,21 Say Mae_Cred->Gastos  Picture "9999999.99"
	@14,21 Say Mae_Cred->Capital Picture "9999999.99"
	capcuot:= mae_cred->capital/mae_cred->cuotas
	tinter:= 0
	tcapit:= 0
	tasadesc:= 4
	cuotasAdeuCtrl:= 0
	tanticipo:= 0
	aPagos:= {}
	aCuotas:= {}
	auxigastos:= 0
	CVS:= .f.
	CERVU:= .f.
	saldoAnti:= ConsRec(cod,cre,,.t.)
	if carhipo->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
		if empty(carhipo->fecinfo)
			CERVU:= .t.
		else
			if carhipo->VU=="S"
				CERVU:= .f.
				CVS:= .t.
			else
				CERVU:= .t.
			endif
		endif
		if en_AJC(cod,cre)
			if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
				CERVU:= .f.
				CVS:= .f.
			endif
		endif
	else
		if mae_oper->moneda==2
			if str(statusacta(),1)$"023" //sin acta o con acta firmada o cancelada
				CVS:= .f.
			else //acta sin firmar
				CVS:= .t.
				if en_AJC(cod,cre)
					if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
						cvs:= .f.
					endif
				endif
			endif
		endif
	endif
	if mae_cred->cuotadeu==0
		cvs:= .f.
		cervu:= .f.
	endif
	xpagocon:= 0
	if CERVU .or. cvs .or. saldoanti>0
		xpagocon:= 1
		///////////////////////////////////////
		if xpagocon==1
			MontoCER:= 0
			MontoCVS:= 0
			XCER:= 0
			xCVS:= 0
			if CERVU
				xCER:= GetCER(myDate())
				MontoCER:= mae_cred->impcuota*xCER
			else
				if CVS
					xCVS:= GetCVS(myDate())
					MontoCVS:= mae_cred->impcuota*xCVS
				endif
			endif
			xgastos:= mae_cred->gastos
			auxigastos:= mae_cred->gastos
		else
			xCVS:= 0
			xCER:= 0
			MontoCER:= 0
			MontoCVS:= 0
			xgastos:= 0
			auxigastos:= 0
		endif
		aPagos:= {}
		rec_dol->(dbSetOrder(2))
		rec_dol->(dbSeek(cod+str(cre,10),.f.))
		while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
			if rec_dol->(total-tomado)>0
				aAdd(aPagos,{rec_dol->(recno()),rec_dol->total,rec_dol->tomado,rec_dol->fecha,rec_dol->(total-tomado),{}})
				tanticipo+= rec_dol->(total-tomado)
			endif
			rec_dol->(dbSkip())
		enddo

		aCuotas:= {}
		ultcanc:= 0
		For I:= 1 to mae_cred->cuotas
			saldoCuot:= SaldoCuota(I)
			if round(saldocuot,2)>0
				aAdd(aCuotas,{I,saldoCuot+MontoCER+MontoCVS+xGastos,UltPago(I),vencimcuot(I),{},xGastos})
				xGastos:= 0
				subind:= len(aCuotas)
				lcancela:= .f.
				For p:= 1 to len(aPagos)
					sintomar:= round(aPagos[p,5],2)
					if sintomar>0
						dp:= 0
						xpuni:= 0
						if mae_cred->diavenc2==0
							auxvto:= aCuotas[subind,4]
						else
							auxvto:= fstday(aCuotas[subind,4])
						endif
						if auxvto==fstDay(myDate()) .or. mae_cred->diavenc2>=17
							auxvto:= auxvto+mae_cred->diavenc2 // el dia 7 del mes en curso
						endif
						if aCuotas[subind,3]>aCuotas[subind,4]
							auxvto:= aCuotas[subind,3]
						endif
						xfecha:= aPagos[p,4]
						if auxvto<xfecha
							dp:= xfecha-auxvto
							xtasa:= mae_oper->TasaInt/30*dp
							xpuni:= round((aCuotas[subind,2]-(aCuotas[subind,6]+montocer+montoCVS))*xtasa,2)
						endif
						aCuotas[subind,2]+= xpuni
						aCuotas[subind,3]:= xfecha
						if round(aCuotas[subind,2],2)>sintomar
							tomar:= sintomar
						else
							tomar:= round(aCuotas[subind,2],2)
						endif	
						aCuotas[subind,2]-= tomar
						aAdd(aCuotas[subind,5],{p,xpuni,tomar,aCuotas[subind,6]})
						aCuotas[subind,6]:= 0
						aPagos[p,5]-= tomar
					endif
					if round(aCuotas[subind,2],2)<=0
						//la cuota quedo cancelada
						lcancela:= .t.
						ultcanc:= I
						exit
					endif
				EndFor
			else
				ultcanc:= I
			endif
		endFor
		///////////////////////////////////////
	else
		xCER:= 0
		MontoCER:= 0
		xCVS:= 0
		MontoCVS:= 0
	endif
	For I:= 1 To Mae_Cred->Cuotas
		sinpunit:= .f.
		if Empty(mae_Cred->cancelado)
			if !en_AJC(cod,cre)
				punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
			else
				if !empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
					//si esta en juicio o bien si de incobrable paso a juicio
					punitAux:= 0
					sinpunit:= .t.
				else
					punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
				endif
			endif
			saldoCuot:= SaldoCuota(I)
			dp:= DiasPunit(I)
			up:= UltPago(I)
		else
			punitAux:= 0
			saldoCuot:= 0
			dp:= 0
			up:= CUltPago(I)
		endif
		if (CERVU .or. CVS .or. tanticipo>0) .and. SaldoCuot>0
			auxsaldo:= SaldoCuot
			subind:= aScan(aCuotas,{|x| x[1]==I})
			SaldoCuot:= round(aCuotas[subind,2],2)
			xpuni:= 0
			xpagos:= 0
			xgastos:= 0
			For subpag:= 1 to len(aCuotas[subind,5])
				p:= aCuotas[subind,5,subpag,1]
				xpuni  += aCuotas[subind,5,subpag,2]
				xpagos += aCuotas[subind,5,subpag,3]
				xgastos+= aCuotas[subind,5,subpag,4]
				up:= aPagos[p,4]
			EndFor
			auxpunit:= xpuni
			dp:= 0
			if !sinpunit
				if VencimCuot(I)<myDate()
					if up>VencimCuot(I)
						dp:= myDate()-up
					else
						if mae_cred->diavenc2==0
							dp:= myDate()-VencimCuot(I)
						else
							if fstday(VencimCuot(I))==fstDay(myDate()) .or. mae_cred->diavenc2>=17
								dp:= myDate()-(fstday(VencimCuot(I))+mae_cred->diavenc2) // el dia 7 del mes en curso
							else
								dp:= myDate()-fstday(VencimCuot(I))
							endif
						endif
					endif
					xtasa:= mae_oper->TasaInt/30*dp
					xpuni+= max((SaldoCuot-(montocer+montocvs)),0)*xtasa
				endif
			else
				dp:= myDate()-max(VencimCuot(I),up)
			endif
			SaldoCuot-= auxpunit
			aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(xpuni,2),0,0,Round(AuxSaldo*PunitAux,2),0,0})
			aDatos[i,9]:= Round(AuxSaldo+Round(aDatos[i,8],2),2)
			aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
			aDatos[i,7]:= auxpunit
			aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(saldoseguro(i),6,0)+'³'+Str(aDatos[i,5],8,0)+'³'+Str(aDatos[i,6],10,2))
		else
			xvar:= 0
			if xtasavar
				if round(saldocuot,2)==mae_cred->impcuota
					xvar:= xvariacion
				endif
			endif
			xseg:= 0
			if mae_cred->seguro>0 .and. i<mae_cred->cuotas .and. !en_AJC(cod,cre) 
				xseg:= saldoseguro(I)
				if xseg>0
					aAdd(aSeguro,{i,xseg,0})
					if i<=mae_cred->(cuotas-cuotadeu+1)
						abonaseg+= xseg //el monto para pagar el seguro de la primer
					endif
					saldoseg+= xseg		
				endif
			endif
			aAdd(aDatos,{I,VencimCuot(I),up,dp,Round((SaldoCuot+xvar)*PunitAux,2),0,0,0,0,xvar})
			aDatos[i,6]:= Round((SaldoCuot+xvar)+Round(aDatos[i,5],2),2)
			//if mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4" .and. myDate()<=aDatos[i,2] .and. round(aDatos[i,6],2)>0 .and. !en_AJC(cod,cre) 
			if mae_cred->descpunt>0 .and. myDate()<=aDatos[i,2] .and. round(aDatos[i,6],2)>0 .and. !en_AJC(cod,cre) 
				//auxidescu:= round((mae_cred->impcuota*(mae_oper->descpunt/100)),2)
				auxidescu:= round((mae_cred->impcuota*(mae_cred->descpunt/100)),0) //cambiado por redondeo el 19/09/2023
				if aDatos[i,6]<auxidescu
					auxidescu:= aDatos[i,6]
				endif
				aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(xseg,6,0)+'³'+Str(aDatos[i,5],8,0)+'³'+Str(aDatos[i,6]-auxidescu,10,2))
				tSaldoPPC+= aDatos[i,6]-auxidescu
			else
				aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(xseg,6,0)+'³'+Str(aDatos[i,5],8,0)+'³'+Str(aDatos[i,6],10,2))
				tSaldoPPC+= aDatos[i,6]
			endif
		endif
		if aDatos[i,2]>lstday(myDate())
			//aca control de descuento
			if i==1
				tasadesc:= 6
			endif
			if saldocuot>capcuot
				tcapit+= capcuot
				tinter+= saldocuot-capcuot
			else
				tcapit+= saldocuot
			endif
		endif
		if nIsColor()==1
			do case
			case !empty(aDatos[i,6]) .and. aDatos[i,2]<f
				//cuota vencida
				if i==PrimCuotAdeu()
					// primer cuota impaga
					aAdd(aColor,{'R/G+','R/W+'})
				else
					aAdd(aColor,{'R/G','R/W'})
				endif
			case !empty(aDatos[i,6])
				//cuota impaga no vencida
				if i==PrimCuotAdeu()
					// primer cuota impaga
					aAdd(aColor,{'B/G+','B/W+'})
				else
					aAdd(aColor,{'B/G','B/W'})
				endif
			otherwise
				//cuota paga
				aAdd(aColor,{'W/G+','W/W+'})
			endcase
		else
			do case
			case !empty(aDatos[i,6]) .and. aDatos[i,2]<f
				//cuota vencida
				if i==PrimCuotAdeu()
					// primer cuota impaga
					aAdd(aColor,{'B/G+','I'})
				else
					aAdd(aColor,{'W/G+','I'})
				endif
			case !empty(aDatos[i,6])
				//cuota impaga no vencida
				if i==PrimCuotAdeu()
					// primer cuota impaga
					aAdd(aColor,{'B/G','I'})
				else
					aAdd(aColor,{'W/G','I'})
				endif
			otherwise
				//cuota paga
				aAdd(aColor,{'W/G','I'})
			endcase
		endif
		if abs(round(aDatos[i,6],2))>=0.01
			cuotasAdeuCtrl++
		endif
		tDias += aDatos[i,4]
		tPunit+= aDatos[i,5]
		tSaldo+= aDatos[i,6]
	EndFor
	//calculo de descuento anticipado
	if tcapit>0
		auxiinter:= tcapit*(((tasadesc/30)*(myDate()-mae_cred->fecalta))/100)
		if auxiinter < 25
			auxiinter:= 25
		endif
		if tinter>auxiinter
			descanti:= tinter-auxiinter
		else
			descanti:= 0
		endif
		if en_AJC(cod,cre) .and. !str(caj_cred->abogado,1)$"045"
			descanti:= 0
		endif
		if descanti>0
			//@ 1,35 Say "Pago anticipado: "+AllTrim(Str(tsaldo-descanti,10,2))+" Desc."+AllTrim(Str(descanti,10,2))
		endif
	endif
	//fin calculo
	esunaca:= .f.
	dxca:= 0
	descuxca:= 0
	abonaxca:= 0
	@23,55 Say saldoseg  Picture "9999.9" //tdias
	@23,62 Say tPunit Picture "99999.99"
	if mae_cred->codop$"PPC^PPR^PP1^PP2^PP3^PP4" .and. !en_AJC(cod,cre)
		auxisaldo:= tSaldoPPC
		@22,71 Say tSaldoPPC Picture "9999999.99"
		@23,71 Say tSaldo Picture "9999999.99"
		_descuppc:= round(tsaldo-tsaldoPPC,2)
	else
		auxisaldo:= tSaldo
		@23,71 Say tSaldo Picture "9999999.99"
		_descuppc:= 0
	endif
	empresas->(cmpreturn(mae_cred->emprecod,,1,.f.))
	if !en_ajc(cod,cre) .and. mae_cred->cuotadeu>2 .and. empresas->rubro<>2
		saldocap:= mae_cred->capital
		saldoint:= mae_cred->((impcuota*cuotas)-capital)
        ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred),,1,.t.))
        ImpuPago->(ordSetFocus(1))
        while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
			saldocap-= impupago->capital	 
			saldoint-= impupago->interes
			impupago->(dbskip())
		EndDo
		saldocap:= round(saldocap,2)
		saldoint:= round(saldoint,2)
		dxca:= 0
		//calculo de cancelacion anticipada automatico
		do case
		case mae_cred->cuotadeu==3
			dxca:= round((saldoint-_descuppc)*0.02,2)
		case mae_cred->cuotadeu>=3 .and. mae_cred->cuotadeu<=8
			dxca:= round((saldoint-_descuppc)*0.04,2)
		case mae_cred->cuotadeu>=9 .and. mae_cred->cuotadeu<=12
			dxca:= round((saldoint-_descuppc)*0.05,2)
		case mae_cred->cuotadeu>=13 
			dxca:= round((saldoint-_descuppc)*0.06,2)
		endcase
		if mae_cred->codop$"PPC^PPR^PP1^PP2^PP3^PP4" 
			abonaxca:= round(tSaldoPPC-dxca+mae_cred->gastos,2)
			descuxca:= round(tSaldo-(tSaldoPPC-dxca),2)
		else
			abonaxca:= round(tSaldo-dxca+mae_cred->gastos,2)
			descuxca:= round(dxca,2)
		endif
		auxi:= abonaxca+descuxca
		abonaxca:= round(abonaxca,0)
		descuxca:= round(auxi-abonaxca,2)         
		if descauto->(dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.))
			if descauto->importe>0 .and. descauto->fecha>=mydate()
				abonaxca:= descauto->importe
				descuxca:= round(auxi-abonaxca,2)        
				Error("Descuento autorizado por "+n_whoami(descauto->userid),"Cobrar $"+str(descauto->importe)+" para cancelar","valido hasta el "+dtoc(descauto->fecha))
			endif
		endif
		@15,04 Say "C.A.:"+str(abonaxca,10,2)+" D.:"+str(descuxca,10,2)
	endif    
	if cuotasAdeuCtrl!=mae_Cred->CuotAdeu
		Error("ERROR EN CANTIDAD DE CUOTAS ADEUDADAS",;
				"SE RECOMIENDA REORGANIZAR INDICES")
		if Confirm("SELECCIONE: ",{"ARREGLAR","CONTINUAR"})==1
			mae_cred->(nrLock())
			replace mae_cred->cuotAdeu with cuotasAdeuCtrl
			mae_cred->(ndbunlock())
			mae_cred->(dbCommit())
		endif
		Loop
	endif
	//ParaRenov()
	@ 23,02 Say "<Enter> Continuar  <Esc> Cancelar"
	auxr:= {}
	sumar:= 0
	sinseguro:= .f.
	sumarseg:= 0
	aKey:= {{43,{|r| lsumar:= aScan(auxr,r)==0, if(lsumar,aAdd(auxr,r),nil), if(lsumar,sumarseg+= val(substr(aStr[r],22,6)),nil), if(lsumar,sumar+=val(substr(aStr[r],38,10)),nil), if(lsumar,aStr[r]:= stuff(aStr[r],3,1,"*"),nil), auxseg:= if(sumar>=auxisaldo,0,sumarseg), say("Abonar: "+str(sumar+auxseg+mae_cred->gastos,10,2),1,59),1}},;
			{45,{|r| restarpos:= aScan(auxr,r), lrestar:= restarpos>0, if(lrestar,auxr[restarpos]:= 0,nil), if(lrestar,sumarseg-= val(substr(aStr[r],22,6)),nil), if(lrestar,sumar-=val(substr(aStr[r],38,10)),nil),if(lRestar,aStr[r]:= stuff(aStr[r],3,1,"³"),nil), auxseg:= if(sumar>=auxisaldo,0,sumarseg),say("Abonar: "+str(sumar+auxseg+mae_cred->gastos,10,2),1,59),-1}}}
	nChoice(8,34,21,76,aStr,aColor,PrimCuotAdeu(),,,,,,aKey)
	@ 23,02 Clear to 23,49
	if lastkey()==27
		loop
	endif

	if en_AJC(cod,cre)
		@ 6,02 Say "EN LEGALES (F3->MAS DATOS)" color nGetColor(14)
	endif
	if empty(Round(tSaldo,2)) .and. if(en_ajc(cod,cre),!Empty(caj_Cred->cancela),.t.)
		if !en_ajc(cod,cre) .and. str(statusacta(),1)$"12"
			@ 23,02 Say "*** FALTA CANCELAR ACTA ***  <F5> Cta.Cte Credito.  "
		else
			@ 23,02 Say "*** CREDITO CANCELADO ***    <F5> Cta.Cte Credito.  "
		endif
		@ 24,02 Say "<CTRL+F5> Comp.Fiscales      <F8> Cobrador.  "
		SK(@oldkey3,@oldkey5,@oldkey6,@oldkey8,@okaf8,@oldkeyas,cod,cre,cobdni,@oldkey10,.f.,@oldkey2,@oldkey7,@oldkeya5,@oldkeyat)
		nInkey(0)
		RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7,oldkeya5,oldkeyat)
		loop
	endif
	if pcre!=nil .or. mae_cred->Propio$NOPROPIO
		@ 23,02 Say "<F5> Ver Cta.Cte Credito  <F8> Cobrador"
		@ 24,02 Say "<CTRL+F5> Comp.Fiscales   <F9> Morator. <F10> Monto Cancelacion <F2> Pase <F7> Mensaje"
		SK(@oldkey3,@oldkey5,@oldkey6,@oldkey8,@okaf8,@oldkeyas,cod,cre,cobdni,@oldkey10,.t.,@oldkey2,@oldkey7,@oldkeya5,@oldkeyat)
		nInkey(0)
		RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7,oldkeya5,oldkeyat)
		//////////////////////////////////////////
		rtamorato:= EnMoratoria(cod,cre,nil,,tsaldo)
		if en_AJC(cod,cre)
			if rangos(caj_cred->abogado,20,40) .and. empty(caj_cred->cobrojud)
				rtamorato[1]:= .f.
			endif
		endif
		//
		if !rtamorato[1]
			smora:= .f.
			morator->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
			if morator->(codop+str(nroCred)==cod+Str(cre,10))
				smora:= .t.
			endif
		else
			smora:= .t.
		endif
		if smora
			BEEP_ERROR()
			BEEP_ERROR()
			BEEP_ERROR()
			BEEP_ERROR()
			if rtamorato[1]
				if !rangos(caj_cred->abogado,20,40)
					if alltrim(moracred->userid_a)<>"INCOB"
						if rtamorato[7]=="A"
							Error("Ver moratoria")
							cPlanMora()
						endif
					else
						Error("CREDITO EN MORATORIA INCOBRABLES","VENC:"+dtoc(rtamorato[9]))
					endif
				endif
				if rtamorato[7]=="C"
					Error("Ver moratoria")
					cPlanMora(tSaldo)
				endif
			else
				Error("CREDITO EN MORATORIA")
			endif
		else
			if rtamorato[21]=="A" .and. rangos(rtamorato[9],mydate()-5,mydate()-1)
				error("Tiene moratoria q vencio el: "+dtoc(rtamorato[9]))
			endif
		endif
		////////////////////////////////////////// fin de imprimir moratoria en F2
		loop
	endif
	while .t.
		xpierdeppc:= .f.
		xtaraldia:= .t.
		xmintardia:= 0
		abona:= round(aDatos[nPrimCuotAdeu(),6],2)
		xSalGast:= 0
		xPSaldoTarj:= 0
		xDSaldoTarj:= 0
		pagoanti:= 0
		if tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.)) 
			if en_ajt(tarjetas->titular,,tarjetas->ntarj) 
				if empty(caj_tarj->cancela)
					xpierdeppc:= .t.      
				endif   
			endif	    
		endif
		if !en_ajc(cod,cre) .and. tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.)) .and. !en_ajt(tarjetas->titular,,tarjetas->ntarj)
			GetCAnt() //cambiado 08/08/06
			dCierreAnt:= cierres->fecCierre
			xdescds3:= 0
			xsdia:= 0
			xdsdia:= 0
			tienetarjeta:= .t.
			tarje:= saldo_tarj(Mae_cred->codsolic,@xInteres,@xIntCob,@xNroLiq,@wtarje,@xCartas,,,,,@xSalGast,,@xDInteres,@xDIntCob,@DTarje,,,,@xsdia,@xdsdia,@xInteresF,@xIntCobF,@xInteresP,@xIntCobP)
			if xsdia<0
				pagoanti:= -xsdia
			endif
			cta_tarj->(dbSetOrder(1))
			cta_tarj->(dbSeek(str(tarjetas->titular),.f.))
			while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
				if cta_tarj->moneda=="D"
					xDSaldoTarj+= cta_tarj->(debe-haber)
				else
					xPSaldoTarj+= cta_tarj->(debe-haber)
				endif
				if Cta_Tarj->CodInt==12 // descuentos
					if Cta_tarj->fecmov>=dCierreAnt+1 .and. Cta_tarj->fecmov<=myDate()
						if alltrim(cta_tarj->userid)=="DS3"
							xdescds3+= Round(Cta_tarj->(Haber-Debe),2)
						endif
					endif
				endif
				cta_tarj->(dbSkip())
			endDo
			liquida->(ordSetFocus(2))
			liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
			liquida->(dbSkip(-1))
			liquida->(ordSetFocus(1))
			//ppcaca1
			if liquida->Titular==tarjetas->titular .and. liquida->feccierre<myDate()
				//solo comparo saldos positivos.- antes del 18/3/2009 el saldo era el 50% rodrigo
				if max(tarje,0) > round(max(0,liquida->(sald_act)/2),2)  //solo comparo saldos positivos
					xtaraldia:= .f.
				endif
				if max(dtarje,0) > round(max(0,liquida->(dsald_act)/2),2)  //solo comparo saldos positivos
					xtaraldia:= .f.
				endif
				if xtaraldia
					xmintardia:= 0
				else
					xmintardia:= round(max(0,liquida->(sald_act+dsald_act)/2),2) - max(tarje+dtarje,0)
				endif
				/////////////////////
				//solo comparo saldos positivos
				if max(tarje,0) > round(max(0,liquida->(sald_act*((pagomin-5)/100))),2)  
					xtaraldia:= .f.
				endif
				if max(dtarje,0) > round(max(0,liquida->(dsald_act*((pagomin-5)/100))),2)  
					xtaraldia:= .f.
				endif
				if xtaraldia
					xmintardia:= 0
				else
					xmintardia:= round(max(0,liquida->((sald_act+dsald_act)*((pagomin-5)/100))),2) - max(tarje+dtarje,0)
				endif
				if liquida->compds3>0 .and. myDate()<=liquida->fecvenc .and. xdescds3==0
					nDS3:= liquida->compds3
					tarje-= nDS3
				endif
			endif
		else
			tarje:= 0
			dtarje:= 0
			wtarje:= .f.
		endif
		auddescu:= .f.
		descu:= 0
		descauto:= 0
		gasto:= Mae_Cred->Gastos-auxigastos
		gastotarj:= xSalGast
		descuTarj:= nDS3
		tarje-= round(gastotarj,2)
		//
		rtamorato:= EnMoratoria(cod,cre,nil,,tsaldo)
		if en_AJC(cod,cre)
			if rangos(caj_cred->abogado,20,40) .and. empty(caj_cred->cobrojud)
				rtamorato[1]:= .f.
			endif
		endif
		//
		if !rtamorato[1]
			smora:= .f.
			pagosmor:= 0
			morator->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
			if morator->(codop+str(nroCred)==cod+Str(cre,10))
				smora:= .t.
				pagosmor:= 0
				morapag->(cmpReturn(cod+Str(cre,10),,1,.t.))
				while morapag->(!Eof() .and. codop==cod .and. nrocred==cre)
					if Rangos(morapag->FecPago,morator->fecha,morator->fecven)
						pagosmor+= morapag->monto
					endif
					morapag->(dbSkip())
				enddo
				stmora:= morator->montoCR-pagosmor
				abona:= morator->montoCR-pagosmor
				descu:= tSaldo-abona
				gasto:= 0
				descuTarj:= 0
				tarje:= 0
				dtarje:= 0
				gastotarj:= 0
			endif
		else
			smora:= .t.
			pagosmor:= rtamorato[5]
			abona   := rtamorato[11]
			stmora  := rtamorato[3]
			phono   := rtamorato[17]
			thono   := rtamorato[15]
			descu   := 0
			gasto   := 0
			if abs(abona-stmora)<0.001
				if tSaldo>stmora
					descu:= tSaldo-stmora
				else
					gasto:= stmora-tSaldo
					abona-= gasto
				endif
			else
				if tSaldo<Abona //agregado para que se carguen gastos
					gasto:= Abona-tSaldo
					Abona-= gasto
				endif
			endif
			descuTarj:= 0
			tarje:= 0
			dtarje:= 0
			gastotarj:= 0
		endif
		if smora
			BEEP_ERROR()
			BEEP_ERROR()
			BEEP_ERROR()
			BEEP_ERROR()
			if rtamorato[1]
				if !rangos(caj_cred->abogado,20,40)
					if alltrim(moracred->userid_a)<>"INCOB"
						if rtamorato[7]=="A"
							cPlanMora()
						endif
						volver:= .f.
						ok4:= SetKey(K_F4,{|| volver:= .t.,pasePlanMora("C",tsaldo)})
						Error("CREDITO EN MORATORIA","F4 - Cambio Plan","PLAN ACT.:"+rtamorato[7]+if(rtamorato[7]=="A"," VENC:"+dtoc(rtamorato[9]),""))
						SetKey(K_F4,ok4)
						if volver
							Loop
						endif
					else
						Error("CREDITO EN MORATORIA INCOBRABLES","VENC:"+dtoc(rtamorato[9]))
					endif
				endif
				if rtamorato[7]=="C"
					cPlanMora(tsaldo)
				endif
			else
				Error("CREDITO EN MORATORIA")
			endif
		else
			if rtamorato[21]=="A" .and. rangos(rtamorato[9],mydate()-5,mydate()-1)
				error("Tiene moratoria q vencio el: "+dtoc(rtamorato[9]))
			endif
		endif
		@ 23,02 Say "<F5> Ver Cta.Cte Credito  <F8> Cobrador"
		@ 24,02 Say "<CTRL-F5> Compr. Fiscales <F9> Morator. <F10> Monto Cancelacion <F2> Pase <F7> Mensaje"
		SK(@oldkey3,@oldkey5,@oldkey6,@oldkey8,@okaf8,@oldkeyas,cod,cre,cobdni,oldkey10,.t.,@oldkey2,@oldkey7,@oldkeya5,@oldkeyat)
		oldkey4:= SetKey(K_F4)
		oldkey9:= SetKey(K_F9)
		SetKey(K_F4,{|| xx:= SetKey(K_F4,oldkey4),verCam(),SetKey(K_F4,xx)})
		SetKey(K_CTRL_F4,{|| CartaAboInt(,cod,cre,23,myDate())})
		regmora:= 0
		emiteanti:= .f.
		if .f. //rangos(caj_cred->abogado,20,40)
			if caj_cred->Abogado<>30
	 
				if !empty(caj_cred->cobrojud)
					Error("Se le puede cobrar al cliente")
				else
					Error("No Se le puede cobrar al cliente","Atencion")
				endif
				//calcular el monto para cancelar
				nnPagos:= nnGastos:= nnDeudaIni:= 0
				xda:= 0
				xfda:= ctod("")
				xuda:= ""
				xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
				aah:= gethono(cod,cre) //caj_cred->hono
				auxihono:= 0
				for ah:= 1 to len(aah)
					if aah[ah,1]<>30
						auxihono+= aah[ah,5]
					endif
				endfor

				if auxihono<=0
					auxihono:= 0
				endif
				if !Empty(caj_cred->GestJud)
					Error("Credito con Embargo Diligenciado") //,"Monto para cancelar "+AllTrim(Str(nnDeudaIni+nnGastos+xPuniJ-nnPagos,10,2)),"mas "+alltrim(str(auxihono,10,2))+" de honorarios")
				else
					Error("Credito sin Embargo Diligenciado") //,"Monto para cancelar "+AllTrim(Str(nnDeudaIni+nnGastos+xPuniJ-nnPagos,10,2)),"mas "+alltrim(str(auxihono,10,2))+" de honorarios")
				endif
			endif
			if !empty(caj_cred->fec2) .or. caj_cred->abogado==30
				moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
				if !(moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate())
					if caj_cred->abogado<>30
						if !Empty(caj_cred->cobrojud)
							MoraAboCr()
							//ojo si no firmo plan no deberia poder continuar
							moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
							if !(moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate())
								if !Autorizado("SUPER")
									Error(n_WhoAmi(),"NO ESTA AUTORIZADO A","CONTINUAR SIN UN PLAN CARGADO")
									loop
								endif
							endif
						else
							ACPlanMora(.f.)
						endif
					endif
				endif
			endif
		else
			carmora->(dbSetOrder(1))
			if carmora->(dbSeek(mae_cred->(codop+str(nrocred)),.f.,.t.))
				if carmora->fecven>=myDate()
					SetKey(K_F9,{|| xx:= SetKey(K_F9,oldkey9),PlanMoraCr(carmora->importe),kesc(),SetKey(K_F9,xx)})
					xcarmora:= .t.
				else
					SetKey(K_F9,{|| xx:= SetKey(K_F9,oldkey9),moratoria(),kesc(),SetKey(K_F9,xx)})
				endif
			else
				SetKey(K_F9,{|| xx:= SetKey(K_F9,oldkey9),moratoria(),kesc(),SetKey(K_F9,xx)})
			endif
		endif
		SetKey(K_ALT_S,{|| xx:= SetKey(K_ALT_S,oldkeyAS),ReimprimeCredito(mae_cred->codop,mae_cred->nrocred),SetKey(K_ALT_S,xx)})
		if mae_oper->mutual .and. mae_cred->mutual!="N"
			descu:= mae_cred->(impcuota*(mae_oper->descmut/100))
			abona-= descu
			gasto:= 0
		endif
		benefaux:= 0
		beneficio:= 0
		aBenefxCuota:= {}
		benppc:= 0
		//if mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4"
		if mae_cred->descpunt>0
			//aca ver tarjeta al dia
			if !(en_AJC(cod,cre) .or. xpierdeppc) //ppcaca2 y no esta en extrajudicial de tarjeta (sin cancelar) o si esta en activos
				//de tarjeta de credito la tarjeta tiene que tener el ultimo resumen pago 
				//el 100%
				//benppc:= round(mae_cred->impcuota*(mae_oper->descpunt/100),2)
				benppc:= round(mae_cred->impcuota*(mae_cred->descpunt/100),0) //cambiado por redondeo el 9/09/2023
				for i:= 1 to len(aDatos)
					if aDatos[I,6]>0 .and. myDate()>aDatos[I,2] //esta vencida
						benppc:= 0
						exit
					endif
				endfor
			endif
		else
			if left(mae_cred->codop,2)=="PP" //.and. xtaraldia
				beneficio:= mae_cred->impcuota //mae_cred->(capital*(mae_cred->porcpunt/100))
				for i:= 1 to len(aDatos)
					vtoaux:= VencimCuot(I)
					if vtocred->(cmpreturn(vtoaux,,1,.f.))
						vtoaux:= vtocred->nuevto
					endif
					if vtoaux<aDatos[i,3] //esto es para controlar el premio puntualidad
						beneficio:= 0
						exit
					else
						if val(str(aDatos[i,5],10,2)) > val(str(mae_cred->impcuota,10,2)) .or. aDatos[i,4] > 0 //esto es para controlar el premio puntualidad
							beneficio:= 0
							exit
						endif
					endif
				endfor
				if beneficio > 0
					//ver tarjeta
					vtoaux:= VencimCuot(1)
					//busco en la tarjeta de credito si esta al dia
					//en todos los resumenes
					liquida->(dbSetOrder(2))
					liquida->(dbSeek(str(mae_cred->codsolic)+str(year(vtoaux),4)+str(month(vtoaux),2),.t.))
					while liquida->(!Eof() .and. titular==mae_cred->codsolic)
						if liquida->(sald_act+dsald_act)>0 .and. liquida->FECVENC<myDate()
							//veo que se haya pagado el 50% del resumen
							//y antes del dia de vencimiento
							xpt:= 0
							cta_tarj->(dbSetOrder(1))
							cta_tarj->(dbSeek(str(liquida->titular)+dtos(liquida->feccierre),.t.))
							while cta_tarj->(!Eof() .and. titular==liquida->titular .and. fecmov<=liquida->fecvenc)
								if cta_tarj->codint==2 .or. cta_tarj->codint==10 .or. cta_tarj->codint==13 .or. cta_tarj->codint==12
									xpt+= cta_tarj->(haber-debe)
								endif
								cta_tarj->(dbSkip())
							enddo
							//ojo pagomin pago minimo resumen esto sigue la mitad del resumen
							if round(liquida->(sald_act+dsald_act)/2,2) > round(xpt,2)
								beneficio:= 0
								Error("Pierde el beneficio ver Resumen de Tarjeta","vto:"+dtoc(liquida->fecvenc))
								exit
							endif
						endif
						liquida->(dbSkip())
					enddo
					liquida->(dbSetOrder(1))
	
				endif
			endif
		endif
		xPagDol:= 0
		pagodolar:= 0
		descudolar:= 0
		if !emiteanti
			if en_AJC(cod,cre)
				aah:= gethono(cod,cre) //,caj_cred->abogado)
				strha:= {}
				auxha:= {}
				auxihono:= 0
				abohono:= caj_cred->abogado
				if len(aah)>0
					for ah:= 1 to len(aah)
						auxihono+= aah[ah,5]
						aAdd(strha,Abogado->(cmpReturn(aah[ah,1],{|| Nombre},1,.f.,.t.))+" Reg."+str(aah[ah,2],8,2)+" Saldo: "+str(aah[ah,5],8,2))
						aAdd(auxha,ah)
					endfor
					while .t.
						ah:= confirm("Honorarios de:",strha,3,3,"M")
						if ah==0
							auxihono:= 0
						else
							auxihono:= aah[auxha[ah],5]
							abohono:= aah[auxha[ah],1]
							if auxihono<=0
								loop
							endif
						endif
						exit
					enddo
				endif
				if rangos(abohono,20,40) .and. auxihono>0 .and. empty(caj_cred->fec3)
					thono:= auxihono
					thono:= round(thono,2)
					phono:= 0 //thono
					deschono:= 0
					if phono>0
						nRecu(5,5,10,70)
						@ 6,6 Say "Abogado: "+Abogado->(cmpReturn(abohono,{|| Nombre},1,.f.,.t.))
						@ 7,6 Say "Saldo Hono: "+str(thono,10,2)
						@ 8,6 Say "Pago Hono.:" Get phono    Picture "9999999.99" valid phono>=0 .and. phono<=thono
						@ 9,6 Say "Desc.Hono.:" Get deschono Picture "9999999.99" valid deschono>=0 .and. phono+deschono<=thono
						read
						xsale:= .f.
						if lastkey()<>27
							if deschono>0
								if !n_Login()
									return
								endif
								if !Autorizado("EXTRASUP")
									Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
									return
								endif
							endif
							if phono>0
								aFPH:= FormaPago(phono,0,.t.,.f.,.f.,caj_cred->abogado,,0,.f.)
								if !empty(aFPH)
									if confirm("Confirma datos",{"Si","No"})==1
										//grabo el cobro de honorarios
										//y emito el recibo corresp.
										rechono:= ActRecurso(54)
										honocred->(ndbAppend())
										replace honocred->reciboh with rechono
										replace honocred->codop   with cod
										replace honocred->nrocred with cre
										replace honocred->fecPago with myDate()
										replace honocred->Monto   with phono
										replace honocred->Descu   with deschono
										replace honocred->abogado with abohono
										replace honocred->pesos   with aFPH[3]
										replace honocred->dolar   with aFPH[4]
										replace honocred->bonos   with aFPH[5]
										replace honocred->lecop   with aFPH[14]
										replace honocred->numtira with prntira(aFPH,strzero(rechono,8),myDate(),"REC.HONO.")
										prnHono(rechono,phono,thono,honocred->numtira,deschono,abohono)
										xsale:= abs(round(thono-(phono+deschono),2))<=0.001
									endif
								endif
							else
								if deschono>0
									if confirm("Confirma datos",{"Si","No"})==1
										//grabo el descuento de honorarios
										//y emito el recibo corresp.
										honocred->(ndbAppend())
										replace honocred->codop   with cod
										replace honocred->nrocred with cre
										replace honocred->fecPago with myDate()
										replace honocred->Descu   with deschono
										replace honocred->abogado with abohono
										xsale:= abs(round(thono-(phono+deschono),2))<=0.001
									endif
								else
									xsale:= .t.
								endif
							endif
						endif
						if !xsale
							return
						else
							thono:= 0
							phono:= 0
							deschono:= 0
						endif
					endif
				endif
				if caj_cred->pagosapr>0
					abona:= caj_cred->pagosapr
				endif
			endif
			auxipago:= 0
			auxabona:= abona
			if mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4"
				if round(abona,2)<round(benppc,2)
					benefaux:= abona
					abona:= 0
				else
					benefaux:= benppc
					abona-= benppc
				endif
			else
				benefaux:= beneficio
			endif
			if sumar==0
				//calcular en forma automatica el sumar de las cuotas vencidas
				sumar:= 0 //mae_cred->gastos
				for r:= 1 to len(aStr)
					_vto:= ctod(substr(aStr[r],4,8))
					segcta:= val(substr(aStr[r],22,6))
					saldocta:=val(substr(aStr[r],38,10))
					if segcta>0 .and. _vto<=lstday(mydate())
						sumarseg+= segcta
					endif
					if saldocta>0 .and. _vto<=lstday(mydate())
						sumar+= saldocta
					endif			 
					if _vto>lstday(mydate()) .and. _vto<=lstday(lstday(mydate())+1)
						if sumar==0 .and. sumarseg==0
							if segcta>0 
								sumarseg+= segcta
							endif
							if saldocta>0 
								sumar+= saldocta
							endif			 
						endif
					endif
				endfor
			endif
			if sumar>=auxisaldo
				sinseguro:= .t.
				sumarseg:= 0
			endif	       
			auxabonar:= round(sumar+sumarseg+mae_cred->gastos,2)
			auxabonartar:= 0
			if tienetarjeta
				auxabonartar:= round(tarje,2)
			endif
			srauxabonar:= round(auxabonar,2)
			srauxabonartar:= round(auxabonartar,2)
			redondeo:= round((auxabonar+auxabonartar)-int(auxabonar+auxabonartar),2)
			if redondeo>0
				redondeo:= 1-redondeo
				if auxabonartar>0
					auxabonartar+= redondeo
				else
					auxabonar+= redondeo
					if auxabonar>auxisaldo+mae_cred->gastos
						if tienetarjeta .and. round(xPSaldoTarj,2)>=0.01
							auxabonartar+= round(auxabonar-(auxisaldo+mae_cred->gastos),2)
						endif
						auxabonar:= auxisaldo+mae_cred->gastos
					endif
				endif
				redondeo:= (auxabonar+auxabonartar)-(srauxabonar+srauxabonartar)
			endif
			@ 1,38 Say "|"+space(39)
			@ 2,38 Say "|"+space(39)
			@ 3,38 Say "|"+space(39)
			@ 1,40 Say space(12)+str(srauxabonar,8,2)+" Cred:" Get auxabonar Picture "9999999.99" valid {|| say(str(auxabonar+auxabonartar,10,2),3,67),auxabonar>0 .and. round(auxabonar,2)<=round(auxisaldo+mae_cred->gastos,2)}
			if tienetarjeta 
				auxpm:= round(liquida->(sald_act*pagomin/100),2)
				if tarje>0
					if round(tarje,2) > round(liquida->(sald_act*(100-pagomin)/100),2)
						auxpm:= round(tarje,2) - round(liquida->(sald_act*(100-pagomin)/100),2)
					else
						auxpm:= 0
					endif
				else
					auxpm:= 0
				endif	       
				if auxpm>0
					minredo:= round((auxpm+auxabonar)-int(auxpm+auxabonar),2)
					if minredo>0
						minredo:= 1-minredo
						minredo:= round(auxpm+minredo,2)
					else
						minredo:= round(auxpm,2)
					endif
				else
					minredo:= 0
				endif
				@ 2,40 Say "SPM"+str(minredo,8,2)+" "+str(srauxabonartar,8,2)+" Tarj:" Get auxabonartar Picture "9999999.99" valid {|| say(str(auxabonar+auxabonartar,10,2),3,67), auxabonartar>=0}
			endif       		  
			@ 3,40 Say "Redondeo "+str(redondeo*100,2)+" Cent.   Total: "+str(auxabonar+auxabonartar,10,2)
			read
			if lastkey()<>27
				tarje:= auxabonartar
				if round(auxabonar,2)>=round(auxisaldo+mae_cred->gastos,2)
					sumarseg:= 0
					sinseguro:= .t.
					sumar:= round(round(auxabonar,2)-round(sumarseg+mae_cred->gastos,2),2)
				else
					//aca hay que repartir el auxabonar de la siguiente manera
					//primero a los gastos del credito
					//luego al monto del credito vencido primero seguro luego cuota
					//luego a la primer cuota que vence en este mes 
					sinseguro:= .f.
					auxabonar-= min(mae_cred->gastos,auxabonar)
					sumarseg:= 0
					sumar:= 0
					for r:= 1 to len(aStr)
						segcta:= val(substr(aStr[r],22,6))
						saldocta:=val(substr(aStr[r],38,10))
						if segcta>0
							sumarseg+= min(segcta,auxabonar)
							auxabonar-= min(segcta,auxabonar)
						endif
						if saldocta>0
							sumar+= min(saldocta,auxabonar)
							auxabonar-= min(saldocta,auxabonar)
						endif			 
					endfor
				endif
			else
				sumar:= 0
				sumarseg:= 0
				sinseguro:= .f.
			endif
			if xsegurook
				abona:= 0
				abonaseg:= 0
				descu:= tsaldo+gasto
				@ 16,22 Get abona Picture "9999999.99" when .f.
				@ 17,12 Get gasto Picture "999999.99" when .f.
				@ 18,22 Get descu Picture "9999999.99" when .f.
			else
				if sinseguro
					abonaseg:= round(0,2)
				else
					if round(sumarseg,2)>0
						abonaseg:= round(sumarseg,2)
					endif
				endif
				if round(sumar,2)>0
					abona:= round(sumar,2)
				endif
				aBenefxCuota:= {}
				altd()
				@ 16,22 Get abona Picture "9999999.99" valid valiAbo(abona,gasto,smora,stmora)
				@ 17,12 Get gasto Picture "999999.99" when {|| gasto:= if(smora,if(abona==auxabona,gasto,0),gasto),.f.}
				@ 17,26 Get abonaseg Picture "9999.99" when saldoseg>0 valid abonaseg>=0 .and. round(abonaseg,2)<=round(saldoseg,2)
				@ 18,22 Get descu Picture "9999999.99" when {|| beneficio:= benefaux,;
																descu:=if(smora,;
																if(abona==stmora,descu,0),; //else
																if(CtrlPuntual(@abona,@descu,tsaldo,@beneficio,aDatos,@aBenefxCuota,.f.),descu,descu)),;
																if(descu<>0,say("("+alltrim(str(descu))+")",18,10),''),;
																!smora};
															valid ValiDescu(@descu,tsaldo,gasto,abona,@beneficio,aDatos,@aBenefxCuota,abonaxca,descuxca)
														//descu==0 .or. (rangos(descu,0,round(tsaldo+gasto-abona,2))) // .and. if(abs(round(descu,2)-round(tsaldo+gasto-abona,2))<0.001 .and. descu>0,CtrlPuntual(@abona,@descu,tsaldo,@beneficio,aDatos,@aBenefxCuota,.t.),.t.))
			endif						
			if mae_oper->mutual .and. mae_cred->mutual!="N"
				tarje:= 0
				dtarje:= 0
				gastotarj:= 0
				descutarj:= 0
			else
				if dtarje>0
					Error("Hay Saldo en dolares de tarjeta",str(dTarje,10,2))
				endif
				//calcular si hay descuento por plan j

				auxipago:= tarje+gastotarj
				dtarje:= 0
				@ 19,14 Get tarje Picture "9999.99" when !en_ajc(cod,cre) .and. tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.)) .and. !en_ajt(tarjetas->titular,,tarjetas->ntarj)  valid rangos(tarje,0)
				@ 20,22 Get gastotarj Picture "9999999.99" when .f.
				@ 21,22 Get descuTarj Picture "9999999.99" when tarje>0 Valid rangos(descuTarj,0,tarje+gastoTarj)
			endif
			okn:= setkey(K_ALT_N,{|| nota_credito_descuento_if(mae_cred->codop,mae_cred->nrocred)})
			Read
			setkey(K_ALT_N,okn)
			concer:= .t.
			if lastkey()<>27
				//controlar si se modifico el descuento sobre los beneficios de puntualidad
				if abs(descu-beneficio)>0.01
					beneficio:= 0
					benppc:= 0
					aBenefxCuota:= {}
				endif	    
				//controlar el descuento por puntualidad
				// desbloqueado el 18/3/2009 aca bloqueado por el mes de diciembre
				xfalta:= 0
				if beneficio>0 .and. descu>0
					if !tarjaldia(@xfalta)
						if round(tarje+gastotarj+descutarj,2)<round(xfalta,2)
							Error("Faltan $"+alltrim(str(xfalta-(tarje+gastotarj+descutarj),10,2))+" en la tarjeta","Pierde el beneficio puntualidad","Ingrese clave de supervisor para no perder el beneficio")
							//ingresar clave para no perder el beneficio
							//11/03/2015
							if n_Login()
								if !Autorizado("EXTRASUP")
									descu:= 0
									beneficio:= 0
									benppc:= 0
									aBenefxCuota:= {}
									Error("Perdio el beneficio")
								endif
							else
								descu:= 0
								beneficio:= 0
								benppc:= 0
								aBenefxCuota:= {}
								Error("Perdio el beneficio")
							endif
						endif
					endif
				endif
				if round(tarje+gastotarj+descutarj,2) < round(xmintardia,2) .and. beneficio>0
					Error("El beneficio por puntualidad","Se pierde por falta de pago","en la tarjeta")
					descu:= 0
					beneficio:= 0
				endif
				//fin control
				lsalida:= .f.
				// ver si alcanza para la cuota o si tomo a cuenta
				if !emiteanti
					if (CERVU .or. CVS .or. tanticipo>0)
						concer:= .t.
						if xpagocon==1 .or. tanticipo>0
						else
							MontoCER:= 0
							xCER:= 0
							MontoCVS:= 0
							xCVS:= 0
							Gasto:= mae_cred->Gastos
							For i:= 1 to len(aDatos)
								aDatos[i,7]:= 0
								aDatos[i,6]:= aDatos[i,9]
								aDatos[i,5]:= aDatos[i,8]
							endFor
						endif
					endif
				endif
				if thono > 0
					if rtamorato[7]=="C"
						auxihono:= phono
						hscr:= saveScreen()
						nrecu(5,5,9,40)
						@ 6,6 Say "Abogado: "+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.,.t.))
						@ 7,6 Say "Saldo de Honorarios: "+str(thono,10,2)
						@ 8,6 Say " Pago de honorarios:" Get phono Picture "9999999.99" valid phono >= auxihono .and. phono<=thono
						Read
						restore Screen From hscr
					else
						auxihono:= phono
						hscr:= saveScreen()
						nrecu(5,5,9,40)
						@ 6,6 Say "Abogado: "+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.,.t.))
						@ 7,6 Say "Saldo de Honorarios: "+str(thono,10,2)
						@ 8,6 Say " Pago de honorarios:" Get phono Picture "9999999.99" valid phono >= 0 .and. phono<=thono
						Read
						restore Screen From hscr
					endif
				endif
			else
				//pulse esc en el read de los datos
				lsalida:= .t.
			endif
		else
			lsalida:= .f.
			smora:= .t.
			moracred->(dbGoto(regmora))
			if moracred->planact=="C"
				phono:= moracred->antihono
				thono:= moracred->hono
				abona:= moracred->anti
			else
				phono:= moracred->hono
				thono:= moracred->hono
				abona:= moracred->plan_a
			endif
			benefaux:= 0
			gasto:= 0
			descu := 0
			tarje:= 0
			dtarje:= 0
			gastotarj:= 0
			descutarj:= 0
			if round(abona,2)>round(tSaldo,2)
				gasto+= Round(abona-tSaldo,2)
				gastosjudi:= Round(abona-tSaldo,2)
				abona-= gastosjudi
			endif
			keyboard chr(13)
			inkey(0)
		endif
		RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7,oldkeya5,oldkeyat)
		SetKey(K_F4,oldKey4)
		SetKey(K_F9,oldKey9)
		@ 23,02 Clear to 24,49
		if !sMora .and. !(mae_oper->mutual .and. mae_cred->mutual!="N")
			//gasto:= Mae_Cred->Gastos
			if abona<0
				gasto:= gasto+abona
				abona:= 0
			endif
			gastotarj:= xSalGast
		endif
		@ 22,22 Say abona+gasto+tarje+dtarje+gastotarj+phono+abonaseg Picture "9999999.99" color "W+*"
		if LastKey()==27
			exit
		endif
		abog:= 0
		if en_ajc(cod,cre)
			abog:= caj_Cred->abogado
			if abog==0
				abog:= 4
			endif
		endif
		auditar:= .f.
		if !en_ajc(cod,cre)
			if mae_oper->mutual .and. mae_cred->mutual!="N"
				if pvez
					if !n_Login()
						Return
					endif
					if !Autorizado("SUPER")
						Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
						Loop
					endif
				endif
				pvez:= .f.
				xmodo:= 3
			else
				xmodo:= 1
			endif
		else
			xmodo:= 1
		endif
		if en_ajc(cod,cre) .and. !str(caj_cred->abogado,1)$"045" //.and. empty(caj_cred->fec3)
			exit
		else
			if xsegurook
				exit
			else
				do case
				case smora .and. abona+gasto>0
					exit	      
				case round(abona-descu,2)>round(tSaldo,2)
					Error("ERROR EN CARGA DE DATOS",;
						"USTED ESTA ABONANDO UN IMPORTE MAYOR QUE EL SALDO",;
						"VERIFIQUE Y VUELVA A INTENTAR.")
					Loop
				case abs(round(abona+gasto,2))<0.001 //error cambiado el 9/9/03 (-descu)
					Error("ERROR EN CARGA DE DATOS",;
						"NO SE PUEDE EMITIR RECIBOS CON IMPORTE CERO",;
						"VERIFIQUE Y VUELVA A INTENTAR.")
					if !n_Login()
						Loop
					endif
					if !Autorizado({"SUPER","SUPLENTE"})
						Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
						loop
					endif
					auddescu:= .t.
					exit
				case (round(descu,2)>round(abona+gasto,2) .and. !smora) 
					if beneficio>0 .and. descu>0 .and. abs(beneficio-descu)<=0.10
						exit
					else
						Error("ERROR EN CARGA DE DATOS",;
							"USTED ESTA DESCONTANDO UN IMPORTE MAYOR QUE EL PAGO",;
							"VERIFIQUE Y VUELVA A INTENTAR.")
						if !n_Login()
							Loop
						endif
						if !Autorizado({"SUPER","SUPLENTE"})
							Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
							loop
						endif
						auddescu:= .t.
						exit
					endif
				otherwise
					exit
				endCase
			endif
		endif
	endDo
	descauto:= 0
	if lastkey()!=27 .and. round((descu-descudolar)+descuTarj,2)<>0 .and. !smora
		if xsegurook
			xctrl1:= .f.
			//si tiene seguro de vida no controlo el descuento
		else
			if descuxca>0 .and. round(descu,2)==round(descuxca,2) .and. abs((abonaxca+descuxca)-(abona+descu))<0.01 
				xctrl1:= .f.
			else
				if beneficio>0
					xctrl1:= round(descu,2)<>round(beneficio,2) .and. descu>0
					//si hay un beneficio y un descuento solo se controla si son distintos
				else
					xctrl1:= round((descu-descudolar),2)>0
					//si no hay un beneficio solo se controla si hay algun descuento
				endif
			endif   
		endif
		if nDS3>0
			xctrl2:= round(descutarj,2)<>round(nDS3,2) .and. descutarj>0
			//si hay un beneficio y un descuento solo se controla si son distintos
		else
			xctrl2:= round(descutarj,2)>0
			//si no hay un beneficio solo se controla si hay algun descuento
		endif
		if xctrl1 .or. xctrl2
			//aca ver lo de la clave
			if !(mae_oper->mutual .and. mae_cred->mutual!="N")
				//control del descuento
				if !n_Login()
					Return
				endif
				if defunc->(dbseek(mae_cred->codsolic,.f.))
					//si es un fallecido si acepta el descuento
					if !Autorizado({"SUPER","SUPLENTE"})
						Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
						loop
					endif
				else
					if descu>descuxca .and. descuxca>0
						if !Autorizado("EXTRASUP")
							Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
							loop
						endif   
					else
						if !Autorizado({"SUPER","SUPLENTE"})
							Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
							loop
						endif
					endif
				endif
				autorizaxca:= .f.
				if descu>descuxca .and. abs((abonaxca+descuxca)-(abona+descu))<0.01 
					if Autorizado("EXTRASUP")
						if confirm("Autoriza Gasto Cancelacion:",{"No","Si"})==2
							autorizaxca:= .t.
						endif
					endif	        
				endif
				//descuento autorizado por x persona
				descauto:= descu+descutarj
			endif
		endif
	endif
	if lastkey()!=27 .and. en_ajc(cod,cre)
		sssaaa:= .f.
		save Screen to scraux
		_numrec:= 0
		__Recibo:= ""
		impreJu:= "S"
		xMarti:= " "
		if str(caj_cred->abogado,1)$"045"
			if smora
				if round(abona-descu+gasto,2)>=round(stmora,2)
					xCancela:= "S"
				else
					xCancela:= "N"
				endif
			else
				if round(abona-descu,2)>=round(tSaldo,2)
					xCancela:= "S"
				else
					xCancela:= "N"
				endif
			endif
		else
			xCancela:= " "
		endif
		xPuniJ:= 0
		if !emiteanti
			sssaaa:= .t.
			nRecu(10,10,14,40)
			@ 11,11 Say "Cancela:" Get xCancela Picture "!" valid xCancela$"SN"
			impreJu:= "S"
			xMarti:= "N"
			Read
		else
			if moracred->planact=="C"
				xCancela:= "N"
				impreju:= "S"
				xmarti:= "N"
			else
				xCancela:= "S"
				impreju:= "S"
				xmarti:= "N"
			endif
		endif
		Restore Screen From ScrAux
		GSUC:= __LSUC
		xmodo:=1
		if !emiteanti
			if xCancela=="S"
				if thono-phono>=0.01
					Error("No esta cancelado el honorario","No se puede cancelar la cuenta","Saldo de Honorarios: "+Str(thono-phono,10,2))
					Loop
				endif
				//ver si tiene cancelado el acta de dolares
				xcanceacta:= .f.
				if CtrlActaAbo()
					Error("Credito no tiene cancelada el acta de Dolares")
					if !smora
						Loop
					else
						if Confirm("Cancela igualmente:",{"Si","No"})==1
							if !n_Login()
								Loop
							endif
							if !Autorizado("EXTRASUP")
								Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
								Loop
							endif
							xcanceacta:= .t.
						else
							Loop
						endif
					endif
				endif
				if !Empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
					//calcular el punitorio judicial
					nnPagos:= nnGastos:= nnDeudaIni:= 0
					xda:= 0
					xfda:= ctod("")
					xuda:= ""
					xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
					if __cancelacon<>nil
						_mc:= __cancelacon
					else
						if !empty(xfda) 
							if xfda>=mydate()
								_mc:= xda
							else
								if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
									_mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
								else
									_mc:= xda
								endif
							endif   
						else
							_mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
						endif	    	 
					endif
					//controlar si el saldo + punitorios de judiciales <= pago
					if Round(_mc,2)>Round(abona+Mae_cred->Gastos,2)
						Error("No se puede cancelar","Saldo+Gastos+Punitorios Judiciales-Pagos a Cuenta:"+Str(_mc,10,2),"Pago:"+Str(abona+Mae_cred->Gastos,10,2))
						if Confirm("Cancela igualmente:",{"Si","No"})==1
							if !n_Login()
								Loop
							endif
							if !Autorizado("SUPER")
								Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
								Loop
							endif
						else
							Loop
						endif
					endif
					if round(abona,2)>round(tSaldo,2)
						gasto+= Round(abona-tSaldo,2)
						gastosjudi:= Round(abona-tSaldo,2)
						abona-= gastosjudi
					else
						//poner descuento
						descu:= tsaldo-abona
						auddescu:= .t.
						descauto:= descu
						nu:= n_UserId()
					endif
				else
					//aca falta el control de lo que falta para cancelar
					if round(abona,2)<round(tSaldo-descu,2)
						if !n_Login()
							Loop
						endif
						if smora
							if !Autorizado("EXTRASUP")
								Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
								Loop
							endif
						else
							if !Autorizado({"SUPER","SUPLENTE"})
								Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
								Loop
							endif
						endif
						//poner descuento
						descu:= tsaldo-abona
						auddescu:= .t.
						descauto:= descu
						nu:= n_UserId() 
					else
						if round(abona,2)>round(tSaldo-descu,2)
							//poner recargo
							aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2)
							aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
						endif
					endif
				EndIf
			else
				if round(abona,2)>round(tSaldo,2)
					if !Empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
						gasto+= Round(abona-tSaldo,2)
						gastosjudi:= Round(abona-tSaldo,2)
						abona-= gastosjudi
					else
						aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2)
						aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
					endif
				endif
			endif
		else
			if xCancela=="S"
				if round(abona,2)>round(tSaldo,2)
					if !Empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
						gasto+= Round(abona-tSaldo,2)
						gastosjudi:= Round(abona-tSaldo,2)
						abona-= gastosjudi
					else
						aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2) //aca
						aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
					endif
				else
					//poner descuento
					descu:= tsaldo-abona
					descauto:= descu
					nu:= n_UserId()		  
				endif
			endif
		endif
		if impreju!='S'
			//controlar la cantidad de creditos o tarjetas que entran en el recibo
			//si es de abogado
			impupago->(dbSetOrder(2))
			aaAux:= {}
			xkey := impupago->(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)))
			impupago->(dbSeek(xkey,.f.))
			While impupago->(!Eof() .and. dtos(fecha)+AllTrim(Recibo)==xkey)
				pos:= aScan(aaAux,{|x| x[1]+str(x[2],10) == impupago->(codop+Str(nroCred)) })
				if pos==0
					aAdd(aaAux,{impupago->codop,impupago->nrocred})
				endif
				impupago->(dbSkip())
			endDo
			impupago->(dbSetOrder(1))
			if len(aaAux)>40
				impreju:= 'S'
			endif
		endif
		//y controlar que todos sean creditos y esten el mismo abogado y no sean
		//extrajudi.
	endif
   
	if !lsalida .and. !en_ajc(cod,cre) .and. mae_cred->cuotadeu>2 .and. descu>0
   
		//no estar en legales y deber mas de dos cuotas impagas
		//tiene que haber algun descuento
		//verificar si es una cancelacion
		
		//Error("Abona:"+str(abona,10,2),"Descuento"+str(descu,10,2),"Saldo:"+str(tSaldo,10,2)+" Gasto:"+str(gasto,10,2))
      
		//lo abonado mas el descuento tiene que ser igual al saldo mas el gasto
		if abs(abona+descu-(tsaldo+gasto))<=0.001
      
			if autorizaxca //ojo hasta el 15/01/2007 era descu == descuxca
				//el descuento tiene que ser mayor o igual al descuento maximo autorizado para el operador...
      
				saldocap:= mae_cred->capital
				saldoint:= mae_cred->((impcuota*cuotas)-capital)
				ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred),,1,.t.))
				ImpuPago->(ordSetFocus(1))
				while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
					saldocap-= impupago->capital	 
					saldoint-= impupago->interes
					impupago->(dbskip())
				EndDo
				saldocap:= round(saldocap,2)
				saldoint:= round(saldoint,2)
				gascanant:= round(abona-(saldocap+(saldoint*0.30)),2) //se paga por b2 el capital + el 30% del interes
				abona-= gascanant
				descu+= gascanant
				Error("Cancelacion de credito:"+str(abona,10,2),;
					"Gasto Canc:"+str(gascanant,10,2),;
					"Abona:"+str(abona+gascanant,10,2))
					
			endif         
		endif
	endif
   

	if !lsalida
		xrecendolar:= .t.
	
		if !emiteanti
	
			mae_oper->(cmpReturn(cod,,1,.f.))
			xdolar:= 0
			xpesos:= 0
			xbonos:= 0
			do case
			case mae_oper->moneda==1
				xpesos:= abona+gasto
			case mae_oper->moneda==2
				xdolar:= abona+gasto
			case mae_oper->moneda==3
				xbonos:= abona+gasto
			otherwise
				xpesos:= abona+gasto
			endcase
			if phono>0.001
				aFPH:= FormaPago(phono,0,.t.,.f.,.f.,caj_cred->abogado,,0,.f.)
				if LastKey()==27 .or. Empty(aFPH)
					loop
				endif
			endif
			if en_ajc(cod,cre)
				xtopebonos:= nil
				if rangos(caj_cred->abogado,20,40)
					if caj_cred->Abogado<>30
						if empty(caj_cred->cobrojud)
							xtopebonos:= 1
						endif
					endif
				endif
				if xtopebonos==nil
					aFP:= FormaPago(xpesos+abonaseg+tarje+gastotarj+dtarje,xdolar,.t.,xCancela=="S",.f.,caj_cred->abogado,,xBonos,smora,if(smora .or. xcarmora .or. !empty(caj_cred->fec3),nil,nil),concer,if(str(statusacta(),1)$"23",0.5,nil),enDolares(cod))
				else
					aFP:= FormaPago(xpesos+abonaseg+tarje+gastotarj+dtarje,xdolar,.t.,xCancela=="S",.f.,caj_cred->abogado,,xBonos,smora,xtopebonos,concer,xtopebonos,enDolares(cod))
				endif
			else
				//ver si cancela
				xPSaldoTarj+= ((xInteres-xIntCob)+(xInteresF-xIntCobF)+(xInteresP-xIntCobP))-(tarje+gastotarj+descutarj)
				xDSaldoTarj+= (xDInteres-xDIntCob)-(Dtarje)
				if tarje<>0
					//entonces estoy pagando una tarjeta hay que ver el tope
					acf:= {}
					topetarj:= topebonos(mae_cred->codsolic,@acf)
					////////
					if auxipago<tarje+gastotarj
						//por el exedente ver la proporcion de bonos en el futuro
						pbonos:= 0
						ppesos:= 0
						if auxipago>0
							pbonos:= auxipago*topetarj
							ppesos:= auxipago-pbonos
						endif
						auxipago:= tarje+gastotarj-auxipago+pagoanti
						for xq:= 1 to len(acf)
							apb:= acf[xq,2]/(acf[xq,2]+acf[xq,3])
							if auxipago<acf[xq,2]+acf[xq,3]
								pbonos+= auxipago*(apb)
								ppesos+= auxipago-(auxipago*(apb))
								auxipago:= 0
								exit
							else
								pbonos+= acf[xq,2]
								ppesos+= acf[xq,3]
								auxipago-= acf[xq,2]+acf[xq,3]
							endif
						endfor
						if auxipago>0
							pbonos+= auxipago/2
							ppesos+= auxipago/2
						endif
						topetarj:= (pbonos/(ppesos+pbonos))
					endif
					////////
					//entonces en bonos es
					teb:= (xpesos*topeb)+((tarje+gastotarj)*topetarj)
				
					topeb:= (100 * teb / (xpesos+tarje+gastotarj))/100
				endif
				if abs((abona+descu)-(tSaldo+gasto))<=0.01 .and. xPSaldoTarj<=0 .and. xDSaldoTarj<=0
					aFP:= FormaPago(xpesos+tarje+gastotarj+dtarje+abonaseg,xdolar,.f.,.t.,.f.,0,,xbonos,,topeb,concer,if(str(statusacta(),1)$"23",0.5,nil),enDolares(cod))
				else
					aFP:= FormaPago(xpesos+tarje+gastotarj+dtarje+abonaseg,xdolar,.f.,.f.,.f.,0,,xbonos,,topeb,concer,if(str(statusacta(),1)$"23",0.5,nil),enDolares(cod))
				endif
			endif
			if LastKey()==27 .or. Empty(aFP)
				loop
			endif
		else
			mae_oper->(cmpReturn(cod,,1,.f.))
			xdolar:= 0
			xpesos:= 0
			xbonos:= 0
			do case
			case mae_oper->moneda==1
				xpesos:= abona+gasto
			case mae_oper->moneda==2
				xdolar:= abona+gasto
			case mae_oper->moneda==3
				xbonos:= abona+gasto
			otherwise
				xpesos:= abona+gasto
			endcase
			//xpesos+= phono
			if phono>0.001
				aFPH:= FormaPago(phono,0,.t.,.f.,.t.,caj_cred->abogado,,0,.f.)
				if LastKey()==27 .or. Empty(aFPH)
					loop
				endif
			endif
			aFP:= FormaPago(xpesos+tarje+gastotarj+dtarje+abonaseg,xdolar,.t.,xcancela=="S",.t.,caj_cred->abogado,,xBonos,,,concer,if(str(statusacta(),1)$"23",0.5,nil),enDolares(cod))
		endif
		aNaipes:= {}
		aTeams:= {}
	
		xfp:= 0
		if lastkey()!=27 .and. (emiteanti .or. str(xfp := Confirm("SELECCIONE:",{"EFECTIVO","MACRO","ROELA","M.P.","CANCELAR"},23),1)$"1234")
			if str(xfp,1)$"234"
				if !n_Login()
					loop
				endif
				nu:= n_userid() //PONER EL LOGIN

				//validar que este autorizado
				rabo:= 0
				if en_AJC(cod,cre)
					if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
						rabo:= caj_cred->abogado
					endif
				endif

				// aca control banco
				__saldodepo:= get_saldo_depos(if(rabo==0,cobdni,0),rabo,if(xfp==2,"810",if(xfp==3,"840","870")))

				if round(xpesos+abonaseg+tarje+gastotarj+dtarje,2) > round(__saldodepo,2)
					Error("Saldo de Depositos en Banco",str(__saldodepo,15,2),"El monto abonado es mayor")
					loop
				endif		

				if !servidores_afip()
					Error("Si el servicio de afip no esta ok","no se puede cobrar por banco","Reintente mas tarde")
					Loop
				endif

			endif
			xformapago:= xfp+1
			_recno_rf:= 0
			if monopat->bolso>0
				xllevaBolso:= .f. //Confirm("Lleva Bolso de $1.50",{"No","Si"})==2
			else
				xllevaBolso:= .f.
			endif
			Start_TTS()
			// grabar e imprimir recibo
			if xCancela == "S"
				if !CtrlActaAbo() .or. xcanceacta //if !str(statusacta(),1)$"12"
					caj_cred->(nrlock())
					replace caj_cred->cancela with myDate()
					caj_Cred->(ndbunlock())
					caj_Cred->(dbCommit())
				endif
			endif
			gastoexjud:= 0
			totalgeneral:= 0
			totaltarj:= 0
			gastoaux:= round(gasto,2)
			if tanticipo<=0
				gastoaux+= auxigastos
			endif
			descuaux:= round(descu,2)
			abonaAux:= round(abona+gasto,2)
			totalAux:= 0
			aAux:= {}
			aReg:= {}
			if !en_ajc(cod,cre)
				GSUC:= __GESUC
				if "/S"$upper(_param1)
					_numrec:= 0
					@ 1,1 Say "Recibo N§" get _numrec Picture "99999999" valid _numrec>0
					Read
					__Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
				else
					do case
					case xmodo==1
						_numrec:= ActRecurso(if(val(__GESUC)==4,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
						__Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
					case xmodo==2
						_numrec:= ActRecurso(if(val(__GESUC)==4,29,30)) // tomo numerador de pagos sin recibo
						__Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
					case xmodo==3
						xletra:= "M"
						_numrec:= 0
						__Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
					endCase
				endif
				if empty(__Recibo)
					Error("Error en numero de recibo")
					return
				endif
				//grabar los naipes
				if !(mae_cred->codop$"^RM ^RP ^")
			
					xnadi:= 0
					//aNaipes:= SaveNaipe(mae_cred->codsolic,__recibo,abona+gasto,tarje+dtarje+gastotarj,xnadi)
					aTeams:= getteams(mae_cred->codsolic,abona+gasto+tarje+dtarje+gastotarj,__recibo,"")
				else
	       
					xnadi:= 0
					//aNaipes:= SaveNaipe(mae_cred->codsolic,__recibo,0,tarje+dtarje+gastotarj,xnadi)
					aTeams:= getteams(mae_cred->codsolic,tarje+dtarje+gastotarj,__recibo,"")
				endif
			else
				if ImpreJu=='S'
					if "/S"$upper(_param1)
						_numrec:= 0
						@ 1,1 Say "Recibo N§" get _numrec Picture "99999999" valid _numrec>0
						Read
					else
						_numrec:= actRecurso(if(val(__GESUC)==4,65,34)) //
					endif
					__Recibo:= "B"+__LSUC+"-"+AllTrim(Str(_numrec))
					if empty(__Recibo)
						Error("Error en numero de recibo")
						return
					endif
					//cambiar
					impupago->(dbSetOrder(2))
					while impupago->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						impupago->(nrLock())
						replace impupago->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						impupago->(ndbunlock())
						impupago->(dbCommit())
					endDo
					impupago->(dbSetOrder(1))
					cta_Cte->(dbSetOrder(3))
					while cta_Cte->(dbSeek('B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						cta_Cte->(nrLock())
						replace cta_Cte->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						cta_Cte->(ndbunlock())
						cta_Cte->(dbCommit())
					endDo
					cta_Cte->(dbSetOrder(1))
					morapag->(dbSetOrder(3))
					while morapag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						morapag->(nrLock())
						replace morapag->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						morapag->(ndbunlock())
						morapag->(dbCommit())
					endDo
					morapag->(dbSetOrder(1))
					moracpag->(dbSetOrder(3))
					while moracpag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						moracpag->(nrLock())
						replace moracpag->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						moracpag->(ndbunlock())
						moracpag->(dbCommit())
					endDo
					moracpag->(dbSetOrder(1))
					rec_fac->(dbSetOrder(1))
					while rec_fac->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						rec_fac->(nrLock())
						replace rec_fac->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						rec_fac->(ndbunlock())
						rec_fac->(dbCommit())
					endDo
					rec_fac->(dbSetOrder(1))
					rec_dol->(dbSetOrder(1))
					while rec_dol->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						rec_dol->(nrLock())
						replace rec_dol->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						rec_dol->(ndbunlock())
						rec_dol->(dbCommit())
					endDo
					rec_dol->(dbSetOrder(1))
					promesas->(dbSetOrder(2))
					while promesas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						promesas->(nrLock())
						replace promesas->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						promesas->(ndbunlock())
						promesas->(dbCommit())
					endDo
					promesas->(dbSetOrder(1))
					ventas->(dbSetOrder(1))
					while ventas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
						ventas->(nrLock())
						replace ventas->factura with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
						ventas->(ndbunlock())
						ventas->(dbCommit())
					endDo
					ventas->(dbSetOrder(1))
					//aca falta gastoscr
					gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
					gastoscr->(dbSeek(dtos(myDate()),.f.))
					while gastoscr->(!Eof() .and. fecha==myDate())
						if alltrim(gastoscr->recibo)=='B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)) .and.  gastoscr->codigo==10
							gastoscr->(nrlock())
							gastoscr->recibo:= __Recibo
							gastoscr->(ndbunlock())
							gastoscr->(dbCommit())
						endif
						gastoscr->(dbSkip())
					enddo
				else
					_numrec:= NroRecibo(caj_cred->abogado)
					__Recibo:= "B"+__LSUC+"-"+AllTrim(Str(_numrec))
					if empty(__Recibo)
						Error("Error en numero de recibo")
						return
					endif
				endif
			endif
			if empty(__Recibo)
				Error("Error en numero de recibo")
				return
			endif
			if len(aBenefxCuota)>0
				descuxxx:= 0
				For i:= nPrimCuotAdeu() to len(aDatos)
					aAdd(aAux,{0,0,0})
					totalAux:= Round(aDatos[i,6],2)
					aAux[len(aAux),2]:= Round(gastoAux,2)
					totalAux+=Round(gastoAux,2)
					gastoAux:= 0
					xposben:= aScan(aBenefxCuota,{|x| x[1]==i})
					if xposben>0
						descuAux:= aBenefxCuota[xposben,2]+descuxxx
					else
						descuAux:= 0
					endif
					if Round(totalAux,2)>Round(descuAux,2)
						aAux[len(aAux),3]:= Round(descuAux,2)
						totalAux-= Round(descuAux,2)
						descuAux:= 0
						if Round(totalAux,2)>=Round(abonaAux,2)
							aAux[len(aAux),1]:= Round(abonaAux,2)
							totalAux-= Round(abonaAux,2)
							abonaAux:= 0
							exit
						else
							aAux[len(aAux),1]:= Round(totalAux,2)
							abonaAux-= Round(totalAux,2)
						endif
					else
						aAux[len(aAux),3]:= Round(totalAux,2)
						descuAux-= Round(totalAux,2)
						descuxxx:= descuAux
					endif
				EndFor
			else
				For i:= nPrimCuotAdeu() to len(aDatos)
					aAdd(aAux,{0,0,0})
					totalAux:= Round(aDatos[i,6],2)
					aAux[len(aAux),2]:= Round(gastoAux,2)
					totalAux+=Round(gastoAux,2)
					gastoAux:= 0
					if Round(totalAux,2)>Round(descuAux,2)
						aAux[len(aAux),3]:= Round(descuAux,2)
						totalAux-= Round(descuAux,2)
						descuAux:= 0
						if Round(totalAux,2)>=Round(abonaAux,2)
							aAux[len(aAux),1]:= Round(abonaAux,2)
							totalAux-= Round(abonaAux,2)
							abonaAux:= 0
							exit
						else
							aAux[len(aAux),1]:= Round(totalAux,2)
							abonaAux-= Round(totalAux,2)
						endif
					else
						aAux[len(aAux),3]:= Round(totalAux,2)
						descuAux-= Round(totalAux,2)
					endif
				EndFor
			endif
			auxianti:= tanticipo
			For i:= 1 to len(aAux)
				if empty(round(aAux[i,1],2)) .and. empty(round(aAux[i,2],2)) .and. empty(round(aAux[i,3],2))
					exit
				endif
				reg:= 0
				xLetra:= "B"
				do case
				case xmodo==1
					xletra:= "B"
                case xmodo==2
					xletra:= "P"
				case xmodo==3
					xletra:= "M"
				endCase
				nu:= n_UserId()
				//poner aca en negativo los pagos de anticipos
				if empty(__Recibo)
					Error("Error en numero de recibo")
					return
				endif
				auxipuni:= 0
				if auxianti>0
					auxianti:= 0
					subind:= 1
					ii:= aCuotas[subind,1]
					xuf:= myDate()
					xur:= __recibo //xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
					For subpag:= 1 to len(aCuotas[subind,5])
						p:= aCuotas[subind,5,subpag,1]
						rec_dol->(dbGoto(aPagos[p,1]))
						xFecha := xuf
						xrecibo:= xur
						xFecha2:= aPagos[p,4]
						xrecibo2:= rec_dol->recibo
						xpuni  := aCuotas[subind,5,subpag,2]
						xpagos := aCuotas[subind,5,subpag,3]
						xgastos:= aCuotas[subind,5,subpag,4]
						//////
						rec_dol->(nrlock())
						porc_tomado:= xpagos/rec_dol->total
						rec_dol->tomado:= rec_dol->tomado+xpagos
						xp:= rec_dol->pesos*porc_tomado
						xd:= rec_dol->dolar*porc_tomado
						xb:= rec_dol->bonos*porc_tomado
						tp:= rec_dol->totp*porc_tomado
						td:= rec_dol->totd*porc_tomado
						tb:= rec_dol->totb*porc_tomado
						rec_dol->(ndbAppend())
						replace rec_dol->codop   with mae_cred->codop
						replace rec_dol->nrocred with mae_cred->nrocred
						replace rec_dol->recibo  with alltrim(xrecibo)
						replace rec_dol->fecha   with xfecha
						replace rec_dol->recibo2  with alltrim(xrecibo2)
						replace rec_dol->fecha2   with xfecha2
						replace rec_dol->total   with -xpagos
						replace rec_dol->tomado  with -xpagos
						replace rec_dol->totp    with -tp
						replace rec_dol->totd    with -td
						replace rec_dol->totb    with -tb
						replace rec_dol->pesos   with -xp
						replace rec_dol->dolar   with -xd
						replace rec_dol->bonos   with -xb
						rec_fac->(ndbAppend())
						replace rec_fac->codop   with mae_cred->codop
						replace rec_fac->nrocred with mae_cred->nrocred
						replace rec_fac->recibo  with xrecibo
						replace rec_fac->fecha   with xfecha
						replace rec_fac->recibo2  with xrecibo2
						replace rec_fac->fecha2   with xfecha2
						replace rec_fac->total   with xpagos
						replace rec_fac->totp    with tp
						replace rec_fac->totd    with td
						replace rec_fac->totb    with tb
						replace rec_fac->pesos   with xp
						replace rec_fac->dolar   with xd
						replace rec_fac->bonos   with xb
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

						//agregar punitorios
						if xpuni<>0
							cta_cte->(ndbAppend())
							replace cta_cte->CODIGO  with mae_cred->codsolic
							replace cta_cte->DEBE    with xpuni
							replace cta_cte->HABER   with 0
							replace cta_cte->CODOP   with mae_Cred->codop
							replace cta_cte->NROCRED with mae_cred->nrocred
							replace cta_cte->CUOTA   with II
							replace cta_cte->FECALT  with xfecha
							replace cta_cte->FECMOV  with xfecha
							replace cta_cte->CODINT  with 3
							replace cta_cte->RECIBO  with xRecibo
							replace cta_cte->RECIBO2 with xRecibo2
							replace cta_cte->FECHA2  with xFecha2
							cta_cte->(ndbunlock())
							auxipuni+= xpuni
						endif
						if xgastos<>0 
							//gastos cta. devengado
							cta_cte->(ndbAppend())
							replace cta_cte->CODIGO  with mae_cred->codsolic
							replace cta_cte->DEBE    with xgastos
							replace cta_cte->HABER   with 0
							replace cta_cte->CODOP   with mae_Cred->codop
							replace cta_cte->NROCRED with mae_cred->nrocred
							replace cta_cte->CUOTA   with II
							replace cta_cte->FECALT  with xfecha
							replace cta_cte->FECMOV  with xfecha
							replace cta_cte->CODINT  with 5
							replace cta_cte->RECIBO  with xRecibo
							replace cta_cte->RECIBO2 with xRecibo2
							replace cta_cte->FECHA2  with xFecha2
							cta_cte->(ndbunlock())
						endif
						if xpagos>0
							//pago de cuota
							cta_cte->(ndbAppend())
							replace cta_cte->CODIGO  with mae_cred->codsolic
							replace cta_cte->DEBE    with 0
							replace cta_cte->HABER   with xpagos
							replace cta_cte->CODOP   with mae_Cred->codop
							replace cta_cte->NROCRED with mae_cred->nrocred
							replace cta_cte->CUOTA   with II
							replace cta_cte->FECALT  with xfecha
							replace cta_cte->FECMOV  with xfecha
							replace cta_cte->CODINT  with 2
							replace cta_cte->RECIBO  with xRecibo
							replace cta_cte->RECIBO2 with xRecibo2
							replace cta_cte->FECHA2  with xFecha2
							cta_cte->(ndbunlock())
						endif
					endFor
				endif
				auxipuni:= 0
				auxigto:= 0
				if xtasavar
					if aDatos[nPrimCuotAdeu()+I-1,10]>0
						cta_cte->(ndbAppend())
						reg:= cta_cte->(Recno())
						replace cta_cte->USERID  with "TAV"
						replace cta_cte->CODIGO  with mae_cred->codsolic
						replace cta_cte->DEBE    with aDatos[nPrimCuotAdeu()+I-1,10]
						replace cta_cte->HABER   with 0
						replace cta_cte->CODOP   with mae_Cred->codop
						replace cta_cte->NROCRED with mae_cred->nrocred
						replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
						replace cta_cte->FECALT  with myDate()
						replace cta_cte->FECMOV  with myDate()
						replace cta_cte->CODINT  with 5
						replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
						cta_cte->(ndbunlock())
					endif
				endif
				if !empty(round(aDatos[nPrimCuotAdeu()+I-1,5]-aDatos[nPrimCuotAdeu()+I-1,7],2))
					// puni. cuota devengado
					auxipuni:= (aDatos[nPrimCuotAdeu()+I-1,5]-aDatos[nPrimCuotAdeu()+I-1,7])
					cta_cte->(ndbAppend())
					reg:= cta_cte->(Recno())
					replace cta_cte->USERID  with nu
					replace cta_cte->CODIGO  with mae_cred->codsolic
					replace cta_cte->DEBE    with auxipuni
					replace cta_cte->HABER   with 0
					replace cta_cte->CODOP   with mae_Cred->codop
					replace cta_cte->NROCRED with mae_cred->nrocred
					replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
					replace cta_cte->FECALT  with myDate()
					replace cta_cte->FECMOV  with myDate()
					replace cta_cte->CODINT  with 3
					replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
					cta_cte->(ndbunlock())
				endif
				if !empty(round(aAux[i,2],2))
					//gastos cta. devengado
					cta_cte->(ndbAppend())
					reg:= cta_cte->(Recno())
					replace cta_cte->USERID  with nu
					replace cta_cte->CODIGO  with mae_cred->codsolic
					replace cta_cte->DEBE    with aAux[i,2]
					replace cta_cte->HABER   with 0
					replace cta_cte->CODOP   with mae_Cred->codop
					replace cta_cte->NROCRED with mae_cred->nrocred
					replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
					replace cta_cte->FECALT  with myDate()
					replace cta_cte->FECMOV  with myDate()
					replace cta_cte->CODINT  with 5
					replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
					cta_cte->(ndbunlock())
				endif
				if !empty(round(aAux[i,1],2))
					//pago de cuota
					cta_cte->(ndbAppend())
					reg:= cta_cte->(Recno())
					replace cta_cte->USERID  with nu
					replace cta_cte->CODIGO  with mae_cred->codsolic
					replace cta_cte->DEBE    with 0
					replace cta_cte->HABER   with aAux[i,1]
					replace cta_cte->CODOP   with mae_Cred->codop
					replace cta_cte->NROCRED with mae_cred->nrocred
					replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
					replace cta_cte->FECALT  with myDate()
					replace cta_cte->FECMOV  with myDate()
					replace cta_cte->CODINT  with 2
					replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
					totalGeneral+= aAux[i,1]
					cta_cte->(ndbunlock())
				endif
				if !empty(round(aAux[i,3],2))
					//descuento de cuota
					cta_cte->(ndbAppend())
					reg:= cta_cte->(Recno())
					replace cta_cte->USERID  with nu
					replace cta_cte->CODIGO  with mae_cred->codsolic
					replace cta_cte->DEBE    with 0
					replace cta_cte->HABER   with aAux[i,3]
					replace cta_cte->CODOP   with mae_Cred->codop
					replace cta_cte->NROCRED with mae_cred->nrocred
					replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
					replace cta_cte->FECALT  with myDate()
					replace cta_cte->FECMOV  with myDate()
					replace cta_cte->CODINT  with 4
					replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
					cta_cte->(ndbunlock())
				endif
				if MontoCER<>0
					cta_cte->(ndbAppend())
					reg:= cta_cte->(Recno())
					replace cta_cte->CODIGO  with mae_cred->codsolic
					replace cta_cte->DEBE    with MontoCER
					replace cta_cte->HABER   with 0
					replace cta_cte->CODOP   with mae_Cred->codop
					replace cta_cte->NROCRED with mae_cred->nrocred
					replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
					replace cta_cte->FECALT  with myDate()
					replace cta_cte->FECMOV  with myDate()
					replace cta_cte->CODINT  with 5
					replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
					replace cta_cte->USERID  with "CER" //parche para decir que este monto es el recargo por CER
					cta_cte->(ndbunlock())
					gastoscr->(ndbAppend())
					gastoscr->CODOP   := mae_cred->codop
					gastoscr->NROCRED := mae_cred->nrocred
					gastoscr->MONTO   := montoCER
					gastoscr->FECHA   := myDate()
					gastoscr->CODIGO  := 12
					gastoscr->RECIBO  := __Recibo
					gastoscr->GXIJ    := .f.
					MontoCer:= 0
				endif
				if MontoCVS<>0
					cta_cte->(ndbAppend())
					reg:= cta_cte->(Recno())
					replace cta_cte->CODIGO  with mae_cred->codsolic
					replace cta_cte->DEBE    with MontoCVS
					replace cta_cte->HABER   with 0
					replace cta_cte->CODOP   with mae_Cred->codop
					replace cta_cte->NROCRED with mae_cred->nrocred
					replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
					replace cta_cte->FECALT  with myDate()
					replace cta_cte->FECMOV  with myDate()
					replace cta_cte->CODINT  with 5
					replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
					replace cta_cte->USERID  with "CVS"
					cta_cte->(ndbunlock())
					gastoscr->(ndbAppend())
					gastoscr->CODOP   := mae_cred->codop
					gastoscr->NROCRED := mae_cred->nrocred
					gastoscr->MONTO   := montoCVS
					gastoscr->FECHA   := myDate()
					gastoscr->CODIGO  := 21
					gastoscr->RECIBO  := __Recibo
					gastoscr->GXIJ    := .f.
					//MontoCVS:= 0
				endif
				if !en_ajc(cod,cre)
					ImputaPagos(__Recibo,.f.,nPrimCuotAdeu()+I-1)
				EndIf
				cta_cte->(ndbunlock())
			EndFor
			if en_ajc(cod,cre)
				ImputaPagos(__Recibo,.t.,0)
			EndIf
			cuotasAdeuCtrl:= 0
			if en_ajc(cod,cre) .and. !Empty(caj_cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
				For I:= 1 To Mae_Cred->Cuotas
					saldcuot:= Round(SaldoCuota(I),2)
					if abs(saldCuot)>=0.01
						cuotasAdeuCtrl++
					endif
				EndFor
			else
				//ver aca
				For I:= 1 To Mae_Cred->Cuotas
					saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
					if abs(saldCuot)>=0.01
						cuotasAdeuCtrl++
					endif
				EndFor
			endif
			mae_cred->(nRLock())
			Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
			if mae_oper->mutual .and. mae_cred->mutual!="N"
				Replace mae_cred->Gastos with 0
			else
				if !sMora
					Replace mae_cred->Gastos with max(mae_cred->Gastos-Gasto+Gastosjudi-auxigastos,0)
				else
					if mae_cred->cuotAdeu==0
						Replace mae_cred->Gastos with 0
					endif
				endif
			endif
			if gastosjudi+gastoexjud>0
				gastoscr->(ndbAppend())
				gastoscr->CODOP   := mae_cred->codop
				gastoscr->NROCRED := mae_cred->nrocred
				gastoscr->MONTO   := gastosjudi+gastoexjud
				gastoscr->FECHA   := myDate()
				gastoscr->CODIGO  := 10
				gastoscr->RECIBO  := __Recibo
				gastoscr->GXIJ    := .f.
			endif
			seguroaux:= abonaseg
			if abonaseg>0
				for ss:= 1 to len(aSeguro)
					if seguroaux>0
						if aSeguro[ss,2]>seguroaux
							aSeguro[ss,3]:= seguroaux
							seguroaux:= 0
						else
							aSeguro[ss,3]:= aSeguro[ss,2]
							seguroaux-= aSeguro[ss,2]
						endif	     
					endif
				endfor
				//grabar en la cuenta corriente y la imputacion de pagos
				for ss:= 1 to len(aSeguro)
					if aSeguro[ss,3]>0
						cta_cte->(ndbAppend())
						reg:= cta_cte->(Recno())
						replace cta_cte->USERID  with "SEG"
						replace cta_cte->CODIGO  with mae_cred->codsolic
						replace cta_cte->DEBE    with aSeguro[ss,3]
						replace cta_cte->HABER   with 0
						replace cta_cte->CODOP   with mae_Cred->codop
						replace cta_cte->NROCRED with mae_cred->nrocred
						replace cta_cte->CUOTA   with aSeguro[ss,1]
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
						replace cta_cte->HABER   with aSeguro[ss,3]
						replace cta_cte->CODOP   with mae_Cred->codop
						replace cta_cte->NROCRED with mae_cred->nrocred
						replace cta_cte->CUOTA   with aSeguro[ss,1]
						replace cta_cte->FECALT  with myDate()
						replace cta_cte->FECMOV  with myDate()
						replace cta_cte->CODINT  with 2
						replace cta_cte->RECIBO  with __Recibo 
						cta_cte->(ndbunlock())
						impupago->(ndbappend())
						replace impupago->CODOP with mae_cred->codop
						replace impupago->NROCRED with mae_cred->nrocred
						replace impupago->FECHA with myDate()
						replace impupago->RECIBO with __Recibo
						replace impupago->CUOTA with aSeguro[ss,1] //aca error
						replace impupago->GASTOSREC with aSeguro[ss,3]
						impupago->(ndbunlock())
						totalGeneral+= aSeguro[ss,3]
					endif	       
				endfor	    
			endif
			mae_cred->(ndbunlock())
			// grabo tarjeta
			nu:= n_UserId()
			if !empty(Round(tarje+dtarje+gastoTarj,2))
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
					totalGeneral+= tarje
					totaltarj+= tarje
					cta_Tarj->(ndbunlock())
				endif
				if dtarje<>0
					cta_Tarj->(ndbAppend())
					replace cta_Tarj->USERID  with nu
					replace cta_Tarj->TITULAR with tarjetas->titular
					replace cta_Tarj->DNI     with tarjetas->titular
					replace cta_Tarj->NTARJ   with tarjetas->nTarj
					replace cta_Tarj->FECALT  with myDate()
					replace cta_Tarj->FECMOV  with myDate()
					replace cta_Tarj->CODINT  with 2
					replace cta_Tarj->DEBE    with 0
					replace cta_Tarj->HABER   with dtarje
					replace cta_Tarj->NROLIQ  with xnroliq
					replace cta_Tarj->NROREC  with __Recibo
					replace cta_Tarj->MONEDA  with "D"
					totalGeneral+= dtarje
					totaltarj+= dtarje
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
					totalGeneral+=gastoTarj
					totaltarj+= gastoTarj
					cta_Tarj->(ndbunlock())
				endif
				if Round(descuTarj,2)<>0
					cta_Tarj->(ndbAppend())
					if abs(descutarj-nDS3)<=0.001 .and. nds3>0
						replace cta_Tarj->USERID  with "DS3"
					else
						replace cta_Tarj->USERID  with nu
					endif
					replace cta_Tarj->TITULAR with tarjetas->titular
					replace cta_Tarj->DNI     with tarjetas->titular
					replace cta_Tarj->NTARJ   with tarjetas->nTarj
					replace cta_Tarj->FECALT  with myDate()
					replace cta_Tarj->FECMOV  with myDate()
					replace cta_Tarj->CODINT  with 12
					replace cta_Tarj->DEBE    with 0
					replace cta_Tarj->HABER   with descuTarj
					replace cta_Tarj->NROLIQ  with xnroliq
					replace cta_Tarj->NROREC  with __Recibo
					cta_Tarj->(ndbunlock())
				endif
				// descargo la carta de tarjetas
				Liquida->(nRLock())
				Replace Liquida->CarCancel with Liquida->Cartas
				Liquida->(ndbunlock())
				// fin
				if Round(gastoTarj+tarje,2)<>0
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
				endif
				if descutarj<>0
					//imputar descuentos
					ImputaDescu(tarjetas->titular,tarjetas->ntarj,descutarj,__recibo,"",0,," ",,"P")
				endif
				if Round(gastoTarj+tarje,2)<>0
					ImputaMov(tarjetas->titular,tarjetas->ntarj,tarje+gastoTarj,__Recibo,"",0)
				endif
				if dtarje<>0
					if !empty(round(xDInteres-xDIntCob,2))
						cta_Tarj->(ndbAppend())
						replace cta_Tarj->USERID  with nu
						replace cta_Tarj->TITULAR with tarjetas->titular
						replace cta_Tarj->DNI     with tarjetas->titular
						replace cta_Tarj->NTARJ   with tarjetas->nTarj
						replace cta_Tarj->FECALT  with myDate()
						replace cta_Tarj->FECMOV  with myDate()
						replace cta_Tarj->CODINT  with 6
						replace cta_Tarj->DEBE    with xDInteres-xDIntCob
						replace cta_Tarj->HABER   with 0
						replace cta_Tarj->NROLIQ  with xnroliq
						replace cta_Tarj->NROREC  with __Recibo
						replace cta_Tarj->MONEDA  with "D"
						cta_Tarj->(ndbunlock())
					endif
					if (xDInteres-xDIntCob)<>0
						imputarj->(ndbappend())
						imputarj->titular := tarjetas->titular
						imputarj->ntarj := ltarjetas->ntarj
						imputarj->codint:= 5
						imputarj->fecha:= myDate()
						imputarj->recibo:= __Recibo
						imputarj->venc:= myDate()
						imputarj->punitorios:= (xDInteres-xDIntCob)
						imputarj->MONEDA:= "D"
					endif
				endif
				if dtarje<>0
					ImputaMov(tarjetas->titular,tarjetas->ntarj,dtarje,__Recibo,"",0,,,,"D")
				endif
			endif
			if emiteanti
				moracpag->(ndbAppend())
				replace moracpag->codop   with cod
				replace moracpag->nrocred with cre
				replace moracpag->fecPago with myDate()
				replace moracpag->Recibo  with __Recibo
				replace moracpag->Monto   with abona
				replace moracpag->Descu   with 0
				replace moracpag->userid  with nu
				moracpag->(ndbunlock())
			else
				if smora
					if rtamorato[1]
						//actualizar el plan si esta en plan A y a pagado con cecor
						moracpag->(ndbAppend())
						replace moracpag->codop   with cod
						replace moracpag->nrocred with cre
						replace moracpag->fecPago with myDate()
						replace moracpag->Recibo  with __Recibo
						replace moracpag->Monto   with abona+gasto
						replace moracpag->Descu   with descu-gasto
						replace moracpag->userid  with nu
						moracpag->(ndbunlock())
					endif
				endif
			endif
			rec_fac->(ndbAppend())
			replace rec_fac->titular with tarjetas->titular
			replace rec_fac->codop   with mae_cred->codop
			replace rec_fac->nrocred with mae_cred->nrocred
			replace rec_fac->factura with mae_cred->factura
			replace rec_fac->recibo  with __Recibo
			replace rec_fac->fecha   with myDate()
			replace rec_fac->total   with totalgeneral
			replace rec_fac->totp    with aFP[1]
			replace rec_fac->totd    with aFP[2]
			replace rec_fac->totb    with aFP[13]
			replace rec_fac->pesos   with aFP[3]
			replace rec_fac->dolar   with aFP[4]
			replace rec_fac->bonos   with aFP[5]
			replace rec_fac->lecop   with aFP[14]
			replace rec_fac->difdxp  with aFP[10]
			replace rec_fac->difbxp  with aFP[11]
			replace rec_fac->benef with beneficio
			replace rec_fac->ctrldesc with descauto
			replace rec_fac->gca     with gascanant
			replace rec_fac->userid  with nu
			if enDolares(mae_cred->codop)
				replace rec_fac->cotiza  with coti->vd
			endif
			replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)        

			totalxbanco:= 0
			if xformapago>=3 //es por banco
				if mae_oper->moneda==2
					totalxbanco:= aFP[3]
				else
					totalxbanco:= totalgeneral
				endif
			endif

			num_de_tira:= rec_fac->numtira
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
			if xllevabolso
				replace rec_fac->bolso with 1.5
				monopat->(nrlock())
				monopat->bolso:= monopat->bolso - 1
				monopat->(ndbunlock())
				monopat->(dbcommit())
				ventas->(ndbappend())
				ventas->factura:= rec_fac->recibo
				ventas->fecha:= myDate()
				ventas->neto:= 1.24
				ventas->iva:= .26
				ventas->total:= 1.5
				ventas->bolso:= 1
				ventas->(ndbunlock())
				ventas->(dbcommit())
			endif
			rec_Fac->(ndbunlock())
			rec_Fac->(dbcommit())
			promesas->(dbSetOrder(1))
			promesas->(dbSeek(str(mae_cred->codsolic),.f.))
			while promesas->(!Eof() .and. codigo==mae_cred->codsolic)
				if promesas->fecha <= myDate() .and. empty(promesas->recibo)
					promesas->(nrlock())
					promesas->recibo:= rec_fac->recibo
					promesas->fecrecibo:= myDate()
				endif
				promesas->(dbSkip())
			enddo
			rechono:= 0
			phono:= round(phono,2)
			if phono>0.001
				//grabo el cobro de honorarios
				//y emito el recibo corresp.
				rechono:= ActRecurso(54)
				honocred->(ndbAppend())
				replace honocred->reciboh with rechono
				replace honocred->codop   with cod
				replace honocred->nrocred with cre
				replace honocred->fecPago with myDate()
				replace honocred->Recibo  with __Recibo
				replace honocred->Monto   with phono
				replace honocred->userid  with nu
				replace honocred->abogado with caj_Cred->abogado
				replace honocred->pesos   with aFPH[3]
				replace honocred->dolar   with aFPH[4]
				replace honocred->bonos   with aFPH[5]
				replace honocred->lecop   with aFPH[14]
				replace honocred->numtira with prntira(aFPH,alltrim(str(rechono)),myDate(),"REC.HONO.")
				tirahono:= honocred->numtira
			endif
			puntosacum:= 0
			if alltrim(gsuc)<>"3" .and. myDate()<=FinPuntos
				//grabar puntos
				if !(left(mae_cred->codop,2)=="PP" .or. mae_cred->codop=="RP ")
					puntosacum:= SavePuntos(1,mae_cred->codsolic,totalgeneral-totaltarj,__Recibo)
				endif
				if totaltarj<>0
					puntosacum:= SavePuntos(2,mae_cred->codsolic,totaltarj,__Recibo)
				endif
			endif
			if auddescu .and. descu<>0
				auditor(n_UserID(),"DESC.CRED. "+alltrim(str(descu,10,2)),__Recibo,mae_cred->codop,mae_cred->nrocred,nil)
			endif
			if descutarj<>0
				auditor(n_UserID(),"DESC.TARJ. "+alltrim(str(descutarj,10,2)),__Recibo,mae_cred->codop,mae_cred->nrocred,tarjetas->titular)
			endif

			//grabar banco
			if totalxbanco>0
				rabo:= 0
				if en_AJC(cod,cre)
					if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
						rabo:= caj_cred->abogado
					endif
				endif

				aID:= grabarbanco(xformapago,__recibo,cobdni,totalxbanco,rabo) //3 Macro 4 Roela
				rec_fac->(dbgoto(_recno_rf))
				rec_Fac->(nrlock())
				rec_fac->id1:= aID[1]
				rec_fac->id2:= aID[2]
				rec_fac->(dbunlock())
				rec_fac->(dbcommit())
			endif

			dbCommitAll()
			End_TTS()
			if phono>0.001
				prnHono(rechono,phono,thono,tirahono,0,caj_cred->abogado)
			endif
			if en_ajc(cod,cre)
				if ImpreJu=="S"
					if str(caj_cred->abogado,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^"
						PrintRecJud(__Recibo,xMarti,rechono)
						if if_conectada()
							ReciboFiscalabog(__Recibo,caj_cred->abogado,!empty(caj_cred->cancela),esincobrable(caj_cred->abogado,caj_cred->fec2,caj_cred->fec3))
						endif
						if fe_conectada()
							ReciboFEabogEJ_INC(__Recibo,caj_cred->abogado,!empty(caj_cred->cancela),esincobrable(caj_cred->abogado,caj_cred->fec2,caj_cred->fec3),xformapago)
						endif
					else
						PrintRecJud(__Recibo,xMarti,rechono)
						if if_conectada()
							ReciboFiscalabog(__Recibo,caj_cred->abogado,!empty(caj_cred->cancela),esincobrable(caj_cred->abogado,caj_cred->fec2,caj_cred->fec3))
						endif
						if fe_conectada()
							if esincobrable(caj_cred->abogado,caj_cred->fec2,caj_cred->fec3)
								ReciboFEabogEJ_INC(__Recibo,caj_cred->abogado,!empty(caj_cred->cancela),.t.,xformapago)
							else
								ReciboFEabog(__Recibo,caj_cred->abogado,!empty(caj_cred->cancela),xformapago)
							endif
						endif
					endif
				else
					Error("Recibo",__Recibo)
				endif
			else
				if xModo==1
					PrintRecibo(__Recibo,puntosacum,concer,cervu .or. cvs,aTeams,gascanant,xsegurook,xformapago)
               
					if gascanant>0
						CerCanc(__Recibo,abona,gascanant)
					endif

					if tarjetas->(cmpreturn(mae_cred->codsolic,,1,.f.))

						xcod:= ""
						enbole:= .f.
						xerror:= chkboletin(mae_cred->codsolic,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole)
						if enbole
							if xerror==0
								//dar de baja
								bajaAutom(mae_cred->codsolic)
							endif
						else
							if xerror<>0
								//dar de alta
								/*
								por ahora no implementado
								boleAutom(xmotivo,mae_cred->codsolic)
								*/
							endif
						endif
					endif
					if mae_cred->codgara>0 .and. tarjetas->(cmpreturn(mae_cred->codgara,,1,.f.))

						xcod:= ""
						enbole:= .f.
						xerror:= chkboletin(mae_cred->codgara,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole)
						if enbole
							if xerror==0
								//dar de baja
								bajaAutom(mae_cred->codgara)
							endif
						else
							if xerror<>0
								//dar de alta
								/*
								por ahora no implementado
								boleAutom(xmotivo,mae_cred->codgara)
								*/
							endif
						endif
					endif
				endif
			endif
		endif
	endif
EndDo
SetColor(OldColor)
Restore Screen From Scr
Return

Function calsf(xcapi,xctas,xTasa)
Local xTotint
Local xTMD
xTotInt := TotInter(xCapi,xTasa/100,xCtas)
xTMD    := ((((xTotInt+xCapi) / xCapi) - 1) * 100) / xctas
Return Round((xcapi*(1+(xTMD*xctas/100)))/xctas,2)

****************************
Function TotInter(Cap,Tas,Ctas)
/*
devuelve el total de intereses hasta la cuota "ctas"
segun el sistema frances de interes sobre saldo para un capital "Cap"
para una tasa "Tas"
*/
Local rtaInter:= 0
Local vCapTotal:= 0
Local vCta:= 0
Local vTasaInt:= 0
Local Rta:= 0
Local MCuot:= Cap/Ctas
Local vInc:= mCuot*.10
Local xContador:= 0
While xContador<=200
   Rta:= 0
   vCapTotal:= Cap
   vTasaInt:=  Tas
   For vCta:= 1 to ctas
      rtaInter:= vCapTotal*vTasaInt
      rta+= rtaInter
      vCapTotal-= MCuot-rtaInter
   EndFor
   if Abs(vCapTotal)<=0.001
      Exit
   endif
   if vCapTotal>0
      MCuot+= vInc
   else
      vInc:= vInc*.75
      MCuot-= vInc
   endif
   xContador++
EndDo
Return Rta

function getdetadeb(cod,cre)
local rta:= {}
detadeb->(dbsetorder(2))
detadeb->(dbseek(cod+str(cre,10),.f.))
while detadeb->(!eof() .and. codop==cod .and. nrocred==cre)
	aAdd(rta,{detadeb->detalle,detadeb->importe})
	detadeb->(dbskip())
enddo
detadeb->(dbsetorder(1))
return rta

Procedure SK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,cod,cre,cobdni,oldkey10,lk10,oldkey2,oldkey7,oldkeya5,oldkeyat)
oldkey2:= SetKey(K_F2)
oldkey3:= SetKey(K_F3)
oldkey10:= SetKey(K_F10)
oldkey5:= SetKey(K_F5)
oldkeya5:= SetKey(K_CTRL_F5)
oldkey6:= SetKey(K_F6)
oldkey8:= SetKey(K_F8)
okaf8:= SetKey(K_ALT_F8)
oldkeyas:= SetKey(K_ALT_S)
oldkeyat:= SetKey(K_ALT_T)
if lk10
   SetKey(K_F10,{|| xx:= SetKey(K_F10,oldkey10),cancelacon(cod,cre),SetKey(K_F10,xx)})
   SetKey(K_F2,{|| xx:= SetKey(K_F2,oldkey2),CAccion_Jud(cod,cre),SetKey(K_F2,xx)})
endif
SetKey(K_F3,{|| xx:= SetKey(K_F3,oldkey3),infLegales(cod,cre),SetKey(K_F3,xx)})
SetKey(K_F5,{|| xx:= SetKey(K_F5,oldkey5),infcuecor(cod,cre),SetKey(K_F5,xx)})
SetKey(K_CTRL_F5,{|| xx:= SetKey(K_CTRL_F5,oldkeya5),infCompFiscales(cod,cre),SetKey(K_CTRL_F5,xx)})
SetKey(K_F6,{|| xx:= SetKey(K_F6,oldkey6),consu_tarj(tarjetas->(cmpReturn(Mae_cred->codsolic,{|| NTarj },2,.f.))),SetKey(K_F6,xx)})
if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic
    SetKey(K_F8,{|| xx:= SetKey(K_F8,oldkey8),cobrador({str(mae_cred->codsolic),str(mae_cred->codgara)}),SetKey(K_F8,xx)})
else
    SetKey(K_F8,{|| xx:= SetKey(K_F8,oldkey8),cobrador(mae_cred->codsolic),SetKey(K_F8,xx)})
endif
SetKey(K_ALT_M,{|| print_liqce(cod,cre,getdetadeb(cod,cre),mae_cred->retefe) })
SetKey(K_ALT_S,{|| xx:= SetKey(K_ALT_S,oldkeyAS),ReimprimeCredito(cod,cre),SetKey(K_ALT_S,xx)})
SetKey(K_ALT_T,{|| xx:= SetKey(K_ALT_T,oldkeyAT),VerTasaCredito(),SetKey(K_ALT_T,xx)})
SetKey(K_ALT_I,{|| ImpuPagoaCta()})
oldkey7:= SetKey(K_F7,{|| mensajescr()})
return

function VerTasaCredito()
local _tasa
local _tnm
local _tna
local _cft
local xtp
local scr:= savescreen()
_tasa:= mae_cred->(((impcuota*cuotas/capital)-1)/cuotas)
_tnm:= (_tasa-(_tasa*0.2565))*100
_tna:= _tnm*12
_cft:= _tasa*100*12
_TEA:= _tna * 1.17 // calculo correcto ... el contador quiere otro calculo (((1+((_TNA/100)/12))^12)-1)*100

if mae_cred->tp == 0
   xtp:= mae_oper->tasaint*100
else
   xtp:= mae_cred->tp
endif
xtp := xtp / 1.5 //para quitar el punitorio
xtp := (xtp-(xtp*0.2565)) //quito los impuestos
Error("TNA:"+str(_tna,6,2)+" TNM:"+str(_tnm,6,2)+" TEA:"+str(_tea,6,2),"CFT:"+str(_cft,6,2),"TNM PUNIT."+str(xtp,6,3))
restore screen from scr
return


function mostrarant(cod,cre,titu,xr,xc)
local auxd
local aDatos:= {}
local xpos

if titu==nil
   descauto->(dbsetorder(1))    
   if descauto->(dbseek(cod+str(cre,10),.f.))
      while descauto->(!eof() .and. codop==cod .and. nrocred==cre)                          //6    7              8            9           10            
         aAdd(aDatos,{descauto->fecalta,descauto->importe,"",descauto->userid,descauto->fecha,0,descauto->b2,descauto->b3,descauto->b4,descauto->b5})
	 descauto->(dbskip())
      enddo
   endif
   if mensajes->(dbseek(str(mae_cred->codsolic),.f.))
      while mensajes->(!eof() .and. codigo==mae_cred->codsolic)
         if left(mensajes->mensaje,25)=="MONTO PARA CANCELAR CRED:"
            aAdd(aDatos,{mensajes->fecha,val(substr(mensajes->mensaje,26)),mensajes->mensaje,mensajes->userid,ctod(""),0,0,0,0,0})
	 endif 
         mensajes->(dbskip())
      enddo
   endif
else
   descauto->(dbsetorder(2))    
   if descauto->(dbseek(titu,.f.,.t.))
      while descauto->(!eof() .and. titular==titu)
         aAdd(aDatos,{descauto->fecalta,descauto->importe,"",descauto->userid,descauto->fecha,0,descauto->b2,descauto->b3,descauto->b4,descauto->b5})
	 descauto->(dbskip())
      enddo
   endif
   if mensajes->(dbseek(str(titu,8),.f.))
      while mensajes->(!eof() .and. codigo==titu)
         if left(mensajes->mensaje,25)=="MONTO PARA CANCELAR TARJ:"
            aAdd(aDatos,{mensajes->fecha,val(substr(mensajes->mensaje,26)),mensajes->mensaje,mensajes->userid,ctod(""),0,0,0,0,0})
	 endif 
         mensajes->(dbskip())
      enddo
   endif
endif
if len(aDatos)>0
aDatos:= aSort(aDatos,,,{|x,y| x[1]<y[1]})
//ver si hay pagos 
if titu==nil
   //del credito
   cta_cte->(dbseek(cod+str(cre,10),.f.)) 
   while cta_cte->(!eof() .and. codop==cod .and. nrocred==cre)
      if cta_cte->codint==2
        //voy del final hacia atras
        for qw:= len(aDatos) to 1 step -1
	    if aDatos[qw,1]<=cta_cte->fecalt
		if aDatos[qw,1]==cta_cte->fecalt .and. aDatos[qw,7]>0
		   //es del mismo dia y debo comparar recibos
		    do case
		    case cta_cte->recibo="B2"
			ok_:= aDatos[qw,7]<val(substr(cta_cte->recibo,4))
		    case cta_cte->recibo="B3"
			ok_:= aDatos[qw,8]<val(substr(cta_cte->recibo,4))
		    case cta_cte->recibo="B4"
			ok_:= aDatos[qw,9]<val(substr(cta_cte->recibo,4))
		    case cta_cte->recibo="B5"
			ok_:= aDatos[qw,10]<val(substr(cta_cte->recibo,4))
		    otherwise
			ok_:= .t.
		    endcase
		    if ok_
			aDatos[qw,6]+= cta_cte->(haber-debe)
			exit
		    endif
		else
		    aDatos[qw,6]+= cta_cte->(haber-debe)
		    exit
		endif
	    endif
	endfor
	
	/*
	 
         xpos:= aScan(aDatos,{|x| x[1] > cta_cte->fecalt})
	 if xpos>1
	    aDatos[xpos-1,6]+= cta_cte->(haber-debe)
	 else
	    if xpos==0
  	       aDatos[len(aDatos),6]+= cta_cte->(haber-debe)
	    endif
	 endif	    
	 */
      endif
      cta_cte->(dbskip())
   enddo
else
   //de la tarjeta 
   cta_tarj->(dbseek(str(titu,8),.f.)) 
   while cta_tarj->(!eof() .and. titular==titu)
      if cta_tarj->codint==2
        for qw:= len(aDatos) to 1 step -1
	    if aDatos[qw,1]<=cta_tarj->fecmov
		if aDatos[qw,1]==cta_tarj->fecmov .and. aDatos[qw,7]>0
		   //es del mismo dia y debo comparar recibos
		    do case
		    case cta_tarj->nrorec="B2"
			ok_:= aDatos[qw,7]<val(substr(cta_tarj->nrorec,4))
		    case cta_tarj->nrorec="B3"
			ok_:= aDatos[qw,8]<val(substr(cta_tarj->nrorec,4))
		    case cta_tarj->nrorec="B4"
			ok_:= aDatos[qw,9]<val(substr(cta_tarj->nrorec,4))
		    case cta_tarj->nrorec="B5"
			ok_:= aDatos[qw,10]<val(substr(cta_tarj->nrorec,4))
		    otherwise
			ok_:= .t.
		    endcase
		    if ok_
			aDatos[qw,6]+= cta_tarj->(haber-debe)
			exit
		    endif
		else
		    aDatos[qw,6]+= cta_tarj->(haber-debe)
		    exit
		endif
	    endif
	endfor

/*


         xpos:= aScan(aDatos,{|x| x[1] > cta_tarj->fecmov})
	 if xpos>1
	    aDatos[xpos-1,6]+= cta_tarj->(haber-debe)
	 else
	    if xpos==0
  	       aDatos[len(aDatos),6]+= cta_tarj->(haber-debe)
	    endif
	 endif	    */
      endif
      cta_tarj->(dbskip())
   enddo
   aj_tarj->(dbseek(str(titu,8),.f.)) 
   while aj_tarj->(!eof() .and. titular==titu)
      if aj_tarj->codint==2
        for qw:= len(aDatos) to 1 step -1
	    if aDatos[qw,1]<=aj_tarj->fecmov
		if aDatos[qw,1]==aj_tarj->fecmov .and. aDatos[qw,7]>0
		   //es del mismo dia y debo comparar recibos
		    do case
		    case aj_tarj->sucursal==2
			ok_:= aDatos[qw,7]<aj_tarj->recibo
		    case aj_tarj->sucursal==3
			ok_:= aDatos[qw,8]<aj_tarj->recibo
		    case aj_tarj->sucursal==4
			ok_:= aDatos[qw,9]<aj_tarj->recibo
		    case aj_tarj->sucursal==5
			ok_:= aDatos[qw,10]<aj_tarj->recibo
		    otherwise
			ok_:= .t.
		    endcase
		    if ok_
			aDatos[qw,6]+= cta_tarj->(haber-debe)
			exit
		    endif
		else
		    aDatos[qw,6]+= cta_tarj->(haber-debe)
		    exit
		endif
	    endif
	endfor
      
      
      /*
         xpos:= aScan(aDatos,{|x| x[1] > aj_tarj->fecmov})
	 if xpos>1
	    aDatos[xpos-1,6]+= aj_tarj->(haber-debe)
	 else
	    if xpos==0
  	       aDatos[len(aDatos),6]+= aj_tarj->(haber-debe)
	    endif
	 endif	    
	 */
      endif
      aj_tarj->(dbskip())
   enddo
endif
for xpos:= 1 to len(aDatos)
   @ xr,xc say "|"+dtoc(aDatos[xpos,1])+"|"+str(aDatos[xpos,2],10,2)+"|"+n_whoami(aDatos[xpos,4])
   xr++
   if aDatos[xpos,6]>0
      @ xr,xc say "|  PAGO  |"+str(aDatos[xpos,6],10,2)+"|"
      xr++
   endif
endfor
endif
return

function cancelacon(cod,cre,titu)
local getlist:= {}
local impo:= 0
local fec:= ctod("")
local scr:= savescreen()
local xr
   if !n_Login()
      return
   endif
   if !Autorizado("EXTRASUP")
       //cuando no es matilde o el conta
       //solo ingresar el monto que se le dice a la persona
       //en los mensajes
      nRecu(5,5,20,75) 
      mostrarant(cod,cre,titu,7,6)
      @ 6,6 Say "Importe de Cancelacion:" Get impo Picture "9999999.99" valid impo>0
      read
      if lastkey()==13
          nromen:= actrecurso(61)
          mensajes->(ndbAppend())
          mensajes->id:= nromen
          mensajes->FECHA:= myDate()
	  if titu==nil
             mensajes->CODIGO:= mae_cred->codsolic
             mensajes->MENSAJE:= "MONTO PARA CANCELAR CRED: "+alltrim(STR(impo,10,2))
	  else
             mensajes->CODIGO:= titu
             mensajes->MENSAJE:= "MONTO PARA CANCELAR TARJ: "+alltrim(STR(impo,10,2))
	  endif     
          mensajes->userid:= n_UserId()
          mensajes->(ndbunlock())
          mensajes->(dbCommit())
      endif	  
      return
   endif
if titu==nil
   descauto->(dbsetorder(1))    
   if descauto->(dbseek(cod+str(cre,10),.f.,.t.))
      impo:= descauto->importe
      fec:= descauto->fecha
   endif
else
   descauto->(dbsetorder(2))    
   if descauto->(dbseek(titu,.f.,.t.))
      impo:= descauto->importe
      fec:= descauto->fecha
   endif
endif
nRecu(5,5,20,75)
mostrarant(cod,cre,titu,8,6)
@ 6,6 Say "Importe de Cancelacion:" Get impo Picture "9999999.99" valid impo>=0
@ 7,6 Say "Fecha tope:" Get fec valid fec>=mydate()
read
if lastkey()==13
   descauto->(ndbappend())
   if titu==nil
      descauto->codop:= cod
      descauto->nrocred:= cre
   else
      descauto->titular:= titu
   endif      
   descauto->fecha:= fec
   descauto->importe:= impo
   descauto->userid:= n_userid()
   descauto->fecalta:= mydate()
   descauto->hora:= time()
   descauto->b2:= getrecurso(8)[1]
   descauto->b3:= getrecurso(34)[1]
   descauto->b4:= getrecurso(6)[1]
   descauto->b5:= getrecurso(65)[1]
   descauto->(dbunlock())
   descauto->(dbcommit())
endif
descauto->(dbsetorder(1))    
restore screen from scr
return 

Procedure RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7,oldkeya5,oldkeyat)
SetKey(K_F2,oldKey2)
SetKey(K_F3,oldKey3)
SetKey(K_F5,oldKey5)
SetKey(K_CTRL_F5,oldKeya5)
SetKey(K_F6,oldKey6)
SetKey(K_F8,oldKey8)
SetKey(K_F10,oldKey10)
SetKey(K_ALT_S,oldKeyas)
SetKey(K_ALT_F8,okaf8)
SetKey(K_F7,oldkey7)
SetKey(K_ALT_T,oldkeyat)
return

Procedure AddMsg(aMsg,pcre)
	if mae_cred->propio$NOPROPIO
		do case
		case mae_cred->propio=="F"
			aAdd(aMsg,{"ATENCION","CREDITO DE FAMA RESIDUAL"})
		case mae_cred->propio=="N"
			aAdd(aMsg,{"ATENCION","CREDITO DE OTORGADO A "+Competencia})
		otherwise
			aAdd(aMsg,{"ATENCION","CREDITO NO PERTENECE A LA FIRMA"})
		endcase
	endif
	if pcre<>nil
      if infocob->(cmpReturn(_ultdni,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==_ultdni)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(_ultdni,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if infocob->dta=="D"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario")
             endif
             if infocob->dta=="T"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Laboral")
             endif
             if infocob->dta=="A"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario y Laboral")
             endif
             if !empty(AllTrim(infoCob->porque))
                aAdd(aMsg[len(aMsg)],"Motivo:"+ AllTrim(infoCob->porque))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe domiciliario: "+dtoc(infoCob->fecinfo))
			 else
				if infocob->dta$"DA"
					aAdd(aMsg[len(aMsg)],"Falta informe domiciliario")
				endif				
             endif
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1T+informe2T+informe3T)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe laboral: "+dtoc(infoCob->fecinfoT))
 			 else
				if infocob->dta$"TA"
					aAdd(aMsg[len(aMsg)],"Falta informe laboral")
				endif				
             endif
             if !empty(AllTrim(infoCob->informe1T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
             endif
             if !empty(AllTrim(infoCob->informe2T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
             endif
             if !empty(AllTrim(infoCob->informe3T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
	else
      if infocob->(cmpReturn(mae_Cred->codsolic,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==mae_Cred->codsolic)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_Cred->codsolic,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if infocob->dta=="D"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario")
             endif
             if infocob->dta=="T"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Laboral")
             endif
             if infocob->dta=="A"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario y Laboral")
             endif
             if !empty(AllTrim(infoCob->porque))
                aAdd(aMsg[len(aMsg)],"Motivo:"+ AllTrim(infoCob->porque))
             endif
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
 			 else
				if infocob->dta$"DA"
					aAdd(aMsg[len(aMsg)],"Falta informe domiciliario")
				endif				
             endif
             if !empty(AllTrim(infoCob->informe1T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
             endif
             if !empty(AllTrim(infoCob->informe2T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
             endif
             if !empty(AllTrim(infoCob->informe3T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
             endif
             if !empty(AllTrim(infoCob->(informe1T+informe2T+informe3T)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe laboral: "+dtoc(infoCob->fecinfoT))
			 else
				if infocob->dta$"TA"
					aAdd(aMsg[len(aMsg)],"Falta informe laboral")
				endif				
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
      if mae_Cred->codgara<>0 .and. infocob->(cmpReturn(mae_Cred->codgara,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==mae_cred->codgara)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codgara,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if infocob->dta=="D"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario")
             endif
             if infocob->dta=="T"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Laboral")
             endif
             if infocob->dta=="A"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Laboral y Domiciliario")
             endif
             if !empty(AllTrim(infoCob->porque))
                aAdd(aMsg[len(aMsg)],"Motivo:"+ AllTrim(infoCob->porque))
             endif
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
			 else
				if infocob->dta$"AD"
					aAdd(aMsg[len(aMsg)],"Falta informe domiciliario")
				endif
			 endif
             if !empty(AllTrim(infoCob->informe1T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
             endif
             if !empty(AllTrim(infoCob->informe2T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
             endif
             if !empty(AllTrim(infoCob->informe3T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
             endif
             if !empty(AllTrim(infoCob->(informe1T+informe2T+informe3T)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe laboral: "+dtoc(infoCob->fecinfoT))
			 else
				if infocob->dta$"AT"
					aAdd(aMsg[len(aMsg)],"Falta informe laboral")
				endif
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
	endif
return

Function CtrlActaAbo()
local rta:= .f.
if str(statusacta(),1)$"12"
   if (caj_cred->abogado==30 .or. str(caj_cred->abogado,1)$"0456")
      rta:= .t.
   endif
endif
Return rta


***************************************
Procedure Recibo120()
local scr:= saveScreen()
local r1:= r2:= r3:= ""
local cod:= space(3)
local cre:= 0
local xdeuda
local xcuotas
local xvto
local xsaldo
local fup
local xtotpago
local auxpago
local xsupago
local xsalcta
local xrecibo
if !n_Login()
   Return
endif
while .t.
   nRecu(5,5,20,70)
   @ 07,06 Say "Codigo:      Credito: "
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
   if cardolar->deuda==0
      Error("Falta hacer el Acta")
      Loop
   endif
   //controlar saldo de carta en dolar
   xdeuda := cardolar->deuda
   xcuotas:= cardolar->cuotas
   xvto   := cardolar->vto
   xsaldo := cardolar->deuda
   fup:= ctod("")
   xtotpago:= 0
   cobdolar->(dbSetOrder(1))
   cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
   while cobdolar->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      xsaldo-= cobdolar->total
      xtotpago+= cobdolar->total
      if cobdolar->fecha>=fup
         fup:= cobdolar->fecha
      endif
      cobdolar->(dbSkip())
   enddo
   xsaldo:= round(xsaldo,2)
   @ 09,06 Say "Deuda Inicial: "+str(xdeuda,10,2)
   @ 10,06 Say "       Cuotas: "+str(xcuotas,10,2)
   @ 11,06 Say " Importe Cta.: "+str(xdeuda/xcuotas,10,2)
   @ 12,06 Say " Total Pagado: "+str(xtotpago,10,2)
   @ 13,06 Say "Fecha Ul.Pago: "+dtoc(fup)
   @ 14,06 Say " Saldo al Dia: "+str(xsaldo,10,2)
   if xsaldo<=0
      Error("Acta de Credito ya cancelada")
      Loop
   endif
   auxpago:= xtotpago
   xsupago:= 0
   For i:= 1 to xcuotas
      xsalcta:= round(xdeuda/xcuotas,2)
      if auxpago>xsalcta
         auxpago-=xsalcta
         xsalcta:= 0
      else
         xsalcta-= auxpago
         auxpago:= 0
      endif
      if xsupago==0
         xsupago:= xsalcta
      endif
      @ 14+i,06 Say "Cuota N§: "+str(i,2)+;
                    " $"+str(xdeuda/xcuotas,10,2)+;
                    " Vto."+dtoc(xvto)+;
                    " Saldo:"+str(xsalcta,10,2)
      xvto:= incmonth(xvto,1)
   EndFor
   xsupago:= round(xsupago,2)
   @ 14+i,6 Say "Su pago:" Get xsupago Picture "9999999.99" valid xsupago>0 .and. xsupago<=xsaldo
   read
   if lastkey()==27
      loop
   endif
   xtopebonos:= 0 //0.50
   //if cardolar->saldo==0 .and. cardolar->cotiza==1.2
   //   xtopebonos:= 1
   //endif
   aFP:= FormaPago(xsupago,0,.f.,.f.,.f.,0,.f.,0,.f.,0)
   if empty(aFP)
      Loop
   endif
   if confirm("confirma pago:",{"Si","No"})==1
      xrecibo:= ActRecurso(60)
      cobdolar->(ndbappend())
      cobdolar->codop  := mae_cred->codop
      cobdolar->nrocred:= mae_cred->nrocred
      cobdolar->fecha  := myDate()
      cobdolar->recibo := xrecibo
      cobdolar->total:= xsupago
      cobdolar->pesos:= aFP[3]
      cobdolar->bonos:= aFP[5]
      cobdolar->lecop:= aFP[14]
      cobdolar->dolar:= aFP[4]
      cobdolar->sucursal:= val(__GESUC)
      cobdolar->numtira:= prntira(aFP,strzero(xrecibo,8),myDate(),"REC.ACTAS.",,.t.)
      if round(xsaldo - xsupago,2) < 0.001
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            //ver si tiene saldo cero en cta_cte para pasar la cancelacion de extrajud
            auxsaldo:= 0
            cta_cte->(dbSetOrder(1))
            if cta_cte->(dbSeek(mae_cred->codop+str(mae_cred->nrocred,10),.f.))
               while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
                  auxsaldo+= cta_cte->(debe-haber)
                  cta_cte->(dbSkip())
               enddo
            endif
            auxsaldo:= round(auxsaldo,2)
            if round(auxsaldo,2)<=0.001
               //credito cancelado
               caj_cred->(nrlock())
               caj_cred->cancela:= myDate()
            endif
         endif
      endif
      GetNumLet(xsupago,2,75,75,75,'*',@r1,@r2,@r3,'La suma de Pesos: ')
      StartPrint(pFacturas,1)
      For copia:= 1 to 2
         ?
         ?
         ? nExpande(empresa)
         ? nNegrita("Prestamos personales")
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? nComprime(direcc+" - "+telef)
         ?
         if copia==1
            ? nNegrita("                                              Original")
         else
            ? nNegrita("                                                Copia")
         endif
         ?
         ? "                                             Recibo N§:",StrZero(xrecibo,8)
         ? "                                                 Fecha:",myDate()
         ?
         ? "Recibi de:",mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre+' -'+Str(codigo) },1,.f.))
         ? r1
         ? r2
         ? r3
         if round(xsaldo - xsupago,2) >= 0.001
            ? "que sera aplicado al pago a cuenta en concepto de Actualizacion  por  Dife-"
            ? "rencia de Cambio de acuerdo acta suscripta credito n§:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))+" de fecha"
            ? cardolar->fecacta
         else
            ? "que sera aplicado al pago total en concepto de Actualizacion por Diferencia"
            ? "de Cambio de acuerdo acta suscripta credito n§:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))+" de fecha",cardolar->fecacta
         endif
         ?
         ? "                         Saldo anterior:",Str(xsaldo,10,2)
         ? "                                   Pago:",Str(xsupago,10,2)
         ? "                           Saldo actual:",Str(xsaldo-xsupago,10,2)
         ?
         ?
         ? "      Tira N§:",str(cobdolar->numtira)
         ?
         ?
         ? "                                       -----------------"
         ? "                                         Por Facil S.A."
         Eject
      endfor
      EndPrint()

      dbunlockall()
      dbcommitall()

   endif
Enddo
restore Screen From scr
Return

Procedure AnulaHono()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
   xrec:= 0
   nRecu(5,5,20,70)
   @ 07,06 Say "Recibo:" Get xrec Picture "99999999" valid xrec > 0
   Read
   if LastKey()==27
      exit
   endif
   xrow:= 8
   xcol:= 6
   encontrado:= .f.
   honocred->(dbSetOrder(3))
   honocred->(dbSeek(dtos(myDate()),.f.))
   while honocred->(!Eof() .and. fecpago==myDate())
      if honocred->reciboh == xrec
         encontrado:= .t.
         @ xrow,xcol Say "Cred:"+honocred->codop+str(honocred->nrocred)+" $"+str(honocred->monto,10,2)
         xrow++
         if xrow==20
            xrow:= 8
            xcol+= 32
         endif
      endif
      honocred->(dbSkip())
   enddo
   if encontrado
      if confirm("Confirma Anulacion",{"No","Si"})==2
         honocred->(dbSetOrder(3))
         honocred->(dbSeek(dtos(myDate()),.f.))
         while honocred->(!Eof() .and. fecpago==myDate())
            if honocred->reciboh == xrec
               honocred->(nrlock())
               if en_ajc(honocred->codop,honocred->nrocred)
                  caj_cred->(nRLock())
                  replace caj_cred->cancela with ctod('')
               endif
               honocred->(dbDelete())
            endif
            honocred->(dbSkip())
         enddo
         dbunlockall()
         dbCommitall()
         Error("Recibo Anulado")
      endif
   else
      Error("Recibo no es del dia","o recibo no registrado")
   endif
enddo
Return

Procedure CargaHono()
if !n_Login()
   Return
endif
while .t.
   cod:= "   "
   cre:= 0
   nRecu(5,5,20,70)
   @ 07,06 Say "Codigo:      Credito: "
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
   if !en_ajc(mae_cred->codop,mae_cred->nrocred)
      Error("Credito no esta en accion judicial")
      Loop
   endif
   if caj_cred->abogado<>20
      Error("Credito no esta en abogado interno")
      Loop
   endif
   if !empty(caj_cred->cancela)
      Error("Credito esta cancelado")
      Loop
   endif
   if empty(caj_cred->fec2)
      Error("Credito no esta en juicio")
      Loop
   endif
   xfecpago:= ctod("")
   xobs:= space(40)
   xobs:= "A CUENTA DE CAPITAL      "
   xp:= xb:= xl:= xd:= 0
   @ 10,6 Say "Fecha Pago:" Get xFecPago
   @ 11,6 Say "     Pesos:" Get xP Picture "9999999.99"
   //@ 12,6 Say "     Bonos:" Get xB Picture "9999999.99"
   //@ 13,6 Say "     Lecop:" Get xL Picture "9999999.99"
   @ 13,6 Say "     Dolar:" Get xD Picture "9999999.99"
   @ 14,6 Say "Obs:" Get xobs Picture "@!"
   read
   if lastkey()==27
      loop
   endif

   honocred->(ndbAppend())
   replace honocred->reciboh with -1
   replace honocred->codop   with mae_cred->codop
   replace honocred->nrocred with mae_cred->nrocred
   replace honocred->fecPago with xfecpago
   replace honocred->Monto   with xp+xb+xl+xd
   replace honocred->Descu   with 0
   replace honocred->abogado with caj_Cred->abogado
   replace honocred->pesos   with xp
   replace honocred->dolar   with xd
   replace honocred->bonos   with xb
   replace honocred->lecop   with xl
   replace honocred->obs     with xobs
enddo
Return




Function ValidaBonos(montobono,montoEfect,tipocambio,cambio,redondea,montoBruto)
local rta:= .t.
//montoBono-=if(redondea,montoBono%5,0)
cambio:= round(montobono-(montobono*tipocambio),2)
montoEfect:= round(montoBruto-(montoBono-cambio),2)
rta := montobono>=0
if cambio>0
   //Error("Diferencia por tipo de cambio",Str(cambio,10,2))
endif
Return rta

Function modiCecor()
local Scr:= SaveScreen(),dRec:= Space(14),dFecha:= myDate()
Local aDatos:= {}, aIndices:= {},jcec:=xcec:= 0
local xtotp:= xtotd:= xtotb:= 0
local xabog
local xcanc
local xsald:= 0
local smora:= .f.
local esincob:= .f.
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
nolog:= .f.
while .t.
   aDatos:= {}
   aIndices:= {}
   nRecu(5,2,23,77,"MODIFICACION DE FORMAS DE PAGO")
   @ 8,3 Say "Recibo:" Color nGetColor(6) Get dRec   Picture "@!" valid !empty(dRec)
   Read
   if LastKey()==27
      exit
   endif
   if !(rec_Fac->(dbSeek(dtos(dfecha)+drec,.f.)) .or. rec_dol->(cmpreturn(dtos(dfecha)+dRec,,1,.f.)))
      Error("Recibo no es del dia","o no existe")
      Loop
   endif
   xabog:= 0
   //
   if rec_dol->(cmpreturn(dtos(dFecha)+dRec,,1,.f.))
      rrrrrr:= 0
      while rec_dol->(!Eof() .and. fecha==dFecha .and. recibo==dRec)
         if rec_dol->total>0 .and. rec_dol->tomado==0
            rrrrrr:= rec_dol->(recno())
            exit
         endif
         rec_dol->(dbSkip())
      enddo
      if rrrrrr>0
         xtotp:= 0
         xtotd:= 0
         xtotb:= 0
         xtotp+= rec_dol->totp
         xtotd+= rec_dol->totd
         xtotb+= rec_dol->totb
         xtira:= rec_dol->numtira
         rec_dol->(nrlock())
         aFP:= FormaPago(0,xtotd,.f.,.f.,.f.,0,.f.,0,.f.,0.50,.t.)
         if !empty(aFP)
            replace rec_dol->pesos   with aFP[3]
            replace rec_dol->dolar   with aFP[4]
            replace rec_dol->bonos   with aFP[5]
            replace rec_dol->lecop   with aFP[14]
            replace rec_dol->difdxp  with aFP[10]
            replace rec_dol->difbxp  with aFP[11]
            replace rec_dol->userid  with n_UserID()
            replace rec_dol->numtira with prntira(aFP,rec_dol->recibo,rec_dol->fecha)
            auditor(n_UserID(),"CAMBIO TIRA: "+AllTrim(str(xtira,10))+" x "+AllTrim(str(rec_dol->numtira)),rec_dol->recibo,rec_dol->codop,rec_dol->nrocred,0)
            dbUnLockAll()
            dbCommitAll()
            Error("Tira Impresa N§"+Str(rec_dol->numtira))
         endif
         Loop
      endif
   endif
   //
   if left(drec,2)$"B3B5"
      if !empty(rec_fac->codop)
         en_ajc(rec_fac->codop,rec_fac->nrocred)
         xabog:= caj_Cred->abogado
         xcanc:= !empty(caj_cred->cancela)
         esincob:= !empty(caj_cred->fec3)
      else
         en_ajt(rec_Fac->titular)
         xabog:= caj_tarj->abogado
         xcanc:= !empty(caj_tarj->cancela)
         esincob:= !empty(caj_tarj->fec3)
      endif
   else
      if !empty(rec_fac->codop)
         mae_cred->(cmpreturn(rec_fac->(codop+str(nrocred)),,3,.f.))
         xcanc:= mae_Cred->cuotadeu==0
      else
         cta_tarj->(dbSetOrder(1))
         cta_tarj->(dbSeek(str(rec_Fac->titular),.f.))
         while cta_tarj->(!Eof() .and. titular==rec_Fac->titular)
            xsald+= cta_tarj->(debe-haber)
            cta_tarj->(dbSkip())
         endDo
         xcanc:= round(xsald,2)<=0
      endif
   endif
   pagoanti:= 0
   acf:= {}
   ///////////////////////
   if !empty(rec_Fac->titular)
      tarjetas->(cmpReturn(rec_Fac->titular,,1,.f.))
      if left(drec,2)$"B3B5"
         en_ajt(rec_Fac->titular)
         if Str(caj_tarj->abogado,1)$"045"
            topet:= TopeBonos(rec_Fac->titular,@acf)
            pagoanti:= 0
            xsdia:= 0
            xdsdia:= 0
            tarje:= saldo_tarj(rec_fac->titular,,,,,,,,,,,,,,,,,,@xsdia,@xdsdia)
            xtotcobt:= 0
            cta_tarj->(dbSetOrder(3))
            cta_tarj->(dbSeek(drec,.f.))
            while cta_tarj->(!eof() .and. nrorec==drec)
               if cta_tarj->titular==rec_fac->titular
                  if cta_tarj->codint==2 .or. cta_tarj->codint==8
                     xtotcobt+= cta_tarj->(haber-debe)
                  endif
               endif
               cta_tarj->(dbSkip())
            enddo
            cta_tarj->(dbSetOrder(1))
            xsdia+= xtotcobt
            if xsdia<0
               pagoanti:= -xsdia
            endif
            pagores:= 0
            pagofut:= 0
            if xsdia>0
               //hay saldo de resumen
               if xtotcobt>xsdia
                  pagores:= xsdia
                  pagofut:= xtotcobt-pagores
               else
                  pagores:= xtotcobt
                  pagofut:= 0
               endif
            else
               //no hay saldo de resumen
               pagores:= 0
               pagofut:= xtotcobt
            endif
            //entonces tengo
            //en pagoanti el total pagado sobre compras futuras en pagos anteriores
            //en pagores el total de pago sobre el resumen
            //en pagofut el total de pago sobre compras futuras
            if pagofut>0
               //por el exedente ver la proporcion de bonos en el futuro
               pbonos:= 0
               ppesos:= 0
               if pagores>0
                  pbonos:= pagores*topet
                  ppesos:= pagores-pbonos
               endif
               auxipago:= pagofut+pagoanti
               for xq:= 1 to len(acf)
                  apb:= acf[xq,2]/(acf[xq,2]+acf[xq,3])
                  if auxipago<acf[xq,2]+acf[xq,3]
                     pbonos+= auxipago*(apb)
                     ppesos+= auxipago-(auxipago*(apb))
                     auxipago:= 0
                     exit
                  else
                     pbonos+= acf[xq,2]
                     ppesos+= acf[xq,3]
                     auxipago-= acf[xq,2]+acf[xq,3]
                  endif
               endfor
               if auxipago>0
                  pbonos+= auxipago/2
                  ppesos+= auxipago/2
               endif
               topet:= (pbonos/(ppesos+pbonos))
            endif
         else
            topet:= 1
         endif
      else
         topet:= TopeBonos(rec_Fac->titular,@acf)
         pagoanti:= 0
         xsdia:= 0
         xdsdia:= 0
         tarje:= saldo_tarj(rec_fac->titular,,,,,,,,,,,,,,,,,,@xsdia,@xdsdia)
         xtotcobt:= 0
         cta_tarj->(dbSetOrder(3))
         cta_tarj->(dbSeek(drec,.f.))
         while cta_tarj->(!eof() .and. nrorec==drec)
            if cta_tarj->titular==rec_fac->titular
               if cta_tarj->codint==2 .or. cta_tarj->codint==8
                  xtotcobt+= cta_tarj->(haber-debe)
               endif
            endif
            cta_tarj->(dbSkip())
         enddo
         cta_tarj->(dbSetOrder(1))
         xsdia+= xtotcobt
         if xsdia<0
            pagoanti:= -xsdia
         endif
         pagores:= 0
         pagofut:= 0
         if xsdia>0
            //hay saldo de resumen
            if xtotcobt>xsdia
               pagores:= xsdia
               pagofut:= xtotcobt-pagores
            else
               pagores:= xtotcobt
               pagofut:= 0
            endif
         else
            //no hay saldo de resumen
            pagores:= 0
            pagofut:= xtotcobt
         endif
         //entonces tengo
         //en pagoanti el total pagado sobre compras futuras en pagos anteriores
         //en pagores el total de pago sobre el resumen
         //en pagofut el total de pago sobre compras futuras
         if pagofut>0
            //por el exedente ver la proporcion de bonos en el futuro
            pbonos:= 0
            ppesos:= 0
            if pagores>0
               pbonos:= pagores*topet
               ppesos:= pagores-pbonos
            endif
            auxipago:= pagofut+pagoanti
            for xq:= 1 to len(acf)
               apb:= acf[xq,2]/(acf[xq,2]+acf[xq,3])
               if auxipago<acf[xq,2]+acf[xq,3]
                  pbonos+= auxipago*(apb)
                  ppesos+= auxipago-(auxipago*(apb))
                  auxipago:= 0
                  exit
               else
                  pbonos+= acf[xq,2]
                  ppesos+= acf[xq,3]
                  auxipago-= acf[xq,2]+acf[xq,3]
               endif
            endfor
            if auxipago>0
               pbonos+= auxipago/2
               ppesos+= auxipago/2
            endif
            topet:= (pbonos/(ppesos+pbonos))
         endif
      endif
   else
      topet:= nil
   endif
   if !empty(rec_Fac->codop)
      mae_cred->(cmpreturn(rec_fac->(codop+str(nrocred)),,3,.f.))
      Mae_Oper->(cmpReturn(rec_fac->codop,,1,.f.))
      if left(drec,2)$"B3B5"
         en_ajc(rec_fac->codop,rec_fac->nrocred)
         if !str(caj_cred->abogado,1)$"045"
            topeb:= 1
         else
            topeb:= 0
         endif
      else
         topeb:= 0
      endif
      if topeb==0
         do case
         case mae_oper->moneda==1
            if empty(mae_cred->cheque)
               topeb:= 0.50
            else
               IF AllTrim(mae_cred->cheque)<>"BONOS"
                  topeb:= 0
               else
                  topeb:= 1
               EndIf
            endif
         case mae_oper->moneda==2
            topeb:= 0
         case mae_oper->moneda==3
            topeb:= 1
         endcase
      endif
   else
      topeb:= nil
   endif
   ///////////////////////
   xtotalrec:= 0
   xtotp:= 0
   xtotd:= 0
   xtotb:= 0
   xrRF:= rec_fac->(recno())
   while rec_fac->(!Eof() .and. fecha==dfecha .and. recibo==drec)
      xtotp+= rec_fac->totp
      xtotd+= rec_fac->totd
      xtotb+= rec_fac->totb
      xtotalrec+= rec_fac->total
      rec_fac->(dbSkip())
   EndDo
   rec_Fac->(dbgoto(xrRF))

   do case
   case topet==nil .and. topeb==nil
      porcbonos:= 0
   case topet==nil
      porcbonos:= topeb
   case topeb==nil
      porcbonos:= topet
   case round(topeb,2)==round(topet,2)
      porcbonos:= topeb
   case round(topeb+topet,2) >= 2
      porcbonos:= 1
   case round(topeb+topet,2) <= 0
      porcbonos:= 0
   otherwise
      //busco el total cobrado y obtengo la proporcion
      pagoscred:= 0
      if !empty(rec_Fac->codop)
         cta_cte->(ordSetFocus(3))
         cta_cte->(cmpreturn(dRec,,3,.f.))
         while cta_cte->(!eof() .and. recibo==drec)
            if cta_cte->codint==2
               pagoscred+= cta_cte->(haber-debe)
            endif
            cta_cte->(dbSkip())
         enddo
         cta_cte->(ordSetFocus(1))
         pagostarj:= xtotalrec-pagoscred
         teb:= (pagostarj*topet)+(pagoscred*topeb)
         porcbonos:= (100 * teb / (xtotalrec))/100
      else
         porcbonos:= topet
      endif

   endcase

   if !(Str(xAbog,1)$"0456" .or. rangos(xAbog,20,40))
      xAbog:= 99
   endif
   moracpag->(dbSetOrder(3))
   if moracpag->(dbSeek(dtos(dfecha)+dRec,.f.))
      smora:= .t.
   endif
   moratpag->(dbSetOrder(3))
   if moratpag->(dbSeek(dtos(dfecha)+dRec,.f.))
      smora:= .t.
   endif
   smora:= .f.
   xtira:= rec_fac->numtira
   rec_fac->(nrlock())
   aFP:= FormaPago(xtotp,xtotd,left(drec,2)$"B3B5",xcanc,.f.,xabog,,xtotb,smora,porcbonos) //if(smora .or. esincob,1,porcbonos))
   if !empty(aFP)
      antval:= {rec_fac->pesos,rec_fac->dolar,rec_fac->bonos,rec_fac->lecop}
      replace rec_fac->pesos   with aFP[3]
      replace rec_fac->dolar   with aFP[4]
      replace rec_fac->bonos   with aFP[5]
      replace rec_fac->lecop   with aFP[14]
      replace rec_fac->difdxp  with aFP[10]
      replace rec_fac->difbxp  with aFP[11]
      if !nolog
         replace rec_fac->userid  with n_UserID()
         replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)
      else
         prntira(aFP,rec_fac->recibo,rec_fac->fecha,"~",rec_fac->numtira)
         prueba->(ndbappend())
         prueba->recibo:= rec_fac->recibo
         prueba->fecha := rec_fac->fecha
         prueba->pesos := antval[1]
         prueba->dolar := antval[2]
         prueba->bonos := antval[3]
         prueba->lecop := antval[4]
         prueba->pesosnue := rec_fac->pesos
         prueba->dolarnue := rec_fac->dolar
         prueba->bonosnue := rec_fac->bonos
         prueba->lecopnue := rec_fac->lecop
      endif
      rec_fac->(dbSkip())
      while rec_fac->(!Eof() .and. fecha==dfecha .and. recibo==drec)
         rec_fac->(nrlock())
         replace rec_fac->pesos   with 0
         replace rec_fac->dolar   with 0
         replace rec_fac->bonos   with 0
         replace rec_fac->lecop   with 0
         replace rec_fac->difdxp  with 0
         replace rec_fac->difbxp  with 0
         replace rec_fac->userid  with n_UserID()
         rec_fac->(dbSkip())
      EndDo
      rec_Fac->(dbgoto(xrRF))
      if !nolog
         auditor(n_UserID(),"CAMBIO TIRA: "+AllTrim(str(xtira,10))+" x "+AllTrim(str(rec_fac->numtira)),rec_fac->recibo,rec_fac->codop,rec_Fac->nrocred,rec_Fac->titular)
      endif
      dbUnLockAll()
      dbCommitAll()
      if !nolog
         Error("Tira Impresa N§"+Str(rec_fac->numtira))
      endif
   endif

EndDo
restore Screen From Scr
Return nil


Function numAuxi()
local xrec:= 0
while .t.
   @ 1,1 Say "Recibo:" Get xrec Picture "99999999" valid xrec>0
   read
   if lastkey()==27
      loop
   endif
   exit
enddo
return xrec



Function CambiaRecDol()
local srecibo:= Space(14)
local xok
while .t.
   nRecu(5,5,23,70)
   @ 6,6 Say "Recibo N§" Get srecibo Picture "!9-99999999"
   read
   if lastkey()==27
      exit
   endif
   xok:= .f.
   xfec:= ctod('07/01/2002')
   while xfec<=myDate()
      if rec_fac->(dbSeek(dtos(xfec)+alltrim(srecibo),.f.))
         xok:= .t.
         exit
      endif
      xfec++
   enddo
   if xok
      dRec:= srecibo
      //tengo que anular el recibo y registrar como pago a cuenta
      //solo por el monto del credito
      rtarj:= cta_tarj->(cmpreturn(dRec,,3,.f.))
      rcred:= cta_cte->(cmpreturn(dRec,,3,.f.))
      nnRec:= SubStr(dRec,4)
      if Left(dRec,2)$"B3B5" .and. Val(nnRec)>0
         rjtar:= aj_tarj->(cmpReturn(dtos(xfec)+Str(Val(nnRec),10)+Str(val(substr(dRec,2,1)),2),,3,.f.))
         aj_tarj->(dbSetOrder(3))
      else
         rjtar:= .f.
      endif
      if !(rtarj .or. rcred .or. rjtar)
         Error("Recibo no registrado")
         Loop
      endif
      pagostarj:= gastostarj:= pagoscred:= gastoscred:= descuTarj:= 0
      descucred:= punicred:= 0
      titu:= 0
      xcod:= '   '
      credi:= 0
      fecrec:= xfec
      if rtarj
         //veo datos de tarjeta
         cta_tarj->(ordSetFocus(3))
         titu:= cta_tarj->titular
         while cta_tarj->(!eof() .and. nrorec==drec)
            if cta_Tarj->fecalt==fecrec
               do case
                  case cta_tarj->codint==2
                     pagostarj+= cta_tarj->(haber-debe)
                  case cta_tarj->codint==8
                     pagostarj+= cta_tarj->(haber-debe)
                     gastostarj+= cta_tarj->(haber-debe)
                  case cta_tarj->codint==12
                     descuTarj+= cta_tarj->(haber-debe)
               endcase
            endif
            cta_tarj->(dbSkip())
         enddo
         cta_tarj->(ordSetFocus(1))
      endif
      if rcred
         //veo datos de credito
         cta_cte->(ordSetFocus(3))
         xcod:= cta_cte->codop
         credi:= cta_cte->nrocred
         while cta_cte->(!eof() .and. recibo==drec)
            if cta_cte->fecalt==fecrec
               do case
                  case cta_cte->codint==2
                     pagoscred+= cta_cte->(haber-debe)
                  case cta_cte->codint==3
                     punicred+= cta_cte->(debe-haber)
                  case cta_cte->codint==4
                     descucred+= cta_cte->(haber-debe)
                  case cta_cte->codint==5
                     gastoscred+= cta_cte->(debe-haber)
               endcase
            endif
            cta_cte->(dbSkip())
         enddo
         cta_cte->(ordSetFocus(1))
      endif
      if rjtar
         xpagos:= 0
         xrr:= aj_tarj->(RecNo())
         While aj_tarj->(!Eof() .and. recibo==val(nnRec) .and. sucursal==val(substr(dRec,2,1)))
            if aj_tarj->fecmov==xfec
               xpagos+= aj_tarj->haber
            endif
            aj_tarj->(dbSkip())
         endDo
         aj_tarj->(dbGoto(xrr))
         @ 13,11 Say "PAGO    -> "+Str(xpagos,10,2)
      else
         @ 12,11 Say "CREDITO -> "+xcod+'-'+allTrim(str(credi,10))
         @ 13,11 Say "         PAGO ->"+Str(pagosCred,10,2)
         @ 14,11 Say "   PUNITORIOS ->"+Str(puniCred,10,2)
         @ 15,11 Say "   DESCUENTOS ->"+Str(descuCred,10,2)
         @ 16,11 Say "       GASTOS ->"+Str(gastosCred,10,2)
         @ 17,11 Say "TARJETA -> " +str(titu,8)
         @ 18,11 Say "         PAGO ->"+Str(pagosTarj,10,2)
         @ 19,11 Say "       GASTOS ->"+Str(gastosTarj,10,2)
         @ 20,11 Say "   DESCUENTOS ->"+Str(descuTarj,10,2)
         @ 21,11 Say "TOTAL RECIBIDO ------->"+Str(pagosTarj+pagosCred,10,2)
         @ 22,11 Say "$"+str(rec_fac->pesos,10,2)+" bonos "+str(rec_fac->bonos,10,2)+" u$s"+str(rec_fac->dolar,10,2)
         if pagostarj+gastostarj+descutarj<>0
            Error("recibo con tarjeta")
            loop
         endif
      endif
      if Confirm("CAMBIA?",{"NO","SI"})==2
         Start_TTS()
         cta_cte->(cmpreturn(dRec,,3,.f.))
         impupago->(cmpreturn(dtos(fecrec)+dRec,,2,.f.))
         if rcred
            //borro datos de creditos
            aCredi:={}
            cta_cte->(ordSetFocus(3))
            while cta_cte->(!eof() .and. recibo==drec)
               if cta_Cte->fecalt==fecrec
                  xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
                  if xposi==0
                     aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred,0})
                     xposi:= len(aCredi)
                  endif
                  if cta_cte->codint==5
                     aCredi[xposi,3]+= cta_cte->(debe-haber)
                  endif
                  cta_cte->(nRLock())
                  aDR:= cta_cte->(getafield2())
                  cta_dol->(putafield2(aDR,1))
                  cta_cte->(dbDelete())
                  cta_cte->(ndbunlock())
                  cta_cte->(dbCommit())
               endif
               cta_cte->(dbSkip())
            enddo
            cta_cte->(ordSetFocus(1))
            impupago->(ordSetFocus(2))
            while impupago->(!eof() .and. recibo==drec .and. fecha==fecrec)
               impupago->(nRLock())
               impupago->(dbDelete())
               impupago->(ndbunlock())
               impupago->(dbCommit())
               impupago->(dbSkip())
            enddo
            impupago->(ordSetFocus(1))
            //reconstruyo cuotas adeudadas y
            //reconstruyo cartas en credito
            for xposi:= 1 to len(aCredi)
               xcodaux:= aCredi[xposi,1]
               crediaux:= aCredi[xposi,2]
               if mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
                  Mae_Oper->(cmpReturn(xcodaux,,1,.f.))
                  mae_cred->(nRLock())
                  Replace mae_cred->Gastos with mae_Cred->Gastos+aCredi[xposi,3]
                  mae_cred->(ndbunlock())
                  mae_Cred->(dbCommit())
                  cuotasAdeuCtrl:= 0
                  For I:= 1 To Mae_Cred->Cuotas
                      saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
                      if abs(saldCuot)>=0.01
                         cuotasAdeuCtrl++
                      endif
                  EndFor
                  mae_cred->(nRLock())
                  Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
                  mae_cred->(ndbunlock())
                  mae_cred->(dbCommit())
               endif
               if en_ajc(xcodaux,CrediAux)
                  caj_cred->(nRLock())
                  replace caj_cred->cancela with ctod('')
                  caj_cred->(ndbunlock())
                  caj_cred->(dbCommit())
               endif
            endfor
            morapag->(dbSetOrder(3))
            morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               morapag->(nRLock())
               morapag->(dbDelete())
               morapag->(ndbunlock())
               morapag->(dbCommit())
               morapag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(3))
            moracpag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               moracpag->(nRLock())
               moracpag->(dbDelete())
               moracpag->(ndbunlock())
               moracpag->(dbCommit())
               moracpag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(1))
         endif
         rec_dol->(ndbAppend())
         replace rec_dol->codop   with rec_fac->codop
         replace rec_dol->nrocred with rec_fac->nrocred
         replace rec_dol->recibo  with rec_fac->recibo
         replace rec_dol->fecha   with rec_fac->fecha
         replace rec_dol->total   with rec_fac->totd*1.4
         replace rec_dol->totp    with rec_fac->totp
         replace rec_dol->totd    with rec_fac->totd*1.4
         replace rec_dol->totb    with rec_fac->totb
         replace rec_dol->pesos   with rec_fac->pesos
         replace rec_dol->dolar   with rec_fac->dolar
         replace rec_dol->bonos   with rec_fac->bonos
         replace rec_dol->numtira with rec_fac->numtira
         //
         rec_Fac->(dbSeek(dtos(fecrec)+drec,.f.))
         while rec_fac->(!Eof() .and. fecha==fecrec .and. recibo==drec)
            rec_fac->(nrLock())
            rec_fac->(dbDelete())
            rec_fac->(ndbunlock())
            rec_fac->(dbCommit())
            rec_fac->(dbSkip())
         EndDo
         End_TTS()
      endif

   else
      Error("Recibo no existe")
   endif
enddo

Function VerCam()
Local scr:= saveScreen()
Local getlist:= {}
Local xBonos:= 0
Local xDolar:= 0

cotVDXP:= 0
cotCDXP:= 0
cotVBXP:= 0
cotCBXP:= 0
cotVDXB:= 0
cotCDXB:= 0
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "BONOS..:" Get xBonos Picture "9999999.99"
   @ 7,6 Say "DOLARES:" Get xDolar Picture "9999999.99"
   read
   if lastkey()==27
      exit
   endif
   cotVBXP:= cambio->V_BXP50
   cotCBXP:= cambio->C_BXP50
   @ 6,40 Say "B x D: "+str(cambio(xBonos,"DXB","-","V",.f.,0,.t.),10,2)
   @ 7,40 Say "B x P: "+str(cambio(xBonos,"BXP","+","V",.f.,0),10,2)
   @ 8,40 Say "D x P: "+str(cambio(xDolar,"DXP","+","V",.f.,0),10,2)
   @ 9,40 Say "D x B: "+str(cambio(xDolar,"DXB","+","C",.f.,0),10,2)
   cotVBXP:= 0
   cotCBXP:= 0
   nInkey(0)
enddo
Restore Screen From Scr
Return

Function GetSaldoxCtaDetallado()
local pos
local aRta:= {}
local xctatope
local xcapiaux
local _redondeo

	for pos:= 1 to mae_cred->cuotas
		aAdd(aRta,{0,0,0,0,0,0,0})
		/*
		 * 1 cap
		 * 2 int
		 * 3 impu cap
		 * 4 impu int
		 * 5 impu punitorios
		 * 6 impu gastos
		 * 7 impu desc
		 */
	endfor
	if mae_cred->coddev>0
		do case
		case mae_cred->coddev==1
			xctatope:= 2
		case mae_cred->coddev==2
			xctatope:= 3
		case mae_cred->coddev==3
			xctatope:= 4
		case mae_cred->coddev==4
			xctatope:= 7
		endcase
		for pos:= 1 to xctatope
			aRta[pos,1]:= round(mae_cred->impCuota,2)
			aRta[pos,2]:= 0
		endfor
		xcapiaux:= round(mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope)),2)
		_redondeo:= round(xcapiaux*(mae_cred->cuotas-xctatope)-mae_cred->(capital-(impcuota*xctatope)),2)
		for pos:= xctatope+1 to mae_cred->cuotas
			aRta[pos,1]:= round(xcapiaux,2)
			aRta[pos,2]:= round(mae_cred->(impCuota-xcapiaux),2)
		endfor
		aRta[mae_cred->cuotas,1]-= _redondeo
		aRta[mae_cred->cuotas,2]+= _redondeo
	else
		for pos:= 1 to mae_cred->cuotas
			aRta[pos,1]:= round(mae_cred->(capital/cuotas),2)
			aRta[pos,2]:= round(mae_cred->(impCuota-(capital/cuotas)),2)
		endfor
	endif

	impupago->(dbsetorder(1))
	impupago->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
	while impupago->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
		if impupago->cuota>0 .and. impupago->cuota<=len(aRta)
			aRta[impupago->cuota,3]+= impupago->capital
			aRta[impupago->cuota,4]+= impupago->interes
			aRta[impupago->cuota,5]+= impupago->punitorios
			aRta[impupago->cuota,6]+= impupago->gastosrec
			aRta[impupago->cuota,7]+= impupago->descuentos			
		endif
		impupago->(dbskip())
	enddo

Return aRta

Procedure DistCapInt()
Local scr:= saveScreen()
Local pos
Local aCapi
Local aInte
Local xctatope
Local xVto
Local cod:= space(3)
Local cre:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say " Codigo:" Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 7,6 Say "Credito:" Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   aCapi:= {}
   aInte:= {}
   StartPrn(,1)
   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      ? "Credito en Legales"
   endif
   ? "Cliente:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.))
   ? "Fecha de Otorgamiento:",Mae_Cred->FecAlta
   ? "Importe de Cuota:",Mae_Cred->ImpCuota
   ? "Cantidad de Cuotas:",Mae_Cred->Cuotas
   ? "Fecha Primer Vencimiento:",Mae_Cred->FecVto
   ? "Capital Otorgado:",Mae_Cred->Capital
   ? "Distribucion de Capital e Interes"
   ? "CT   VTO.      CAPITAL    INTERES"
   For pos:= 1 to mae_cred->cuotas
      aAdd(aCapi,0)
      aAdd(aInte,0)
   EndFor
   if mae_cred->coddev>0
      do case
      case mae_cred->coddev==1
         xctatope:= 2
      case mae_cred->coddev==2
         xctatope:= 3
      case mae_cred->coddev==3
         xctatope:= 4
      case mae_cred->coddev==4
         xctatope:= 7
      endcase
      For pos:= 1 to xctatope
          aCapi[pos]:= round(mae_cred->impCuota,2)
          aInte[pos]:= 0
      endFor
      xcapiaux:= round(mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope)),2)
      _redondeo:= round(xcapiaux*(mae_cred->cuotas-xctatope)-mae_cred->(capital-(impcuota*xctatope)),2)
      For pos:= xctatope+1 to mae_cred->cuotas
          aCapi[pos]:= round(xcapiaux,2)
          aInte[pos]:= round(mae_cred->(impCuota-xcapiaux),2)
      endFor
      aCapi[mae_cred->cuotas]-= _redondeo
      aInte[mae_cred->cuotas]+= _redondeo
   else
      For pos:= 1 to mae_cred->cuotas
          aCapi[pos]:= round(mae_cred->(capital/cuotas),2)
          aInte[pos]:= round(mae_cred->(impCuota-(capital/cuotas)),2)
      endFor
   endif
   xvto:= Mae_Cred->FecVto
   For pos:= 1 to mae_cred->cuotas
      ? str(pos,2),xvto,Str(aCapi[pos],10,2),Str(aInte[pos],10,2)
      xvto:= incmonth(xvto,1)
   EndFor
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function statusacta(xsaldoacta,fup)
   local rta:= 0
   local xdeuda
   local xcuotas
   local xvto
   local xsaldo
   local xtotpago
   local auxpago
   local i
   local xsalcta
   fup:= ctod("")
   xsaldoacta:= 0
   if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if cardolar->deuda>0
         //controlar saldo de carta en dolar
         xsaldoacta := cardolar->deuda
         cobdolar->(dbSetOrder(1))
         cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
         while cobdolar->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            if cobdolar->fecha>=fup
               fup:= cobdolar->fecha
            endif
            xsaldoacta-= cobdolar->total
            cobdolar->(dbSkip())
         enddo
         xsaldoacta:= round(xsaldoacta,2)
         if xsaldoacta<=0
            rta:= 3 //acta cancelada
         else
            rta:= 2 //acta sin cancelar
         endif
      else
         rta:= 1 //con acta sin firmar
      endif
   else
      rta:= 0 //sin acta
   endif
   return rta

Function verActaCred(lprinter,aMSG)
   local rta:= 0
   local xdeuda
   local xcuotas
   local xvto
   local xsaldo
   local fup
   local xtotpago
   local auxpago
   local i
   local xsalcta
   local scr:= saveScreen()
   ifnil(@lprinter,0)
   if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if cardolar->deuda>0
         //controlar saldo de carta en dolar
         xdeuda := cardolar->deuda
         xcuotas:= cardolar->cuotas
         xvto   := cardolar->vto
         xsaldo := cardolar->deuda
         fup:= ctod("")
         xtotpago:= 0
         cobdolar->(dbSetOrder(1))
         cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
         while cobdolar->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            xsaldo-= cobdolar->total
            xtotpago+= cobdolar->total
            if cobdolar->fecha>=fup
               fup:= cobdolar->fecha
            endif
            cobdolar->(dbSkip())
         enddo
         do case
         case lprinter==0
            nRecu(8,5,22,60)
            @ 09,06 Say "Deuda Inicial: "+str(xdeuda,10,2)
            @ 10,06 Say "       Cuotas: "+str(xcuotas,10,2)
            @ 11,06 Say " Importe Cta.: "+str(xdeuda/xcuotas,10,2)
            @ 12,06 Say " Total Pagado: "+str(xtotpago,10,2)
            @ 13,06 Say "Fecha Ul.Pago: "+dtoc(fup)
            @ 14,06 Say " Saldo al Dia: "+str(xsaldo,10,2)
         case lprinter==1
            ? "-------------- Acta de Acuerdo de Dolares --------------"
            ? "    Deuda Inicial: "+str(xdeuda,10,2)
            ? "           Cuotas: "+str(xcuotas,10,2)
            ? "     Importe Cta.: "+str(xdeuda/xcuotas,10,2)
            ? "     Total Pagado: "+str(xtotpago,10,2)
            ? "    Fecha Ul.Pago: "+dtoc(fup)
            ? "     Saldo al Dia: "+str(xsaldo,10,2)
         case lprinter==2
            aAdd(aMsg,{"-------------- Acta de Acuerdo de Dolares --------------",;
                       "    Deuda Inicial: "+str(xdeuda,10,2),;
                       "           Cuotas: "+str(xcuotas,10,2),;
                       "     Importe Cta.: "+str(xdeuda/xcuotas,10,2),;
                       "     Total Pagado: "+str(xtotpago,10,2),;
                       "    Fecha Ul.Pago: "+dtoc(fup),;
                       "     Saldo al Dia: "+str(xsaldo,10,2)})
         endcase
         rta:= xsaldo
         auxpago:= xtotpago
         For i:= 1 to xcuotas
            xsalcta:= round(xdeuda/xcuotas,2)
            if auxpago>xsalcta
               auxpago-=xsalcta
               xsalcta:= 0
            else
               xsalcta-= auxpago
               auxpago:= 0
            endif
            do case
            case lprinter==0
               @ 14+i,06 Say "Cuota N§: "+str(i,2)+;
                             " $"+str(xdeuda/xcuotas,10,2)+;
                             " Vto."+dtoc(xvto)+;
                             " Saldo:"+str(xsalcta,10,2)
            case lprinter==1
               ? "     Cuota N§: "+str(i,2)+;
                 " $"+str(xdeuda/xcuotas,10,2)+;
                 " Vto."+dtoc(xvto)+;
                 " Saldo:"+str(xsalcta,10,2)
            case lprinter==2
               aAdd(aMsg[len(aMsg)],"     Cuota N§: "+str(i,2)+;
                                    " $"+str(xdeuda/xcuotas,10,2)+;
                                    " Vto."+dtoc(xvto)+;
                                    " Saldo:"+str(xsalcta,10,2))
            endcase
            xvto:= incmonth(xvto,1)
         EndFor
         if lprinter==0
            nInkey(0)
         endif
      else
         do case
         case lprinter==0
            Error("Carta de Inivtacion por Creditos en dolar","Enviada el "+dtoc(cardolar->fecha)+" sin acta firmada.")
         case lprinter==1
            ? "Carta de Inivtacion por Creditos en dolar"
            ? "Enviada el "+dtoc(cardolar->fecha)+" sin acta firmada."
         case lprinter==2
            aAdd(aMsg,{"Carta de Inivtacion por Creditos en dolar",;
                       "Enviada el "+dtoc(cardolar->fecha)+" sin acta firmada."})
         endcase
      endif
   endif
   restore Screen From Scr
   return rta


Function ConsRec(cod,cre,xtitular,xprinter)
local xok:= .f.
local xtot:= 0
local xblo
local rta:= 0
if xtitular==nil
   rec_dol->(dbSetOrder(2))
   xok:= rec_dol->(dbSeek(cod+str(cre,10),.f.))
   xblo:= {|| rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)}
else
   rec_dol->(dbSetOrder(3))
   xok:= rec_dol->(dbSeek(str(xtitular,8),.f.))
   xblo:= {|| rec_dol->(!Eof() .and. titular==xtitular)}
endif

if xok
   if xprinter
      StartPrn(.t.)
   endif
   ? "--------------------------------------------------------"
   ? "  FECHA  RECIBO              TOTAL     TOMADO      SALDO"
   ? "--------------------------------------------------------"
   while eval(xblo)
      if rec_dol->total>0
         ? rec_dol->fecha,rec_dol->recibo,rec_dol->total,rec_dol->tomado,str(rec_dol->(total-tomado),10,2)
         xtot+= rec_dol->(total-tomado)
      endif
      rec_dol->(dbSkip())
   enddo
   ? "--------------------------------------------------------"
   ? "TOTAL:                                      ",str(xtot,10,2)
   ? "--------------------------------------------------------"
   rta:= xtot
   if xprinter
      Eject
      EndPrn()
   endif
endif
rec_dol->(dbSetOrder(1))
Return round(rta,2)

Procedure ReciboACta(cod,cre,xtitular,xtarj,dDni,abona,aFP,activ,smora)
local r1:= r2:= r3:= ''
local _numrec

   ifnil(@smora,.f.)
   if activ
      _numrec:= "B"+__GESUC+"-"+alltrim(str(actRecurso(if(val(__GESUC)==4,6,8))))
   else
      _numrec:= "B"+__LSUC+"-"+alltrim(str(actRecurso(if(val(__GESUC)==4,65,34))))
   endif

   num_de_tira:= prntira(aFP,_numrec,myDate())
   rec_dol->(ndbAppend())
   replace rec_dol->titular with xtitular
   replace rec_dol->codop   with cod
   replace rec_dol->nrocred with cre
   replace rec_dol->recibo  with _numrec
   replace rec_dol->fecha   with myDate()
   replace rec_dol->total   with abona
   replace rec_dol->totp    with aFP[1]
   replace rec_dol->totd    with aFP[2]
   replace rec_dol->totb    with aFP[13]
   replace rec_dol->pesos   with aFP[3]
   replace rec_dol->dolar   with aFP[4]
   replace rec_dol->bonos   with aFP[5]
   replace rec_dol->lecop   with aFP[14]
   replace rec_dol->numtira with num_de_tira
   if smora
      moracpag->(ndbAppend())
      replace moracpag->codop   with cod
      replace moracpag->nrocred with cre
      replace moracpag->fecPago with myDate()
      replace moracpag->Recibo  with _numrec
      replace moracpag->Monto   with abona
      replace moracpag->Descu   with 0
      moracpag->(ndbunlock())
   endif

   GetNumLet(abona,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')

   if activ
      StartPrint(pRecibos,0)
   else
      StartPrint(pRecLeg,0)
   endif
   SetPageL(51)
   copi:= 1
   For III:= 1 to copi
      ?
      ? Space(50),myDate(),'N§:'+_numrec
      ?
      ?
      ?
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
      ? Space(9),r1
      ? Space(2),r2
      if xtarj==nil
         ?
         ? Space(30)
         ?? " A CUENTA DE",cod,str(cre)
      else
         ? Space(30)
         ?? " A CUENTA DE",xtarj
         ?
      endif
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ? "       ",Str(num_de_tira,10)
      ?
      ?? Space(61-pcol())
      ?? " $ "+Str(abona,10,2)
      ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
      ? nComprime("SU DEUDA SERA PESIFICADA Y ACTUALIZADA SEGUN COEFICIENTE DE ESTABILIZACION DE REFERENCIA (CER).-")
      ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
      ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
      ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DA¥OS  Y")
      ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
      ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
      Eject
   endFor
   EndPrint()
Return

Function prntira(aFP,rec,fec,tipoComp,rnum,lforce,quien,copias)
Local num:= 0
local fh
nolog:= .f.
ifnil(@lforce,.f.)
ifnil(@copias,1)
if tipocomp<>nil
   nolog:= left(tipocomp,1)=="~"
   if nolog
      tipoComp:= AllTrim(subStr(tipocomp,2))
   endif
   if empty(tipoComp)
      tipoComp:= "Recibo:"
   endif
endif
ifnil(@tipoComp,"Recibo:")
//if lforce .or. (!(aFP[1]==aFP[3] .and. aFP[2]==aFP[4]) .or. aFP[5]+aFP[14]<>0) cambiado el 27/6/2006
if lforce .or. !((aFP[1]+aFP[13])==aFP[3] .and. aFP[2]==aFP[4])
   dbcommitall()
   while file(__tiraaux)
   enddo
   fh:= fCreate(__tiraaux)
   if rnum==nil
      num:= actRecurso(55)
   else
      num:= rnum
   endif
   for cop:= 1 to copias
      if nolog
         fWrite(fh,"~Tira: "+Str(num,10)+""+chr(13)+chr(10))
      else
         fWrite(fh,"Tira: "+Str(num,10)+""+chr(13)+chr(10))
      endif
      fWrite(fh,"Caja Nro: "+Str(__caja,2)+""+chr(13)+chr(10))
      fWrite(fh,tipoComp+" "+Rec+" Fecha:"+dtoc(fec)+""+chr(13)+chr(10))
      if tipoComp$"^Recibo:^REC.HONO.^"
         fWrite(fh,"Pesos: "+Str(aFP[1],10,2)+""+chr(13)+chr(10))
		 if aFP[2]<>0
	         fWrite(fh,"Dolar: "+Str(aFP[2],10,2)+""+chr(13)+chr(10))
		 endif
         //fWrite(fh,"Bonos: "+Str(aFP[13],10,2)+""+chr(13)+chr(10))
      endif
      fWrite(fh,"Pago en Pesos: "+Str(aFP[3],10,2)+""+chr(13)+chr(10))
	  if aFP[4]<>0
	      fWrite(fh,"Pago en Dolar: "+Str(aFP[4],10,2)+""+chr(13)+chr(10))
	  endif
      //fWrite(fh,"Pago en Bonos: "+Str(aFP[5],10,2)+""+chr(13)+chr(10))
      //fWrite(fh,"Pago en Lecop: "+Str(aFP[14],10,2)+""+chr(13)+chr(10))
      if quien<>nil
         fWrite(fh,n_whoami(quien)+""+chr(13)+chr(10))
      endif
   endfor
   fClose(fh)
   grabatira(__tiraaux)
   __t:= spooler_tira(__tiraaux,__tira)
endif
Return num

Function ParaRenov()
local ca:= select()
local xok
select mae_cred
xok:= .f.
if propio$"S " .and. cuotadeu>0 .and. cuotadeu<=(cuotas/2)
   while .t.
      xdni := codsolic
      rdni := rdni(xdni)
      //xseven := moroso->(cmpreturn(rdni,,1,.f.))
      xsexo:= ""
      sevdni:= val(rdni(xdni,@xsexo))
      cantseven:= iSeven(sevdni,xsexo,,.t.)
      xseven:= cantseven[1]<0 .or. ((cantseven[1]-cantseven[3]) + (cantseven[2]-cantseven[4])>0)
      //no seven
      if xseven
         exit
      endif
      //ver si tiene tarjeta
      xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
      if xtarjs
         exit
      endif
      xej:= caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if xej
         exit
      endif
      xmora:= GetMora()
      if xmora > 2
         exit
      endif
      xok:= .t.
      exit
   enddo
endif
if xok
   //Error("Credito en condiciones de renovar")
endif
select (ca)
Return

Procedure kesc()
keyboard chr(27)
return

Procedure prnHono(rechono,phono,thono,tirahono,deschono,abohono)
local r1:= r2:= r3:= ""
ifnil(@tirahono,0)
GetNumLet(phono,2,75,75,75,'*',@r1,@r2,@r3,'La suma de Pesos: ')
StartPrint(pLaser,1)
For copia:= 1 to 2
   if abohono==20
      ? nExpande("Dr. Elcar Jesus Godoy")
      ? nNegrita("Abogado - MP 1-31435")
      ? nNegrita("CUIT 20-24188137-8")
   else
      ? nExpande("Dr. Gonzalez Edgardo Alberto")
      ? nNegrita("Abogado - MP 1-31541")
      ? nNegrita("CUIT 20-20080586-1")
   endif
   ? nNegrita("IVA RESPONSABLE NO INSCRIPTO")
   ? nNegrita("Av Olmos 20 SubSuelo - Cba - Te: 351-5551330")
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   if copia==1
      ? nNegrita("                                              Original")
   else
      ? nNegrita("                                                Copia")
   endif
   ?
   ? "                                             Recibo N§:",StrZero(rechono,8)
   ? "                                                 Fecha:",myDate()
   ?
   ? "Recibi de:",mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre+' -'+Str(codigo) },1,.f.))
   ? r1
   ? r2
   ? r3
   if deschono>0
      ? "Descuento de Honorarios:",str(deschono,10,2)
   endif
   if thono - (phono+deschono) >= 0.01
      ? "que sera aplicado al pago a cuenta en concepto de honorarios profesionales,"
      ? "por gestiones extrajudiciales del credito n§:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
   else
      ? "que sera aplicado al pago total en concepto de honorarios profesionales,"
      ? "por gestiones extrajudiciales del credito n§:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
   endif
   ? "cuyo acreedor es FACIL S.A."
   ?
   ? "Saldo anterior de Honorarios:",Str(thono,10,2)
   ? "                        Pago:",Str(phono,10,2)
   if deschono>0
   ? "     Descuento de Honorarios:",str(deschono,10,2)
   endif
   ? "  Saldo actual de Honorarios:",Str(thono-(phono+deschono),10,2)
   ?
   ?
   ?
   if abohono==20
   ? "               ---------------------------------------------"
   ? "               Por Cuenta y Orden de Dr. Elcar Jesus Godoy." //"+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.))
   ? "                                       (Sello de Caja)"
   else
   ? "               --------------------------------------------------"
   ? "               Por Cuenta y Orden de Dr. Gonzalez Edgardo Alberto"
   ? "                                       (Sello de Caja)"
   endif
   ?
   ? "Abog N§",abohono
   if tirahono>0
      ? "Tira N§",alltrim(str(tirahono,10))
   endif
   Eject
endfor
EndPrint()
Return

Function valiAbo(abona,gasto,smora,stmora)
Local rta:= rangos(abona,-gasto,if(smora,stmora,nil))
if !rta
   if smora
      Error("El monto supera al saldo de la moratoria","ingrese clave de supervisor para continuar")
      if n_Login()
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         else
            rta:= .t.
         endif
      endif
   endif
endif
return rta


Function vermsgcred(aMsg)
local i,j
if len(aMsg)>0
   BEEP_ERROR()
   BEEP_ERROR()
   BEEP_ERROR()
   BEEP_ERROR()
   StartPrn(.t.)
   ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
   For i:= 1 to len(amsg)
      For j:= 1 to len(amsg[i])
         ? amsg[i,j]
      endfor
      ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
   endfor
   EndPrn()
endif
Return

Function ValiDescu(descu,tsaldo,gasto,abona,beneficio,aDatos,aBenefxCuota,abonaxca,descuxca)
if descu==0
	return .t.
else
	if (rangos(descu,0.01,round(tsaldo+gasto-abona,2)))
		//el descuento es > 0 y menor o igual que el saldo
		if abs(round(descu,2)-round(tsaldo+gasto-abona,2))<=0.001
			//el descuento es == al saldo a pagar
			if abs(beneficio-descu)<=0.01
				//el descuento es igual al beneficio puntual...
				return .t.
			else
				return CtrlPuntual(@abona,@descu,tsaldo,@beneficio,aDatos,@aBenefxCuota,.t.,abonaxca,descuxca)
			endif
		else
			return .t.
		endif
	else
		return .f.
	endif
endif
Return .f.

Function CtrlPuntual(abona,descu,tsaldo,beneficio,aDatos,aBenefxCuota,escancela,abonaxca,descuxca)
local i:= 0
local auxpago:= abona
local xic:= 0
local ben:= 0
local descutot:= 0
local __intcuota:= 0
local aSaldos:= {}
local xpos
local __auxbenef:= beneficio
local __auxbenefxcuota:= aBenefxCuota
if escancela

	//pedir clave de supervisor
	if !(round(abona,2)==round(abonaxca,2) .and. round(descu,2)==round(descuxca,2))
		//si el monto y el descuento es igual al monto autorizado por cancelacion anticipada... no se pide clave
		if !n_Login(,,"CANCELACION DE CREDITO")
			return .f.
		endif
		if !Autorizado("EXTRASUP")
			Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
			return .f.
		endif
	endif

	//tengo que descontar tsaldo-abona
	descutot:= descu
	aBenefxCuota:= {}
	//veo cuantas cuotas estoy abonando y que descuento corresponde
	aSaldos:= GetSaldoxCtaDetallado()
	beneficio:= 0
	if !en_AJC(mae_cred->codop,mae_cred->nrocred)
		for i:= len(aDatos) to 1 step -1
			if aDatos[I,6]>0 //cuota con saldo
				if descutot>0.01					          //sumar punitorios
						__intcuota:= aSaldos[i,2]-aSaldos[i,4]+aDatos[i,5]
						if descutot>=__intcuota
							ben:= __intcuota
							if aDatos[i,6]<ben
								ben:= aDatos[i,6]
							endif
							xic:= aDatos[i,6]-ben
							descutot-= ben
						else
							ben:= descutot
							if aDatos[i,6]<ben
								ben:= aDatos[i,6]
							endif
							xic:= aDatos[i,6]-ben
							descutot-= ben
						endif						
						if round(ben,2)<>0
							beneficio+= ben
							aAdd(aBenefxCuota,{I,round(ben,2)})
						endif
				endif
			endif
		endfor
		if descutot>0.01
			//quiere decir que hay que descontar punitorios y gastos y quizas capital
			Error("Aun queda por descontar "+str(descutot,10,2),"Y ya se desconto "+str(beneficio,10,2),"Sobre los intereses de las cuotas pendientes + punitorios")
			if confirm("quiere continuar descontando capital",{"No","Si"})==2
				for i:= len(aDatos) to 1 step -1
					if aDatos[I,6]>0 //cuota con saldo
						if descutot>0.01					          //sumar punitorios
								__capcuota:= aSaldos[i,1]-aSaldos[i,3]
								if descutot>=__capcuota
									ben:= __capcuota
									descutot-= ben
								else
									ben:= descutot
									descutot-= ben
								endif						
								if round(ben,2)<>0
									beneficio+= ben
									xpos:= aScan(aBenefxCuota,{|x| x[1]==i})
									if xpos==0
										aAdd(aBenefxCuota,{I,round(ben,2)})
									else
										aBenefxCuota[xpos,2]+= round(ben,2)
									endif
								endif
						endif
					endif
				endfor
			else
				//beneficio:= 0
				descu:= __auxbenef
				//aBenefxCuota:= {}
				beneficio:= __auxbenef
				aBenefxCuota:= __auxbenefxcuota
				return .f.
			endif
		endif
	endif
	descu:= beneficio
else
	aBenefxCuota:= {}
	if mae_oper->descpunt>0
		//veo cuantas cuotas estoy abonando y que descuento corresponde
		beneficio:= 0
		if !en_AJC(mae_cred->codop,mae_cred->nrocred)
			for i:= 1 to len(aDatos)
				if aDatos[I,6]>0 //cuota con saldo
					if auxpago>=0.01 //antes > 0.01 6/10/2020
						if myDate()<=aDatos[I,2]
							ben:= round(mae_cred->impcuota*(mae_cred->descpunt/100),0) //cambiado por redondeo 19/09/2023
							if aDatos[i,6]<ben
								ben:= aDatos[i,6]
							endif
							xic:= aDatos[i,6]-ben
						else
							xic:= aDatos[i,6]
							ben:= 0
						endif
						if round(auxpago,2)>=round(xic,2)
							auxpago-= xic
							beneficio+= ben
							if round(ben,2)<>0
								aAdd(aBenefxCuota,{I,round(ben,2)})
							endif
						else
							exit
						endif
					else
						exit
					endif
				endif
			endfor
		endif
		descu:= beneficio
	else
		if beneficio>0
			if abs(abona-(tsaldo-beneficio))<=0.01
				descu:= beneficio
			else
				beneficio:= 0
			endif
		endif
	endif
endif
return .t.


Function SalvaReg()
local areg:= "",i
For i:= 1 to 255
    IF !EMPTY(ALIAS(I))
       areg+= left(ALIAS(I)+space(10),10)+Str((I)->(INDEXORD()),2)+Str((I)->(Recno()),8)
    ENDIF
ENDFOR
Return aReg

Function RestoreReg(areg)
local i,t:= len(areg)/20,a,r,o
for i:= 1 to t
   a:= substr(areg,(i*20)-20+ 1,10)
   o:= val(substr(areg,(i*20)-20+11, 2))
   r:= val(substr(areg,(i*20)-20+13, 8))
   &(a)->(dbSetOrder(o))
   &(a)->(dbGoto(r))
endfor
return

Function verCredito(xDni,Cre,Cod,solorta)
local lcred,crta,crta1,crta2,aStr:= {},cc:= {},scr:= saveScreen()
ifnil(@solorta,.f.)
if xDni>0
   //ver creditos
   lcred:= ""
   crta:= .f.
   crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
   // me fijo por garante
   crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
   if crta1 .or. crta2
      //existen credito personales
      aAdd(aStr,PadR(mae_cli->(str(codigo)+'-'+left(nombre,30)+' >> CREDITOS <<'),80))
      if crta1
         mae_Cred->(cmpReturn(xDni,,1,.f.))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  if !caj_cred->propio$nopropio
                     aAdd(aStr,PadR("Leg.S->"+mae_cred->codop+'-'+str(mae_cred->nrocred,6)+'- Ctas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu()))+" UP:"+dtoc(ultpago()),80))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            else
               if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
                  if !mae_cred->propio$nopropio
                     aAdd(aStr,PadR("Sol. ->"+mae_cred->codop+'-'+str(mae_cred->nrocred,6)+'- Ctas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu()))+" UP:"+dtoc(ultpago()),80))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta2
         mae_Cred->(cmpReturn(xDni,,2,.f.))
         mae_cred->(ordSetFocus(2))
         While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  if !caj_cred->propio$nopropio
                     aAdd(aStr,PadR("Leg.G->"+mae_cred->codop+'-'+str(mae_cred->nrocred,6)+'- Ctas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu()))+" UP:"+dtoc(ultpago()),80))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            else
               if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
                  if !mae_cred->propio$nopropio
                     aAdd(aStr,PadR("Gar. ->"+mae_cred->codop+'-'+str(mae_cred->nrocred,6)+'- Ctas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu()))+" UP:"+dtoc(ultpago()),80))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if !solorta
       if crta
         nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
         Say("CREDITOS .....",5,7)
         if len(aStr)>2
    	    op:= aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr,,,2)
         else
    	    op:= 2
         endif
         if op>1
    	    Cod:= cc[op-1,1]
    	    Cre:= cc[op-1,2]
         endif
       else
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            Error("Cliente con tarjeta","Ver Tarjetas (F9)")
         else
            Error("Verificar cliente con F2")
         endif
       endif
      endif
   else
      if !solorta
       if tarjetas->(cmpreturn(xdni,,1,.f.))
         Error("Cliente con tarjeta","Ver Tarjetas (F9)")
       else
         Error("Verificar cliente con F2")
       endif
      endif
   endif
endif
restore Screen From Scr
if solorta
    Return aStr
else
    Return
endif


Function cambiobono(maxbono,tope)
local okb:= setKey(K_ALT_B)
if !n_Login()
   setKey(K_ALT_B,okb)
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   setKey(K_ALT_B,okb)
   Return
endif
auditar:= .t.
maxbono:= tope
setKey(K_ALT_B,okb)
Return

Function PrintRecMut()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if Confirm("Confirma recibo de mutuales?",{"Si","No"})==1
   impupago->(dbSetOrder(2))
   if impupago->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
      _numrec:= ActRecurso(if(val(__GESUC)==1,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
      //cambiar
      impupago->(dbSetOrder(2))
      while impupago->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
         impupago->(nrLock())
         replace impupago->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         impupago->(ndbunlock())
         impupago->(dbCommit())
      endDo
      impupago->(dbSetOrder(1))
      cta_Cte->(dbSetOrder(3))
      while cta_Cte->(dbSeek('M'+__GESUC+'-0',.f.))
         cta_Cte->(nrLock())
         replace cta_Cte->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         cta_Cte->(ndbunlock())
         cta_Cte->(dbCommit())
      endDo
      cta_Cte->(dbSetOrder(1))
      rec_fac->(dbSetOrder(1))
      while rec_fac->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
         rec_fac->(nrLock())
         replace rec_fac->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         rec_fac->(ndbunlock())
         rec_fac->(dbCommit())
      endDo
      rec_fac->(dbSetOrder(1))
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
         promesas->(nrLock())
         replace promesas->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))
      gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
      gastoscr->(dbSeek(dtos(myDate()),.f.))
      while gastoscr->(!Eof() .and. fecha==myDate())
         if alltrim(gastoscr->recibo)=='M'+__LSUC+'-0' .and.  gastoscr->codigo==10
            gastoscr->(nrlock())
            gastoscr->recibo:= 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
            gastoscr->(ndbunlock())
            gastoscr->(dbCommit())
         endif
         gastoscr->(dbSkip())
      enddo

      PrintMRecibo("B"+AllTrim(__GESUC)+"-"+AllTrim(Str(_numrec)))
   else
      impupago->(dbSetOrder(1))
      error("no hay nada para imprimir")
   endif
Endif
Return

Function NroRecibo(xabo)
Return Int(Val('9999999'+AllTrim(Str(xAbo,3))))


Function JPunitorios(t,xPagos,pGastos,xDeudaIni,fecupag,daup,xda,xfda,xuda,xfectope)
local rta:= 0,xCuotas:= 0,xSaldo:= 0,xCuotaImp:= 0
local apagos:= {}
local qgasto:= 0
local auxigto:= 0
local xdescauto:= 0
local xdescfecha:= ctod("")
local xdescfa:= ctod("")
local ultb2:= 0
local ultb3:= 0
local ultb4:= 0
local ultb5:= 0
//mae_oper->tasajint // esto ya no se usa mas 8/6/23 ...22-12-2021 antes entraba con 0.01 y ahora es 0.025
t:= 0.035 //esta es la nueva tasa.. igual no se usa... se utiliza la funcion calcpunijud
ifnil(@xfectope,mydate())
xuda:= ""
if descauto->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
   while descauto->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)    
    if descauto->fecalta<=xfectope
     if descauto->importe>0 .and. descauto->fecalta>=caj_cred->fec2 //despues de pasar a juicio
       xdescfecha:= descauto->fecha+10 //sumar 7 dias
       xdescauto:= descauto->importe
       xdescfa:= descauto->fecalta
       xuda:= descauto->userid
       ultb2:= descauto->b2
       ultb3:= descauto->b3
       ultb4:= descauto->b4
       ultb5:= descauto->b5
       //cargar intereses mensuales //agrego matilde el 30/10/14
       //mae_oper->tasajint
       __ccft:= descauto->fecha+10
       if mydate()>__ccft
			/* sacado el 8/6/23
    	 	__ccdias:= mydate()-xdescfa
		 	__ccint:= round(xdescauto*(mae_oper->tasajint/30*__ccdias),2)
		 	*/
			__ccint:= CalcPuniJud(xdescauto,mydate(),xdescfa)
		 	xdescauto+= __ccint
      endif
     endif   
    endif
    descauto->(dbskip())
   enddo
endif
daup:= 0
fecupag:= ctod("")
Gastoscr->(dbSetOrder(2))
if Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
   While Gastoscr->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_Cred->nrocred)
     if gastoscr->fecha<=xfectope
      if gastoscr->codigo==10
         qgasto+= gastoscr->monto
      else
         auxigto+= gastoscr->monto
      endif
     endif 
     Gastoscr->(dbSkip())
   EndDo
endif
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<caj_cred->fec2)
    if !((cta_cte->debe==0 .and. cta_cte->haber==0) .or. alltrim(cta_cte->userid)=="SEG")
		if cta_cte->fecalt<=xfectope
			if cta_Cte->Cuota>xCuotas
				xCuotas:= cta_Cte->Cuota
			endif
		endif 
    endif
    cta_cte->(dbSkip())
enddo
//cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+str(xCuotas,2),.f.)) //agregado el 29/12/2022 por que sino no me computa los pagos a cuenta
aPagos:= {}
xPagos:= 0
pGastos:= auxigto
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
    if !(cta_cte->debe==0 .and. cta_cte->haber==0)
		if cta_cte->codint==2 .and. cta_cte->fecalt<=xfectope
    	    xPagos+= cta_cte->(haber-debe)
    	    aAdd(aPagos,{cta_cte->fecalt,cta_cte->(haber-debe)})
    	    if fecupag<cta_cte->fecalt
        		fecupag:= cta_cte->fecalt
    	    endif
    	    if !empty(xdescfa)
	        	if cta_cte->fecalt>=xdescfa
				    if ultb2>0 .and. xdescfa==cta_cte->fecalt
						do case
						case cta_cte->recibo="B2"
						    ok_:= ultb2<val(substr(cta_cte->recibo,4))
						case cta_cte->recibo="B3"
						    ok_:= ultb3<val(substr(cta_cte->recibo,4))
						case cta_cte->recibo="B4"
						    ok_:= ultb4<val(substr(cta_cte->recibo,4))
						case cta_cte->recibo="B5"
						    ok_:= ultb5<val(substr(cta_cte->recibo,4))
						otherwise
					    	ok_:= .t.
		    			endcase
				    else
			    		ok_:= .t.
				    endif
				    if ok_
						xdescauto-= cta_cte->(haber-debe)
			    	endif
				endif
		    endif
        endif
    endif
    cta_cte->(dbSkip())
enddo
xdeudaini:= 0
if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
   if cardolar->deudajud>0 .and. cardolar->fecha<=xfectope
      xDeudaini:= cardolar->deudajud
      rta:= 0 //por ahora va 0 de punitorios
      pgastos:= 30 //fijo 30 de gastos
   endif
endif
if xdeudaini==0
   if xCuotas>0
      xSaldo:= mae_Cred->ImpCuota
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
      while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. cuota==xcuotas  .and. fecAlt<caj_cred->fec2)
         if cta_cte->fecalt<=xfectope
            xSaldo+= cta_cte->(Debe-Haber)
		 endif
         cta_cte->(dbSkip())
      enddo
      if Round(xSaldo,2)<=0
         xCuotas++
      endif
      xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
   else
      xCuotaImp:= mae_Cred->Cuotas
      xCuotas:= 1
   endif
   if xCuotaImp<=0
      xDeudaIni:= 0
      Rta:= 0
   else
      xDeudaIni:= mae_Cred->ImpCuota*xCuotaImp
      xfecini:= VencimCuot(xCuotas)
      sCap:= xDeudaIni
      sGas:= auxigto
      rta:= 0
      sInt:= 0
	  auxpuni:= CalcPuniJud(sCap,caj_cred->fec2+90,xFecIni)
	  sInt+= auxpuni
	  rta+= auxpuni
	  //fin bloque nuevo
      xFecIni:= (caj_cred->fec2+90)
      xdias:= 0
      for p:= 1 to len(aPagos)
		 auxipago:= aPagos[p,2]
		 if auxipago>0 .and. sGas>0
	    	if sGas<auxipago
		       auxipago-= sGas
		       sGas:=0
		    else
		       sGas-= auxipago
		       auxipago:= 0
		    endif
		 endif
	
		 auxpuni:= 0
		 if auxipago > 0

			auxpuni:= CalcPuniJud(sCap,aPagos[p,1],xFecIni)
			sInt+= auxpuni
			rta+= auxpuni
			if auxpuni>0
				xFecini:= aPagos[p,1]
			endif
			//fin bloque nuevo	
      	    if auxipago>0 .and. sInt>0
		       if sInt<auxipago
		          auxipago-= sInt
		          sInt:=0
		       else
		          sInt-= auxipago
		          auxipago:= 0
	    	   endif
		    endif
	    	if auxipago>0 .and. sCap>0
		       if sCap<auxipago
		          auxipago-= sCap
		          sCap:=0
		       else
		          sCap-= auxipago
		          auxipago:= 0
		       endif
		    endif
		 endif
      endfor
      //sumar deuda hasta hoy
      if !empty(fecupag)
         daup:= round(rta,2)
      endif	

	  /*
	  xdias:= xfectope-xfecini
      if sCap>0 .and. xDias>0
         auxipuni:= (sCap)*(t/30)*xDias
         sInt+= auxipuni
         rta+= auxipuni
	  endif
	  */
	  auxpuni:= CalcPuniJud(sCap,xfectope,xFecIni)
	  sInt+= auxpuni
	  rta+= auxpuni

      rta:= round(rta,2)

   endif
endif
if !empty(xdescfecha)
   xfda:= xdescfecha
   xda:= xdescauto
else
   xfda:= ctod("")
   xda:= 0
endif
Return round(rta,0)

Function CalcPuniJud(sCap,xhasta,xdesde)
    local t:= 0
    local p:= 0
    local xd
    local xh
    local xdias:= 0
    local rta:= 0
    local pdesde:= 0
    local phasta:= 0
    local aTasas:= {{ctod("01/06/2023"),0.035},;
            		{ctod(""),0.025}} //01/12/2021
            		//{ctod(""),0.01}}
  
    pdesde:= aScan(aTasas, {|x| xDesde>=x[1] })
    phasta:= aScan(aTasas, {|x| xHasta>=x[1] })
  
    if pdesde==phasta
      t:= aTasas[pdesde,2]
      xdias:= xHasta-xDesde
	  if xDias>0 //agregado el 19/03/2024 para arreglar el fec2+90 y si paga antes... le restaba
      	rta:= (sCap)*(t/30)*xDias
	  endif
    else
      for p:= pdesde to phasta step -1
        if p==pdesde
          xd:= xdesde
        else
          xd:= aTasas[p,1]
        endif
        if p==phasta
          xh:= xhasta
        else
          xh:= aTasas[p-1,1]-1
        endif
        rta+= CalcPuniJud(sCap,xh,xd)
      end for
    endif
  return rta

Function ReciboFiscalAbog(num_rec,xabog,escancelacion) //abogado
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

if xabog<>nil
    es_exj:= str(xabog,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^"
else
    es_exj:= .t.
endif

if num_rec==nil
    escan:= "N"
    xabog:= 0
    num_rec:= space(14)
    @ 5,5 Say "Recibo:" get num_rec
    @ 6,5 Say "Fecha:" get fecrec 
    @ 7,5 Say "Abogado:" get xabog
    @ 9,5 Say "Es cancelacion:" get escan Picture "!" valid escan$"SN"
    read
    if lastkey()==27
	return ""
    endif
    escancelacion:= escan=="S"
    es_exj:= str(xabog,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^"
    test:= .t.
endif

_recibo:= val(substr(num_rec,4))
_suc:= val(substr(num_rec,2,1))


if !rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))
    Error("Error en archivo de recibos")
    return ""
else
    if es_exj
	xcod:= rec_fac->codop
	xcred:= rec_fac->nrocred
	xtarj:= rec_fac->titular
	if !empty(xcod)
	    //es un credito
	    mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
	    mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
	else
	    mae_cli->(cmpreturn(xtarj,,1,.f.))
	endif
	ddni:= mae_cli->codigo
	if mae_cli->dni<>0
	    ddni:= mae_cli->dni
	endif
	cmd+= ifcmd({"b",alltrim(mae_cli->nombre),alltrim(str(ddni,8)),"C","2",alltrim(mae_cli->Domicilio)})
	abogado->(cmpreturn(xabog,,1,.f.))
    else
	abogado->(cmpreturn(xabog,,1,.f.))
	if empty(abogado->cuit)
	    cmd+= ifcmd({"b",alltrim(Abogado->nombre),"1","C","2",alltrim(abogado->Domicilio)})
	else
	    cmd+= ifcmd({"b",alltrim(Abogado->nombre),alltrim(str(abogado->cuit)),"C","C",alltrim(abogado->Domicilio)})
	endif
    endif
    cmd+= ifcmd({"@","B","S"})

    cmd+= ifcmd({"A",doble+"RECIBO:"+alltrim(num_rec)+" "+alltrim(str(xabog))+" "+alltrim(Abogado->nombre),"0"})
    if escancelacion
		cmd+= ifcmd({"A",doble+"CANCELACION","0"})
    else
		cmd+= ifcmd({"A",doble+"PAGO A CUENTA","0"})
    endif
endif

tarjrepe:= {}
credrepe:= {}

while rec_fac->(!eof() .and. alltrim(recibo)==alltrim(num_rec) .and. fecha==fecrec)

    xcod:= rec_fac->codop
    xcred:= rec_fac->nrocred

    xtarj:= rec_fac->titular
    xdescugral:= 0
    if !test
	rec_fac->(nrlock())
	rec_fac->abogado := xabog
	rec_fac->(dbunlock())
	rec_fac->(dbcommit())
    endif


    if !empty(xcod)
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
        	    Endif
		    	if es_exj
					xfa:= .t. // 5/10/2015
					__id:= id2ej(fstday(fecrec),@xfa)
			    else
					xfa:= .t.
					__id:= id2(fstday(fecrec),@xfa)
			    endif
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

	    if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
			_ntarj:= "- "+alltrim(tarjetas->ntarj)
	    else
			_ntarj:= ""
	    endif
		cmd+= ifcmd({"A",xcod+alltrim(str(xcred))+_ntarj+"-"+alltrim(mae_cli->nombre),"0"})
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
    if !empty(xtarj)
	//sumar de aj_tarj
	/*
	1 no hay
	2 pagos haber
	3 no hay
	4 descuentos haber
	5 no hay
	6 no hay
	7 punitorios debe
	8 o mas no hay
	y de impuinte los montos imputados
	*/
	if ascan(tarjrepe,xtarj)==0
	    aAdd(tarjrepe,xtarj)
	    tpagos:= 0
	    tdescu:= 0
	    tinte:= 0
	    aj_tarj->(dbsetorder(3)) //dtos(fecmov)+str(recibo,10)+str(sucursal,2)
	    aj_tarj->(dbseek(dtos(fecrec)+str(_recibo,10)+str(_suc,2),.f.))
	    while aj_tarj->(!eof() .and. fecmov==fecrec .and. recibo==_recibo .and. sucursal==_suc)
		if aj_tarj->titular==xtarj
		    do case
		    case aj_tarj->codint==2
			tpagos+= aj_tarj->(haber-debe)
		    case aj_tarj->codint==4
			tdescu+= aj_tarj->(haber-debe)
		    case aj_tarj->codint==7
			tinte+= aj_tarj->(debe-haber)
		    endcase
		endif
		aj_tarj->(dbskip())
	    enddo
	    impuinte->(dbsetorder(1))
	    if impuinte->(dbseek(str(xtarj,8)+num_rec,.f.))
		tinte+= impuinte->monto //es un monto cobrado imputado a intereses de cupones
	    endif
	    if tpagos>0 .or. tdescu>0 .or. tinte>0
		if tdescu>0
		    if tdescu<=tinte
			tinte-= tdescu
			tdescu:= 0
		    else
			tdescu-= tinte
			tinte:= 0
		    endif
		endif
		if tinte>0 
		    if es_exj
				xfa:= .t.
				__id:= id2ej(fstday(fecrec),@xfa)
		    else
				xfa:= .t.
				__id:= id2(fstday(fecrec),@xfa)
		    endif
		    if !xfa
				tinte:= tinte*__id
		    endif
		endif

		if tinte>0
		    if tinte>tpagos
			tinte:= tpagos
			//el monto de interes no puede superar al total pagado
			//hay que tener en cuenta que si tinte tiene algun valor
			//tdescu esta en 0
			//en esta parte se trunca que el interes sea mayor que el pago
		    endif
		endif

		tgravado:= tinte
		texento:= tpagos+tdescu-tgravado

		mae_cli->(cmpreturn(xtarj,,1,.f.))
		if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
		    _ntarj:= " -"+alltrim(tarjetas->ntarj)
		else
		    _ntarj:= ""
		endif

		cmd+= ifcmd({"A",str(xtarj)+_ntarj+"-"+alltrim(mae_cli->nombre),"0"})
    		if texento>0
		    cmd+= ifcmd({"B","CAPITAL Y MONTOS EXENTOS","1.000",alltrim(str(texento,12,2)),"00.00","M","0.00","0","T"}) //T incluye iva //B no incluye iva
		    xtotal+= texento
		endif
		if tgravado>0
		    cmd+= ifcmd({"B","INTERESES, PUNITORIOS Y OTROS","1.000",alltrim(str(tgravado,12,2)),"21.00","M","0.00","0","T"})
		    xtotal+= tgravado
		endif
		if tdescu>0
		    cmd+= ifcmd({"U","DESCUENTO SOBRE MONTOS NO GRAVADOS",alltrim(str(tdescu,12,2)),"m","0","T"})
		    xtotal-= tdescu
		endif
	    endif
	endif
    endif
    if xdescugral>0
	//poner descuento general
	cmd+= ifcmd({"T","DESCUENTO GENERAL",alltrim(str(xdescugral,12,2)),"m","0","T"})
    endif
    rec_fac->(dbskip())
Enddo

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
    if test
	? cmd
	ninkey(0)
	ximprime:= confirm("Imprime",{"No","Si"})==2
    else
	ximprime:= .t.
    endif
    if ximprime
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
endif
return xfactura

function esincobrable(_abogado,_fec2,_fec3)
if empty(_fec3)
    return .f.
else
    if str(_abogado,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^"
	//es un extrajudicial
	return !empty(_fec3)
    else
	if empty(_fec2)
	    return .f.
	else
	    if _fec2<_fec3
		return .t.
	    else
		return .f.
	    endif
	endif
    endif
endif
return .f.

Function ReciboFEAbogEJ_INC(num_rec,xabog,escancelacion,esincobrable,xformapago) //extra jud o incobrable
local cmd:= ""
local aDatos:= {}
local xtotal:= 0
local xtotseg:= 0
local xtotalant:= 0
local aseguro:= {}
local ddni:= 0
local doble:= chr(244)   
local fecrec:= mydate() //date 21/07/2020
local xfactura:= ""
local _recibo:= 0
local _suc:= 0
local tpagos:= 0
local tdescu:= 0
local tinte:= 0
local xdescugral:= 0
local es_exj:= .t.
local ximprime:= .t.
local rc:= chr(10)
local buff:= "<?php"+rc
local dbuff := "$deta = array ("+rc
local rta:= .f.
local _tneto:= 0
local _texento:= 0
local _tc:= "C"
local _td:= "2"
local _nomb:= ""
local _domi:= ""
local aLin:= {} //14/12/2026
local _cotrec:= 0
local _usdcred:= 0
local _eqpes:= 0
local _equsd:= 0
local _eqcot:= 0
local _equivale:= ""
test:= .f.

ifnil(@xformapago,1)
ifnil(@esincobrable,.f.)

comillas:= '"'

if xabog<>nil
    if esincobrable
		es_exj:= .t.
    else
		es_exj:= str(xabog,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^"
    endif
else
    es_exj:= .t.
endif

if num_rec==nil
	escan:= "N"
	xabog:= 0
	num_rec:= space(14)
	@ 5,5 Say "Recibo:" get num_rec
	@ 6,5 Say "Fecha:" get fecrec 
	@ 7,5 Say "Abogado:" get xabog
	@ 9,5 Say "Es cancelacion:" get escan Picture "!" valid escan$"SN"
	read
	if lastkey()==27
		return ""
	endif
	escancelacion:= escan=="S"
	es_exj:= str(xabog,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^"
	test:= .t.
endif

_recibo:= val(substr(num_rec,4))
_suc:= val(substr(num_rec,2,1))


if !rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))
	Error("Error en archivo de recibos")
	return ""
endif
buff += "$tipo = 'RECIBO';"+rc
buff += "$fecha = '"+dtoc(fecrec)+"';"+rc //date()
tienemail:= .f.
if es_exj
	xcod:= rec_fac->codop
	xcred:= rec_fac->nrocred
	xtarj:= rec_fac->titular
	if !empty(xcod)
		//es un credito
		mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
		mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
		buff += "$credito = '"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+"';"+rc 
	else
		mae_cli->(cmpreturn(xtarj,,1,.f.))
	endif
	ddni:= mae_cli->codigo
	if mae_cli->dni<>0
		ddni:= mae_cli->dni
	endif

	buff += "$dni = '"+alltrim(str(ddni,8))+"';"+rc
	buff += "$nombre = "+comillas+ctrlchar(alltrim(mae_cli->nombre))+comillas+";"+rc
	buff += "$domicilio = "+comillas+ctrlchar(alltrim(mae_cli->domicilio))+comillas+";"+rc
	_nomb:= mae_cli->nombre
	_domi:= mae_cli->domicilio
	if !empty(mae_cli->email) .and. "@"$mae_cli->email
		tienemail:= .t.
	else
		tienemail:= .f.
	endif

	//cmd+= ifcmd({"b",alltrim(mae_cli->nombre),alltrim(str(ddni,8)),"C","2",alltrim(mae_cli->Domicilio)})
	abogado->(cmpreturn(xabog,,1,.f.))
	_tc:= "C"
	_td:= "2"
else
	abogado->(cmpreturn(xabog,,1,.f.))
	if empty(abogado->cuit)
		ddni:= 1
	    buff += "$dni = '1';"+rc
	    buff += "$nombre = "+comillas+ctrlchar(alltrim(abogado->nombre))+comillas+";"+rc
	    buff += "$domicilio = "+comillas+ctrlchar(alltrim(abogado->domicilio))+comillas+";"+rc
	    _nomb:= abogado->nombre
	    _domi:= abogado->domicilio
	    _tc:= "C"
	    _td:= "2"
	else
	    ddni:= abogado->cuit
	    buff += "$dni = '"+alltrim(str(abogado->cuit))+"';"+rc
	    buff += "$nombre = "+comillas+ctrlchar(alltrim(abogado->nombre))+comillas+";"+rc
	    buff += "$domicilio = "+comillas+ctrlchar(alltrim(abogado->domicilio))+comillas+";"+rc
	    _nomb:= abogado->nombre
	    _domi:= abogado->domicilio
	    _tc:= "C"
	    _td:= "C"
	endif
endif

buff += "$recibo2 = '"+alltrim(num_rec)+"';"+rc

if escancelacion
	buff += "$enconcepto = 'CANCELACION';"+rc
else
	buff += "$enconcepto = 'PAGO A CUENTA';"+rc
endif

do case
case xformapago==2
	buff += "$formapago = 'Efectivo';"+rc
case xformapago==3
	buff += "$formapago = 'Dep/Transf Bco Macro"+if(tienemail,""," (Sin Mail)")+"';"+rc
case xformapago==4
	buff += "$formapago = 'Dep/Transf Bco Roela"+if(tienemail,""," (Sin Mail)")+"';"+rc
case xformapago==5
	buff += "$formapago = 'Dep/Transf MercadoPago"+if(tienemail,""," (Sin Mail)")+"';"+rc
endcase


tarjrepe:= {}
credrepe:= {}

while rec_fac->(!eof() .and. alltrim(recibo)==alltrim(num_rec) .and. fecha==fecrec)

    xcod:= rec_fac->codop
    xcred:= rec_fac->nrocred

    xtarj:= rec_fac->titular
    xdescugral:= 0
    if !test
		rec_fac->(nrlock())
		rec_fac->abogado := xabog
		rec_fac->(dbunlock())
		rec_fac->(dbcommit())
	endif

    if !empty(xcod)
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
					Endif
					if es_exj
						xfa:= .t. // 5/10/2015
						__id:= id2ej(fstday(fecrec),@xfa)
					else
						xfa:= .t.
						__id:= id2(fstday(fecrec),@xfa)
					endif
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
		    xgravado:= _interes+_punitorios ///-_descuentos modificado el 14/09/2017
		    if _descuentos>xgravado
				_descuentos-= xgravado
				xgravado:= 0
		    else
				xgravado-= _descuentos
				_descuentos:= 0
		    endif
		    xexento-= _descuentos
	
		    _usdcred:= 0
		    if enDolares(xcod) .and. round(xexento+xgravado,2)>0
				//14/12/2026 credito en dolares: el recibo electronico va en pesos.
				//los pesos cobrados son el dato real: se reparten entre gravado y exento
				//en proporcion y el exento absorbe los centavos (ver LinPesos)
				_usdcred:= round(xexento+xgravado,2) //dolares acreditados al credito
				aLin:= {{"",xgravado,"N"},{"",xexento,"E"}}
				LinPesos(aLin,PesosCobCred(fecrec,num_rec,xcod,xcred,@_cotrec),_cotrec)
				xgravado:= aLin[1,2]
				xexento:= aLin[2,2]
				//14/12/2026 para la leyenda de equivalencia al pie
				_eqpes+= xgravado+xexento
				_equsd+= _usdcred
				if _eqcot==0
					_eqcot:= _cotrec
				endif
		    endif
		    xtotal+= xexento+xgravado
		    _tneto+= xgravado
		    _texento+= xexento
	
		    if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
				_ntarj:= "- "+alltrim(tarjetas->ntarj)
		    else
				_ntarj:= ""
		    endif
	
	
			//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+_ntarj+"-"+alltrim(mae_cli->nombre)
			//dbuff += '"'+_as+'" => "",'+rc
			__monto:= 0
			if xexento>0
				//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+"-CAPITAL"
	    		//dbuff += '"'+_as+'" => "'+alltrim(str(xexento,16,2))+'",'+rc
				__monto += xexento
			endif
			if xgravado>0
				//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+"-INTERESES Y OTROS"
				//dbuff += '"'+_as+'" => "'+alltrim(str(xgravado,16,2))+'",'+rc
				__monto += xgravado
			else
				if xgravado<0
					xdescu:= -xgravado
					if xdescu>xexento
						xdescugral+= xdescu-xexento //donde descuento general es un descuento a aplicar
													//a toda la factura
						xdescu:= xexento
					endif
					//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+"-DESC.CAPITAL"
					//dbuff += '"'+_as+'" => "'+alltrim(str(-xdescu,16,2))+'",'+rc
					__monto -= xdescu
				endif
			endif
			_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+_ntarj+"-"+alltrim(mae_cli->nombre)
			if _usdcred<>0
				_as+= " (USD "+alltrim(str(_usdcred,16,2))+")" //14/12/2026 el pago en dolares, el importe va en pesos
			endif
			dbuff += '"'+_as+'" => "'+alltrim(str(__monto,16,2))+'",'+rc
		endif
	endif
    if !empty(xtarj)
		//sumar de aj_tarj
		/*
		1 no hay
		2 pagos haber
		3 no hay
		4 descuentos haber
		5 no hay
		6 no hay
		7 punitorios debe
		8 o mas no hay
		y de impuinte los montos imputados
		*/
		if ascan(tarjrepe,xtarj)==0
			aAdd(tarjrepe,xtarj)
			tpagos:= 0
			tdescu:= 0
			tinte:= 0
			aj_tarj->(dbsetorder(3)) //dtos(fecmov)+str(recibo,10)+str(sucursal,2)
			aj_tarj->(dbseek(dtos(fecrec)+str(_recibo,10)+str(_suc,2),.f.))
			while aj_tarj->(!eof() .and. fecmov==fecrec .and. recibo==_recibo .and. sucursal==_suc)
				if aj_tarj->titular==xtarj
					do case
					case aj_tarj->codint==2
						tpagos+= aj_tarj->(haber-debe)
					case aj_tarj->codint==4
						tdescu+= aj_tarj->(haber-debe)
					case aj_tarj->codint==7
						tinte+= aj_tarj->(debe-haber)
					endcase
				endif
				aj_tarj->(dbskip())
			enddo
			impuinte->(dbsetorder(1))
			if impuinte->(dbseek(str(xtarj,8)+num_rec,.f.))
				tinte+= impuinte->monto //es un monto cobrado imputado a intereses de cupones
			endif
			if tpagos>0 .or. tdescu>0 .or. tinte>0
				if tdescu>0
					if tdescu<=tinte
						tinte-= tdescu
						tdescu:= 0
					else
						tdescu-= tinte
						tinte:= 0
					endif
				endif
				if tinte>0 
					if es_exj
						xfa:= .t.
						__id:= id2ej(fstday(fecrec),@xfa)
					else
						xfa:= .t.
						__id:= id2(fstday(fecrec),@xfa)
					endif
					if !xfa
						tinte:= tinte*__id
					endif
				endif

				if tinte>0
					if tinte>tpagos
						tinte:= tpagos
						//el monto de interes no puede superar al total pagado
						//hay que tener en cuenta que si tinte tiene algun valor
						//tdescu esta en 0
						//en esta parte se trunca que el interes sea mayor que el pago
					endif
				endif

				tgravado:= tinte
				texento:= tpagos+tdescu-tgravado

				mae_cli->(cmpreturn(xtarj,,1,.f.))
				if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
					_ntarj:= alltrim(tarjetas->ntarj)
				else
					_ntarj:= ""
				endif

				//_as:= ">>>"+alltrim(_ntarj)+"-"+alltrim(mae_cli->nombre)
				//dbuff += '"'+_as+'" => "",'+rc
				__monto := 0
				if texento>0
					//_as:= ">>>"+alltrim(str(xtarj))+"-CAPITAL"
					//dbuff += '"'+_as+'" => "'+alltrim(str(texento,16,2))+'",'+rc
					xtotal+= texento
					_texento+= texento
					__monto += texento
				endif
				if tgravado>0
					//_as:= ">>>"+alltrim(str(xtarj))+"-INTERESES Y OTROS"
					//dbuff += '"'+_as+'" => "'+alltrim(str(tgravado,16,2))+'",'+rc
					xtotal+= tgravado
					_tneto+= tgravado
					__monto += tgravado
				endif
				if tdescu>0
					//_as:= ">>>"+alltrim(str(xtarj))+"-DESCUENTOS EXENTOS"
					//dbuff += '"'+_as+'" => "'+alltrim(str(-tdescu,16,2))+'",'+rc
					xtotal-= tdescu
					_texento-= tdescu
					__monto-= tdescu
				endif
				_as:= ">>>"+alltrim(_ntarj)+"-"+alltrim(mae_cli->nombre)
				dbuff += '"'+_as+'" => "'+alltrim(str(__monto,16,2))+'",'+rc
			endif
		endif
	endif
    if xdescugral>0
		//poner descuento general
		//cmd+= ifcmd({"T","DESCUENTO GENERAL",alltrim(str(xdescugral,12,2)),"m","0","T"})
		_as:= "DESCUENTOS GENERAL"
    	dbuff += '"'+_as+'" => "'+alltrim(str(-xdescugral,16,2))+'",'+rc
		xtotal-= tdescu
		_tneto-= tdescu
    endif
    rec_fac->(dbskip())
Enddo

rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))

if xtotal==0
    //cmd+= ifcmd({"B","AJUSTE 1 CENTAVO","1.000","0.01","00.00","M","0.00","0","T"})
    dbuff += '"AJUSTE 1 CENTAVO" => "'+alltrim(str(0.01,12,2))+'",'+rc
    _texento := 0.01
    xtotal:= 0.01
endif
//cmd+= ifcmd({"D","Su Pago",alltrim(str(xtotal,12,2)),"T","0"})
//cmd+= ifcmd({"E","2"})

xfactura:= ""

//14/12/2026 creditos en dolares: cuantos dolares equivalen los pesos recibidos
if _equsd<>0
	_equivale:= TxtEquivale(_eqpes,_equsd,_eqcot)
	dbuff += '"'+_equivale+'" => "",'+rc
	buff += "$equivale = '"+_equivale+"';"+rc
endif
dbuff += ");"+rc

buff += dbuff

buff += "$total = '$"+alltrim(str(xtotal,16,2))+"';"+rc

r1:= r2:= r3:= ""
GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc

_tiva:= round(round(_tneto/1.21,2)*.21,2)
if _tiva<0.01 .and. _tneto>0
    _tiva:= 0
    _texento+= _tneto
    _tneto:= 0
else
    _tneto:= round(_tneto-_tiva,2)
endif


buff += "$neto = '"+str(_tneto,16,2)+"';"+rc
buff += "$iva = '"+str(_tiva,16,2)+"';"+rc
buff += "$exento = '"+str(_texento,16,2)+"';"+rc

_letra:= "B"
_cuit:= '30694291674'
if left(num_rec,2)=="B2"
    _pvta:= '0008'
	_provrec:= 83
else
    _pvta:= '0009'
	_provrec:= 84
endif
_tipocomp:= '06' //por ahora son todos B
_dni:= alltrim(str(ddni))
_tipodoc:= '96' //ojo con los abogados
if len(_dni)==3
    //es un cuit
    _tipodoc:= '80'
endif

_interno:= alltrim(num_rec)

__fescr:= savescreen()
__fer:= row()
__fec:= col()

@ 5,1 Say _interno+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))
@ 6,1 Say ""

if internet_conectado() .or. xformapago>=3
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


		librovta->(ndbappend())
		librovta->REF:= left(num_rec,2)
		librovta->COMPROB:= num_rec
		librovta->id:= 0
		librovta->fecha:= ctod(left(_FchProceso,10))
		librovta->hora:= substr(_FchPRoceso,12)
		librovta->tipo:= "F"
		librovta->factura:= _rec
		librovta->letra:= _letra
		librovta->nombre:= _nomb //mae_cli->nombre
		librovta->cuit:= alltrim(str(ddni))
		librovta->tc:= _tc //"C" //I insc M monto C cf E exento
        librovta->td:= _td //"2" //C cuit 2 dni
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
		rta:= .t.
    else
		_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)
		buff += "$recibo = '"+alltrim(_provisorio)+"';"+rc //ojo aca va el oficial

		rec_fac->(nrlock())
		rec_fac->PROVISORIO:= _provisorio
		rec_fac->(dbunlock())
		rec_fac->(dbcommit())
    endif
else
	_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)
	buff += "$recibo = '"+alltrim(_provisorio)+"';"+rc //ojo aca va el oficial

	rec_fac->(nrlock())
	rec_fac->PROVISORIO:= _provisorio
	rec_fac->(dbunlock())
	rec_fac->(dbcommit())
endif

buff += "?>"

if !rta
    ferase('/srv/sistema/fe/'+alltrim(_provisorio)+'.php')
    fh:= fcreate('/srv/sistema/fe/'+alltrim(_provisorio)+'.php')
    fwrite(fh,buff)
    fclose(fh)
    __run('php -f /srv/sistema/fe/recibo.php '+alltrim(_provisorio)+'.php')
    if file('/srv/sistema/fe/'+alltrim(_provisorio)+'.pdf')
		_opt:= " -o inputslot=MPTRAY " 
		__run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(_provisorio)+' /srv/sistema/fe/'+alltrim(_provisorio)+'.pdf')
    else
		Error("ocurrio un error","se grabo el recbio , pero no se genero el pdf",_provisorio)
    endif
    xfactura:= ""
else
    ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
    fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
    fwrite(fh,buff)
    fclose(fh)

    __run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')
    if file('/srv/sistema/fe/'+alltrim(_rec)+'.pdf')
		_opt:= " -o inputslot=MPTRAY " 
		__run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(_rec)+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
    else
		Error("ocurrio un error","se facturo, pero no se genero el pdf",_rec)
    endif
    xfactura:= _rec
endif
restore screen from __fescr
setpos(__fer,__fec)

return xfactura

Function ReciboFEAbog(num_rec,xabog,escancelacion,xformapago) //solo abogado abogado
local cmd:= ""
local aDatos:= {}
local xtotal:= 0
local xtotseg:= 0
local xtotalant:= 0
local aseguro:= {}
local ddni:= 0
local doble:= chr(244)   
local fecrec:= mydate()
local xfactura:= ""
local _recibo:= 0
local _suc:= 0
local tpagos:= 0
local tdescu:= 0
local tinte:= 0
local xdescugral:= 0
local ximprime:= .t.
local rc:= chr(10)
local ibuff:= "<?php"+rc
local buff:= "<?php"+rc
local abuff := "$detaleg = ["+rc
local dbuff := "$deta = array ("+rc
local rta:= .f.
local _tneto:= 0
local _texento:= 0
local _tc:= "C"
local _td:= "2"
local _nomb:= ""
local _domi:= ""
local aRec:= {}
local xposrec:= 0
local aLin:= {} //14/12/2026
local _cotrec:= 0
local _usdcred:= 0
local _eqpes:= 0
local _equsd:= 0
local _eqcot:= 0
local _equivale:= ""

ifnil(@xformapago,1) //1 no identificado 2 efectivo 3 macro 4 roela

test:= .f.

//este modulo es solo para abogados 
//no es para incobrable


comillas:= '"'

_recibo:= val(substr(num_rec,4))
_suc:= val(substr(num_rec,2,1))

if !rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))
	Error("Error en archivo de recibos")
	return ""
endif
buff += "$tipo = 'RECIBO';"+rc
buff += "$fecha = '"+dtoc(mydate())+"';"+rc

abogado->(cmpreturn(xabog,,1,.f.))
if empty(abogado->cuit)
	ddni:= 1
    buff += "$dni = '1';"+rc
    buff += "$nombre = "+comillas+ctrlchar(alltrim(abogado->nombre))+comillas+";"+rc
    buff += "$domicilio = "+comillas+ctrlchar(alltrim(abogado->domicilio))+comillas+";"+rc
    _nomb:= abogado->nombre
    _domi:= abogado->domicilio
    _tc:= "C"
    _td:= "2"
else
    ddni:= abogado->cuit
    buff += "$dni = '"+alltrim(str(abogado->cuit))+"';"+rc
    buff += "$nombre = "+comillas+ctrlchar(alltrim(abogado->nombre))+comillas+";"+rc
    buff += "$domicilio = "+comillas+ctrlchar(alltrim(abogado->domicilio))+comillas+";"+rc
    _nomb:= abogado->nombre
    _domi:= abogado->domicilio
    _tc:= "C"
    _td:= "C"
endif

buff += "$recibo2 = '"+alltrim(num_rec)+"';"+rc

if escancelacion
	buff += "$enconcepto = 'CANCELACION';"+rc
else
	buff += "$enconcepto = 'PAGO A CUENTA';"+rc
endif

tarjrepe:= {}
credrepe:= {}


while rec_fac->(!eof() .and. alltrim(recibo)==alltrim(num_rec) .and. fecha==fecrec)

    xcod:= rec_fac->codop
    xcred:= rec_fac->nrocred

    xtarj:= rec_fac->titular
    
	aAdd(aRec,{rec_fac->(recno()),rec_fac->titular,0,0})
	xposrec:= len(aRec)
			
    xdescugral:= 0
    if !test
		rec_fac->(nrlock())
		rec_fac->abogado := xabog
		rec_fac->(dbunlock())
		rec_fac->(dbcommit())
	endif

    if !empty(xcod)
		//es un credito
		if ascan(credrepe,xcod+str(xcred))==0
			aAdd(credrepe,xcod+str(xcred))

			mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))

			mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
			
			aRec[xposrec,2]:= mae_cred->codsolic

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
					Endif
					xfa:= .t.
					__id:= id2(fstday(fecrec),@xfa)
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
		    xgravado:= _interes+_punitorios ///-_descuentos modificado el 14/09/2017
		    if _descuentos>xgravado
				_descuentos-= xgravado
				xgravado:= 0
		    else
				xgravado-= _descuentos
				_descuentos:= 0
		    endif
		    xexento-= _descuentos
	
		    _usdcred:= 0
		    if enDolares(xcod) .and. round(xexento+xgravado,2)>0
				//14/12/2026 credito en dolares: el recibo electronico va en pesos.
				//los pesos cobrados son el dato real: se reparten entre gravado y exento
				//en proporcion y el exento absorbe los centavos (ver LinPesos)
				_usdcred:= round(xexento+xgravado,2) //dolares acreditados al credito
				aLin:= {{"",xgravado,"N"},{"",xexento,"E"}}
				LinPesos(aLin,PesosCobCred(fecrec,num_rec,xcod,xcred,@_cotrec),_cotrec)
				xgravado:= aLin[1,2]
				xexento:= aLin[2,2]
				//14/12/2026 para la leyenda de equivalencia al pie
				_eqpes+= xgravado+xexento
				_equsd+= _usdcred
				if _eqcot==0
					_eqcot:= _cotrec
				endif
		    endif
		    xtotal+= xexento+xgravado
		    _tneto+= xgravado
	    	aRec[xposrec,3]+= xgravado

		    _texento+= xexento
	    	aRec[xposrec,4]+= xexento

	
		    if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
				_ntarj:= "- "+alltrim(tarjetas->ntarj)
		    else
				_ntarj:= ""
		    endif	

			//cambio pedido por contador y matilde para que no se discrimine lo que se paga
			//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+_ntarj+"-"+alltrim(mae_cli->nombre)
			//dbuff += '"'+_as+'" => "",'+rc
	
			__monto:= 0
			if xexento>0
				//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+"-CAPITAL"
	    		//dbuff += '"'+_as+'" => "'+alltrim(str(xexento,16,2))+'",'+rc
				__monto += xexento
		    endif
		    if xgravado>0
				//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+"-INTERESES Y OTROS"
	    		//dbuff += '"'+_as+'" => "'+alltrim(str(xgravado,16,2))+'",'+rc
				__monto += xgravado
			else
				if xgravado<0
					xdescu:= -xgravado
					if xdescu>xexento
						xdescugral+= xdescu-xexento //donde descuento general es un descuento a aplicar
													//a toda la factura
						xdescu:= xexento
					endif
					//_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+"-DESC.CAPITAL"
	    		    //dbuff += '"'+_as+'" => "'+alltrim(str(-xdescu,16,2))+'",'+rc
					__monto += -xdescu
				endif
			endif
			_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+_ntarj+"-"+alltrim(mae_cli->nombre)
			if _usdcred<>0
				_as+= " (USD "+alltrim(str(_usdcred,16,2))+")" //14/12/2026 el pago en dolares, el importe va en pesos
			endif
			dbuff += '"'+_as+'" => "'+alltrim(str(__monto,16,2))+'",'+rc
		endif
	endif
    if !empty(xtarj)
		//sumar de aj_tarj
		/*
		1 no hay
		2 pagos haber
		3 no hay
		4 descuentos haber
		5 no hay
		6 no hay
		7 punitorios debe
		8 o mas no hay
		y de impuinte los montos imputados
		*/
		if ascan(tarjrepe,xtarj)==0
			aAdd(tarjrepe,xtarj)
			tpagos:= 0
			tdescu:= 0
			tinte:= 0
			aj_tarj->(dbsetorder(3)) //dtos(fecmov)+str(recibo,10)+str(sucursal,2)
			aj_tarj->(dbseek(dtos(fecrec)+str(_recibo,10)+str(_suc,2),.f.))
			while aj_tarj->(!eof() .and. fecmov==fecrec .and. recibo==_recibo .and. sucursal==_suc)
				if aj_tarj->titular==xtarj
					do case
					case aj_tarj->codint==2
						tpagos+= aj_tarj->(haber-debe)
					case aj_tarj->codint==4
						tdescu+= aj_tarj->(haber-debe)
					case aj_tarj->codint==7
						tinte+= aj_tarj->(debe-haber)
					endcase
				endif
				aj_tarj->(dbskip())
			enddo
			impuinte->(dbsetorder(1))
			if impuinte->(dbseek(str(xtarj,8)+num_rec,.f.))
				tinte+= impuinte->monto //es un monto cobrado imputado a intereses de cupones
			endif
			if tpagos>0 .or. tdescu>0 .or. tinte>0
				if tdescu>0
					if tdescu<=tinte
						tinte-= tdescu
						tdescu:= 0
					else
						tdescu-= tinte
						tinte:= 0
					endif
				endif
				if tinte>0 
					xfa:= .t.
					__id:= id2(fstday(fecrec),@xfa)
					if !xfa
						tinte:= tinte*__id
					endif
				endif

				if tinte>0
					if tinte>tpagos
						tinte:= tpagos
						//el monto de interes no puede superar al total pagado
						//hay que tener en cuenta que si tinte tiene algun valor
						//tdescu esta en 0
						//en esta parte se trunca que el interes sea mayor que el pago
					endif
				endif

				tgravado:= tinte
				texento:= tpagos+tdescu-tgravado

				mae_cli->(cmpreturn(xtarj,,1,.f.))
				if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
					_ntarj:= alltrim(tarjetas->ntarj)
				else
					_ntarj:= ""
				endif

				__monto:= 0
				//_as:= ">>>"+alltrim(_ntarj)+"-"+alltrim(mae_cli->nombre)
				//dbuff += '"'+_as+'" => "",'+rc
				if texento>0
					//_as:= ">>>"+alltrim(str(xtarj))+"-CAPITAL"
					//dbuff += '"'+_as+'" => "'+alltrim(str(texento,16,2))+'",'+rc
					xtotal+= texento
					_texento+= texento
			    	aRec[xposrec,4]+= texento
					__monto += texento
				endif
				if tgravado>0
					//_as:= ">>>"+alltrim(str(xtarj))+"-INTERESES Y OTROS"
					//dbuff += '"'+_as+'" => "'+alltrim(str(tgravado,16,2))+'",'+rc
					xtotal+= tgravado
					_tneto+= tgravado
					aRec[xposrec,3]+= tgravado
					__monto += tgravado
				endif
				if tdescu>0
					//_as:= ">>>"+alltrim(str(xtarj))+"-DESCUENTOS EXENTOS"
					//dbuff += '"'+_as+'" => "'+alltrim(str(-tdescu,16,2))+'",'+rc
					xtotal-= tdescu
					_texento-= tdescu
					aRec[xposrec,4]-= tdescu
					__monto-= tdescu
				endif
				_as:= ">>>"+alltrim(_ntarj)+"-"+alltrim(mae_cli->nombre)
				dbuff += '"'+_as+'" => "'+alltrim(str(__monto,16,2))+'",'+rc
			endif
		endif
	endif
	if xdescugral>0
		//poner descuento general
		//cmd+= ifcmd({"T","DESCUENTO GENERAL",alltrim(str(xdescugral,12,2)),"m","0","T"})
		_as:= "DESCUENTOS GENERAL"
		dbuff += '"'+_as+'" => "'+alltrim(str(-xdescugral,16,2))+'",'+rc
		xtotal-= tdescu
		_tneto-= tdescu
		aRec[xposrec,3]-= tdescu
	endif
    rec_fac->(dbskip())
Enddo

rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))

if xtotal==0
    //cmd+= ifcmd({"B","AJUSTE 1 CENTAVO","1.000","0.01","00.00","M","0.00","0","T"})
    dbuff += '"AJUSTE 1 CENTAVO" => "'+alltrim(str(0.01,12,2))+'",'+rc
    _texento := 0.01    
    xtotal:= 0.01
endif
//cmd+= ifcmd({"D","Su Pago",alltrim(str(xtotal,12,2)),"T","0"})
//cmd+= ifcmd({"E","2"})

xfactura:= ""

//14/12/2026 creditos en dolares: cuantos dolares equivalen los pesos recibidos
if _equsd<>0
	_equivale:= TxtEquivale(_eqpes,_equsd,_eqcot)
	dbuff += '"'+_equivale+'" => "",'+rc
	buff += "$equivale = '"+_equivale+"';"+rc
endif
dbuff += ");"+rc

buff += dbuff

buff += "$total = '$"+alltrim(str(xtotal,16,2))+"';"+rc
do case
case xformapago==2
	buff += "$formapago = 'Efectivo';"+rc
case xformapago==3
	buff += "$formapago = 'Dep/Transf Bco Macro';"+rc
case xformapago==4
	buff += "$formapago = 'Dep/Transf Bco Roela';"+rc
case xformapago==5
	buff += "$formapago = 'Dep/Transf Mercado Pago';"+rc
endcase


r1:= r2:= r3:= ""
GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc

_tiva:= round(round(_tneto/1.21,2)*.21,2)
if _tiva<0.01 .and. _tneto>0
    _tiva:= 0
    _texento+= _tneto
    _tneto:= 0
else
    _tneto:= round(_tneto-_tiva,2)
endif

buff += "$neto = '"+str(_tneto,16,2)+"';"+rc
buff += "$iva = '"+str(_tiva,16,2)+"';"+rc
buff += "$exento = '"+str(_texento,16,2)+"';"+rc

buff += "$recibo = '"+alltrim(num_rec)+"';"+rc //ojo aca va el oficial

_letra:= "B"
_cuit:= '30694291674'
_pvta:= '0009' //poner B 12 --- un numerador nuevo para los abogados aunque sigan siendo B3
_provrec:= 84

_tipocomp:= '06' //por ahora son todos B


xError:= .f.


for xposrec:= 1 to len(aRec)
	_dni:= alltrim(str(aRec[xposrec,2]))
	_tipodoc:= '96'
	mae_cli->(cmpreturn(aRec[xposrec,2],,1,.f.))
	_nomb:= mae_cli->nombre
	_domi:= mae_cli->domicilio
	_clabona:= round(aRec[xposrec,3]+aRec[xposrec,4],2)
	rec_fac->(dbgoto(aRec[xposrec,1]))
	
	_rec:= ""

	if round(abs(aRec[xposrec,3]),0)>0.01
		
		_interno:= alltrim(num_rec)+"_"+alltrim(str(xposrec))
		
		__fescr:= savescreen()
		__fer:= row()
		__fec:= col()
		
		_tneto:= round(aRec[xposrec,3]/1.21,2)
		_tiva:= round(aRec[xposrec,3]-_tneto,2)
		_texento:= 0
			
		@ 5,1 Say _interno+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))
		@ 6,1 Say ""
		
		
		if internet_conectado() .or. xformapago>=3
			bloqueafe()
			__run('php -f /srv/sistema/fe/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno)
			desbloqueafe()

		
			restore screen from __fescr
			setpos(__fer,__fec)
		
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
		if _resultado<>nil
		    if _resultado=="A"
				_Cuit:= leerfe(_ferta,"Cuit")
				_CAE:= leerfe(_ferta,"CAE")
				_CAEFchVto:= leerfe(_ferta,"CAEFchVto")
				_FchProceso:= leerfe(_ferta,"FchProceso")
				_FchProceso:= substr(_FchProceso,7,2)+"/"+substr(_FchProceso,5,2)+"/"+substr(_FchProceso,1,4)+" "+substr(_FchProceso,9,2)+":"+substr(_FchProceso,11,2)+":"+substr(_FchProceso,13,2)
			
				_CbteDesde:= leerfe(_ferta,"CbteDesde")
				_codbar:= codbar(_cuit,_tipocomp,_pvta,_cae,_caefchvto)
				_rec:= _letra+_pvta+"-"+strzero(val(_CbteDesde),8)			
				
				abuff += "["+_dni+","
				abuff += "'"+alltrim(_nomb)+"',"
				abuff += "'"+alltrim(_rec)+"',"
				abuff += "'"+alltrim(_codbar)+"',"
				abuff += "'"+alltrim(_CAE)+"',"
				abuff += "'"+alltrim(_CAEFchVto)+"',"
				abuff += alltrim(str(aRec[xposrec,3],15,2))+"],"+rc
				
				librovta->(ndbappend())
				librovta->REF:= left(num_rec,2)
				librovta->COMPROB:= num_rec
				librovta->id:= 0
				librovta->fecha:= ctod(left(_FchProceso,10))
				librovta->hora:= substr(_FchPRoceso,12)
				librovta->tipo:= "F"
				librovta->factura:= _rec
				librovta->letra:= _letra
				librovta->nombre:= _nomb //mae_cli->nombre
				librovta->cuit:= _dni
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
				rta:= .t.
		    else
				_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)
	
				rec_fac->(nrlock())
				rec_fac->PROVISORIO:= _provisorio
				rec_fac->(dbunlock())
				rec_fac->(dbcommit())

				abuff += "["+_dni+","
				abuff += "'"+alltrim(_nomb)+"',"
				abuff += "'Prov "+alltrim(_provisorio)+"',"
				abuff += "'"+alltrim(_msg)+"',"
				abuff += "'',"
				abuff += "'',"
				abuff += alltrim(str(aRec[xposrec,3],15,2))+"],"+rc
				
				xerror:= .t.
		    endif
		else
			_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)

			rec_fac->(nrlock())
			rec_fac->PROVISORIO:= _provisorio
			rec_fac->(dbunlock())
			rec_fac->(dbcommit())

			abuff += "["+_dni+","
			abuff += "'"+alltrim(_nomb)+"',"
			abuff += "'Prov "+alltrim(_provisorio)+"',"
			abuff += "'Sin Internet',"
			abuff += "'',"
			abuff += "'',"
			abuff += alltrim(str(aRec[xposrec,3],15,2))+"],"+rc
			xerror:= .t.
		endif

	endif
endfor

abuff += "];"+rc

buff += abuff

buff += "?>"
		
ferase('/srv/sistema/fe/'+alltrim(num_rec)+'.php')
fh:= fcreate('/srv/sistema/fe/'+alltrim(num_rec)+'.php')
fwrite(fh,buff)
fclose(fh)
__run('php -f /srv/sistema/fe/recibo.php '+alltrim(num_rec)+'.php')
if file('/srv/sistema/fe/'+alltrim(num_rec)+'.pdf')
	_opt:= " -o inputslot=MPTRAY " 
	__run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(num_rec)+' /srv/sistema/fe/'+alltrim(num_rec)+'.pdf')
endif

for xposrec:= 1 to len(aRec)

	_dni:= alltrim(str(aRec[xposrec,2]))
	_tipodoc:= '96'
	
	mae_cli->(cmpreturn(aRec[xposrec,2],,1,.f.))
	
	_nomb:= mae_cli->nombre
	_domi:= mae_cli->domicilio
	
	_clabona:= round(aRec[xposrec,3]+aRec[xposrec,4],2)
	
	rec_fac->(dbgoto(aRec[xposrec,1]))

	_rec:= alltrim(rec_fac->FISCAL)+alltrim(rec_fac->PROVISORIO)

	if round(abs(aRec[xposrec,3]),0)>0.01 .and. !empty(_rec)
	
		idbuff := "$deta = array ("+rc
	
		ibuff:= "<?php"+rc
		ibuff += "$tipo = 'RECIBO';"+rc
		ibuff += "$fecha = '"+dtoc(mydate())+"';"+rc
		
		ibuff += "$dni = '"+_dni+"';"+rc
		ibuff += "$nombre = "+comillas+ctrlchar(alltrim(mae_cli->nombre))+comillas+";"+rc
		ibuff += "$domicilio = "+comillas+ctrlchar(alltrim(mae_cli->domicilio))+comillas+";"+rc
		ibuff += "$recibo = '"+alltrim(_rec)+"';"+rc	
	
		_tneto:= round(aRec[xposrec,3]/1.21,2)
		_tiva:= round(aRec[xposrec,3]-_tneto,2)
		_texento:= 0
				
		_cae:= rec_fac->CAE
		_FchProceso:= rec_fac->FECHAPROC
		_CAEFchVto:= rec_fac->CAEVTO
		_codbar:= rec_fac->CODBAR
		_tneto:= rec_fac->NETO
		_tiva:= rec_fac->IVA
		_texento:= rec_fac->EXENTO

		if !empty(_cae)

			_Fch:= substr(_FchProceso,7,4)+"-"+substr(_FchProceso,4,2)+"-"+substr(_FchProceso,1,2)
			ibuff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
			ibuff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
			ibuff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
			ibuff += "$qnro = "+alltrim(str(val(substr(rec_fac->fiscal,7))))+";"+rc //numero
			ibuff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
			ibuff += "$qcont = "+_tipodoc+";"+rc

			ibuff += "$cae = '"+_CAE+"';"+rc
			ibuff += "$vtocae = '"+_CAEFchVto+"';"+rc
			ibuff += "$codbar = '"+_codbar+"';"+rc
		endif
		
		xtotal:= _tneto+_tiva+_texento

		ibuff += "$neto = '"+str(_tneto,16,2)+"';"+rc
		ibuff += "$iva = '"+str(_tiva,16,2)+"';"+rc
		ibuff += "$exento = '"+str(_texento,16,2)+"';"+rc

		ibuff += "$total = '$"+alltrim(str(xtotal,16,2))+"';"+rc

		r1:= r2:= r3:= ""
		GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
		ibuff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
		ibuff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
		ibuff += "$pesos3 = '$"+alltrim(r3)+"';"+rc
		
		if escancelacion
			ibuff += "$enconcepto = 'CANCELACION';"+rc
		else
			ibuff += "$enconcepto = 'PAGO A CUENTA';"+rc
		endif

		ibuff += "$recibo2 = '"+alltrim(num_rec)+"';"+rc

		if !empty(rec_fac->titular)
			//es cobranza de tarjeta

		    if tarjetas->(cmpReturn(rec_fac->titular,,1,.f.)) //buscar por dni
				_ntarj:= "- "+alltrim(tarjetas->ntarj)
		    else
				_ntarj:= ""
		    endif
		
			ibuff += "$tarjeta = '"+_ntarj+"';"+rc 
				
			idbuff += '"TARJETA FACIL CARD '+alltrim(_ntarj)+' - INTERESES COBRADOS" => "'+alltrim(str(xtotal,12,2))+'",'+rc
			
		else
			//es cobranza de creditos
			_as:= alltrim(rec_fac->codop)+"-"+alltrim(str(rec_fac->nrocred,10))+"-INTERESES COBRADOS"
    		idbuff += '"'+_as+'" => "'+alltrim(str(xtotal,16,2))+'",'+rc			
		endif
		
		idbuff += ");"+rc

		ibuff += idbuff

		
		ibuff += "?>"
		
		ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
		fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
		fwrite(fh,ibuff)
		fclose(fh)
		__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')

	endif
endfor

if !file('/srv/sistema/fe/'+alltrim(num_rec)+'.pdf')
	Error("ocurrio un error","no se genero el pdf",num_rec)
endif
if xerror
	//Error("Algunos intereses no se facturaron.","Problema con factura electronica","Ver con el contador")
endif

return alltrim(num_rec)

Procedure FactInd()
local buff:= ''
local rc:= chr(10)
local _rec:= "B0009-00000000"
local xCan:= "N"
comillas:= '"'
while .t.
	nRecu(5,5,10,70)
	@ 6,6 Say "FE:" Get _rec Picture "!9999-99999999"
	@ 7,6 Say "Es Cancelacion:" Get xCan Picture "!" valid xCan$"SN"
	read
	if lastkey()==27
		exit
	endif
	select rec_fac
	dbgotop()
	locate for fiscal==_rec
	_ntarj:= ""
	if found()

		buff+= "<?php"+rc
		buff+= "$tipo = 'RECIBO';"+rc
		buff+= "$fecha = '"+left(rec_fac->fechaproc,6)+"18';"+rc
		//buscar cliente
		if !empty(rec_fac->codop)
			mae_cred->(cmpreturn(rec_fac->(codop+str(nrocred)),,3,.f.))
			xdni:= mae_cred->codsolic
		else
			xdni:= rec_fac->titular
		    if tarjetas->(cmpReturn(rec_fac->titular,,1,.f.)) //buscar por dni
				_ntarj:= "- "+alltrim(tarjetas->ntarj)
		    else
				_ntarj:= ""
		    endif	
			buff += "$tarjeta = '"+_ntarj+"';"+rc 
			
		endif
		mae_cli->(cmpreturn(xdni,,1,.f.))

		buff += "$dni = '"+alltrim(str(xdni))+"';"+rc
		buff += "$nombre = "+comillas+ctrlchar(alltrim(mae_cli->nombre))+comillas+";"+rc
		buff += "$domicilio = "+comillas+ctrlchar(alltrim(mae_cli->domicilio))+comillas+";"+rc
		buff += "$recibo = '"+alltrim(_rec)+"';"+rc	

		_cae:= rec_fac->CAE
		_FchProceso:= rec_fac->FECHAPROC
		_CAEFchVto:= rec_fac->CAEVTO
		_codbar:= rec_fac->CODBAR
		_tneto:= rec_fac->NETO
		_tiva:= rec_fac->IVA
		_texento:= rec_fac->EXENTO

		_Fch:= substr(_FchProceso,7,4)+"-"+substr(_FchProceso,4,2)+"-"+substr(_FchProceso,1,2)
		buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
		buff += "$qpv = "+alltrim(str(val(substr(rec_fac->fiscal,2,4))))+";"+rc  //numero
		buff += "$qtc = 6;"+rc //numero
		buff += "$qnro = "+alltrim(str(val(substr(rec_fac->fiscal,7))))+";"+rc //numero
		buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
		buff += "$qcont = 96;"+rc

		buff += "$cae = '"+_CAE+"';"+rc
		buff += "$vtocae = '"+_CAEFchVto+"';"+rc
		buff += "$codbar = '"+_codbar+"';"+rc
		
		xtotal:= _tneto+_tiva+_texento

		buff += "$neto = '"+str(_tneto,16,2)+"';"+rc
		buff += "$iva = '"+str(_tiva,16,2)+"';"+rc
		buff += "$exento = '"+str(_texento,16,2)+"';"+rc

		buff += "$total = '$"+alltrim(str(xtotal,16,2))+"';"+rc

		r1:= r2:= r3:= ""
		GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
		buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
		buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
		buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc
		
		if xCan=="S"
			buff += "$enconcepto = 'CANCELACION';"+rc
		else
			buff += "$enconcepto = 'PAGO A CUENTA';"+rc
		endif

		buff += "$recibo2 = '"+alltrim(rec_fac->recibo)+"';"+rc

		buff+= "$deta = array ("+rc
		if !empty(rec_fac->codop)
			buff+= '"'+alltrim(rec_fac->codop)+'-'+alltrim(str(rec_fac->nrocred))+'-INTERESES COBRADOS" => "'+alltrim(str(xtotal))+'",'+rc
		else				
			buff+= '"TARJETA FACIL CARD '+alltrim(_ntarj)+' - INTERESES COBRADOS" => "'+alltrim(str(xtotal))+'",'+rc
		endif
		buff+= ");"+rc
		buff+= "?>"

		ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
		fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
		fwrite(fh,buff)
		fclose(fh)
		__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')
		
	else
		Error("No encontrado")
	endif
enddo
Return

//14/12/2026 creditos en dolares que se cobran en pesos (por ej. transferencia)
//los pesos que entraron son el dato real y los dolares se derivan de ellos.
//devuelve los pesos cobrados en el recibo para el credito, sin la parte que ya
//se cobraba en pesos (totp: seguro, tarjeta, etc.), y en nCot la cotizacion
//grabada al cobrar (rec_fac->cotiza), asi una reimpresion da lo mismo.
//si el recibo no tiene pesos registrados para el credito devuelve 0
function PesosCobCred(fecrec,num_rec,xcod,xcred,nCot)
local _rr:= rec_fac->(recno())
local _pesos:= 0
local _cot:= 0
nCot:= 0
rec_fac->(cmpReturn(dtos(fecrec)+num_rec,,1,.f.))
while rec_fac->(!eof() .and. alltrim(recibo)==alltrim(num_rec) .and. fecha==fecrec)
	if rec_fac->codop==xcod .and. rec_fac->nrocred==xcred
		_cot:= rec_fac->cotiza
		if _cot<=0
			_cot:= coti->vd //recibos viejos sin cotizacion grabada
		endif
		if nCot==0
			nCot:= _cot
		endif
		_pesos+= rec_fac->pesos+(rec_fac->dolar*_cot)-rec_fac->totp
	endif
	rec_fac->(dbskip())
enddo
rec_fac->(dbgoto(_rr))
if nCot==0
	nCot:= coti->vd
endif
return max(round(_pesos,2),0)

//14/12/2026 pasa a pesos las lineas de un recibo de credito en dolares
//aLin: {texto,importe,tipo} tipo "S" (seguro) ya esta en pesos y no se toca
//nPesos: pesos cobrados, se reparten en proporcion entre las lineas y la
//ultima linea con importe absorbe los centavos para que la suma de exacto.
//si no hay pesos cobrados (nPesos==0) se multiplica cada linea por nCot
function LinPesos(aLin,nPesos,nCot)
local x
local _base:= 0
local _suma:= 0
local _ult:= 0
for x:= 1 to len(aLin)
	if aLin[x,3]<>"S"
		_base+= aLin[x,2]
		if round(aLin[x,2],2)<>0
			_ult:= x
		endif
	endif
next
_base:= round(_base,2)
for x:= 1 to len(aLin)
	if aLin[x,3]<>"S"
		if _base>0 .and. nPesos>0
			aLin[x,2]:= round(aLin[x,2]*nPesos/_base,2)
		else
			aLin[x,2]:= round(aLin[x,2]*nCot,2)
		endif
		_suma+= aLin[x,2]
	endif
next
if _base>0 .and. nPesos>0 .and. _ult>0
	aLin[_ult,2]:= round(aLin[_ult,2]+(nPesos-_suma),2)
endif
return nil

//14/12/2026 leyenda para el pie del recibo de un credito en dolares
function TxtEquivale(nPesos,nUsd,nCot)
return "LOS $ "+alltrim(transform(round(nPesos,2),"@E 999,999,999.99"))+;
	" RECIBIDOS EQUIVALEN A USD "+alltrim(transform(round(nUsd,2),"@E 999,999,999.99"))+;
	" (COTIZACION "+alltrim(transform(round(nCot,2),"@E 999,999.99"))+")"

function enDolares(x)
local enDolares:= .f.
		if mae_oper->(cmpReturn(x,,1,.f.))
			enDolares:= mae_oper->moneda==2
		endif
	return enDolares


Function ReciboFE(num_rec,xabog,escancelacion,xformapago) //activo y extrajudicial
local cmd:= ""
local aDatos:= {}
local xtotal:= 0
local xtotseg:= 0
local xtotalant:= 0
local aseguro:= {}
local ddni:= 0
local doble:= chr(244)   
local fecrec:= mydate()
local xfactura:= ""
local xdescugral:= 0
local rc:= chr(10)
local buff:= "<?php"+rc
local dbuff := "$deta = array ("+rc
local rta:= .f.
local _tneto:= 0
local _texento:= 0
local _ntarj:= ""
local enDolares:= .f.
local aLin:= {} //lineas del detalle {texto,importe,tipo} 14/12/2026
local _cotrec:= 0
local _fecrf:= ctod('')
local aUsd:= {}
local _eqpes:= 0
local _equsd:= 0
local _eqcot:= 0
local _equivale:= ""

comillas:= '"'

ifnil(@xformapago,0)
ifnil(@xabog,0) ///str(xabog,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^" entran solo estos
		    //y lo unico que cambia es que los gastos se consideran judiciales 
		    //y pasan para el capital
test:= .f.

if num_rec==nil
    test:= .t.
    num_rec:= space(14)
    @ 5,5 Say "Recibo:" get num_rec
    @ 6,5 Say "Fecha:" Get fecrec
    read
    if lastkey()==27
		return ""
    endif
    xabog:= 0
endif
if rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))
	_fecrf:= rec_fac->fecha
	if !empty(rec_fac->codop)
		enDolares:= enDolares(rec_fac->codop)
	endif
	if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
		// una parte es con credito
		// recibo de credito
		fecRec:= cta_cte->FecMov
		dDni:= cta_Cte->codigo
		xcred:= cta_cte->nrocred
		xcod:= cta_cte->codop
		xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'Dolares ',if(moneda==3,'Bonos ','Pesos '))},1,.f.))
		xMon   := mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'USD ',if(moneda==3,'BON ',' $  '))},1,.f.))
		if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
			error("Error en indices (mae_cred)")
			Return ""
		endif

		mae_cli->(cmpreturn(dDni,,1,.f.))
		if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
			_ntarj:= "Facil Card: "+alltrim(tarjetas->ntarj)
		else
			_ntarj:= alltrim(xcod)+"-"+alltrim(str(xcred,10))
		endif

		buff += "$dni = '"+alltrim(str(ddni,8))+"';"+rc
		buff += "$nombre = "+comillas+ctrlchar(alltrim(mae_cli->nombre))+comillas+";"+rc
		buff += "$domicilio = "+comillas+ctrlchar(alltrim(mae_cli->domicilio))+comillas+";"+rc

		buff += "$tipo = 'RECIBO';"+rc
		buff += "$fecha = '"+dtoc(mydate())+"';"+rc
		buff += "$credito = '"+_ntarj+"';"+rc 

		do case
		case xformapago==2
			buff += "$formapago = 'Efectivo';"+rc
		case xformapago==3
			buff += "$formapago = 'Dep/Transf Bco Macro';"+rc
		case xformapago==4
			buff += "$formapago = 'Dep/Transf Bco Roela';"+rc
		case xformapago==5
			buff += "$formapago = 'Dep/Transf Mercado Pago';"+rc
		endcase


		//credito de referencia y recibo de referencia
		if xabog==0
			buff += "$recibo2 = '"+alltrim(num_rec)+"';"+rc
		else
			abogado->(cmpreturn(xabog,,1,.f.))
			buff += "$recibo2 = '"+alltrim(num_rec)+"';"+rc
		endif

		if escancelacion<>nil
			if escancelacion
				buff += "$enconcepto = 'CANCELACION';"+rc
			else
				buff += "$enconcepto = 'PAGO A CUENTA';"+rc
			endif
		endif

    	dbuff += '"--------------------------------------------------------------------------------" => "------------------",'+rc
    	_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))
    	dbuff += '"'+_as+'" => "",'+rc
    	dbuff += '"---------------------------------------------------------------------------------" => "------------------",'+rc

		if !empty(rec_fac->provisorio)
			dbufaux:= dbuff
		endif

		cta_cte->(ordSetFocus(3))
		While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
			if alltrim(cta_cte->userid)=="SEG"
				if cta_cte->codint==5
					xtotseg+= cta_cte->debe
					aAdd(aSeguro,{cta_cte->cuota,cta_cte->debe,0})
				endif
			else
				x:= aScan(aDatos,{|x| x[1]==cta_cte->cuota})
				if x==0
					aAdd(aDatos,Array(11))
					rr:= cta_cte->(recno())
					sc:= Round(SaldoCuota(cta_cte->cuota,fecrec,Num_Rec),2)
					cta_cte->(ordSetFocus(3))
					cta_Cte->(dbGoto(rr))
					x:= len(aDatos)
					aDatos[x,1]:=cta_cte->cuota
					if mae_cred->diavenc2==0
						aDatos[x,2]:=VencimCuot(cta_cte->cuota)
					else
						aDatos[x,2]:=fstday(VencimCuot(cta_cte->cuota))+DiaVtoDoc()-1 //vencimiento de cuota (dia 1 desde FECHA_VTO_DIA1)
					endif	      
					aDatos[x,3]:=mae_cred->impcuota //Importe de cuota
					aDatos[x,4]:=0 //Punitorios
					aDatos[x,5]:=0 //gastos
					aDatos[x,6]:=0 //Descuento
					aDatos[x,7]:=sc //Saldo
					aDatos[x,8]:=0 //Abonado
					aDatos[x,9]:=sc //Saldo Cuota
					aDatos[x,10]:=0 //capital
					aDatos[x,11]:=0 //interes
				endif
				do case
				case cta_cte->codint==2
					aDatos[x,8]+= cta_cte->Haber  //Pagos
					aDatos[x,7]-= cta_cte->Haber  //resto del saldo de cuota
				EndCase
			endif
			cta_cte->(dbSkip())
		EndDo
    	cta_cte->(ordSetFocus(1))
		sseguro:= {}
		if xtotseg>0
			for ss:= 1 to len(aSeguro)
				aSeguro[ss,3]:= Saldoseguro(aSeguro[ss,1])
				xxsuma:= 0 //cambiado el 2/8/17 a media ma¤ana hasta el 10/8
				if mae_cred->fecalta>=ctod("13/03/2013")
					xxsuma:= 1
				else
					xxsuma:= 0
				endif
				if aSeguro[ss,3]<=0.001
					aAdd(sSeguro,{"SEGURO CUOTA "+alltrim(str(aSeguro[ss,1]+xxsuma,2)),aSeguro[ss,2]})
				else
					aAdd(sSeguro,{"A CUENTA SEGURO CUOTA "+alltrim(str(aSeguro[ss,1]+xxsuma,2)),aSeguro[ss,2]})
				endif
			endfor
		endif
		impuPago->(ordSetFocus(2))
		ImpuPago->(cmpReturn(DtoS(fecRec)+AllTrim(Num_Rec),,2,.f.))
		While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==fecRec)
			x:= aScan(aDatos,{|x| x[1]==ImpuPago->cuota})
			if x>0
				aDatos[x,6]+= ImpuPago->Descuentos  //Descuentos
				aDatos[x,7]-= ImpuPago->Descuentos  //Descuentos
				if xabog==0
					aDatos[x,5]+= ImpuPago->GastosRec   //Gastos
				else
					aDatos[x,10]+= ImpuPago->GastosRec   //Gastos Judiciales los paso a capital
				endif
				_capital:= Impupago->capital   //capital
				_interes:= ImpuPago->Interes   //Interes
	            if _Interes<>0
    		    	if mae_cred->exento<>"S"
						//ver si es sobre una cuota que vencio en enero de 2005 o mas
						if year(aDatos[x,2])<2005
							//si es exento el interes lo paso al capital
							_capital+= _interes
							_interes:= 0
            	    	endif
					else
		    			//si es exento el interes lo paso al capital
		    			_capital+= _interes
		    			_interes:= 0
        			endif     
            	Endif
    	    	aDatos[x,4]+= ImpuPago->Punitorios  //Punitorios
    	    	aDatos[x,10]+= _Capital   //Capital
    	    	aDatos[x,11]+= _Interes   //Interes
        	endif
        	ImpuPago->(dbSkip())
    	EndDo
    	for ss:= 1 to len(aSeguro)
	        x:= aScan(aDatos,{|x| x[1]==aSeguro[ss,1]})
    	    if x>0
    		    aDatos[x,5]-= aSeguro[ss,2]
			endif
    	endfor
    	impuPago->(ordSetFocus(1))


		For x:= 1 to len(aDatos)

			xcapital:= aDatos[x,10]
			xipyo:= round(aDatos[x,11]+aDatos[x,4]+aDatos[x,5]-aDatos[x,6],2)

			xtotal+= max(xcapital+xipyo,0)
			scx:= Round(SaldoCuota(aDatos[x,1]),2)

			if scx<=0
				__monto:= 0
				if xcapital<>0
					_as:= "CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" CAPITAL"
					aAdd(aLin,{_as,xcapital,"E"})
					_texento+= xcapital
					__monto += xcapital
				endif

				if xipyo>0
					_as:= "CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" INT, PUNITORIOS Y OTROS"
					aAdd(aLin,{_as,xipyo,"N"})
					_tneto+= xipyo
					__monto += xipyo
				else
					if xipyo<0
						//ojo el descuento no puede ser mayor al monto del capital
						if (-xipyo)>xcapital
							//ojo el descuento no puede ser mayor al monto del capital
							//guardar el monto no descontado por exeder en xdescugral
							xdescugral+= (-xipyo)-xcapital
							_as:= "CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" DESCUENTO SOBRE CAPITAL"
							aAdd(aLin,{_as,-xcapital,"E"})
							_texento-= xcapital
							__monto -= xcapital 
						else
							_as:= "CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" DESCUENTO SOBRE CAPITAL"
							aAdd(aLin,{_as,xipyo,"E"})
							_texento-= -xipyo
							__monto -= -xipyo
						endif
					endif
				endif
				if __monto<>0
					//_as:= "CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])
					//dbuff += '"'+_as+'" => "'+alltrim(str(__monto,16,2))+'",'+rc
				endif
			else
				__monto:= 0
				if xcapital<>0
					_as:= "A CUENTA DE CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" CAPITAL"
					aAdd(aLin,{_as,xcapital,"E"})
					_texento+= xcapital
					__monto += xcapital
				endif
				if xipyo>0
					/*10/09/2021 SE PUSO A CUENTA*/
					_as:= "A CUENTA DE CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" INT, PUNITORIOS Y OTROS"
					aAdd(aLin,{_as,xipyo,"N"})
					_tneto+= xipyo
					__monto += xipyo
				else
					if xipyo<0
						if (-xipyo)>xcapital
							//ojo el descuento no puede ser mayor al monto del capital
							//guardar el monto no descontado por exeder en xdescugral
							xdescugral+= (-xipyo)-xcapital
							/*10/09/2021 SE PUSO A CUENTA*/
							_as:= "A CUENTA DE CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" DESCUENTO SOBRE CAPITAL"
							aAdd(aLin,{_as,-xcapital,"E"})
							_texento-= xcapital
							__monto -= xcapital
						else
							/*10/09/2021 SE PUSO A CUENTA*/
							_as:= "A CUENTA DE CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" DESCUENTO SOBRE CAPITAL"
							aAdd(aLin,{_as,xipyo,"E"})
							_texento-= -xipyo
							__monto -= -xipyo
						endif
					endif
				endif
				if __monto<>0
					//_as:= "A CUENTA DE CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])
					//dbuff += '"'+_as+'" => "'+alltrim(str(__monto,16,2))+'",'+rc
				endif
			endif
	    EndFor
		For x:= 1 to len(sseguro)
			aAdd(aLin,{sseguro[x,1],sseguro[x,2],"S"})
			xtotal+= sSeguro[x,2]
			_tneto+= sSeguro[x,2]
		endfor

		if xdescugral>0
			//poner descuento general
			aAdd(aLin,{"DESCUENTO GENERAL",-xdescugral,"D"})
			_tneto-= xdescugral
		endif

		if enDolares
			//14/12/2026 credito en dolares: el recibo electronico va en pesos.
			//los pesos cobrados son el dato real: se reparten entre las lineas
			//en proporcion y la ultima absorbe los centavos (ver LinPesos)
			aUsd:= {}
			for x:= 1 to len(aLin)
				aAdd(aUsd,aLin[x,2])
			next
			LinPesos(aLin,PesosCobCred(_fecrf,num_rec,xcod,xcred,@_cotrec),_cotrec)
			//14/12/2026 cada linea dice el pago en dolares, el importe va en pesos
			for x:= 1 to len(aLin)
				if aLin[x,3]<>"S"
					aLin[x,1]+= " (USD "+alltrim(str(aUsd[x],16,2))+")"
					_eqpes+= aLin[x,2]
					_equsd+= aUsd[x]
				endif
			next
			_eqcot:= _cotrec
			xtotal:= 0
			_tneto:= 0
			_texento:= 0
			for x:= 1 to len(aLin)
				do case
				case aLin[x,3]=="E"
					_texento+= aLin[x,2]
					xtotal+= aLin[x,2]
				case aLin[x,3]=="D"
					_tneto+= aLin[x,2] //el descuento general no resta del total (igual que en pesos)
				otherwise
					_tneto+= aLin[x,2]
					xtotal+= aLin[x,2]
				endcase
			next
		endif
		for x:= 1 to len(aLin)
			dbuff += '"'+aLin[x,1]+'" => "'+alltrim(str(aLin[x,2],16,2))+'",'+rc
		next
		if !empty(rec_fac->provisorio)
			dbuff:= dbufaux
		endif

		_as:= ">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))
		dbuff += '"'+_as+'" => "'+alltrim(str(xtotal,16,2))+'",'+rc

	EndIf


	//hasta aca es credito

	/* se anula el bloque de tarjetas
	if cta_tarj->(cmpReturn(Num_Rec,,3,.f.))

		__auxdni:= cta_tarj->titular
		__numtarj:= cta_tarj->ntarj
		fecRec:= cta_tarj->FecMov

		tResult:= {0,0,0,0}
		if !impu_pag_liq(cta_tarj->titular,cta_tarj->nroliq,cta_tarj->nrorec,@tResult)
			error("Error en archivo de tarjeta")
			return ""
		else
			if ddni==0
				ddni:= __auxdni
				mae_cli->(cmpreturn(dDni,,1,.f.))
		
				buff += "$dni = '"+alltrim(str(ddni,8))+"';"+rc
				buff += "$nombre = "+comillas+ctrlchar(alltrim(mae_cli->nombre))+comillas+";"+rc
				buff += "$domicilio = "+comillas+ctrlchar(alltrim(mae_cli->domicilio))+comillas+";"+rc
		
				buff += "$tipo = 'RECIBO';"+rc
				buff += "$fecha = '"+dtoc(mydate())+"';"+rc

				//credito de referencia y recibo de referencia
				if xabog==0
					buff += "$recibo2 = '"+num_rec+"';"+rc
				else
					abogado->(cmpreturn(xabog,,1,.f.))
					buff += "$recibo2 = '"+num_rec+"';"+rc
				endif

				if escancelacion<>nil
					if escancelacion
						buff += "$obs = 'CANCELACION';"+rc
					else
						buff += "$obs = 'PAGO A CUENTA';"+rc
					endif
				endif

			endif

			buff += "$tarjeta = '"+__numtarj+"';"+rc 

			dbuff += '"----------------------------------------------------------------------------------" => "------------------",'+rc
			dbuff += '">>>TARJETA FACIL CARD '+alltrim(__numtarj)+'" => "'+alltrim(str(tResult[1],12,2))+'",'+rc
			dbuff += '"-----------------------------------------------------------------------------------" => "------------------",'+rc


			xtotal+= tResult[1]   //su pago de tarjeta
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
					//gravado tarjeta
					dbuff += '"TARJETA FACIL CARD INTERESES Y OTROS" => "'+alltrim(str(_tg,16,2))+'",'+rc
					_tneto += _tg
				endif
				if round(_te,2)>0 //monto exento
					//exento tarjeta
					dbuff += '"TARJETA FACIL CARD CAPITAL" => "'+alltrim(str(_te,16,2))+'",'+rc
					_texento += _te
				endif
				if round(tResult[3]-_tg,2)>0 //monto gravado
					dbuff += '"ANTICIPO FACIL CARD INTERESES Y OTROS" => "'+alltrim(str(tResult[3]-_tg,16,2))+'",'+rc
		
					_tneto += tResult[3]-_tg
					if tResult[3]-_tg<=_texento
						dbuff += '"NC ANTICIPO FACIL CARD CAPITAL" => "'+alltrim(str(-(tResult[3]-_tg),16,2))+'",'+rc
						_texento -= tResult[3]-_tg
					else
						if _texento>0
							dbuff += '"NC ANTICIPO FACIL CARD CAPITAL" => "'+alltrim(str(-(_texento),16,2))+'",'+rc
						else
							xtotalant:= (tResult[3]-_tg)-_texento
							_texento:= 0
						endif
					endif
				endif
			else
				if tResult[3]>0 //monto gravado
					//gravado tarjeta
					dbuff += '"TARJETA FACIL CARD INTERESES Y OTROS" => "'+alltrim(str(tResult[3],16,2))+'",'+rc
					_tneto += tResult[3]
				endif
				if tResult[4]>0 //monto exento
					//exento tarjeta
					dbuff += '"TARJETA FACIL CARD CAPITAL" => "'+alltrim(str(tResult[4],16,2))+'",'+rc
					_texento += tResult[4]
				endif
			endif
		endif
	endif
	*/  //se anula el bloque de tarjetas

	if xtotal==0
		dbuff += '"AJUSTE 1 CENTAVO" => "'+alltrim(str(0.01,12,2))+'",'+rc
		xtotal:= 0.01
		_texento := 0.01
	endif
	if xtotalant>0
		dbuff += '"Pago anticipo de Tarjeta" => "'+alltrim(str(-xtotalant,16,2))+'",'+rc

		buff += "$totalant = '$"+alltrim(str(xtotalant,16,2))+"';"+rc
		buff += "$totalfac = '$"+alltrim(str(xtotal+xtotalant,16,2))+"';"+rc
		
	endif
	//14/12/2026 creditos en dolares: cuantos dolares equivalen los pesos recibidos
	if _equsd<>0
		_equivale:= TxtEquivale(_eqpes,_equsd,_eqcot)
		dbuff += '"'+_equivale+'" => "",'+rc
		buff += "$equivale = '"+_equivale+"';"+rc
	endif
	dbuff += ");"+rc

	buff += dbuff

	buff += "$total = '$"+alltrim(str(xtotal,16,2))+"';"+rc

	r1:= r2:= r3:= ""
	GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
	buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
	buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
	buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc

	//14/12/2026 los creditos en dolares ya se pasaron a pesos linea por linea
	//con los pesos cobrados (antes aca se multiplicaba neto y exento por coti->vd del dia
	//y las lineas, el total y el importe en letras quedaban en dolares)

	_tiva:= round(round(_tneto/1.21,2)*.21,2)
	if _tiva<0.01 .and. _tneto>0
		_tiva:= 0
		_texento+= _tneto
		_tneto:= 0
	else
		_tneto:= round(_tneto-_tiva,2)
	endif

	buff += "$neto = '"+str(_tneto,16,2)+"';"+rc
	buff += "$iva = '"+str(_tiva,16,2)+"';"+rc
	buff += "$exento = '"+str(_texento,16,2)+"';"+rc

	_letra:= "B"
	_cuit:= '30694291674'
	if left(num_rec,2)=="B2"
		_pvta:= '0008'
		_provrec:= 83
	else
		_pvta:= '0009'
		_provrec:= 84
	endif
	_tipocomp:= '06' //por ahora son todos B
	_dni:= alltrim(str(ddni))
	_tipodoc:= '96'
	_interno:= alltrim(num_rec)

	__fescr:= savescreen()
	__fer:= row()
	__fec:= col()

	@ 5,1 Say _interno+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))
	@ 6,1 Say ""

	if internet_conectado() .or. xformapago>=3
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

			buff += "$cae = '"+_CAE+"';"+rc
			buff += "$vtocae = '"+_CAEFchVto+"';"+rc
			buff += "$codbar = '"+_codbar+"';"+rc
			buff += "$recibo = '"+alltrim(_rec)+"';"+rc //ojo aca va el oficial

			buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
			buff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
			buff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
			buff += "$qnro = "+alltrim(str(val(_cbtedesde)))+";"+rc //numero
			buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
			buff += "$qcont = "+_tipodoc+";"+rc

			librovta->(ndbappend())
			librovta->REF:= left(num_rec,2)
			librovta->COMPROB:= num_rec
			librovta->id:= 0
			librovta->fecha:= ctod(left(_FchProceso,10))
			librovta->hora:= substr(_FchPRoceso,12)
			librovta->tipo:= "F"
			librovta->factura:= _rec
			librovta->letra:= _letra
			librovta->nombre:= mae_cli->nombre
			librovta->cuit:= alltrim(str(ddni))
			librovta->tc:= "C" //I insc M monto C cf E exento
			librovta->td:= "2" //C cuit 2 dni
			librovta->domicilio:= mae_cli->domicilio
			librovta->neto0:= _texento
			librovta->neto21:= _tneto
			librovta->iva21:= _tiva
			librovta->cae:= _cae
			librovta->caevto:= _caefchvto
			librovta->fechaproc:= _FchProceso
			librovta->codbar:= _codbar

			librovta->(dbunlock())
			librovta->(dbcommit())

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
			rta:= .t.
		else
			_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)
			buff += "$recibo = '"+alltrim(_provisorio)+"';"+rc //ojo aca va el oficial
			buff += "?>"
			rec_fac->(nrlock())
			rec_fac->PROVISORIO:= _provisorio
			rec_fac->(dbunlock())
			rec_fac->(dbcommit())
		endif
	else
		_provisorio:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8)
		buff += "$recibo = '"+alltrim(_provisorio)+"';"+rc //ojo aca va el oficial
		buff += "?>"
		rec_fac->(nrlock())
		rec_fac->PROVISORIO:= _provisorio
		rec_fac->(dbunlock())
		rec_fac->(dbcommit())
	endif

	buff += "?>"

	if !rta
		/* borrado para que no imprima
		ferase('/srv/sistema/fe/'+alltrim(_provisorio)+'.php')
		fh:= fcreate('/srv/sistema/fe/'+alltrim(_provisorio)+'.php')
		fwrite(fh,buff)
		fclose(fh)
		__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_provisorio)+'.php')
		if file('/srv/sistema/fe/'+alltrim(_provisorio)+'.pdf')
			_opt:= " -o inputslot=MPTRAY " 
			__run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(_provisorio)+' /srv/sistema/fe/'+alltrim(_provisorio)+'.pdf')
		else
			Error("ocurrio un error","no se genero el pdf",_provisorio)
		endif
		*/
		xfactura:= ""
	else
		/* borrado para que no imprima
		ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
		fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
		fwrite(fh,buff)
		fclose(fh)

		__run('php -f /srv/sistema/fe/recibo.php '+alltrim(_rec)+'.php')
		if file('/srv/sistema/fe/'+alltrim(_rec)+'.pdf')
			_opt:= " -o inputslot=MPTRAY "
			__run('lp -d '+pFactE+' -n 1 '+_opt+' -t '+alltrim(_rec)+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
		else
			Error("ocurrio un error","se facturo, pero no se genero el pdf",_rec)
		endif
		*/
		xfactura:= _rec
	endif
	restore screen from __fescr
	setpos(__fer,__fec)

else
    xfactura := ""
    Error("Recibo no registrado")
endif
return xfactura


Function ReciboFiscal(num_rec,xabog,escancelacion) //activo y extrajudicial
local cmd:= ""
local aDatos:= {}
local xtotal:= 0
local xtotseg:= 0
local xtotalant:= 0
local aseguro:= {}
local ddni:= 0
local doble:= chr(244)   
local fecrec:= mydate()
local xfactura:= ""
local xdescugral:= 0
local _ntarj:= ""

ifnil(@xabog,0) ///str(xabog,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^" entran solo estos
		    //y lo unico que cambia es que los gastos se consideran judiciales 
		    //y pasan para el capital
test:= .f.
if num_rec==nil
    test:= .t.
    num_rec:= space(14)
    @ 5,5 Say "Recibo:" get num_rec
    read
    if lastkey()==27
	return ""
    endif
    xabog:= 0
endif

if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
    // una parte es con credito
    // recibo de credito
    fecRec:= cta_cte->FecMov
    dDni:= cta_Cte->codigo
    xcred:= cta_cte->nrocred
    xcod:= cta_cte->codop
    xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'Dolares ',if(moneda==3,'Bonos ','Pesos '))},1,.f.))
    xMon   := mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'USD ',if(moneda==3,'BON ',' $  '))},1,.f.))
    if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
        error("Error en indices (mae_cred)")
        Return ""
    endif

    mae_cli->(cmpreturn(dDni,,1,.f.))
    if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.)) //buscar por dni
	_ntarj:= "-TAR:"+alltrim(tarjetas->ntarj)
    else
	_ntarj:= ""
    endif

    cmd+= ifcmd({"b",alltrim(mae_cli->nombre),alltrim(str(ddni,8)),"C","2",alltrim(mae_cli->Domicilio)})
    cmd+= ifcmd({"@","B","S"})


    //credito de referencia y recibo de referencia
    if xabog==0
	cmd+= ifcmd({"A",doble+"RECIBO:"+num_rec,"0"})
    else
        abogado->(cmpreturn(xabog,,1,.f.))
	cmd+= ifcmd({"A",doble+"RECIBO:"+num_rec+" "+alltrim(Abogado->nombre),"0"})
    endif

    if escancelacion<>nil
	if escancelacion
	    cmd+= ifcmd({"A",doble+"CANCELACION","0"})
	else
	    cmd+= ifcmd({"A",doble+"PAGO A CUENTA","0"})
        endif
    endif

    auxcmd:= cmd
    cmd:= ""

    cta_cte->(ordSetFocus(3))
    While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
        if alltrim(cta_cte->userid)=="SEG"
	    if cta_cte->codint==5
        	xtotseg+= cta_cte->debe
		aAdd(aSeguro,{cta_cte->cuota,cta_cte->debe,0})
	    endif
        else
            x:= aScan(aDatos,{|x| x[1]==cta_cte->cuota})
            if x==0
        	aAdd(aDatos,Array(11))
        	rr:= cta_cte->(recno())
        	sc:= Round(SaldoCuota(cta_cte->cuota,fecrec,Num_Rec),2)
        	cta_cte->(ordSetFocus(3))
        	cta_Cte->(dbGoto(rr))
        	x:= len(aDatos)
        	aDatos[x,1]:=cta_cte->cuota
		if mae_cred->diavenc2==0
            	    aDatos[x,2]:=VencimCuot(cta_cte->cuota)
		else
            	    aDatos[x,2]:=fstday(VencimCuot(cta_cte->cuota))+DiaVtoDoc()-1 //vencimiento de cuota (dia 1 desde FECHA_VTO_DIA1)
        	endif	      
        	aDatos[x,3]:=mae_cred->impcuota //Importe de cuota
        	aDatos[x,4]:=0 //Punitorios
        	aDatos[x,5]:=0 //gastos
        	aDatos[x,6]:=0 //Descuento
        	aDatos[x,7]:=sc //Saldo
        	aDatos[x,8]:=0 //Abonado
        	aDatos[x,9]:=sc //Saldo Cuota
		aDatos[x,10]:=0 //capital
		aDatos[x,11]:=0 //interes
            endif
            do case
            case cta_cte->codint==2
        	aDatos[x,8]+= cta_cte->Haber  //Pagos
        	aDatos[x,7]-= cta_cte->Haber  //resto del saldo de cuota
            EndCase
        endif
        cta_cte->(dbSkip())
    EndDo
    cta_cte->(ordSetFocus(1))
    sseguro:= {}
    if xtotseg>0
        for ss:= 1 to len(aSeguro)
            aSeguro[ss,3]:= Saldoseguro(aSeguro[ss,1])
	    xxsuma:= 0 //cambiado el 2/8/17 a media ma¤ana 10/8
	    if mae_cred->fecalta>=ctod("13/03/2013")
	        xxsuma:= 1
	    else
	        xxsuma:= 0
            endif
            if aSeguro[ss,3]<=0.001
                aAdd(sSeguro,{"SEGURO CUOTA "+alltrim(str(aSeguro[ss,1]+xxsuma,2)),aSeguro[ss,2]})
            else
                aAdd(sSeguro,{"A CUENTA SEGURO CUOTA "+alltrim(str(aSeguro[ss,1]+xxsuma,2)),aSeguro[ss,2]})
            endif
        endfor
    endif
    impuPago->(ordSetFocus(2))
    ImpuPago->(cmpReturn(DtoS(fecRec)+AllTrim(Num_Rec),,2,.f.))
    While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==fecRec)
        x:= aScan(aDatos,{|x| x[1]==ImpuPago->cuota})
        if x>0
            aDatos[x,6]+= ImpuPago->Descuentos  //Descuentos
            aDatos[x,7]-= ImpuPago->Descuentos  //Descuentos
	    if xabog==0
    		aDatos[x,5]+= ImpuPago->GastosRec   //Gastos
	    else
    		aDatos[x,10]+= ImpuPago->GastosRec   //Gastos Judiciales los paso a capital
	    endif
	    _capital:= Impupago->capital   //capital
	    _interes:= ImpuPago->Interes   //Interes
            if _Interes<>0
        	if mae_cred->exento<>"S"
            	    //ver si es sobre una cuota que vencio en enero de 2005 o mas
            	    if year(aDatos[x,2])<2005
			//si es exento el interes lo paso al capital
			_capital+= _interes
			_interes:= 0
            	    endif
		else
		    //si es exento el interes lo paso al capital
		    _capital+= _interes
		    _interes:= 0
        	endif     
            Endif
    	    aDatos[x,4]+= ImpuPago->Punitorios  //Punitorios
    	    aDatos[x,10]+= _Capital   //Capital
    	    aDatos[x,11]+= _Interes   //Interes
        endif
        ImpuPago->(dbSkip())
    EndDo
    for ss:= 1 to len(aSeguro)
        x:= aScan(aDatos,{|x| x[1]==aSeguro[ss,1]})
        if x>0
    	    aDatos[x,5]-= aSeguro[ss,2]
	endif
    endfor
    impuPago->(ordSetFocus(1))

    For x:= 1 to len(aDatos)

		xcapital:= aDatos[x,10]
		xipyo:= round(aDatos[x,11]+aDatos[x,4]+aDatos[x,5]-aDatos[x,6],2)

		xtotal+= max(xcapital+xipyo,0)

		if test
			error(str(xcapital),str(xipyo),str(xtotal))
			ERROR(str(aDatos[x,10]),str(aDatos[x,11]),str(+aDatos[x,4]))
			Error(str(aDatos[x,5]),str(aDatos[x,6]))
		endif

		if Round(aDatos[x,7],2)<=0
			cmd+= ifcmd({"B","CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" CAPITAL","1.000",alltrim(str(xcapital,12,2)),"00.00","M","0.00","0","T"}) //T incluye iva //B no incluye iva
			if xipyo>0
				cmd+= ifcmd({"B","INTERESES, PUNITORIOS Y OTROS","1.000",alltrim(str(xipyo,12,2)),"21.00","M","0.00","0","T"})
			else
				if xipyo<0
					//ojo el descuento no puede ser mayor al monto del capital
					if (-xipyo)>xcapital
						//ojo el descuento no puede ser mayor al monto del capital
						//guardar el monto no descontado por exeder en xdescugral
						xdescugral+= (-xipyo)-xcapital
						cmd+= ifcmd({"U","DESCUENTO SOBRE MONTOS NO GRAVADOS",alltrim(str(xcapital,12,2)),"m","0","T"})
					else
						cmd+= ifcmd({"U","DESCUENTO SOBRE MONTOS NO GRAVADOS",alltrim(str(-xipyo,12,2)),"m","0","T"})
					endif
				endif
			endif
		else
			cmd+= ifcmd({"B","A CUENTA DE CUOTA "+Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0)+" VTO:"+dtoc(aDatos[x,2])+" CAPITAL","1.000",alltrim(str(xcapital,12,2)),"00.00","M","0.00","0","T"}) //T incluye iva //B no incluye iva
			if xipyo>0
				cmd+= ifcmd({"B","INTERESES, PUNITORIOS Y OTROS","1.000",alltrim(str(xipyo,12,2)),"21.00","M","0.00","0","T"})
			else
				if xipyo<0
					//cmd+= ifcmd({"U","DESCUENTO SOBRE MONTOS NO GRAVADOS",alltrim(str(-xipyo,12,2)),"m","0","T"})
					if (-xipyo)>xcapital
						//ojo el descuento no puede ser mayor al monto del capital
						//guardar el monto no descontado por exeder en xdescugral
						xdescugral+= (-xipyo)-xcapital
						cmd+= ifcmd({"U","DESCUENTO SOBRE MONTOS NO GRAVADOS",alltrim(str(xcapital,12,2)),"m","0","T"})
					else
						cmd+= ifcmd({"U","DESCUENTO SOBRE MONTOS NO GRAVADOS",alltrim(str(-xipyo,12,2)),"m","0","T"})
					endif
				endif
			endif
		endif
    EndFor
    For x:= 1 to len(sseguro)
		cmd+= ifcmd({"B",sseguro[x,1],"1.000",alltrim(str(sseguro[x,2],12,2)),"21.00","M","0.00","0","T"})
		xtotal+= sSeguro[x,2]
    endfor

    if xdescugral>0
		//poner descuento general
		cmd+= ifcmd({"T","DESCUENTO GENERAL",alltrim(str(xdescugral,12,2)),"m","0","T"})
    endif

    cmd:= auxcmd+ifcmd({"A",doble+">>>"+alltrim(xcod)+"-"+alltrim(str(xcred,10))+":"+alltrim(str(xtotal,12,2)),"0"})+ifcmd({"A",doble+_ntarj+".","0"})+cmd

EndIf

if cta_tarj->(cmpReturn(Num_Rec,,3,.f.))

    if xtotal>0
	cmd+= ifcmd({"A",".","0"})
    endif

    __auxdni:= cta_tarj->titular
    __numtarj:= cta_tarj->ntarj
    fecRec:= cta_tarj->FecMov

    tResult:= {0,0,0,0}
    if !impu_pag_liq(cta_tarj->titular,cta_tarj->nroliq,cta_tarj->nrorec,@tResult)
        error("Error en archivo de tarjeta")
	return ""
    else
	if ddni==0
	    ddni:= __auxdni
	    mae_cli->(cmpreturn(dDni,,1,.f.))
    	    cmd+= ifcmd({"b",alltrim(mae_cli->nombre),alltrim(str(ddni,8)),"C","2",alltrim(mae_cli->Domicilio)})
    	    cmd+= ifcmd({"@","B","S"})
	    //credito de referencia y recibo de referencia
	    if xabog==0
		cmd+= ifcmd({"A",doble+"RECIBO:"+num_rec,"0"})
	    else
    		abogado->(cmpreturn(xabog,,1,.f.))
		cmd+= ifcmd({"A",doble+"RECIBO:"+num_rec+" "+alltrim(Abogado->nombre),"0"})
	    endif

	    if escancelacion<>nil
		if escancelacion
		    cmd+= ifcmd({"A",doble+"CANCELACION","0"})
		else
		    cmd+= ifcmd({"A",doble+"PAGO A CUENTA","0"})
    		endif
	    endif

	endif
	cmd+= ifcmd({"A",doble+"TARJ.:"+__numtarj,"0"})
	cmd+= ifcmd({"A",doble+">>>TOT.TARJ:"+alltrim(str(tResult[1],10,2)),"0"})

        xtotal+= tResult[1]   //su pago de tarjeta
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
		//gravado tarjeta
    		cmd+= ifcmd({"B","TARJETA FACIL CARD GRAVADO","1.000",alltrim(str(_tg,12,2)),"21.00","M","0.00","0","T"})
    	    endif
	    if round(_te,2)>0 //monto exento
    		//exento tarjeta
        	cmd+= ifcmd({"B","TARJETA FACIL CARD EXENTO","1.000",alltrim(str(_te,12,2)),"00.00","M","0.00","0","T"})
	    endif
    	    if round(tResult[3]-_tg,2)>0 //monto gravado
		cmd+= ifcmd({"A",".","0"})
		cmd+= ifcmd({"A",doble+"ANTICIPO MES ANTERIOR","0"})
		//gravado tarjeta
    		cmd+= ifcmd({"B","ANTICIPO FACIL CARD GRAVADO","1.000",alltrim(str(tResult[3]-_tg,12,2)),"21.00","M","0.00","0","T"})
		xtotalAnt+= round(tResult[3]-_tg,2)
    	    endif
	    /*
	    esto no se factura por que no tiene sentido. ya se facturo como exento cuando se le cobro
	    if round(tResult[4]-_te,2)>0 //monto exento
    		//exento tarjeta
        	cmd+= ifcmd({"B","ANTICIPO FACIL CARD EXENTO","1.000",alltrim(str(tResult[4]-_te,12,2)),"00.00","M","0.00","0","T"})
		xtotalAnt+= round(tResult[4]-_te,2)
	    endif
	    */
	else
    	    if tResult[3]>0 //monto gravado
		//gravado tarjeta
    		cmd+= ifcmd({"B","TARJETA FACIL CARD GRAVADO","1.000",alltrim(str(tResult[3],12,2)),"21.00","M","0.00","0","T"})
    	    endif
	    if tResult[4]>0 //monto exento
    		//exento tarjeta
        	cmd+= ifcmd({"B","TARJETA FACIL CARD EXENTO","1.000",alltrim(str(tResult[4],12,2)),"00.00","M","0.00","0","T"})
	    endif
	endif
    endif
endif

if xtotal==0
    cmd+= ifcmd({"B","AJUSTE 1 CENTAVO","1.000","0.01","00.00","M","0.00","0","T"})
    xtotal:= 0.01
endif
if xtotalant>0
    cmd+= ifcmd({"D","Tomo anticipo de Tarjeta",alltrim(str(xtotalant,12,2)),"T","0"})
endif
cmd+= ifcmd({"D","Su Pago",alltrim(str(xtotal,12,2)),"T","0"})
cmd+= ifcmd({"E","2"})

xfactura:= ""

if !rec_fac->(cmpReturn(dtos(fecrec)+Num_Rec,,1,.f.))
   Error("Error en archivo de recibos")
   return ""
else
    if test
	? cmd
	ninkey(0)
    else
	rec_fac->(nrlock())
	xfactura:= ""
	rta:= sndcmd(cmd,"REC",num_rec,@xfactura)
	if empty(xfactura)
	    rec_fac->fiscal:= "ERROR"
	    dbunlockall()
    	    dbcommitall()
	    error("Error en factura fiscal","Anular o Reimprimir",num_rec)
	else
	    rec_fac->fiscal:= xfactura
    	    dbunlockall()
    	    dbcommitall()
	endif
    endif
endif
return xfactura

function impu_pag_liq(xtitular,xnroliq,xnrorec,tResult)
local aRecibos:= {}
local xpos
local i
local xcap:= 0
local xint:= 0
local xsaldopend:= 0
local xsellados:= 0
local xgastos:= 0
local xpunitorios:= 0
local xajuste:= 0
local xdescuentos:= 0
local xexceso:= 0
local xdif:= 0
local xsaldoact:= 0
local xgravado:= 0
local xexento:= 0
local xok:= .f.
local xsen:= .f.
local xsupago_pend:= 0
local xsupago_aju:= 0

tResult:= {}
//buscar la liquidacion
if !empty(xnroliq)
    if liquida->(cmpreturn(xnroliq,,1,.f.))
		//poner todo lo que entra en la liquidacion
		
		//saldo pendiente
		xsaldopend:= liquida->(sald_ant-pagos)
		// si es negativo es a favor del cliente y tengo que imputarlo
		// como pago
		// si es positivo lo tengo que facturar como exento
			
		//compras que entran en el mes
		cup_item->(dbsetorder(3)) //titular + mes y aÃ±o
		cup_item->(dbseek(str(xtitular,8),.f.))
		while cup_item->(!eof() .and. titular==xtitular)
		    if cup_item->nroliq==xnroliq
				if cupones->(cmpreturn(cup_item->nrocupon,,2,.f.))
				    aCuotas:= cupones->(getinfocupon())
				    xcap+= aCuotas[cup_item->cuota,2]
				    xint+= aCuotas[cup_item->cuota,3]
				endif
		    endif
		    cup_item->(dbskip())
		enddo
	
		//sellados
		xsellados:= liquida->sellados
	
		//excesos
		xexceso:= liquida->exceso
	
		//gastos
		xgastos:= liquida->gastos
	
		//punitorios
		xpunitorios:= liquida->(interescob+intereses)
	
		//descuentos y ajustes
		xdescuentos:= liquida->descuentos
		xajuste:= liquida->ajuste
	
		//saldo actual
		xsaldoact:= liquida->sald_act
	
		//si hay diferencia ???
		xdif:= (xsaldopend+xcap+xint+xsellados+xexceso+xgastos+xpunitorios-xdescuentos)-xsaldoact
	
		if xdif<>0
		    //Error("Dif:",str(xdif,10,2))
		    //Error(str(xsaldopend,6,2)+str(xcap,6,2)+str(xint,6,2)+str(xsellados,6,2),str(xexceso,6,2)+str(xgastos,6,2)+str(xpunitorios,6,2)+str(xajuste,6,2),str(xdescuentos,6,2)+str(xsaldoact,6,2))
		endif

    else
		return nil //error
    endif
else
    //sin liquidacion
endif

//Error("SA",str(xsaldoact,10,2))

xsen:= .t.
//armo un array de cobranzas de toda la liquidacion
cta_tarj->(ordSetFocus(1)) //por titular y fecha de mov
cta_tarj->(dbseek(str(xtitular,8)+dtos(liquida->feccierre+1),.t.))
While cta_tarj->(!Eof() .and. titular==xtitular .and. fecmov<=mydate()) //se supone que no hay mas nada grabado que hasta el ultimo recibo
    if !empty(cta_tarj->nrorec)
		if cta_tarj->nrorec==xnrorec
		    xsen:= .f.
		    xok:= .t.
		else
		    xok:= xsen    
		endif
		if xok
			xpos:= aScan(aRecibos,{|x| x[1]==cta_tarj->nrorec})
			if xpos==0      
			    aAdd(aRecibos,{cta_tarj->nrorec,cta_tarj->fecmov,0,0})
			    xpos:= len(aRecibos)
			    /*
			    3 pagos
			    4 descuentos
			    */
			endif
	    	do case
	    	case cta_tarj->codint==2
	    	    if cta_Tarj->moneda<>"D"
			        aRecibos[xpos,3]+= cta_tarj->(haber-debe)
	    	    endif
	    	case cta_tarj->codint==10
	    	    if cta_Tarj->moneda<>"D"
			        aRecibos[xpos,3]+= cta_tarj->(haber-debe)
	    	    endif
	    	case cta_tarj->codint==12
		    //descuentos
	    	    if cta_Tarj->moneda<>"D"
			        aRecibos[xpos,4]+= cta_tarj->(haber-debe)
	    	    endif
	    	endcase
		endif
    endif
    cta_tarj->(dbSkip())
EndDo

xgravado:= xint+xgastos+xpunitorios+xexceso
xexento:= xcap+xsellados

//error("xgrav"+str(xint)+str(xgastos),str(xpunitorios)+str(xexceso))

if xsaldopend>0
    xexento+= xsaldopend //se lo aumento al monto exento
else
    if xsaldopend<0
		//es algo que ya me pago. de lo que facturo lo pago con eso.
		xsupago_pend:= -xsaldopend
    endif
endif

//error("EG:",str(xgravado,10,2),str(xexento,10,2))

xsupago_aju:= 0
if xajuste>0 //es parte del pago de lo que facturo
    xsupago_aju:= xajuste
else
    if xajuste<0
		xdescuentos+= -xajuste
    endif
endif

if xdescuentos>0
    //aplico el descuento a lo gravado primero
    if xdescuentos>=xgravado
		xdescuentos-= xgravado
		xgravado:= 0
    else
		xgravado-= xdescuentos
		xdescuentos:= 0
    endif
endif
if xdescuentos>0
    //aplico el descuento a lo exento luego
    if xdescuentos>=xexento
		xdescuentos-= xexento
		xexento:= 0
    else
		xexento-= xdescuentos
		xdescuentos:= 0
    endif
endif

//ahora tengo que facturar lo que me pago anticipado
//xsupago_aju+xsupago_pend
auxpag:= xsupago_aju+xsupago_pend

//ERROR("PAGO ANT"+str(auxpag,10,2),"AJU"+STR(XSUPAGO_AJU,10,2),"PEND"+STR(XSUPAGO_PEND,10,2))

saldo_gravado:= xgravado
saldo_exento:= xexento

imputo_gravado:= 0
imputo_exento:= 0
ya_impu_gravado:= 0
ya_impu_exento:= 0

if auxpag>0
    if saldo_exento>0
		if auxpag>saldo_exento
		    auxpag-= saldo_exento
		    saldo_exento:= 0
        else
		    saldo_exento-= auxpag
		    auxpag:= 0
        endif
    endif
endif
if auxpag>0
    if saldo_gravado>0
		if auxpag>saldo_gravado
		    auxpag-= saldo_gravado
		    saldo_gravado:= 0
		else
		    saldo_gravado-= auxpag
		    auxpag:= 0
		endif
    endif
endif
if auxpag>0
    //aun tiene un pago sobre el capital futuro
    //volver a facturar como exento
    saldo_exento-= auxpag
endif

imputo_gravado:= xgravado-saldo_gravado
imputo_exento:= xexento-saldo_exento

supagoant:= imputo_exento+imputo_gravado
supago:= 0

//ERROR("PAGO ANT"+str(supagoant,10,2),str(imputo_exento,10,2),str(imputo_gravado,10,2))


//ordenar por fecha y por recibo
//ordenado por numero de registro
//fin de ordenar

for i:= 1 to len(aRecibos)

	supago:= aRecibos[i,3]
	auxpag:= aRecibos[i,3]

	//ERROR("PAGO "+str(i,1)+str(supago,10,2))

	if auxpag>0
	    if saldo_exento>0
			if auxpag>saldo_exento
			    auxpag-= saldo_exento
			    saldo_exento:= 0
			else
			    saldo_exento-= auxpag
			    auxpag:= 0
			endif
	    endif
	endif
	if auxpag>0
	    if saldo_gravado>0
			if auxpag>saldo_gravado
			    auxpag-= saldo_gravado
			    saldo_gravado:= 0
			else
			    saldo_gravado-= auxpag
			    auxpag:= 0
			endif
	    endif
	endif

	if auxpag>0
	    //aun tiene un pago sobre el capital futuro
	    //volver a facturar como exento
	    saldo_exento-= auxpag
	    //error(str(auxpag,12,2))
	endif

	imputo_gravado:= xgravado-saldo_gravado
	imputo_exento:= xexento-saldo_exento

	if i<len(aRecibos)
	    ya_impu_gravado:= imputo_gravado
	    ya_impu_exento:= imputo_exento
	    supagoant:= 0
	else
	    imputo_gravado-= ya_impu_gravado
	    imputo_exento-= ya_impu_exento
	endif
endfor

//en la imputacion de los pagos
//esta lo que acaba de abonar la persona
//y lo que abono en forma adelantada el mes pasado

//error(str(imputo_gravado,10,2),str(imputo_exento,10,2),str(supago,10,2)+str(supagoant,10,2))

tResult:= {supago,supagoant,imputo_gravado,imputo_exento}

return .t.

Function PrintRecibo(num_rec,pa,concer,cervu,aTeams,gascanant,xsegurook,xformapago)
local aDatos:= {},x,dpagosTarj:= 0,pagosTarj:= 0,rr,sc
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod('')
local r1:= r2:= r3:= '',xTarj:= '',tAbona,gastosTarj:= 0,xmoneda:= 'Pesos ',xMon:= ' $ '
local d1:= d2:= d3:= ''
local b1:= b2:= b3:= ''
local xp:= .f.
local xb:= .f.
local xd:= .f.
local xtotseg:= 0
local aseguro:= {}
local sseguro:= {}
ifnil(@xsegurook,.f.)
ifnil(@concer,.t.)
ifnil(@cervu,.f.)
ifnil(@gascanant,0)


if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
   // recibo de credito
   fecRec:= cta_cte->FecMov
   dDni:= cta_Cte->codigo
   xcred:= cta_cte->nrocred
   xcod:= cta_cte->codop
   xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'Dolares ',if(moneda==3,'Bonos ','Pesos '))},1,.f.))
   xMon   := mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'USD ',if(moneda==3,'BON ',' $  '))},1,.f.))
   if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
      error("Error en indices (mae_cred)")
      Return nil
   endif
   cta_cte->(ordSetFocus(3))
   While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
      if alltrim(cta_cte->userid)=="SEG"
	 if cta_cte->codint==5
            xtotseg+= cta_cte->debe
	    aAdd(aSeguro,{cta_cte->cuota,cta_cte->debe,0})
	 endif
      else
         x:= aScan(aDatos,{|x| x[1]==cta_cte->cuota})
         if x==0
            aAdd(aDatos,Array(9))
            rr:= cta_cte->(recno())
            sc:= Round(SaldoCuota(cta_cte->cuota,fecrec,Num_Rec),2)
            cta_cte->(ordSetFocus(3))
            cta_Cte->(dbGoto(rr))
            x:= len(aDatos)
            aDatos[x,1]:=cta_cte->cuota
	    if mae_cred->diavenc2==0
               aDatos[x,2]:=VencimCuot(cta_cte->cuota)
	    else
               aDatos[x,2]:=fstday(VencimCuot(cta_cte->cuota))+DiaVtoDoc()-1 //vencimiento de cuota (dia 1 desde FECHA_VTO_DIA1)
            endif	      
            aDatos[x,3]:=mae_cred->impcuota //Importe de cuota
            aDatos[x,4]:=0 //Punitorios
            aDatos[x,5]:=0 //gastos
            aDatos[x,6]:=0 //Descuento
            aDatos[x,7]:=sc //Saldo
            aDatos[x,8]:=0 //Abonado
            aDatos[x,9]:=sc //Saldo Cuota
         endif
         do case
         case cta_cte->codint==2
            aDatos[x,8]+= cta_cte->Haber  //Pagos
            aDatos[x,7]+= cta_cte->Haber  //resto del saldo de cuota
         EndCase
      endif
      cta_cte->(dbSkip())
   EndDo
   cta_cte->(ordSetFocus(1))
   if xtotseg>0
      sseguro:= {"PAGO SEGURO:"}
      ssi:= 1
      for ss:= 1 to len(aSeguro)
          aSeguro[ss,3]:= Saldoseguro(aSeguro[ss,1])
	  xxsuma:= 0 //cambiado el 2/8/17 a media ma¤ana //vuelto a cambiar el 10/8 por que estaba ok
	  if mae_cred->fecalta>=ctod("13/03/2013")
	     xxsuma:= 1
	  else
	     xxsuma:= 0
          endif
          if aSeguro[ss,3]<=0.001
             sSeguro[ssi]+= " CUOTA "+alltrim(str(aSeguro[ss,1]+xxsuma,2))+" $"+alltrim(str(aSeguro[ss,2],10,2))+","
          else
             sSeguro[ssi]+= " A CUENTA CUOTA "+alltrim(str(aSeguro[ss,1]+xxsuma,2))+" $"+alltrim(str(aSeguro[ss,2],10,2))+","
          endif
	  if len(sSeguro[ssi])>=90
	     aAdd(sSeguro,"")
	     ssi++
	  endif
      endfor
      sSeguro[ssi]:= left(sSeguro[ssi],len(sSeguro[ssi])-1) //para quitar la ultima coma
      if len(sSeguro[ssi])>=90
         aAdd(sSeguro,"")
         ssi++
      endif
      sSeguro[ssi]+= ". TOTAL: $"+alltrim(str(xtotseg,10,2))+".-" 
   endif
   impuPago->(ordSetFocus(2))
   ImpuPago->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,2,.f.))
   While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==myDate())
      x:= aScan(aDatos,{|x| x[1]==ImpuPago->cuota})
      if x>0
         aDatos[x,4]+= ImpuPago->Punitorios  //Punitorios
         aDatos[x,6]+= ImpuPago->Descuentos  //Descuentos
         aDatos[x,5]+= ImpuPago->GastosRec   //Gastos
      endif
      ImpuPago->(dbSkip())
   EndDo
   for ss:= 1 to len(aSeguro)
      x:= aScan(aDatos,{|x| x[1]==aSeguro[ss,1]})
      if x>0
         aDatos[x,5]-= aSeguro[ss,2]
      endif
   endfor
   impuPago->(ordSetFocus(1))
   For x:= 9 to len(aDatos)
      aDatos[8,1]:= aDatos[x,1]
      aDatos[8,3]+= aDatos[x,3]
      aDatos[8,4]+= aDatos[x,4]
      aDatos[8,5]+= aDatos[x,5]
      aDatos[8,6]+= aDatos[x,6]
      aDatos[8,7]+= aDatos[x,7]
      aDatos[8,8]+= aDatos[x,8]
      aDatos[8,9]+= aDatos[x,9]

      aDatos[x,1]:=0
      aDatos[x,2]:=ctod('')
      aDatos[x,3]:=0
      aDatos[x,4]:=0
      aDatos[x,5]:=0
      aDatos[x,6]:=0
      aDatos[x,7]:=0
      aDatos[x,8]:=0
      aDatos[x,9]:=0
   EndFor
EndIf

if cta_tarj->(cmpReturn(Num_Rec,,3,.f.))
   dDni:= cta_tarj->titular
   fecRec:= cta_tarj->FecMov
   xTarj:= cta_tarj->ntarj
   //recibo de tarjetas
   cta_tarj->(ordSetFocus(3))
   dpagosTarj:= 0
   pagosTarj:= 0
   descuTarj:= 0
   While cta_tarj->(!Eof() .and. AllTrim(NroRec)==AllTrim(Num_Rec))
      do case
      case cta_tarj->codint==2
         if cta_Tarj->moneda=="D"
            dpagosTarj+= cta_tarj->haber
         else
            pagosTarj+= cta_tarj->haber
         endif
      case cta_tarj->codint==10
         if cta_Tarj->moneda=="D"
            dpagosTarj+= cta_tarj->haber
         else
            pagosTarj+= cta_tarj->haber
         endif
         gastosTarj+= cta_tarj->haber
      case cta_tarj->codint==12
         descuTarj+= cta_tarj->haber
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cta_tarj->(ordSetFocus(1))
endif

if dDni==0
   Error("Error en numero de documento","o recibo no existe!","verifique")
   Return
endif
//calcular pAnti
//sumarlo de rec_dol


// calculo el total abonado
tAbona:= 0
For x:= 1 to len(aDatos)
   tAbona+= aDatos[x,8]
EndFor
tAbona+= PagosTarj+dPagosTarj+xtotseg
tAbona-= tAnticipo
tAbona:= Round(tAbona,2)

if val(subStr(num_rec,2,at('-',num_rec)-2))==4
   xrec:= getRecurso(6)
else
   xrec:= getRecurso(8)
endif

aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb,tbolso,tb,fpbn}
         //tp     td      tb       fpd
if abs((aMon[2]+aMon[3]+aMon[8])-aMon[5])<= 0
   //es una cobranza en dolares
   xsinleyenda:= .t.
else
   xsinleyenda:= .f.
endif


if enDolares(xcod)
   xB:= aMon[6]+aMon[9] <> 0
   xP:= aMon[4] <> 0
   xD:= aMon[5] <> 0
   GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
   GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
   GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
else
	if !xsinleyenda
		if xrecendolar
			do case
			case xmoneda=='Pesos '
				if dPagosTarj<>0 .and. abs(dPagosTarj-aMon[5])<0.01
					xB:= .f.
					xP:= .f.
					xD:= .t.
					GetNumLet(tabona,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
				else
					xB:= .f.
					xP:= tabona <> 0
					xD:= .f.
					GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
				endif
			case xmoneda=='Bonos '
				xB:= tabona-(PagosTarj+dPagosTarj) <> 0
				xP:= PagosTarj+dPagosTarj <> 0
				xD:= .f.
				GetNumLet(tabona-(PagosTarj+dPagosTarj),2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
				GetNumLet(PagosTarj+dPagosTarj,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
			otherwise
				/*
				xB:= .f.
				xP:= PagosTarj+dPagosTarj <> 0
				xD:= tabona-(PagosTarj+dPagosTarj) <> 0
				GetNumLet(PagosTarj+dPagosTarj,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
				GetNumLet(tabona-(PagosTarj+dPagosTarj),2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
				*/
				if concer
					if aMon[5]>0 .and. abs((aMon[2]+aMon[3]+aMon[8])-aMon[5])<=0.01
					xB:= .f.
					xP:= .f.
					xD:= .t.
					GetNumLet(tabona,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
					xMon:= 'USD '
					else
					xB:= .f.
					xP:= tabona <> 0
					xD:= .f.
					GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
					xMon:= ' $  '
					endif
				else
					xB:= .f.
					xP:= .f.
					xD:= .t.
					GetNumLet(tabona,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
					xMon:= 'USD '
				endif
			endcase
		else
			//aca cambiar
			xP:= aMon[4] <> 0
			xD:= aMon[5] <> 0
			xB:= aMon[6]+aMon[9] <> 0
			GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
			GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
			GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
		endif
	else
		//aca cambiar
		xP:= aMon[4] <> 0
		xD:= aMon[5] <> 0
		xB:= aMon[6]+aMon[9] <> 0
		GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
		GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
		GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
		do case
		case xP .and. !xD .and. !xB
			xMon:= " $  "
		case !xP .and. xD .and. !xB
			xMon:= "USD "
		case !xP .and. !xD .and. xB
			xMon:= "BON "
		otherwise
			xMon:= "    "
		endcase
	endif
endif

if val(__GESUC)==1
   StartPrint(pRecibos,0)
else
   StartPrint(pRecibos,0)
endif
SetPageL(51)
copi:= 1
For III:= 1 to copi
   ?
   ? Space(50),fecRec,'N§:'+num_rec
   ?
   ?
   ?
   ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
   do case
   case xP .and. xD .and. xB
      ? Space(9),r1
      ? "     mas",d1
      ? "     mas",b1
   case xP .and. xD
      ? Space(9),r1
      ? "     mas",d1
   case xP .and. xB
      ? Space(9),r1
      ? "     mas",b1
   case xD .and. xB
      ? Space(9),d1
      ? "     mas",b1
   case xP
      ? Space(9),r1
      ? Space(2),r2
   case xD
      ? Space(9),d1
      ? Space(2),d2
   case xB
      ? Space(9),b1
      ? Space(2),b2
   endcase
   if !Empty(pagosTarj) .or. !Empty(dpagosTarj)
      ? Space(30),xtarj
   else
      ?
   EndIf
   if !Empty(aDatos)
      ? Space(21),AllTrim(xCod)+'-'+AllTrim(Str(xCred))
   else
      ?
   endif
   ?
   if enDolares(xcod)
      ? space(13),"Valores expresados en dolares."
   else
      ?
   endif      
   ?
   if xrecendolar
      if !enDolares(xcod) .and. (!cervu .and. (!xsinleyenda .and. (dPagosTarj<>0 .or. (xmoneda=='Dolares ' .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)))))
         x:= 8
         rec_pen->(ndbappend())
         rec_pen->fecha:= myDate()
         rec_pen->recibo:= num_rec
         rec_pen->(dbunlock())
         setcomp(.t.)
         ? 'RECIBO A CUENTA DEUDA EN DOLARES'
         setcomp(.f.)
      else
         if gascanant>0
           ? nNegrita("*** RECIBO POR CANCELACION DE CREDITO ***")
           ?
           x:= 2
         else
           For x:= 1 to min(len(aDatos),8)
            if Round(aDatos[x,9],2)<=0
               ? Space(1),Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0),;
                 aDatos[x,2],;
                 Str(aDatos[x,3], 8,2),;
                 Str(aDatos[x,4], 6,2),;
                 Str(aDatos[x,5], 6,2),;
                 Str(aDatos[x,6], 6,2),;
                 Str(aDatos[x,7], 8,2),;
                 Str(aDatos[x,8], 7,2),;
                 Str(aDatos[x,9],10,2)
            else
               ? Space(1),Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0),;
                 aDatos[x,2],;
                 "A CUENTA",;
                 Str(aDatos[x,4], 6,2),;
                 Str(aDatos[x,5], 6,2),;
                 Str(aDatos[x,6], 6,2),;
                 Str(aDatos[x,7], 8,2),;
                 Str(aDatos[x,8], 7,2),;
                 Str(aDatos[x,9],10,2)
            endif
            ?
           EndFor
         endif
      endif
   else
      x:= 1
   endif
   For x:= x to 8 // salto hasta el final de las cuotas
      ?
      ?
   EndFor
   if xrecendolar
      if tAnticipo<>0
         ? "    Imputacion de Anticipo a Cuenta:",str(tAnticipo,10,2)
      else
         ?
      endif
      seguro1:= space(105) //santa rosa 954 1c
      seguro2:= space(105)
      seguro3:= space(105)
      seguro4:= space(105)
      if xtotseg>0
         for ssi:= 1 to len(sSeguro)
            do case
	    case ssi==1
	       seguro1:= padr("    "+sSeguro[ssi],105)
	    case ssi==2
	       seguro2:= padr("    "+sSeguro[ssi],105)
	    case ssi==3
	       seguro3:= padr("    "+sSeguro[ssi],105)
	    case ssi==4
	       seguro4:= padr("    "+sSeguro[ssi],105)
	    endcase	    
         endfor
      endif
      if !Empty(pagosTarj) .or. !Empty(dpagosTarj)
         ?
         ? nComprime(seguro1)," ",Str(pagosTarj+dpagosTarj-gastosTarj,10,2)
         ? nComprime(seguro2)," ",Str(gastosTarj,10,2)
         ? nComprime(seguro3)," ",Str(descuTarj,10,2)
         ? nComprime(seguro4)," ",Str(dpagosTarj+pagosTarj,10,2)
      else
         ?
         ? nComprime(seguro1)
         ? nComprime(seguro2)
         ? nComprime(seguro3)
         ? nComprime(seguro4)
      EndIf
   else
      ?
      ?
      ?
      ?
      ?
      ?
   endif
   ?
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   benpun:=0
   benpun:= aMon[1]
   ? "       ",Str(num_de_tira,10)
   if xrecendolar .and. !enDolares(xcod)
      ?? Space(61-pcol())
      ?? xmon+Str(tAbona,10,2)
      if !xsinleyenda
         if dPagosTarj<>0
            ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
            ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
            ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
            ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DA¥OS  Y")
            ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
            ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
         else
            if xmoneda=='Dolares ' .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)
               ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
               ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
               ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
               ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DA¥OS  Y")
               ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
               ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
            endif
         endif
      endif
   else
      ?? Space(63-pcol())
      ?? " $ "+Str(aMon[4],10,2)
      if aMon[5]<>0
         ? Space(45),"               U$D",Str(aMon[5],10,2)
      endif
      if aMon[6]+aMon[9]<>0
         ? Space(45),"               BON",Str(aMon[6]+aMon[9],10,2)
      endif
      if enDolares(xcod)
         xcamdolar:= round(aMon[3]-aMon[5],2)
	 	 xcotdolar:= coti->vd
         //14/12/2026 cotizacion grabada en el recibo y pesos cobrados de verdad
         //(los pesos recibidos menos la parte que ya era en pesos)
         if rec_fac->(cmpReturn(dtos(fecRec)+num_rec,,1,.f.)) .and. rec_fac->cotiza>0
            xcotdolar:= rec_fac->cotiza
         endif
         xpesdolar:= round(aMon[4]-aMon[2],2)
         if xpesdolar<=0
            xpesdolar:= round(xcamdolar*xcotdolar,2)
         endif
         if xcamdolar>0.01
	    	? nNegrita("       COTIZACION:"+alltrim(str(xcotdolar,10,4)))
	    	?? Space(63-pcol()),nNegrita("CREDITO EN DOLARES") 
            ? nNegrita("       CAMBIO: $"+(str(xpesdolar,12,2))+" RECIBIDOS = u$s"+(str(xcamdolar,10,2)))
         endif	    
	 	 ? nNegrita("       TOTAL DE U$S RECIBIDOS......... u$s"+(str(aMon[5],10,2)))
	 	 ? nNegrita("       TOTAL DE U$S ACREDITADOS....... u$s"+(str(aMon[3],10,2)))
      endif
   endif
   if mae_cred->PROPIO=='S' .and. !Empty(aDatos)
      setComp(.t.)
      ? '    EL IMPORTE PAGADO EN ESTE RECIBO, CORRESPONDE AL CREDITO DE REFE-'
      ? '    RENCIA, QUE FUERA CEDIDO A FAVOR DE FACIL S.A. POR FAMA S.R.L.'
      setComp(.f.)
   else
      if pa<>0
         setComp(.t.)
         ? '    EL PUNTAJE ACUMULADO PODRA SER CANJEADO POR UNO DE LOS PREMIOS'
         ? '    DETALLADOS EN EL CATALOGO. SU PUNTAJE ACUMULADO ES DE: '+alltrim(str(pa,10))+"."
         setComp(.f.)
      endif
   endif
   if len(aTeams)>0
      SetComp(.t.)
      sx:= ""
      sss:= "Equipos obtenidos: "
      for na:= 1 to len(aTeams)
	 do case 
	 case aTeams[na,2]==1
	    sx:= "1ero "+alltrim(aTeams[na,3])+", "
	 case aTeams[na,2]==2
	    sx:= "2do "+alltrim(aTeams[na,3])+", "
	 case aTeams[na,2]==3
	    sx:= "3ro "+alltrim(aTeams[na,3])+", "
	 case aTeams[na,2]==4
	    sx:= "4to "+alltrim(aTeams[na,3])+", "
	 otherwise
	    sx:= alltrim(str(aTeams[na,2]))+" "+alltrim(aTeams[na,3])
	 endcase
	 if len(sss)+len(sx)<=75
	    sss+= sx
	 else
	    ? sss
	    sss:= sx
	 endif
      endfor
      sss:= left(sss,len(sss)-2)+"."
      ? sss
      SetComp(.f.)
   endif
   if benpun<>0
      ? "    Devolucion por BENEFICIO PUNTUALIDAD  $",alltrim(Str(benpun,10,2))
   endif
   if xtotseg>0
      setcomp(.t.)
      for ssi:= 5 to len(sSeguro)
         ? "   ",sSeguro[ssi]
      endfor
      setcomp(.f.)
   endif
   if xsegurook
      setcomp(.t.)
      do case
      case !empty(xCod) .and. !empty(xTarj)
         ? "    SE DA POR CANCELADO EL CREDITO "+alltrim(xCod)+"-"+alltrim(str(xCred))+" Y TARJETA "+xtarj
	 ? "    POR PRESENTAR PARTIDA DE DEFUNCION Y TENER SEGURO DE VIDA"
      case empty(xCod) .and. !empty(xTarj)
         ? "    SE DA POR CANCELADO LA TARJETA "+xtarj
	 ? "    POR PRESENTAR PARTIDA DE DEFUNCION Y TENER SEGURO DE VIDA"
      case !empty(xCod) .and. empty(xTarj)
         ? "    SE DA POR CANCELADO EL CREDITO "+alltrim(xCod)+"-"+alltrim(str(xCred))
	 ? "    POR PRESENTAR PARTIDA DE DEFUNCION Y TENER SEGURO DE VIDA"
      endcase
      setcomp(.f.)
   endif
   Eject
endFor
EndPrint(num_rec,,,"MPTRAY")
if val(__GESUC)==1
   //PrnSemaforo("RECB1","VERDE")
Else
   //PrnSemaforo("RECB2","VERDE")
endif

if if_conectada()
    recibofiscal(num_rec,0,nil)
endif
if fe_conectada()
    recibofe(num_rec,0,nil,xformapago) //forma vieja
	close data
	if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
		// recibo de credito
		__recibo:= cta_cte->recibo
		__fecha := cta_cte->FecMov
		__dni := cta_Cte->codigo
		print_recibo(__recibo,__fecha,__dni)
	else
		Error(num_rec,"Error en archivo cta cte")
	endif  
endif

Return nil

Function saldoseguro(c,xrecibo,xcobrado)
local rta:= 0
local rn:= cta_cte->(recno())
local or:= cta_cte->(indexord())
xcobrado:= 0
if mae_cred->seguro>0 .and. c<mae_cred->cuotas .and. mae_cred->cuotadeu>0
   rta:= mae_cred->seguro
   cta_cte->(dbsetorder(1))
   if cta_cte->(dbseek(mae_cred->(codop+str(nrocred))+str(c,2),.f.))
      while cta_cte->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred .and. cuota==c)
         if alltrim(cta_cte->userid)=="SEG" .and. cta_cte->codint==2
            rta-= cta_cte->haber
			if xrecibo<>nil
				if cta_cte->recibo==xrecibo
					xcobrado+= cta_cte->haber
				endif
			endif
	     endif
         cta_cte->(dbskip())
      enddo
   endif   
   cta_cte->(dbsetorder(or))
   cta_cte->(dbgoto(rn))
endif
return round(rta,2)

Function PrintRecIMP(num_rec,fecrec,xtarj,dDni,dImpAnt,dNroCup,dPorAnt,xctas,xImpCuota)

local r1:= r2:= r3:= ''
local d1:= d2:= d3:= ''
local b1:= b2:= b3:= ''
local xp:= .f.
local xb:= .f.
local xd:= .f.

   aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb}

   xP:= aMon[4] <> 0
   xD:= aMon[5] <> 0
   xB:= aMon[6]+aMon[9] <> 0
   GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
   GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
   GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')

   if val(__GESUC)==1
      //PrnSemaforo("RECB1","ROJO")
      StartPrint(pRecibos,0)
   else
      //PrnSemaforo("RECB2","ROJO")
      StartPrint(pRecibos,0)
   endif
   SetPageL(51)
   copi:= 1
   For III:= 1 to copi
      ?
      ? Space(50),fecRec,'N§:'+num_rec
      ?
      ?
      ?
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
      do case
      case xP .and. xD .and. xB
         ? Space(9),r1
         ? "     mas",d1
         ? "     mas",b1
      case xP .and. xD
         ? Space(9),r1
         ? "     mas",d1
      case xP .and. xB
         ? Space(9),r1
         ? "     mas",b1
      case xD .and. xB
         ? Space(9),d1
         ? "     mas",b1
      case xP
         ? Space(9),r1
         ? Space(2),r2
      case xD
         ? Space(9),d1
         ? Space(2),d2
      case xB
         ? Space(9),b1
         ? Space(2),b2
      endcase
      ? Space(30),xtarj
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      bcecor:= 0
      bdifcambio:= 0
      xdifcambio:= 0
      benpun:=0
      benpun:= aMon[1]
      ? "       ",Str(num_de_tira,10)
      ?? Space(61-pcol())
      ?? " $ "+Str(aMon[4],10,2)
      if aMon[5]<>0
         ? Space(43),"               U$D",Str(aMon[5],10,2)
      else
         ?
      endif
      if aMon[6]+aMon[9]<>0
         ? Space(43),"               BON",Str(aMon[6]+aMon[9],10,2)
      endif
      if dPorAnt==100
         ? "      PAGO DE IMPUESTOS Y SERVICIOS CUPON N§:",dNroCup
      else
         ? "      ANTICIPO DE IMPUESTOS Y SERVICIOS CUPON N§:",dNroCup
         ? "      SALDO EN:",str(xctas,2),"CUOTAS DE $",Str(xImpCuota,10,2),"= $",Str(xImpCuota*xctas,10,2)
      endif
      Eject
   endFor
   EndPrint()
   if val(__GESUC)==1
      //PrnSemaforo("RECB1","VERDE")
   Else
      //PrnSemaforo("RECB2","VERDE")
   endif
Return nil


Function GetMoneda(nr,fr)
local rta:= 0
benpun:= 0
tp:= 0
td:= 0
tb:= 0
fpp:= 0
fpd:= 0
fpb:= 0
fpbn:= 0
tbolso:= 0
rec_fac->(dbsetorder(1))
rec_Fac->(dbSeek(dtos(fr)+nr))
While rec_fac->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   tp+= rec_fac->totp
   td+= rec_fac->totd
   tb+= rec_fac->totb
   fpp+= rec_fac->pesos
   fpd+= rec_fac->dolar
   fpb+= rec_fac->bonos
   fpbn+= rec_fac->lecop
   tbolso+= rec_fac->bolso
   benpun+= rec_fac->benef
   rec_fac->(dbSkip())
EndDo
rec_dol->(dbSetOrder(1))
rec_dol->(dbSeek(dtos(fr)+nr))
While rec_dol->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   tp+= rec_dol->totp
   td+= rec_dol->totd
   tb+= rec_dol->totb
   fpp+= rec_dol->pesos
   fpd+= rec_dol->dolar
   fpb+= rec_dol->bonos
   fpbn+= rec_dol->lecop
   rec_dol->(dbSkip())
EndDo
Return {benpun,tp,td,fpp,fpd,fpb,tbolso,tb,fpbn}
 //         1   2 3   4    5 6    7      8   9

Function GetCecor(nr,fr,dc,bdc,bce,benpun)
local rta:= 0
benpun:= 0
bdc:= 0
bce:= 0
dc:= 0
rec_Fac->(dbSeek(dtos(fr)+nr))
While rec_fac->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   bce+= rec_fac->cecorb
   rta+= rec_fac->cecor
   dc+= rec_fac->difmoneda
   bdc+= rec_fac->difmonedab
   benpun+= rec_fac->benef
   rec_fac->(dbSkip())
EndDo
Return rta

***********************************
Function PrintMRecibo(num_rec)
local x,rr,sc
local xcred:= 0,xcod:= '   ',fecRec:= ctod('')
local r1:= r2:= r3:= '',tAbona:= 0,xmoneda:= 'Pesos ',tDescu:= 0
local xCredMin:= 0,xvtocta
if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
   // recibo de credito
   xCredMin:= 0
   tAbona:= 0
   tDescu:= 0
   fecRec:= cta_cte->FecMov
   xcred:= cta_cte->nrocred
   xcod:= cta_cte->codop
   xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda!=2,'Pesos ','Dolares ')},1,.f.))
   if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
      error("Error en indices (mae_cred)")
      Return nil
   endif
   xvtocta:=VencimCuot(cta_cte->cuota) //vencimiento de cuota
   aCrediCob:= {}
   cta_cte->(ordSetFocus(3))
   While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
      xCred:= cta_Cte->nrocred
      aposi:= aScan(aCrediCob,xCred)
      if aposi==0
         aAdd(aCrediCob,xCred)
      endif
      do case
      case cta_cte->codint==2
         tAbona+= cta_cte->haber
      EndCase
      cta_cte->(dbSkip())
   EndDo
   cta_cte->(ordSetFocus(1))
   impuPago->(ordSetFocus(2))
   ImpuPago->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,2,.f.))
   While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==myDate())
      tDescu+= ImpuPago->Descuentos  //Descuentos
      ImpuPago->(dbSkip())
   EndDo
   impuPago->(ordSetFocus(1))
Else
   Return
EndIf

aCrediCob:= aSort(aCrediCob,{|x,y| x>y})

strcredi1:= ""
strcredi2:= ""
xcredMin:= aCrediCob[1]
for aposi:= 2 to len(aCredicob)
   if aCrediCob[aposi-1]!=aCrediCob[aposi]-1
      if len(strcredi1)<50
         strcredi1+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
      else
         strcredi2+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
      endif
      xcredmin:= aCrediCob[aposi]
   endif
endFor
if len(strcredi1)<50
   strcredi1+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[len(aCrediCob)]))+") "
else
   strcredi2+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
endif

tAbona:= Round(tAbona,2)

GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

if val(__GESUC)==1
   //Captura("RECB1","2")
   //StartPrint("LPT2",0)
   StartPrint(pRecibos,0)
else
   //Captura("RECB2","2")
   //StartPrint("LPT2",0) //CAMBIADO POR LPT1
   StartPrint(pRecibos,0)
endif
SetPageL(51)
copi:= 1
For III:= 1 to copi
   ?
   ? Space(50),fecRec,'N§:'+num_rec
   ?
   ?
   ?
   ? Space(12),mae_oper->descrip
   ? Space(9),r1
   ? Space(2),r2
   ?
   ? Space(21),AllTrim(xCod)+'-'+PadR(strCredi1,max(50,len(strCredi1)),"*")
   ? Space(21),Space(len(AllTrim(xCod))+1)+PadR(strCredi2,max(50,len(strCredi2)),"*")
   ? Space(21),"     SEGUN DETALLE ADJUNTO"
   ?
   ? Space(3),'  ',' ',;
     xVtoCta,;
     Str(tAbona-tDescu,8,2),;
     Space(6),;
     Space(6),;
     Str(tDescu,6,2),;
     Space(8),;
     Str(tAbona,7,2),;
     Str(0,10,2)
   ?
   For x:= 2 to 8 // salto hasta el final de las cuotas
      ?
      ?
   EndFor
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   xcecor:= GetCecor(num_rec,fecrec,@xdifcambio,@bdifcambio,@bcecor)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Dif. por Cotizacion: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str(xdifcambio,10,2))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str(bdifcambio,10,2))+") "
      endif
   else
      ?
   endif
   ?? Space(66-pcol())
   ?? Str(tAbona+xDifCambio+bDifCambio,10,2)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Cotizacion Cecor: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str((xcecor - xDifCambio) / xcecor,10,4))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str((bcecor - bDifCambio) / bcecor,10,4))+") "
      endif
   else
      ?
   endif
   /*
   ? Space(55),"CECOR (C)",Str(xCecor,10,2)
   ? Space(55),"CECOR (B)",Str(bCecor,10,2)
   */
   ?
   ?
   if Round(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),2)<0
      ? Space(59),"VTO $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   else
      ? Space(59),"    $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   endif
   Eject
endFor
EndPrint()
//EndCap("2")
Return nil

Function ImpAbog()
   local xAbo:= 0,scr:= saveScreen()
   local _numrec
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   tAnticipo:= 0
   nRecu(5,5,10,70,"REIMPRIMIR RECIBO DE ABOGADOS")
   @ 8,6 Say "Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid AyuAbogado(@xAbo)
   Read
   if lastkey()!=27
      _numrec:= actRecurso(if(val(__GESUC)==4,65,34))
      //cambiar
      impupago->(dbSetOrder(2))
      while impupago->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         impupago->(nrLock())
         replace impupago->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         impupago->(ndbunlock())
         impupago->(dbCommit())
      endDo
      impupago->(dbSetOrder(1))
      cta_Cte->(dbSetOrder(3))
      while cta_Cte->(dbSeek('B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         cta_Cte->(nrLock())
         replace cta_Cte->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         cta_Cte->(ndbunlock())
         cta_Cte->(dbCommit())
      endDo
      cta_Cte->(dbSetOrder(1))
      morapag->(dbSetOrder(3))
      while morapag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         morapag->(nrLock())
         replace morapag->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         morapag->(ndbunlock())
         morapag->(dbCommit())
      endDo
      morapag->(dbSetOrder(1))
      moracpag->(dbSetOrder(3))
      while moracpag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         moracpag->(nrLock())
         replace moracpag->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         moracpag->(ndbunlock())
         moracpag->(dbCommit())
      endDo
      moracpag->(dbSetOrder(1))
      rec_fac->(dbSetOrder(1))
      while rec_fac->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         rec_fac->(nrLock())
         replace rec_fac->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         rec_fac->(ndbunlock())
         rec_fac->(dbCommit())
      endDo
      rec_fac->(dbSetOrder(1))
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         promesas->(nrLock())
         replace promesas->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))
      ventas->(dbSetOrder(1))
      while ventas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         ventas->(nrLock())
         replace ventas->factura with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         ventas->(ndbunlock())
         ventas->(dbCommit())
      endDo

      xrecendolar:= .t.
      num_de_tira:= 0
      PrintRecJud('B'+__LSUC+'-'+AllTrim(Str(_numrec)))

   endif


   Restore Screen From Scr

   Return


********************************************************************

Function PrintRecJud(num_rec,xMarti,rechono,rabo,xcyo)
local x,rr,sc,aDatos:= {},xAbo:= 0,aDatos2:= {}
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod(''),tPunit:= tGastos:= tDescu:= tInteres:= 0
local r1:= r2:= r3:= '',xTarj:= '',tAbona:= 0,gastosTarj:= 0,xmoneda:= 'Pesos ',xmon:= " $ "
local d1:= d2:= d3:= ''
local b1:= b2:= b3:= ''
local bn1:= bn2:= bn3:= ''
xP:= .f.
xB:= .f.
xBN:= .f.
xD:= .f.
ifNil(@xcyo,.f.)
ifNil(@xMarti,"N")
ifNil(@rechono,0)
if ImpuPago->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,2,.f.))
   // recibo de credito
   fecRec:= myDate()
   ImpuPago->(dbSetOrder(2))
   While ImpuPago->(!Eof() .and. Fecha==myDate() .and. AllTrim(Recibo)==AllTrim(num_Rec))
      ImpuPago->(aAdd(aDatos,{CodOp,NroCred,Capital,Interes,Punitorios,GastosRec,Descuentos}))
      pos:= len(aDatos)
      CAJ_Cred->(cmpReturn(aDatos[pos,1]+STR(aDatos[pos,2],10),,1,.f.))
      mae_cred->(cmpReturn(impupago->(codop+str(nrocred)),,3,.f.))
      aFec:= {Caj_Cred->Fecha,Caj_Cred->Fec1,Caj_Cred->Fec2,Caj_Cred->Fec3,Caj_Cred->Fec4,Caj_Cred->Cancela}
      aFec:= aSort(aFec)
      xFec:= ctod('')
      For ii:= 1 to len(aFec)
         xFec:= aFec[ii]
         if !empty(aFec[ii])
            exit
         endif
      endFor
      tAbona+=   ImpuPago->(Capital+Interes+Punitorios+GastosRec-Descuentos)
      tPunit+=   ImpuPago->Punitorios
      tGastos+=  ImpuPago->GastosRec
      tDescu+=   ImpuPago->Descuentos
      // falta ver si no entro en libro iva normal
      if fstDay(VencimCuot(ImpuPago->Cuota))+13 > xFec
         tInteres+= ImpuPago->Interes
      endif
      ImpuPago->(dbSkip())
   EndDo
   ImpuPago->(dbSetOrder(1))
   aDatos:= aSort(aDatos,,,{|x,y| x[1]+str(x[2],10) < y[1]+str(y[2],10)})
   aDatos2:= {}
   For I:= 1 To Len(aDatos)
      pos:= aScan(aDatos2,{|x| x[1]+str(x[2],10) == aDatos[i,1]+Str(aDatos[i,2],10)})
      if pos==0
         aAdd(aDatos2,{aDatos[i,1],aDatos[i,2],aDatos[i,3],aDatos[i,4],aDatos[i,5],aDatos[i,6],aDatos[i,7]})
      else
         aDatos2[Pos,3]+= aDatos[i,3]
         aDatos2[Pos,4]+= aDatos[i,4]
         aDatos2[Pos,5]+= aDatos[i,5]
         aDatos2[Pos,6]+= aDatos[i,6]
         aDatos2[Pos,7]+= aDatos[i,7]
      endif
   EndFor
   CAJ_Cred->(cmpReturn(aDatos2[1,1]+STR(aDatos2[1,2],10),,1,.f.))

   xmorator:= (morapag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. ;
              moracpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. ;
              moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)));
              .and. str(Caj_Cred->Abogado,1)$"045"
	      
   if xmorator
      if str(caj_cred->abogado,1)$"04" .and. !empty(caj_cred->cancela)
         //pasar a abogado 5
	 	paseabog(,caj_cred->codop,caj_cred->nrocred,caj_cred->abogado,5,fecrec)
	 	caj_cred->(nrlock())
        caj_cred->abogado:= 5
	 	caj_cred->(dbunlock())
	 	caj_cred->(dbcommit())
      endif   
   endif

   aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb}

   if Caj_cred->Abogado>0 .and. !str(Caj_Cred->Abogado,2)$"^ 4^ 5^16^" .and. empty(caj_cred->fec3)
      //recibo de varios creditos
      //abogado validar contra el primer credito
      xAbo:= Caj_Cred->Abogado
      //14/12/2026 la moneda sale del primer credito, igual que en activos
      //(antes xcod quedaba vacio y un credito en dolares se imprimia como pesos)
      xcod:= aDatos2[1,1]
      if rAbo<>nil
         xAbo:= rAbo
      endif
      if rangos(xAbo,20,40)
         if !empty(caj_cred->cobrojud)
            xAbo:= 0
            mae_cred->(cmpReturn(caj_cred->(codop+str(nrocred)),,3,.f.))
            dDni:= mae_cred->codsolic
         endif
      endif
   else
      Mae_Cred->(cmpReturn(aDatos2[1,1]+STR(aDatos2[1,2],10),,3,.f.))
      dDni:= Mae_Cred->CodSolic
      xcod:= mae_cred->codop
      if !xmorator
         xMoneda:= mae_oper->(cmpReturn(aDatos2[1,1],{|| if(moneda!=2,'Pesos ','Dolares ')},1,.f.))
         xMon:= mae_oper->(cmpReturn(aDatos2[1,1],{|| if(moneda!=2,' $ ','USD')},1,.f.))
         do case
         case mae_oper->moneda==1
            xP:= .t.
         case mae_oper->moneda==2
            if concer
               xMoneda:= 'Pesos '
               if aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01
                  xB:= .f.
                  xP:= .f.
                  xD:= .t.
                  xMon:= 'USD '
                  xMoneda:= 'Dolares '
               else
                  xB:= .f.
                  xP:= tabona <> 0
                  xD:= .f.
                  xMon:= ' $  '
               endif
            else
               xB:= .f.
               xP:= .f.
               xD:= .t.
               xMon:= 'USD '
               xMoneda:= 'Dolares '
            endif
         case mae_oper->moneda==3
            xB:= .t.
         endcase
      else
         xP:= .t.
         xB:= .f.
         xD:= .f.
      endif
   endif
   //controlar anticipos
   tAnticipo:= 0
   aAnticipo:= {}
   rec_dol->(dbSetOrder(1))
   if rec_dol->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,1,.f.))
      while rec_dol->(!eof() .and. fecha==myDate() .and. alltrim(recibo)==alltrim(num_rec))
         tAnticipo+= -rec_dol->total
         antpos:= aScan(aAnticipo,{|x| x[1]==rec_dol->codop .and. x[2]==rec_dol->nrocred})
         if antpos==0
            aAdd(aAnticipo,{rec_dol->codop,rec_dol->nrocred,-rec_dol->total})
         else
            aAnticipo[antpos,3]+= -rec_dol->total
         endif
         rec_dol->(dbSkip())
      enddo
   endif
   //sumar anticipos

   tAbona-= tAnticipo

   if !enDolares(xcod)
      if xrecendolar
         GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)
      else
         //aca cambiar
         xP:= aMon[4] <> 0
         xD:= aMon[5] <> 0
         xB:= aMon[6] <> 0
         xBN:= aMon[9] <> 0
         GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
         GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
         GetNumLet(aMon[6],2,65,72,72,'*',@b1,@b2,@b3,'Lecop CBA. ')
         GetNumLet(aMon[9],2,65,72,72,'*',@bn1,@bn2,@bn3,'Lecop NAC. ')
      endif
   else
      xMoneda:= "Dolares "
      GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)
   endif

   //Captura("RECLEG","2")
   //StartPrint("LPT2",0)
   StartPrint(pRecLeg,0)
   SetPageL(51)
   ?
   ?
   ? Space(50),fecRec,'N§:'+num_rec
   ?
   ?
   ?
   ?
   if xAbo==0
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.)),"  Abog. "+alltrim(str(caj_cred->abogado))
   else
      if xcyo
         ? Space(12),"Dra. ADRIANA BLANCO, por cuenta y orden de Dra. DANIELA KAPLAN."
      else
         ? Space(12),abogado->(cmpReturn(xAbo,{|| Str(codigo)+' - '+nombre },1,.f.))
      endif	 
   endif
   if xmorator
      ?? " *M*"
   endif
   if enDolares(xcod)
      ? Space(9),r1
      ? Space(2),r2
   else   
      if xrecendolar
         ? Space(9),r1
         ? Space(2),r2
      else
         xmas:= "        "
         if xP
            ? xmas,r1
            if xD .or. xB .or. xBN
               xmas:= "     mas"
            else
               ? xmas,r2
            endif
         endif
         if xD
            ? xmas,d1
            if xB .or. xBN
               xmas:= "     mas"
            else
               if empty(xmas)
                  ? xmas,d2
               endif
            endif
         endif
         if xB
            ? xmas,b1
            if xBN
               xmas:= "     mas"
            else
               if empty(xmas)
                  ? xmas,b2
               endif
            endif
            xmas:= "     mas"
         endif
         if xBN
            ? xmas,bn1
            if empty(xmas)
               ? xmas,bn2
            endif
         endif
      endif
   endif
   ?
   ? space(30),if(!empty(caj_cred->cancela),"CANCELACION. ","PAGO A CUENTA. ")
   ?
   ?
   SetComp(.t.)
   ? '    ³'
   //
   For I:= 1 To Len(aDatos2)
      antpos:= aScan(aAnticipo,{|x| x[1]==aDatos2[I,1] .and. x[2]==aDatos2[I,2]})
      tanticipo:= 0
      if antpos>0
         tanticipo:= aAnticipo[antpos,3]
      endif
      ?? aDatos2[I,1],Str(aDatos2[I,2],10),'->',Str(aDatos2[I,3]+aDatos2[I,4]+aDatos2[I,5]+aDatos2[I,6]-aDatos2[I,7]-tAnticipo,10,2)+'³'
      Mae_Cred->(cmpReturn(aDatos2[I,1]+STR(aDatos2[I,2],10),,3,.f.))
      CAJ_Cred->(cmpReturn(aDatos2[I,1]+STR(aDatos2[I,2],10),,1,.f.))
      dDni:= Mae_Cred->CodSolic
      ?? mae_cli->(cmpReturn(dDni,{|| left(nombre,10) },1,.f.)),if(!empty(caj_cred->cancela),"³CANC. ","³A.CTA ")
      if i%2==0
         ? '    ³'
      endif
      tanticipo:= 0
   EndFor
   SetComp(.f.)
   //
   if xMarti=="S"
      ? "ESTE IMPORTE ABONADO NO INCLUYE GASTOS NI HONORARIOS"
      ? "DEL ABOGADO NI DEL MARTILLERO"
   endif
   if enDolares(xcod)
      ? space(13),"Valores expresados en dolares."
   endif      
   if xrecendolar
      if xAbo==0 .and. mae_oper->moneda==2 .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)
         rec_pen->(ndbappend())
         rec_pen->fecha:= myDate()
         rec_pen->recibo:= num_rec
         rec_pen->(dbunlock())
         setcomp(.t.)
         ? 'RECIBO A CUENTA DEUDA EN DOLARES'
         setcomp(.f.)
      endif
   endif
   if enDolares(xcod)
         xcamdolar:= round(aMon[3]-aMon[5],2)
	 	 xcotdolar:= coti->vd
         //14/12/2026 cotizacion grabada en el recibo y pesos cobrados de verdad
         //(los pesos recibidos menos la parte que ya era en pesos)
         if rec_fac->(cmpReturn(dtos(fecRec)+num_rec,,1,.f.)) .and. rec_fac->cotiza>0
            xcotdolar:= rec_fac->cotiza
         endif
         xpesdolar:= round(aMon[4]-aMon[2],2)
         if xpesdolar<=0
            xpesdolar:= round(xcamdolar*xcotdolar,2)
         endif
         if xcamdolar>0.01
	    	? nNegrita("       COTIZACION:"+alltrim(str(xcotdolar,10,4)))
	    	?? Space(63-pcol()),nNegrita("CREDITO EN DOLARES") 
            ? nNegrita("       CAMBIO: $"+(str(xpesdolar,12,2))+" RECIBIDOS = u$s"+(str(xcamdolar,10,2)))
         endif	    
	 ? nNegrita("       TOTAL DE U$S RECIBIDOS......... u$s"+(str(aMon[5],10,2)))
	 ? nNegrita("       TOTAL DE U$S ACREDITADOS....... u$s"+(str(aMon[3],10,2)))
   endif

   While prow()<36
      ?
   EndDo
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   ?
   if xrecendolar .and. !enDolares(xcod)
      ? Space(32),space(10),Space(18),Str(tAbona,10,2)
      if xAbo==0 .and. mae_oper->moneda==2 .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)
         ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
         ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
         ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
         ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DA¥OS  Y")
         ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
         ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
      endif
   else
      ? Space(32),space(10),space(14)," $ "+Str(aMon[4],10,2)
      if aMon[5]<>0
         ? Space(32),space(10),space(14),"U$D"+Str(aMon[5],10,2)
      else
         ?
      endif
      if aMon[6]<>0
         ? Space(32),space(10),space(14),"B.P"+Str(aMon[6],10,2)
      endif
      if aMon[9]<>0
         ? Space(32),space(10),space(14),"B.N"+Str(aMon[9],10,2)
      endif
   endif
   ?
   if rechono>0
      ?
      ? "RECIBO DE HONORARIOS N§",Str(rechono,10)
   else
      ?
      ?
   endif
   ? "       ",Str(num_de_tira,10)
   if aMon[7]>0
      ? Space(43),"           Bolso $",Str(aMon[7],10,2)
      ? Space(43),"                  ",Str(tAbona+aMon[7],10,2)
   else
      ?
      ?
   endif
   Eject
   EndPrint(,,,"MPTRAY")
   //EndCap("2")
EndIf
Return nil


Function ImputaPagos(xRecibo,xJud,xCuotaDesde,xFecha,rt)
Local auxtotal:= 0
			//cap,int,pun gas desc otro
			//1     2   3   4    5    6
local aRta:= {0  ,  0,  0,  0,   0,   0}
ifnil(@xfecha,myDate())
rec_fac->(dbsetorder(1))
if xJud
	//Legales
	capiant:= inteant:= puniant:= gastosant:= descuAnt:= 0
	pagosDev:= gastosDev:= punitDev:= descuDev:= 0
	aCapi:= {}
	aInte:= {}
	aPagos:= {}
	aGastos:= {}
	aPunit:= {}
	aDescu:= {}
	For i:= 1 to mae_cred->cuotas
		aAdd(aCapi,{0,0,0})
		aAdd(aInte,{0,0,0})
		aAdd(aPagos,{0,0,0})
		aAdd(aGastos,{0,0,0})
		aAdd(aPunit,{0,0,0})
		aAdd(aDescu,{0,0,0})
	EndFor
	cta_cte->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(1,2),,1,.t.))
	cta_cte->(ordSetFocus(1))
	While cta_cte->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
		xok:= .f.
		do case
		case cta_cte->fecalt<xfecha
			xok:= .t.
		case cta_cte->fecalt>xfecha
			xok:= .f.
		otherwise
			if rt<>nil
				if aScan(rt,cta_cte->(recno()))>0
					xok:= .t.
				endif
			else
				nrec:= val(substr(cta_cte->recibo,4))
				if nrec<=val(substr(xrecibo,4))
					xok:= .t.
				endif
			endif
		endcase
		if xok
			if cta_cte->codint==2
				pagosDev+= cta_cte->(Haber-Debe)
				aPagos[cta_cte->Cuota,1]+= Round(cta_cte->(Haber-Debe),2)
			endif
			if cta_cte->codint==5
				gastosDev+= cta_cte->(Debe-Haber)
				aGastos[cta_cte->Cuota,1]+= Round(cta_cte->(Debe-Haber),2)
			endif
			if cta_cte->codint==3 .or. (cta_cte->codint==6 .and. cta_cte->Debe>0)
				punitDev+= cta_cte->(Debe-Haber)
				aPunit[cta_cte->Cuota,1]+= Round(cta_cte->(Debe-Haber),2)
			endif
			if cta_cte->codint==4 .or. (cta_cte->codint==6 .and. cta_cte->Haber>0)
				DescuDev+= cta_cte->(Haber-Debe)
				aDescu[cta_cte->Cuota,1]+= Round(cta_cte->(Haber-Debe),2)
			endif
		endif
		cta_cte->(dbSkip())
	EndDo
	if mae_cred->coddev>0
		do case
		case mae_cred->coddev==1
			xctatope:= 2
		case mae_cred->coddev==2
			xctatope:= 3
		case mae_cred->coddev==3
			xctatope:= 4
		case mae_cred->coddev==4
			xctatope:= 7
		endcase
		For pos:= 1 to xctatope
			aCapi[pos,1]:= round(mae_cred->impCuota,2)
			aInte[pos,1]:= 0
		endFor
		xcapiaux:= round(mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope)),2)
		For pos:= xctatope+1 to mae_cred->cuotas
			aCapi[pos,1]:= round(xcapiaux,2)
			aInte[pos,1]:= round(mae_cred->(impCuota-xcapiaux),2)
		endFor
		_redondeo:= round(xcapiaux*(mae_cred->cuotas-xctatope)-mae_cred->(capital-(impcuota*xctatope)),2)
		aCapi[mae_cred->cuotas,1]-= _redondeo
		aInte[mae_cred->cuotas,1]+= _redondeo
	else
		For pos:= 1 to mae_cred->cuotas
			aCapi[pos,1]:= round(mae_cred->(capital/cuotas),2)
			aInte[pos,1]:= round(mae_cred->(impCuota-(capital/cuotas)),2)
		endFor
	endif
	ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(1,2),,1,.t.))
	ImpuPago->(ordSetFocus(1))
	while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
		xok:= .f.
		do case
		case impupago->fecha<xfecha
			xok:= .t.
		case impupago->fecha>xfecha
			xok:= .f.
		otherwise
			nrec:= val(substr(impupago->recibo,4))
			if nrec<=val(substr(xrecibo,4))
				xok:= .t.
			endif
		endcase
		if xok
			capiant+=   ImpuPago->capital
			inteant+=   ImpuPago->interes
			puniAnt+=   ImpuPago->punitorios
			gastosAnt+= ImpuPago->gastosRec
			descuAnt+=  ImpuPago->descuentos
			aCapi[ImpuPago->Cuota,2]+= Round(ImpuPago->Capital,2)
			aInte[ImpuPago->Cuota,2]+= Round(ImpuPago->Interes,2)
			aGastos[ImpuPago->Cuota,2]+= Round(ImpuPago->GastosRec,2)
			aPunit[ImpuPago->Cuota,2]+= Round(ImpuPago->Punitorios,2)
			aDescu[ImpuPago->Cuota,2]+= Round(ImpuPago->Descuentos,2)
		endif
		ImpuPago->(dbSkip())
	EndDo
	pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
	capiCta:= round(mae_cred->capital-CapiAnt,2)
	inteCta:= round(mae_cred->((impCuota*cuotas)-capital)-InteAnt,2)
	GastosCta:= Round(GastosDev-GastosAnt,2)
	DescuCta:= Round(DescuDev-DescuAnt,2)
	PunitCta:= Round(PunitDev-PuniAnt,2)
	xPunit:= 0
	xDescu:= 0
	xGastos:= 0
	xInte:= 0
	xCapi:= 0
	//////////
	if DescuCta>0
		While .t.
			//tengo que imputar los descuentos a ...
			if PunitCta>0
				// ... punitorios
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aPunit[I,1]-aPunit[I,2],2))>=0.01
						if DescuCta>Round(aPunit[I,1]-aPunit[I,2],2)
							aPunit[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
							aDescu[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
							DescuCta-= Round(aPunit[I,1]-aPunit[I,2],2)
							PunitCta-= Round(aPunit[I,1]-aPunit[I,2],2)
						else
							aPunit[I,3]+= DescuCta
							aDescu[I,3]+= DescuCta
							PunitCta-= DescuCta
							DescuCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			If DescuCta<=0
				Exit
			EndIf
			if GastosCta>0
				// ... gastos
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
						if DescuCta>Round(aGastos[I,1]-aGastos[I,2],2)
							aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
							aDescu[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
							DescuCta-= Round(aGastos[I,1]-aGastos[I,2],2)
							GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
						else
							aGastos[I,3]+= DescuCta
							aDescu[I,3]+= DescuCta
							GastosCta-= DescuCta
							DescuCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			If DescuCta<=0
				Exit
			EndIf
			if InteCta>0
				// ... interes
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aInte[I,1]-aInte[I,2],2))>=0.01
						if DescuCta>Round(aInte[I,1]-aInte[I,2],2)
							aInte[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
							aDescu[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
							DescuCta-= Round(aInte[I,1]-aInte[I,2],2)
							InteCta-= Round(aInte[I,1]-aInte[I,2],2)
						else
							aInte[I,3]+= DescuCta
							aDescu[I,3]+= DescuCta
							InteCta-= DescuCta
							DescuCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			If DescuCta<=0
				Exit
			EndIf
			if CapiCta>0
				// ... capital
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aCapi[I,1]-aCapi[I,2],2))>=0.01
						if DescuCta>Round(aCapi[I,1]-aCapi[I,2],2)
							aCapi[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
							aDescu[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
							DescuCta-= Round(aCapi[I,1]-aCapi[I,2],2)
							CapiCta-= Round(aCapi[I,1]-aCapi[I,2],2)
						else
							aCapi[I,3]+= DescuCta
							aDescu[I,3]+= DescuCta
							CapiCta-= DescuCta
							DescuCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			exit
		enddo
	endif
	/////////
	if PagoCta>0
		While .t.
			if CapiCta>0
				// ... capital
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aCapi[I,1]-aCapi[I,2],2))>=0.01
						if PagoCta>Round(aCapi[I,1]-aCapi[I,2],2)
							aCapi[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
							PagoCta-= Round(aCapi[I,1]-aCapi[I,2],2)
							CapiCta-= Round(aCapi[I,1]-aCapi[I,2],2)
						else
							aCapi[I,3]+= PagoCta
							CapiCta-= PagoCta
							PagoCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			If PagoCta<=0
				Exit
			EndIf
			if InteCta>0
				// ... interes
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aInte[I,1]-aInte[I,2],2))>=0.01
						if PagoCta>Round(aInte[I,1]-aInte[I,2],2)
							aInte[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
							PagoCta-= Round(aInte[I,1]-aInte[I,2],2)
							InteCta-= Round(aInte[I,1]-aInte[I,2],2)
						else
							aInte[I,3]+= PagoCta
							InteCta-= PagoCta
							PagoCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			If PagoCta<=0
				Exit
			EndIf
			if GastosCta>0
				// ... gastos
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
						if PagoCta>Round(aGastos[I,1]-aGastos[I,2],2)
							aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
							PagoCta-= Round(aGastos[I,1]-aGastos[I,2],2)
							GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
						else
							aGastos[I,3]+= PagoCta
							GastosCta-= PagoCta
							PagoCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			If PagoCta<=0
				Exit
			EndIf
			if PunitCta>0
				// ... punitorios
				For I:= 1 to mae_cred->cuotas
					If Abs(Round(aPunit[I,1]-aPunit[I,2],2))>=0.01
						if PagoCta>Round(aPunit[I,1]-aPunit[I,2],2)
							aPunit[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
							PagoCta-= Round(aPunit[I,1]-aPunit[I,2],2)
							PunitCta-= Round(aPunit[I,1]-aPunit[I,2],2)
						else
							aPunit[I,3]+= PagoCta
							PunitCta-= PagoCta
							PagoCta:= 0
							exit
						endif
					EndIf
				EndFor
			endif
			exit
		enddo
	endif
	auxtotal:= 0
	For I:= 1 to mae_cred->cuotas
		If Abs(Round(aPunit[I,3],2))>=0.01 .or. Abs(Round(aGastos[I,3],2))>=0.01;
			.or. Abs(Round(aInte[I,3],2))>=0.01 .or. Abs(Round(aCapi[I,3],2))>=0.01;
			.or. Abs(Round(aDescu[I,3],2))>=0.01
			ImpuPago->(ndbAppend())
			Replace ImpuPago->CODOP      with mae_cred->codOp
			Replace ImpuPago->NROCRED    with mae_cred->nroCred
			Replace ImpuPago->FECHA      with xFecha
			Replace ImpuPago->RECIBO     with xRecibo
			Replace ImpuPago->CUOTA      with I
			Replace ImpuPago->CAPITAL    with aCapi[I,3]
			Replace ImpuPago->INTERES    with aInte[I,3]
			Replace ImpuPago->PUNITORIOS with aPunit[I,3]
			Replace ImpuPago->GASTOSREC  with aGastos[I,3]
			Replace ImpuPago->DESCUENTOS with aDescu[I,3]
			//cap,int,pun gas desc otro
			//1     2   3   4    5    6
			aRta[1]+= Impupago->CAPITAL
			aRta[2]+= Impupago->INTERES
			aRta[3]+= Impupago->PUNITORIOS
			aRta[4]+= Impupago->GASTOSREC
			aRta[5]+= Impupago->DESCUENTOS

			auxtotal+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
			ImpuPago->(ndbunlock())
		EndIf
	EndFor
	/////////////////////////
else
	capiant:= inteant:= puniant:= gastosant:= descuAnt:= 0
	pagosDev:= gastosDev:= punitDev:= descuDev:= 0
	cta_cte->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(xCuotaDesde,2),,1,.f.))
	cta_cte->(ordSetFocus(1))
	While cta_cte->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred .and. Round(cuota,2)==Round(xCuotaDesde,2))
	  xok:= .f.
	  do case
	  case cta_cte->fecalt<xfecha
		 xok:= .t.
	  case cta_cte->fecalt>xfecha
		 xok:= .f.
	  otherwise
		 if rt<>nil
			if aScan(rt,cta_cte->(recno()))>0
			   xok:= .t.
			endif
		 else
			nrec:= val(substr(cta_cte->recibo,4))
			if nrec<=val(substr(xrecibo,4))
			   xok:= .t.
			endif
		 endif
	  endcase
	  if xok
		 if cta_cte->codint==2
			pagosDev+= cta_cte->(Haber-Debe)
		 endif
		 if cta_cte->codint==5
			gastosDev+= cta_cte->(Debe-Haber)
		 endif
		 if cta_cte->codint==3
			punitDev+= cta_cte->(Debe-Haber)
		 endif
		 if cta_cte->codint==4
			DescuDev+= cta_cte->(Haber-Debe)
		 endif
	  endif
	  cta_cte->(dbSkip())
	EndDo
	ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(xCuotaDesde,2),,1,.f.))
	ImpuPago->(ordSetFocus(1))
	while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred .and. Round(cuota,2)==Round(xCuotaDesde,2))
	  xok:= .f.
	  do case
	  case impupago->fecha<xfecha
		 xok:= .t.
	  case impupago->fecha>xfecha
		 xok:= .f.
	  otherwise
		 nrec:= val(substr(impupago->recibo,4))
		 if nrec<=val(substr(xrecibo,4))
			xok:= .t.
		 endif
	  endcase
	  if xok
		 capiant+=   ImpuPago->capital
		 inteant+=   ImpuPago->interes
		 puniAnt+=   ImpuPago->punitorios
		 gastosAnt+= ImpuPago->gastosRec
		 descuAnt+=  ImpuPago->descuentos
	  endif
	  ImpuPago->(dbSkip())
	EndDo
	if mae_cred->coddev>0
	  do case
	  case mae_cred->coddev==1
		 xctatope:= 2
	  case mae_cred->coddev==2
		 xctatope:= 3
	  case mae_cred->coddev==3
		 xctatope:= 4
	  case mae_cred->coddev==4
		 xctatope:= 7
	  endcase
	  pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
	  if xcuotadesde<=xctatope
		 capiCta:= round(mae_cred->impCuota-CapiAnt,2)
		 inteCta:= round(-InteAnt,2)
	  else
		 xcapiaux:= mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope))
		 capiCta:= round(xcapiaux-CapiAnt,2)
		 inteCta:= round(mae_cred->(impCuota-xcapiaux)-InteAnt,2)
	  endif
	else
	  pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
	  capiCta:= round(mae_cred->(capital/cuotas)-CapiAnt,2)
	  inteCta:= round(mae_cred->(impCuota-(capital/cuotas))-InteAnt,2)
	endif
	GastosCta:= Round(GastosDev-GastosAnt,2)
	DescuCta:= Round(DescuDev-DescuAnt,2)
	PunitCta:= Round(PunitDev-PuniAnt,2)
	ImpuPago->(ndbAppend())
	Replace ImpuPago->CODOP   with mae_cred->codOp
	Replace ImpuPago->NROCRED with mae_cred->nroCred
	Replace ImpuPago->FECHA   with xFecha
	Replace ImpuPago->RECIBO  with xRecibo
	Replace ImpuPago->CUOTA   with xCuotaDesde
	While .t.
	  if DescuCta>0
		 if PunitCta>0
			if DescuCta>PunitCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[3]+= PunitCta
				aRta[5]+= PunitCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+PunitCta
				replace ImpuPago->Punitorios with ImpuPago->Punitorios+PunitCta
				DescuCta-= PunitCta
				PunitCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[3]+= DescuCta
				aRta[5]+= DescuCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
				replace ImpuPago->Punitorios with ImpuPago->Punitorios+DescuCta
				PunitCta-= DescuCta
				DescuCta:= 0
				Exit
			endif
		 endif
		 if GastosCta>0
			if DescuCta>GastosCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[4]+= GastosCta
				aRta[5]+= GastosCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+GastosCta
				replace ImpuPago->GastosRec  with ImpuPago->GastosRec+GastosCta
				DescuCta-= GastosCta
				GastosCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[4]+= DescuCta
				aRta[5]+= DescuCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
				replace ImpuPago->GastosRec  with ImpuPago->GastosRec+DescuCta
				GastosCta-= DescuCta
				DescuCta:= 0
				Exit
			endif
		 endif
		 if InteCta>0
			if DescuCta>InteCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[2]+= InteCta
				aRta[5]+= InteCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+InteCta
				replace ImpuPago->Interes    with ImpuPago->Interes+InteCta
				DescuCta-= InteCta
				InteCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[2]+= DescuCta
				aRta[5]+= DescuCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
				replace ImpuPago->Interes    with ImpuPago->Interes+DescuCta
				InteCta-= DescuCta
				DescuCta:= 0
				Exit
			endif
		 endif
		 if CapiCta>0
			if DescuCta>CapiCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[1]+= CapiCta
				aRta[5]+= CapiCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+CapiCta
				replace ImpuPago->Capital    with ImpuPago->Capital+CapiCta
				DescuCta-= CapiCta
				CapiCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[1]+= DescuCta
				aRta[5]+= DescuCta
				replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
				replace ImpuPago->Capital    with ImpuPago->Capital+DescuCta
				CapiCta-= DescuCta
				DescuCta:= 0
				Exit
			endif
		 endif
	  EndIf
	  Exit
	EndDo
	/////////////////////////
	While .t.
	  if PagoCta>0
		 if CapiCta>0
			if PagoCta>CapiCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[1]+= CapiCta
				replace ImpuPago->Capital    with CapiCta+ImpuPago->Capital
				PagoCta-= CapiCta
			   CapiCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[1]+= PagoCta
				replace ImpuPago->Capital    with PagoCta+ImpuPago->Capital
				CapiCta-= PagoCta
				PagoCta:= 0
			   Exit
			endif
		 endif
		 if InteCta>0
			if PagoCta>InteCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[2]+= InteCta
				replace ImpuPago->Interes    with InteCta+ImpuPago->Interes
				PagoCta-= InteCta
				InteCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[2]+= PagoCta
				replace ImpuPago->Interes    with PagoCta+ImpuPago->Interes
				InteCta-= PagoCta
				PagoCta:= 0
				Exit
			endif
		 endif
		 if GastosCta>0
			if PagoCta>GastosCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[4]+= GastosCta
				replace ImpuPago->GastosRec  with GastosCta+ImpuPago->GastosRec
				PagoCta-= GastosCta
				GastosCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[4]+= PagoCta
				replace ImpuPago->GastosRec  with PagoCta+ImpuPago->GastosRec
				GastosCta-= PagoCta
				PagoCta:= 0
				Exit
			endif
		 endif
		 if PunitCta>0
			if PagoCta>PunitCta
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[3]+= PunitCta
				replace ImpuPago->Punitorios with PunitCta+ImpuPago->Punitorios
				PagoCta-= PunitCta
				PunitCta:=0
			else
				//cap,int,pun gas desc otro
				//1     2   3   4    5    6
				aRta[3]+= PagoCta
				replace ImpuPago->Punitorios with PagoCta+ImpuPago->Punitorios
				PunitCta-= PagoCta
				PagoCta:= 0
				Exit
			endif
		 endif
	  EndIf
	  Exit
	EndDo
	/////////////////////////
	ImpuPago->(ndbunlock())
	auxtotal:= impupago->(capital+interes+gastosrec+punitorios-descuentos)
endif
if mae_cred->codop=="RM "
	mae_cred->(addmoviRM(codop,nrocred,round(auxtotal,2),0,"RE:"+alltrim(xrecibo)+" CR:"+alltrim(codop)+"/"+alltrim(str(nrocred)),xrecibo))
endif
Return aRta

Function AyudaCred(cred,cod,modo)
local rta:= .f.,xdni:=0,li,ntxaux,po
if (empty(cred) .and. modo==2) .or. (empty(cod) .and. modo==1)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      xdni:= MAE_CLI->CODIGO
      ca:= select()
      select mae_cred
      po:= indexOrd()
      li:= indexlst()
      ordSetFocus(1)
      cmpReturn(xdni,,1,.f.)
      ntxAux:= left(GetNomDbfAux("tmp",".ntx"),8)
      auxi:= alltrim(str(xdni))
      Index On nroCred To (ntxaux) while codSolic==&auxi.
      close index
      ldbSetIndex(ntxaux)
      ordSetFocus(1)
      if Ayuda2("COD   CREDITO    FECHA   IMP.CUOTA",;
             "CODOP+'³'+STR(NROCRED)+'³'+DTOC(FECALTA)+'³'+STR(IMPCUOTA)",,"MAE_CRED",{{"CREDITO:",1}})
         cred:= NROCRED
         cod:= codOp
      endif
      close index
      fErase(ntxaux+OrdBagExt())
      For n:=1 to len(li)
          ldbSetIndex(li[n])
      endFor
      ordSetFocus(po)
      select (ca)
   endif
else
   if modo==1
      rta:= mae_oper->(cmpreturn(cod,,1,.f.))
   else
      rta:= mae_cred->(cmpreturn(cod+Str(Cred,10),,3,.f.))
   endif
endif
Return rta

Function infLegales(cod,cre)
local scr:= saveScreen(),op,getList:= {},xAbo,xFec,tmonto:= 0,ok:= .t.
local xopc
local xobs
if en_ajc(cod,cre)
   while .t.
      nRecu(10,10,20,70)
      @ 11,11 Say "Proceso     "+dtoc(caj_cred->fecha  ) color nGetColor(6)
      @ 12,11 Say "Ex.Judicial "+dtoc(caj_cred->fec1   ) color nGetColor(6)
      @ 13,11 Say "Judicial    "+dtoc(caj_cred->fec2   ) color nGetColor(6)
      @ 14,11 Say "Incobrable  "+dtoc(caj_cred->fec3   ) color nGetColor(6)
      @ 15,11 Say "Cedido      "+dtoc(caj_cred->fec4   ) color nGetColor(6)
      @ 16,11 Say "Cancelado   "+dtoc(caj_cred->cancela) color nGetColor(6)
      @ 17,11 Say "Abogado     "+abogado->(cmpReturn(caj_Cred->abogado,{|| nombre},1,.f.)) color nGetColor(6)
      op:= Confirm("Selec:",{"Abog","Juicio","Incob","Cedido","Canc","ExtraJ","Cta.Ban."})
      if op==0
         exit
      endif
      if !n_Login()
         exit
      endif
      do case
         case op==1
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // abogado
            xAbo:= caj_cred->abogado
            @ 18,11 Say "Codigo de Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid AyuAbogado(@xAbo)
            Read
            if lastKey()!=27
               if xAbo==2 .and. xAbo!=caj_cred->abogado
                  tmonto:= 3
                  //cambio abogado a nudelman
                  //agregar gasto de 3 $
                  //control
                  ok:= .t.
                  Gastoscr->(dbSetOrder(2))
                  Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
                  While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                     if Gastoscr->codigo==5 //GASTO INFORME NUDELMAN
                        Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha))
                        if !n_Login()
                           ok:= .f.
                           exit
                        endif
                        if !Autorizado("SUPER")
                           Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                           ok:= .f.
                           exit
                        endif
                        exit
                     endif
                     Gastoscr->(dbSkip())
                  EndDo
                  if ok
                     Start_TTS()
                     gastoscr->(ndbAppend())
                     Replace gastoscr->userid with n_UserId()
                     Replace gastoscr->codop with cod
                     Replace gastoscr->nrocred with cre
                     Replace gastoscr->monto with tmonto
                     Replace gastoscr->fecha with myDate()
                     Replace gastoscr->codigo with 5
                     gastoscr->(ndbunlock())
                     gastoscr->(dbCommit())
                     mae_cred->(nRLock())
                     Replace mae_cred->Gastos with mae_cred->Gastos+tMonto
                     mae_cred->(ndbunlock())
                     mae_cred->(dbCommit())
                     End_TTS()
                  endif
               endif
                caj_cred->(nrLock())
	       	    if xAbo!=caj_cred->abogado
            	    if PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,xAbo,myDate())
		                caj_cred->(nrLock())
                		replace caj_cred->abogado with xabo
                		if empty(caj_cred->FecAbog)
                    	    replace caj_cred->fecabog with myDate()
                		endif
            	    endif
	       		endif
                caj_cred->(ndbunlock())
                caj_cred->(dbCommit())
            EndIf
         case op==2
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // juicio
            xFec:= caj_cred->fec2
            @ 18,11 Say "Accion Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec2 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==3
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // incobrable
            xFec:= caj_cred->fec3
            @ 18,11 Say "Incobrable:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec3 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
               //agregar a incob
	       incob->(ndbappend())
               incob->fecha:= mydate()
               incob->hora:= time()
               incob->codop:= caj_cred->codop
               incob->nrocred:= caj_cred->nrocred
               incob->fec3:= xfec
               if empty(xFec)
                  xobs:= space(30)
                  @ 18,11 Say "Sacado de Incobrable por:" color ngetcolor(6) Get xObs Picture "@!"
                  read
                  infabog->(ndbappend())
                  infabog->fecha     := myDate()
                  infabog->dni       := mae_cred->codsolic
                  infabog->codop     := mae_cred->codop
                  infabog->nrocredito:= mae_cred->nroCred
                  infabog->obs1:= "SACADO DE INCOBRABLE POR: "+xobs
                  infabog->(ndbunlock())
                  infabog->(dbCommit())
               else
                  xopc:= confirm("Pase a Incobrable por...",{"Saldo Minimo","Informe"})
                  if xopc<>0
                     infabog->(ndbappend())
                     infabog->fecha     := xFec
                     infabog->dni       := mae_cred->codsolic
                     infabog->codop     := mae_cred->codop
                     infabog->nrocredito:= mae_cred->nroCred
                     if xopc==1
                        infabog->obs1:= "PASE A INCOBRABLE POR SALDO MINIMO"
                        pCartaIncob("C",0)
                     else
                        infabog->obs1:= "PASE A INCOBRABLE POR INFORME"
                     endif
                     infabog->(ndbunlock())
                     infabog->(dbCommit())
                  endif
               endif
            EndIf
         case op==4
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // cedido
            xFec:= caj_cred->fec4
            @ 18,11 Say "Cedido:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec4 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==5
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // cancela
            xFec:= caj_cred->cancela
            @ 18,11 Say "Cancelacion:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->cancela with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==6
            if !Autorizado("ACJUD")  //30/12/96
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // extra judicial
            xFec:= caj_cred->fec1
            @ 18,11 Say "Accion Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec1 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==7
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            xCtaBan:= caj_cred->CtaBan
            @ 18,11 Say "Cta.Banc.:" color ngetcolor(6) Get xCtaBan Picture "@!"
            Read
            if lastKey()!=27 .and. !Empty(xCtaBan)
               caj_cred->(nrLock())
               replace caj_cred->CtaBan with xCtaBan
               if empty(caj_cred->FecBan)
                  replace caj_cred->FecBan with myDate()
               endif
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
      endCase
   endDo
endif
Restore Screen From Scr
Return

******************
Function SaldoCuota(x,f,r,inc)
local xdebe:= xhaber:= 0,xsen:= .f.
if !empty(mae_cred->cancelado)
   return 0
endif
if r==nil
   r:= replicate("z",14) // para que tome todos los recibos
   inc:= .t.
endif
if inc==nil
   inc:= .f.
endif
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if f==nil .or. cta_cte->fecmov<=f
      if alltrim(cta_cte->recibo)==alltrim(r)
         if !inc
            exit
         endif
         xsen:= .t.
      else
         if xsen
            exit
         endif
      endif
      xdebe+=  cta_cte->debe
      xhaber+= cta_cte->haber
   endif
   cta_cte->(dbSkip())
EndDo
Return Round(Mae_cred->impCuota+(xDebe-xHaber),2)

******************
Function Punitorios(x,t,fj)
if !Empty(mae_Cred->cancelado)
   return 0
endif
Return diasPunit(x)*t

******************
Function DiasPunit(x,_codop)
// nota esta forma de calcular los dias de atrazo es una politica de la empresa
local fecUlt,fecven
local f,rd
if mae_cred->propio$NOPROPIO
   f:= feciniact
else
   f:= myDate()
endif
if _codop==nil
   _codop:= mae_oper->CODOP
endif
if CuotaAdeu(x) .and. VencimCuot(x)<f
   fecult:=UltPago(x)
   fecven:= VencimCuot(x)
   if fecult<fecven
      mae_oper->(cmpreturn(_codop,,1,.f.))
      if mae_cred->diavenc2==0
         fecult:= fecven+1
      else
         fecult:= fstDay(fecven)
         if fecult==fstDay(f) .or. alltrim(_codop)$'^J^K^' .or. mae_cred->diavenc2>=17
            fecult:= fecult+mae_cred->diavenc2 // el dia 7 del mes en curso
         endif
      endif
	  rd:= restardias(f,fecult+1)
      Return f-fecult+1-rd //hay que restar los dias de cuarentena
   else
	  rd:= restardias(f,fecult)
      Return f-fecult-rd //hay que restar los dias de cuarentena
   endif
else
   Return 0
endif
return 0

function restardias(hoy,desde) //25 de marzo 2020.... 
return 0
/* 31 marzo 15 horas
local ic:= ctod("19/03/2020") //covid19
local fc:= ctod("31/03/2020") //covid19
local resta:= 0
do case 
case desde<=ic .and. hoy<=ic //caso 2
	resta:= 0
case desde>fc .and. hoy>fc //caso 6
	resta:= 0
case desde<=ic .and. hoy>fc //caso 1
	resta:= fc-ic
case desde<=ic .and. hoy<=fc .and. hoy>ic //caso 3
	resta:= hoy-ic
case desde>ic .and. hoy<=fc .and. hoy>ic //caso 4
	resta:= hoy-desde
case desde>ic .and. hoy>fc .and. desde<=fc //caso 5
	resta:= fc-desde
otherwise
	resta:= 0
endcase
//Error("Restar",str(resta,5))
return resta
*/

******************
Function LMesesPunit(x,f)
local xMeses:= 0
if f==nil
   f:= myDate()
else
   if empty(f)
      f:= myDate()
   endif
endif
if mae_cred->propio$NOPROPIO
   f:= feciniact
endif
x:= fstDay(x)
While x<fstDay(f)
   xMeses++
   x:= IncMonth(x,1)
endDo
Return xMeses

Function CUltPago(x)
local fecult:=ctod('')
histpago->(ordSetFocus(1))
if histpago->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.t.))
   While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. histpago->cuota==x
      if fecult<histpago->fecha
         fecult:= histpago->fecha
      endif
      histpago->(dbSkip())
   EndDo
else
   While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) // .and. histpago->cuota==x
      if fecult<histpago->fecha
         fecult:= histpago->fecha
      endif
      histpago->(dbSkip())
   EndDo
endif
Return fecult


******************
Function UltPago(x,f)
local fecult:=ctod('')
cta_cte->(ordSetFocus(1))
if x==nil
    cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
    While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred))
	if f==nil .or. cta_cte->fecmov<=f
	    if alltrim(cta_cte->userid)<>"SEG" .and. (cta_cte->codint==2 .or. cta_cte->codint==10)
    		if fecult<cta_cte->fecmov
        	    fecult:= cta_Cte->fecmov
    		endif
	    endif
	endif
	cta_cte->(dbSkip())
    EndDo
else
    cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
    While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
	if f==nil .or. cta_cte->fecmov<=f
	    if alltrim(cta_cte->userid)<>"SEG"
    		if fecult<cta_cte->fecmov
        	    fecult:= cta_Cte->fecmov
    		endif
	    endif
	endif
	cta_cte->(dbSkip())
    EndDo
endif
Return fecult

******************
Function totPago(x)
local tpago:= 0
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if cta_cte->codint==2 .or. cta_cte->codint==4
      tpago+= cta_Cte->(haber-debe)
   endif
   cta_cte->(dbSkip())
EndDo
Return tpago


******************
Function GetMora(f)
local rta:= 0
if mae_cred->propio$NOPROPIO
   ifnil(@f,FecIniAct)
else
   ifnil(@f,myDate())
endif
if CuotaAdeu(mae_Cred->Cuotas) .and. VencimCuot(PrimCuotAdeu())<f
   rta:= (year(f)-year(VencimCuot(PrimCuotAdeu())))*12+(month(f)-month(VencimCuot(PrimCuotAdeu())))
   if day(VencimCuot(1))<day(f)
      rta++
   endif
endif
Return int(rta)

****************
/*Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)*/

****************
Function VencimCuot(x)
//local rta:= incmonth(fstday(Mae_Cred->fecvto)+9,x-1) //siempre se saca sobre el dia 10
local rta:= incmonth(Mae_Cred->fecvto,x-1)
/*
if mae_cred->codop=="PPC" .and. rta==ctod("10/04/2016") .and. (mydate()==ctod("14/04/2016"))
   return ctod("14/04/2016")
endif
if mae_cred->codop=="PP " .or. mae_cred->codop=="PPS" .or. mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4"
   //para que no lo afecten los cambios de vencimientos
   return rta
endif
*/
if vtocred->(cmpreturn(myDate(),,2,.f.))
   if rta==vtocred->vtocred .and. !empty(vtocred->nuevto)
	IF !empty(vtocred->excepto)
	    if !"^"+alltrim(mae_cred->codop)+"^"$vtocred->excepto
    		rta:= vtocred->nuevto
    	    endif
	else
    	    rta:= vtocred->nuevto
	endif
   endif
endif
Return rta


****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

****************
Function nPrimCuotAdeu()
Rta:= PrimCuotAdeu()
if Rta>Mae_Cred->Cuotas
   Return Mae_Cred->Cuotas
endif
Return Rta


****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

****************
Function nCalcCred(x,f)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
local rta:= {0,0,0,0,0,0}
local btarj:= {|| !PROPIO$NOPROPIO }
if Mae_cred->(cmpReturn(x,,1,.f.,,btarj))
   mae_cred->(ordSetFocus(1))
   while mae_cred->(!eof() .and. codsolic==x)
      if mae_cred->(Eval(btarj))
         mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
         if Empty(mae_cred->cancelado)
			lcomp:= .t.
            for i:= 1 to mae_Cred->cuotas
               xvto:= vencimCuot(i)
			   lcompx:= .f.
			   if lcomp
					if fstday(xvto)<=fstday(mydate())
						lcompx:= .t.
					else
						if fstday(xvto)<=fstday(f)
							lcompx:= .t.
							lcomp:= .f.
						else
							lcomp:= .f.
						endif
					endif
			   endif
               if lcompx //xvto<myDate() .or. fstDay(xvto)==f
                  punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                  saldoCuot:= SaldoCuota(I)
                  rta[1]+= Round(SaldoCuot*(1+punitAux),2)
                  rta[3]+= Round(SaldoCuot*(1+punitAux),2)
				  if left(mae_cred->codop,2)=="CE"
                     rta[5]+= Round(SaldoCuot*(1+punitAux),2)
                     rta[6]+= Round(SaldoCuot*(1+punitAux),2)
				  endif
               else
                  rta[3]+= SaldoCuota(I)
				  if left(mae_cred->codop,2)=="CE"
                     rta[6]+= SaldoCuota(I)
				  endif
               endif
            endFor
         endif
      endif
      mae_cred->(dbskip())
   enddo
endif
if Mae_cred->(cmpReturn(x,,2,.f.,,btarj))
   mae_cred->(ordSetFocus(2))
   while mae_cred->(!eof() .and. codgara==x)
      if mae_cred->(Eval(btarj))
         if Empty(mae_cred->cancelado)
			lcomp:= .t.
            if mae_Cred->codsolic!=x //para los casos en que el garante es el solic.
               mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
               for i:= 1 to mae_Cred->cuotas
                  xvto:= vencimCuot(i)
					lcompx:= .f.
			   		if lcomp
						if fstday(xvto)<=fstday(mydate())
							lcompx:= .t.
						else
							if fstday(xvto)<=fstday(f)
								lcompx:= .t.
								lcomp:= .f.
							else
								lcomp:= .f.
							endif
						endif
				   endif
               	   if lcompx //xvto<myDate() .or. fstDay(xvto)==f
                     punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                     saldoCuot:= SaldoCuota(I)
                     rta[2]+= Round(SaldoCuot*(1+punitAux),2)
                     rta[4]+= Round(SaldoCuot*(1+punitAux),2)
                  else
                     rta[4]+= SaldoCuota(I)
                  endif
               endFor
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   mae_cred->(ordSetFocus(1))
endif
return rta

****************
Function CalculosCred(x,f)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
local rta:= {0,0,0,0}
local btarj:= {|| !PROPIO$NOPROPIO }
ifnil(@f,myDate())
if Mae_cred->(cmpReturn(x,,1,.f.,,btarj))
   mae_cred->(ordSetFocus(1))
   while mae_cred->(!eof() .and. codsolic==x)
      if mae_cred->(Eval(btarj))
         mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
         if Empty(mae_cred->cancelado)
            for i:= 1 to mae_Cred->cuotas
               if empty(f) .or. fstDay(vencimCuot(i))<=f
                  punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                  saldoCuot:= SaldoCuota(I)
                  rta[1]+= Round(SaldoCuot*(1+punitAux),2)
                  rta[3]+= Round(SaldoCuot*(1+punitAux),2)
               else
                  rta[3]+= SaldoCuota(I)
               endif
            endFor
         endif
      endif
      mae_cred->(dbskip())
   enddo
endif
if Mae_cred->(cmpReturn(x,,2,.f.,,btarj))
   mae_cred->(ordSetFocus(2))
   while mae_cred->(!eof() .and. codgara==x)
      if mae_cred->(Eval(btarj))
         if Empty(mae_cred->cancelado)
            if mae_Cred->codsolic!=x //para los casos en que el garante es el solic.
               mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
               for i:= 1 to mae_Cred->cuotas
                  if empty(f) .or. fstDay(vencimCuot(i))<=f
                     punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                     saldoCuot:= SaldoCuota(I)
                     rta[2]+= Round(SaldoCuot*(1+punitAux),2)
                     rta[4]+= Round(SaldoCuot*(1+punitAux),2)
                  else
                     rta[4]+= SaldoCuota(I)
                  endif
               endFor
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   mae_cred->(ordSetFocus(1))
endif
return rta


****************
Function Cal_Cred(cod,cre)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
/*           +-------------------- saldo del credito
                +------------------ punitorios
                                                    */
local rta:= {0,0}
local condescu:= .f. //ci_desc->(cmpReturn(cod+str(cre,10),,1,.f.)) 07/04/2004
f:= myDate()
if Mae_cred->(cmpReturn(cod+str(cre,10),,3,.f.))
   if mae_cred->propio$NOPROPIO
      f:= feciniact
   endif
   mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
   if empty(mae_Cred->cancelado)
      for i:= 1 to mae_Cred->cuotas
          if !condescu
             punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
             saldoCuot:= SaldoCuota(I)
             rta[1]+= Round(SaldoCuot*(1+punitAux),2)
             rta[2]+= Round(SaldoCuot*(1+punitAux),2)-saldoCuot
          else
             //agregado especial
             punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
             saldoCuot:= SaldoCuota(I)
             xpuni:= Round(SaldoCuot*(punitAux),2)
             yvto:= year(vencimcuot(i))
             do case
             case yvto<=1999
                xpuni:= xpuni-xpuni*0.75
             case yvto==2000
                xpuni:= xpuni-xpuni*0.55
             case yvto==2001
                xpuni:= xpuni-xpuni*0.30
             endcase
             if xpuni>0 .and. saldocuot>0
                xpuni:= round((mae_cred->impcuota+xpuni)-SaldoCuot,2)
             endif
             rta[1]+= Round(SaldoCuot+xpuni,2)
             rta[2]+= xpuni
          endif
      endFor
   endif
endif
return rta

***************************
Function SaldoCre()
local xdebe:= xhaber:= 0,xsen:= .f.
if !empty(mae_cred->cancelado)
   return 0
endif
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred))
   xdebe+=  cta_cte->debe
   xhaber+= cta_cte->haber
   cta_cte->(dbSkip())
EndDo
Return Round(xdebe-xhaber,2)



*************************************
*
* Anulacion de comprobantes
*
Function Anula_Rec()
local dRec:= Space(14),scr:= saveScreen(),rtarj,rcred,fecrec
local pagostarj:= gastostarj:= pagoscred:= gastoscred:= 0
local descucred:= punicred:= 0
local _numrec
local xmotivo:= space(50)
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
    __fiscal:= {}
    __fiscalstr:= ""
    xmotivo:= space(50)
   	Cre:= 0
   	Cod:= Space(3)
   	nRecu(10,10,23,90)
   	@ 10,11 Say "RECIBO B2 o B3 o B4 o B5 -> PARA SALTEAR NUMERACION"
   	@ 11,11 Say "NRO.RECIBO INTERNO:" Color nGetColor(6) Get dRec Picture "@!" valid !empty(dRec)
   	@ 12,10 Get Cod Picture "@!" Valid Cod=="   " .or. ayudaCred(@Cre,@Cod,1)  when left(dRec,5)=="B1-999" .or. allTrim(dRec)=="M1-0" .or. left(dRec,3)$"^B3-^B5-^"
   	@ 12,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) when cod!="   "
   	@ 13,11 Say "Motivo de anulacion:" Get xmotivo Picture "@!" valid !empty(xmotivo)
   	Read
   	if lastkey()==27
      	exit
   	endif
   	auxerror:= .f.
   	if ALLTRIM(DREC)=="B2" .or. ALLTRIM(DREC)=="B3" .or. ALLTRIM(DREC)=="B4" .or. ALLTRIM(DREC)=="B5"
      	If Confirm("Carga Anulado y saltea numeracion?",{"No","Si"})==2
         	Start_TTS()
	 		do case
	 		case ALLTRIM(DREC)=="B2"
            	_numrec:= ActRecurso(8) // tomo numerador de recibos 8-SUC2 34->B3
	 		case ALLTRIM(DREC)=="B3"
	            _numrec:= ActRecurso(34) // tomo numerador de recibos 8-SUC2 34->B3
	 		case ALLTRIM(DREC)=="B4"
	    		_numrec:= ActRecurso(6) // tomo numerador de recibos 8-SUC2 34->B3
	 		case ALLTRIM(DREC)=="B5"
            	_numrec:= ActRecurso(65) // tomo numerador de recibos 8-SUC2 34->B3
         	endcase
         	reci_anu->(ndbAppend())
         	replace reci_anu->RECIBO  with ALLTRIM(DREC)+"-"+AllTrim(Str(_numrec))
         	replace reci_anu->USERID  with n_UserID()
         	replace reci_anu->FECMOV  with myDate()
         	replace reci_anu->FECHA   with myDate()
	 		replace reci_anu->MOTIVO  With xmotivo
         	reci_anu->(ndbunlock())
         	reci_anu->(dbCommit())
         	End_TTS()
      	endif
      	loop
   	endif
   	if empty(cod)
      	if reci_anu->(cmpreturn(dRec,,1,.f.)) .and. allTrim(dRec)!="M1-0"
         	Error("RECIBO YA ANULADO")
         	LOOP
      	endif
   	endif
   	if !rec_Fac->(dbSeek(dtos(myDate())+drec,.f.))
		Error("Recibo no encontrado o recibo no es del dia")
		Loop
   	else
		while rec_fac->(!eof() .and. fecha==mydate() .and. recibo==drec)
	    	if !empty(rec_fac->fiscal)
				if empty(cod) .or. (cod==rec_fac->codop .and. cre==rec_fac->nrocred)
					aAdd(__fiscal,rec_fac->fiscal)
					__fiscalstr+= rec_fac->fiscal+" - "
				endif
	    	endif
	    	rec_fac->(dbskip())
		enddo
   	endif

   	if rec_dol->(cmpreturn(dtos(myDate())+dRec,,1,.f.))
      	rrrrrr:= 0
      	while rec_dol->(!Eof() .and. fecha==myDate() .and. recibo==dRec)
         	if rec_dol->total>0 .and. rec_dol->tomado==0
            	rrrrrr:= rec_dol->(recno())
            	exit
         	endif
         	rec_dol->(dbSkip())
      	enddo
      	if rrrrrr>0
        	@ 13,11 Say "PAGO    -> "+Str(rec_dol->total,10,2)
         	if Confirm("ANULA?",{"SI","NO"})==1
            	Start_TTS()
            	reci_anu->(ndbAppend())
            	replace reci_anu->RECIBO  with DREC
            	replace reci_anu->USERID  with n_UserID()
            	replace reci_anu->TPAGOS  with rec_dol->total
            	replace reci_anu->FECMOV  with rec_dol->fecha
            	replace reci_anu->FECHA   with myDate()
		    	replace reci_anu->MOTIVO  With xmotivo
	            reci_anu->(ndbunlock())
        	    reci_anu->(dbCommit())
            	moracpag->(dbSetOrder(3))
            	moracpag->(dbSeek(dtos(myDate())+dRec,.f.))
            	while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==myDate())
               		if cod=="   " .or. (moracpag->codop==cod .and. moracpag->nrocred==cre)
                  		moracpag->(nRLock())
	                  	moracpag->(dbDelete())
                  		moracpag->(ndbunlock())
                  		moracpag->(dbCommit())
               		endif
               		moracpag->(dbSkip())
            	enddo
            	moracpag->(dbSetOrder(1))
            	rec_dol->(nRLock())
            	rec_dol->(dbDelete())
            	rec_dol->(ndbunlock())
            	rec_dol->(dbCommit())
            	//anular pago de morat
            	End_TTS()
         	endif
         	Loop
      	endif
   	endif
   	rtarj:= cta_tarj->(cmpreturn(dRec,,3,.f.))
   	rcred:= cta_cte->(cmpreturn(dRec,,3,.f.))
   	nnRec:= SubStr(dRec,4)
   	if Left(dRec,2)$"B3B5" .and. Val(nnRec)>0
      	rjtar:= aj_tarj->(cmpReturn(dtos(myDate())+Str(Val(nnRec),10)+str(val(substr(dRec,2,1)),2),,3,.f.))
      	aj_tarj->(dbSetOrder(3))
   	else
      	rjtar:= .f.
   	endif
   	if !(rtarj .or. rcred .or. rjtar)
      	if Confirm("Recibo no registrado",{"Cancela","Carga anulado"})==2
         	Start_TTS()
         	reci_anu->(ndbAppend())
         	replace reci_anu->RECIBO  with DREC
         	replace reci_anu->USERID  with n_UserID()
         	replace reci_anu->FECMOV  with myDate()
         	replace reci_anu->FECHA   with myDate()
	 		replace reci_anu->MOTIVO  With xmotivo
         	reci_anu->(ndbunlock())
         	reci_anu->(dbCommit())
         	End_TTS()
      	endif
      	Loop
   	endif
   	pagostarj:= gastostarj:= pagoscred:= gastoscred:= descuTarj:= 0
   	descucred:= punicred:= 0
   	titu:= 0
   	xcod:= '   '
   	credi:= 0
   	fecrec:= myDate()
   	if rtarj
      	//veo datos de tarjeta
      	aTarj:= {}
      	cta_tarj->(ordSetFocus(3))
      	titu:= cta_tarj->titular
      	while cta_tarj->(!eof() .and. nrorec==drec)
         	if cta_Tarj->fecalt==fecrec
            	do case
               		case cta_tarj->codint==2
                  		pagostarj+= cta_tarj->(haber-debe)
               		case cta_tarj->codint==8
                  		pagostarj+= cta_tarj->(haber-debe)
                  		gastostarj+= cta_tarj->(haber-debe)
               		case cta_tarj->codint==12
                  		descuTarj+= cta_tarj->(haber-debe)
            	endcase
            	xpos:= aScan(aTarj,{|x| x[1]==cta_tarj->titular})  //aca seguir
            	if xpos==0
               		aAdd(aTarj,{cta_tarj->titular,cta_tarj->(recno())})
            	else
               		if aTarj[xpos,2]<cta_tarj->(recno())
                  		aTarj[xpos,2]:= cta_tarj->(recno())
               		endif
            	endif
         	endif
         	cta_tarj->(dbSkip())
      	enddo
      	cta_tarj->(ordSetFocus(1))
      	//controlar si hay movimientos posteriores en la cuenta corriente
      	for xx:= 1 to len(aTarj)
         	cta_tarj->(dbSeek(str(aTarj[xx,1],8),.f.))
         	while cta_tarj->(!eof() .and. titular==aTarj[xx,1])
            	if cta_tarj->(recno())>aTarj[xx,2]
               		Error("Tarjeta: "+str(aTarj[xx,1],8),"con movimientos posteriores","en la cuenta corriente")
               		auxerror:= .t.
               		exit
            	endif
            	cta_tarj->(dbSkip())
         	enddo
      	endfor
      	if auxerror
        	Loop
      	endif
   	endif
   	if rcred
      	//veo datos de credito
      	cta_cte->(ordSetFocus(3))
      	if cod!="   "
        	xcod:= cod
         	credi:= cre
      	else
         	xcod:= cta_cte->codop
         	credi:= cta_cte->nrocred
      	endif
      	//veo si no hay mas recibos sobre el/los creditos
      	aCred:= {}
      	while cta_cte->(!eof() .and. recibo==drec)
         	if cta_cte->fecalt==fecrec .and. (cod=="   " .or. (cta_cte->codop==cod .and. cta_cte->nrocred==cre))
            	do case
               		case cta_cte->codint==2
                  		pagoscred+= cta_cte->(haber-debe)
               		case cta_cte->codint==3
                  		punicred+= cta_cte->(debe-haber)
               		case cta_cte->codint==4
                  		descucred+= cta_cte->(haber-debe)
               		case cta_cte->codint==5
                  		gastoscred+= cta_cte->(debe-haber)
            	endcase
            	xpos:= aScan(aCred,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})  //aca seguir
            	if xpos==0
               		aAdd(aCred,{cta_cte->codop,cta_cte->nrocred,cta_cte->(recno())})
            	else
               		if aCred[xpos,3]<cta_cte->(recno())
                  		aCred[xpos,3]:= cta_cte->(recno())
               		endif
            	endif
         	endif
         	cta_cte->(dbSkip())
      	enddo
      	cta_cte->(ordSetFocus(1))
      	//controlar si hay movimientos posteriores en la cuenta corriente
      	for xx:= 1 to len(aCred)
         	cta_cte->(dbSeek(aCred[xx,1]+str(aCred[xx,2],10),.f.))
         	while cta_cte->(!eof() .and. codop==aCred[xx,1] .and. nrocred==aCred[xx,2])
            	if cta_cte->(recno())>aCred[xx,3]
               		Error("Credito: "+aCred[xx,1]+str(aCred[xx,2],10),"con movimientos posteriores","en la cuenta corriente")
               		auxerror:= .t.
               		exit
            	endif
            	cta_cte->(dbSkip())
         	enddo
      	endfor
      	if auxerror
         	Loop
      	endif
   	endif
   	if rjtar
    	aLTarj:= {}
      	xpagos:= 0
      	xrr:= aj_tarj->(RecNo())
      	While aj_tarj->(!Eof() .and. recibo==val(nnRec) .and. sucursal==val(substr(dRec,2,1)))
         	if aj_tarj->fecmov==myDate()
	    		if aj_tarj->codint==2
               		xpagos+= aj_tarj->haber
	    		endif
            	xpos:= aScan(aLTarj,{|x| x[1]==aj_tarj->titular})  //aca seguir
            	if xpos==0
               		aAdd(aLTarj,{aj_tarj->titular,aj_tarj->(recno())})
            	else
               		if aLTarj[xpos,2]<aj_tarj->(recno())
                  		aLTarj[xpos,2]:= aj_tarj->(recno())
               		endif
            	endif
         	endif
         	aj_tarj->(dbSkip())
      	endDo
      	//controlar si hay movimientos posteriores en la cuenta corriente
      	for xx:= 1 to len(aLTarj)
         	aj_tarj->(dbSetOrder(1))
         	aj_tarj->(dbSeek(str(aLTarj[xx,1],8),.f.))
         	while aj_tarj->(!eof() .and. titular==aLTarj[xx,1])
            	if aj_tarj->(recno())>aLTarj[xx,2]
               		Error("Tarjeta: "+str(aLTarj[xx,1],8),"con movimientos posteriores","en la cuenta corriente")
               		auxerror:= .t.
               		exit
            	endif
            	aj_tarj->(dbSkip())
         	enddo
         	aj_tarj->(dbSetOrder(3))
      	endfor
      	if auxerror
         	Loop
      	endif
      	aj_tarj->(dbGoto(xrr))
      	@ 13,11 Say "PAGO    -> "+Str(xpagos,10,2)
   	else
      	@ 12,11 Say "CREDITO -> "+xcod+'-'+allTrim(str(credi,10))
      	@ 13,11 Say "         PAGO ->"+Str(pagosCred,10,2)
      	@ 14,11 Say "   PUNITORIOS ->"+Str(puniCred,10,2)
      	@ 15,11 Say "   DESCUENTOS ->"+Str(descuCred,10,2)
      	@ 16,11 Say "       GASTOS ->"+Str(gastosCred,10,2)
      	@ 17,11 Say "TARJETA -> " +str(titu,8)
      	@ 18,11 Say "         PAGO ->"+Str(pagosTarj,10,2)
      	@ 19,11 Say "       GASTOS ->"+Str(gastosTarj,10,2)
      	@ 20,11 Say "   DESCUENTOS ->"+Str(descuTarj,10,2)
      	@ 21,11 Say "TOTAL RECIBIDO ------->"+Str(pagosTarj+pagosCred,10,2)
   	endif
   	@ 22,11 Say "Fiscal: "+__fiscalstr
	//bloquear cobranza de xcod credi  
   	if Confirm("ANULA?",{"SI","NO"})==1
      	Start_TTS()
      	//buscar en archivo de eqxdni
      	eqxdni->(dbsetorder(2)) //por recibo
      	if eqxdni->(dbseek(drec,.f.))
         	while eqxdni->(!eof() .and. recibo==drec)
	    		eqxdni->(nrlock())
	    		eqxdni->anulado:= .t.
            	eqxdni->(ndbunlock())
            	eqxdni->(dbCommit())
	    		eqxdni->(dbskip())
	 		enddo
      	endif
      	if rjtar
         	While aj_tarj->(!Eof() .and. recibo==Val(nnRec))
            	if aj_tarj->fecmov==myDate()
               		reci_anu->(ndbAppend())
               		replace reci_anu->RECIBO  with DREC
               		replace reci_anu->USERID  with n_UserID()
               		replace reci_anu->TPAGOS  with aj_tarj->haber
               		replace reci_anu->FECMOV  with aj_tarj->fecmov
               		replace reci_anu->FECHA   with myDate()
               		replace reci_anu->titular with aj_tarj->titular
	       			replace reci_anu->MOTIVO  With xmotivo
               		reci_anu->(ndbunlock())
               		reci_anu->(dbCommit())
               		caj_tarj->(dbSeek(aj_tarj->titular))
               		caj_tarj->(nRLock())
               		replace caj_tarj->cancela with ctod('')
               		caj_tarj->(ndbunlock())
               		caj_tarj->(dbCommit())
               		aj_tarj->(nRLock())
               		aj_tarj->(dbDelete())
               		aj_tarj->(ndbunlock())
               		aj_tarj->(dbCommit())
            	endif
            	aj_tarj->(dbSkip())
         	endDo
         	morapag->(dbSetOrder(3))
         	morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
         	while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
            	morapag->(nRLock())
            	morapag->(dbDelete())
            	morapag->(ndbunlock())
            	morapag->(dbCommit())
            	morapag->(dbSkip())
         	enddo
         	moratpag->(dbSetOrder(3))
         	moratpag->(dbSeek(dtos(fecrec)+dRec,.f.))
         	while moratpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
            	moratpag->(nRLock())
            	moratpag->(dbDelete())
            	moratpag->(ndbunlock())
            	moratpag->(dbCommit())
            	moratpag->(dbSkip())
         	enddo
         	moratpag->(dbSetOrder(1))
      	else
         	reci_anu->(ndbAppend())
         	replace reci_anu->RECIBO  with DREC
         	replace reci_anu->USERID  with n_UserID()
         	replace reci_anu->TPAGOS  with pagostarj
         	replace reci_anu->CPAGOS  with pagoscred
         	replace reci_anu->TGASTOS with gastosTarj
         	replace reci_anu->CGASTOS with gastosCred
         	replace reci_anu->CDESCUE with descuCred
         	replace reci_anu->CPUNITO with punicred
         	replace reci_anu->TDESCUE with descuTarj
         	replace reci_anu->FECMOV  with fecrec
         	replace reci_anu->FECHA   with myDate()
         	replace reci_anu->titular with titu
         	replace reci_anu->codop   with xcod
         	replace reci_anu->nrocred with credi
	 		replace reci_anu->MOTIVO  With xmotivo
         	reci_anu->(ndbunlock())
         	reci_anu->(dbCommit())
	 		ctarm->(dbsetorder(3))
	 		ctarm->(dbseek(drec,.f.))
	 		while ctarm->(!eof() .and. recibo==drec)
	    		ctarm->(nrlock())
	    		ctarm->(dbdelete())
	    		ctarm->(ndbunlock())
	    		ctarm->(dbcommit())
	    		ctarm->(dbskip())
	 		enddo
	 		ctarm->(dbsetorder(1))
         	cta_tarj->(cmpreturn(dRec,,3,.f.))
         	cta_cte->(cmpreturn(dRec,,3,.f.))
         	impupago->(cmpreturn(dtos(fecrec)+dRec,,2,.f.))
         	if rtarj
            	//borro datos de tarjeta
            	if caj_tarj->(dbSeek(titu))
               		caj_tarj->(nRLock())
               		replace caj_tarj->cancela with ctod('')
               		caj_tarj->(ndbunlock())
               		caj_tarj->(dbCommit())
	    		endif
            	cta_tarj->(ordSetFocus(3))
            	while cta_tarj->(!eof() .and. nrorec==drec)
               		if cta_tarj->fecalt==fecrec
                  		cta_tarj->(nRLock())
                  		cta_tarj->(dbDelete())
                  		cta_tarj->(ndbunlock())
                  		cta_tarj->(dbCommit())
               		endif
               		cta_tarj->(dbSkip())
            	enddo
            	cta_tarj->(ordSetFocus(1))
            	imputarj->(dbSetOrder(1))
            	imputarj->(dbSeek(str(titu,8),.f.))
            	while imputarj->(!Eof() .and. titular==titu)
               		if imputarj->RECIBO==dRec
                  		impuTarj->(nRLock())
                  		impuTarj->(dbDelete())
                  		impuTarj->(ndbunlock())
                  		impuTarj->(dbCommit())
               		EndIf
               		imputarj->(dbSkip())
            	EndDo
            	moratpag->(dbSetOrder(3))
            	moratpag->(dbSeek(dtos(fecrec)+dRec,.f.))
            	while moratpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               		moratpag->(nRLock())
               		moratpag->(dbDelete())
               		moratpag->(ndbunlock())
               		moratpag->(dbCommit())
               		moratpag->(dbSkip())
            	enddo
            	moratpag->(dbSetOrder(1))

            	//reconstruyo cartas en liquidacion
            	Liquida->(ordSetFocus(2))
            	liquida->(cmpReturn(str(titu+1,8),,2,.t.))
            	liquida->(dbSkip(-1))
            	xCartas:= 0
            	if liquida->Titular==titu
               		Liquida->(nRLock())
               		Replace Liquida->CarCancel with Liquida->CarCancel-Round(gastosTarj/Param->CartaTarj,0)
               		Liquida->(ndbunlock())
               		Liquida->(dbCommit())
            	endif
         	endif
         	if rcred
            	//borro datos de creditos
            	aCredi:={}
            	aGastosCER:= {}
            	cta_cte->(ordSetFocus(3))
            	while cta_cte->(!eof() .and. recibo==drec)
               		if cta_Cte->fecalt==fecrec .and. (cod=="   " .or. (cta_cte->codop==cod .and. cta_cte->nrocred==cre))
                  		xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
                  		if xposi==0
                     		aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred,0})
                     		xposi:= len(aCredi)
                  		endif
                  		if cta_cte->codint==5
                     		if alltrim(cta_cte->userid)=="CER" .or. alltrim(cta_cte->userid)=="CVS"
                        		aAdd(aGastosCER,{cta_cte->fecalt,cta_Cte->codop,cta_cte->nrocred,cta_cte->(debe-haber),if(alltrim(cta_cte->userid)=="CER",12,21)})
                     		else
                        		if alltrim(cta_cte->userid)<>"QRT" .and. alltrim(cta_cte->userid)<>"TAV" .and. alltrim(cta_cte->userid)<>"SEG"
                           			aCredi[xposi,3]+= cta_cte->(debe-haber)
                        		endif
                     		endif
                  		endif
                  		cta_cte->(nRLock())
                  		cta_cte->(dbDelete())
                  		cta_cte->(ndbunlock())
                  		cta_cte->(dbCommit())
               		endif
               		cta_cte->(dbSkip())
            	enddo
            	cta_cte->(ordSetFocus(1))
            	impupago->(ordSetFocus(2))
            	while impupago->(!eof() .and. recibo==drec .and. fecha==fecrec)
               		if cod=="   " .or. (impupago->codop==cod .and. impupago->nrocred==cre)
                  		impupago->(nRLock())
                  		impupago->(dbDelete())
                  		impupago->(ndbunlock())
                  		impupago->(dbCommit())
               		endif
               		impupago->(dbSkip())
            	enddo
            	impupago->(ordSetFocus(1))
            	arecdol:= {}
            	rec_dol->(dbSetOrder(1))
            	if rec_dol->(cmpreturn(dtos(myDate())+dRec,,1,.f.))
               		while rec_dol->(!Eof() .and. fecha==myDate() .and. recibo==dRec)
	                	if rec_dol->total<0
                     		rec_dol->(nrlock())
                     		rec_dol->(aAdd(arecdol,{fecha2,recibo2,-total}))
                     		rec_dol->(dbDelete())
                  		endif
                  		rec_dol->(dbSkip())
               		enddo
            	endif
            	for rd:= 1 to len(arecdol)
               		rec_dol->(cmpreturn(dtos(aRecDol[rd,1])+aRecDol[rd,2],,1,.f.))
               		while rec_dol->(!Eof() .and. fecha==aRecDol[rd,1] .and. recibo==aRecDol[rd,2])
                  		if rec_dol->total>0
                     		rec_dol->(nrlock())
                     		rec_dol->tomado:= rec_dol->tomado-aRecDol[rd,3]
                     		exit
                  		endif
                  		rec_dol->(dbSkip())
               		enddo
            	endfor
            	gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
            	for gt:= 1 to len(aGastosCER)
               		gastoscr->(dbSeek(dtos(aGastosCER[gt,1])+aGastosCER[gt,2]+str(aGastosCER[gt,3],10),.f.))
               		while gastoscr->(!Eof() .and. fecha==aGastosCER[gt,1] .and. codop==aGastosCER[gt,2] .and. nrocred==aGastosCER[gt,3])
                  		if gastoscr->codigo==aGastosCER[gt,5]
                     		if round(gastoscr->monto,2)==round(aGastosCER[gt,4],2)
                        		gastoscr->(nrlock())
                        		gastoscr->(dbDelete())
                        		exit
                     		endif
                  		endif
                  		gastoscr->(dbSkip())
               		enddo
            	endfor
				//reconstruyo cuotas adeudadas y
				//reconstruyo cartas en credito
				for xposi:= 1 to len(aCredi)
					xcodaux:= aCredi[xposi,1]
					crediaux:= aCredi[xposi,2]
					if mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
						gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
						gastoscr->(dbSeek(dtos(fecrec)+xcodaux+str(crediaux,10),.f.))
						auxigtojud:= 0
						while gastoscr->(!Eof() .and. fecha==fecrec .and. codop==xcodaux .and. nrocred==crediaux)
							if alltrim(gastoscr->recibo)==alltrim(drec) .and.  gastoscr->codigo==10
								gastoscr->(nrlock())
								auxigtojud+= gastoscr->monto
								gastoscr->(dbDelete())
							endif
							gastoscr->(dbSkip())
						enddo
						Mae_Oper->(cmpReturn(xcodaux,,1,.f.))
						mae_cred->(nRLock())
						Replace mae_cred->Gastos with mae_Cred->Gastos+(aCredi[xposi,3]-auxigtojud)
						mae_cred->(ndbunlock())
						mae_Cred->(dbCommit())
						//ver aca
						cuotasAdeuCtrl:= 0
						For I:= 1 To Mae_Cred->Cuotas
							saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
							if abs(saldCuot)>=0.01
								cuotasAdeuCtrl++
							endif
						end for
						mae_cred->(nRLock())
						Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
						mae_cred->(ndbunlock())
						mae_cred->(dbCommit())
					endif
					if en_ajc(xcodaux,CrediAux)
						caj_cred->(nRLock())
						replace caj_cred->cancela with ctod('')
						caj_cred->(ndbunlock())
						caj_cred->(dbCommit())
					endif
				end for
				morapag->(dbSetOrder(3))
				morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
				while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
					if cod=="   " .or. (morapag->codop==cod .and. morapag->nrocred==cre)
						morapag->(nRLock())
						morapag->(dbDelete())
						morapag->(ndbunlock())
						morapag->(dbCommit())
					endif
					morapag->(dbSkip())
				enddo
				moracpag->(dbSetOrder(3))
				moracpag->(dbSeek(dtos(fecrec)+dRec,.f.))
				while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
					if cod=="   " .or. (moracpag->codop==cod .and. moracpag->nrocred==cre)
						moracpag->(nRLock())
						moracpag->(dbDelete())
						moracpag->(ndbunlock())
						moracpag->(dbCommit())
					endif
					moracpag->(dbSkip())
				enddo
				moracpag->(dbSetOrder(1))
         	endif
      	endif
      	puntos->(dbSetOrder(2))
      	puntos->(dbSeek(dtos(fecrec)+drec,.f.))
      	while puntos->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         	puntos->(nrLock())
         	puntos->(dbDelete())
         	puntos->(ndbunlock())
         	puntos->(dbCommit())
         	puntos->(dbSkip())
         	work()
      	enddo
      	puntos->(dbSetOrder(1))
      	mazocli->(dbSetOrder(4))
      	mazocli->(dbSeek(dtos(fecrec)+drec,.f.))
      	while mazocli->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         	mazocli->(nrLock())
         	mazocli->(dbDelete())
         	mazocli->(ndbunlock())
         	mazocli->(dbCommit())
         	mazocli->(dbSkip())
         	work()
      	enddo
      	mazocli->(dbSetOrder(1))
      	//
      	rec_Fac->(dbSeek(dtos(fecrec)+drec,.f.))
      	while rec_fac->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         	if cod=="   " .or. (rec_Fac->codop==cod .and. rec_fac->nrocred==cre)
            	rec_fac->(nrLock())
				if rec_fac->id1<>0
					transval->(dbSetOrder(1))
					if transval->(dbSeek(DTOS(rec_fac->fecha)+STR(rec_fac->id1,10),.f.))
						transval->(nrlock())
						transval->(dbDelete())
					endif
				endif
				if rec_fac->id2<>0
					depobco->(dbSetOrder(1))
					if depobco->(dbSeek(DTOS(rec_fac->fecha)+STR(rec_fac->id2,7),.f.))
						depobco->(nrlock())
						xbco:= depobco->bco
				    	xinterno:= 0
				    	ctaban->(dbsetorder(2))
				    	if ctaban->(dbseek(xbco+dtos(rec_fac->fecha),.f.))
							while ctaban->(!eof() .and. ctabanc==xbco .and. fecemis==rec_fac->fecha)
								if ctaban->nromov==rec_fac->id2
									ctaban->(nrlock())
									xinterno:= ctaban->nroint
					    			contraasiento(0,rec_fac->fecha,xinterno)
					    			ctaban->(dbdelete())
									exit
								endif
								ctaban->(dbskip())
							enddo
			    		endif
 						depobco->(dbdelete())
					endif
				endif
				imp_bco->(dbsetorder(2)) //por recibo char 14
				if imp_bco->(dbseek(rec_fac->recibo,.f.))
					while imp_bco->(!eof() .and. alltrim(recibo)==alltrim(rec_fac->recibo))
						if empty(imp_bco->anulado)
							imp_bco->(nrlock())
							imp_bco->anulado:= mydate()
							imp_bco->(dbunlock())
							imp_bco->(dbcommit())
							auto_bco->(dbsetorder(1))
							if auto_bco->(dbseek(imp_bco->autobco_id,.f.)) .and. imp_bco->importe>0
								auto_bco->(nrlock())
								auto_bco->tomado := auto_bco->tomado - imp_bco->importe
								auto_bco->completado:= ctod("")
								xint:= auto_bco->interno
								auto_bco->interno:= 0
								auto_bco->(dbunlock())
								auto_bco->(dbcommit())
								//revertir el asiento de pase al banco
								if xint<>0
									if auto_bco->abog>0
										abogado->(cmpreturn(auto_bco->abog))
										__nota:= "Anul.:DEP.EF. "+left(abogado->nombre,8)+" "+alltrim(drec)
									else
										__nota:= "Anul.:DEP.EF. "+str(auto_bco->dni,8)+" "+alltrim(drec)
									endif
									asiTempoBco(__nota,auto_bco->bco,mydate(),-auto_bco->importe)
								endif
							endif
						endif
						imp_bco->(dbskip())
					enddo
				endif
            	rec_fac->(dbDelete())
            	rec_fac->(ndbunlock())
	            rec_fac->(dbCommit())
    	    endif
         	rec_fac->(dbSkip())
      	EndDo
      	//promesas
      	promesas->(dbSetOrder(2))
      	while promesas->(dbSeek(dtos(fecrec)+drec,.f.))
         	promesas->(nrLock())
         	replace promesas->recibo with ""
         	replace promesas->fecrecibo with ctod("")
         	promesas->(ndbunlock())
         	promesas->(dbCommit())
      	endDo
      	promesas->(dbSetOrder(1))
      	if ventas->(cmpreturn(dtos(fecrec)+drec,,1,.f.))
         	ventas->(nrlock())
         	monopat->(nrlock())
         	monopat->bolso := monopat->bolso + 1
         	ventas->(dbDelete())
      	endif
      	dbunlockall()
      	dbCommitall()
      	__nc:= ""
      	if !empty(__fiscalstr)
	    	for nc:= 1 to len(__fiscal)
				if val(substr(__fiscal[nc],2,4))>=7
			    	__auxnc:= ""
			    	nota_credito_if(__fiscal[nc],alltrim(dRec)+" - "+xmotivo,@__auxnc)
		    		__nc+= __auxnc+" - "
				else
			    	Error("No se hace Nota de Credito","por que no hay factura electronica")
				endif
	    	endfor
      	else
	    	Error("No se hace Nota de Credito","por que no hay factura electronica")
      	endif	
      	End_TTS()
		startprint(pFactE,1)
		? "ANULACION DE COBRANZA",DREC,"  ",Date(),time(),n_whoami()
		? "Motivo:",xmotivo
		? "Fiscal:",__fiscalstr
		? "Nota de Credito:",__nc
		? 
		? "Escriba aqui cualquier otro detalle de la anulacion:"
		?
		?
		?
		? "____________________________________________________________________"
		?
		?
		?
		? "____________________________________________________________________"
		?
		?
		?
		? "____________________________________________________________________"
		?
		?
		?
		? "____________________________________________________________________"
		?
		?
		?
		? "____________________________________________________________________"
		?
		?
		?
		? "____________________________________________________________________"
		?
		?
		?
		? "____________________________________________________________________"
		?
		?
		?
		? "                                                  _____________"
		? "                                                      FIRMA"
		endprint()
   	endif
enddo
restore screen from scr
Return nil


Function bTotal(s)
local rn,tcec:= 0
if FIELD->CECOR<=FIELD->TOTAL .or. s
   rn:= recno()
   sum all cecor to tcec
   @ 23,40 Say "TOTAL CECOR:"+str(tcec,10,2)
   goto rn
endif
Return nil

Function nTotal()
local tcec:= 0
sum all cecor to tcec
Return tcec

Function kbdagregar()
Keyboard chr(K_ALT_A)
Return .t.

Function Cambia_Rec()
local dRec:= Space(14),scr:= saveScreen(),rtarj,rcred,fecrec
local pagostarj:= gastostarj:= pagoscred:= gastoscred:= 0
local descucred:= punicred:= 0
local _numrec
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
   Cre:= 0
   Cod:= Space(3)
   fecrec:= myDate()
   nRecu(10,10,22,70)
   @ 11,11 Say "NRO.RECIBO INTERNO:" Color nGetColor(6) Get dRec Picture "@!" valid !empty(dRec)
   @ 12,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 12,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) when cod!="   "
   @ 12,50 Say "Fecha:" Get fecRec valid !empty(fecRec)
   Read
   if lastkey()==27
      exit
   endif
   auxerror:= .f.
   if reci_anu->(cmpreturn(dRec,,1,.f.))
      Error("RECIBO YA ANULADO")
      LOOP
   endif
   rcred:= cta_cte->(cmpreturn(dRec,,3,.f.))
   nnRec:= SubStr(dRec,4)
   pagostarj:= gastostarj:= pagoscred:= gastoscred:= descuTarj:= 0
   descucred:= punicred:= 0
   titu:= 0
   xcod:= '   '
   credi:= 0
   if rcred
      //veo datos de credito
      cta_cte->(ordSetFocus(3))
      if cod!="   "
         xcod:= cod
         credi:= cre
      else
         xcod:= cta_cte->codop
         credi:= cta_cte->nrocred
      endif
      //veo si no hay mas recibos sobre el/los creditos
      aCred:= {}
      while cta_cte->(!eof() .and. recibo==drec)
         if cta_cte->fecalt==fecrec .and. cta_cte->codop==cod .and. cta_cte->nrocred==cre
            do case
               case cta_cte->codint==2
                  pagoscred+= cta_cte->(haber-debe)
               case cta_cte->codint==3
                  punicred+= cta_cte->(debe-haber)
               case cta_cte->codint==4
                  descucred+= cta_cte->(haber-debe)
               case cta_cte->codint==5
                  gastoscred+= cta_cte->(debe-haber)
            endcase
            xpos:= aScan(aCred,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})  //aca seguir
            if xpos==0
               aAdd(aCred,{cta_cte->codop,cta_cte->nrocred,cta_cte->(recno())})
            else
               if aCred[xpos,3]<cta_cte->(recno())
                  aCred[xpos,3]:= cta_cte->(recno())
               endif
            endif
         endif
         cta_cte->(dbSkip())
      enddo
      cta_cte->(ordSetFocus(1))
      //controlar si hay movimientos posteriores en la cuenta corriente
      for xx:= 1 to len(aCred)
         cta_cte->(dbSeek(aCred[xx,1]+str(aCred[xx,2],10),.f.))
         while cta_cte->(!eof() .and. codop==aCred[xx,1] .and. nrocred==aCred[xx,2])
            if cta_cte->(recno())>aCred[xx,3]
               Error("Credito: "+aCred[xx,1]+str(aCred[xx,2],10),"con movimientos posteriores","en la cuenta corriente")
               auxerror:= .t.
               exit
            endif
            cta_cte->(dbSkip())
         enddo
      endfor
      if auxerror
         Loop
      endif
   endif
   @ 12,11 Say "CREDITO -> "+xcod+'-'+allTrim(str(credi,10))
   @ 13,11 Say "         PAGO ->"+Str(pagosCred,10,2)
   @ 14,11 Say "   PUNITORIOS ->"+Str(puniCred,10,2)
   @ 15,11 Say "   DESCUENTOS ->"+Str(descuCred,10,2)
   @ 16,11 Say "       GASTOS ->"+Str(gastosCred,10,2)
   @ 17,11 Say "TOTAL RECIBIDO ------->"+Str(pagosTarj+pagosCred,10,2)
   if Confirm("CAMBIO?",{"SI","NO"})==1
     Start_TTS()
     cta_cte->(cmpreturn(dRec,,3,.f.))
     impupago->(cmpreturn(dtos(fecrec)+dRec,,2,.f.))
     //borro datos de creditos
     aCredi:={}
     aGastosCER:= {}
     cta_cte->(ordSetFocus(3))
     while cta_cte->(!eof() .and. recibo==drec)
        if cta_Cte->fecalt==fecrec .and. cta_cte->codop==cod .and. cta_cte->nrocred==cre
           xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
           if xposi==0
              aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred,0})
              xposi:= len(aCredi)
           endif
           if cta_cte->codint==5
              if alltrim(cta_cte->userid)=="CER" .or. alltrim(cta_cte->userid)=="CVS"
                 aAdd(aGastosCER,{cta_cte->fecalt,cta_Cte->codop,cta_cte->nrocred,cta_cte->(debe-haber),if(alltrim(cta_cte->userid)=="CER",12,21)})
              else
                 if alltrim(cta_cte->userid)<>"QRT" .and. alltrim(cta_cte->userid)<>"TAV"
                    aCredi[xposi,3]+= cta_cte->(debe-haber)
                 endif
              endif
           endif
           cta_cte->(nRLock())
           cta_cte->(dbDelete())
           cta_cte->(ndbunlock())
           cta_cte->(dbCommit())
        endif
        cta_cte->(dbSkip())
     enddo
     cta_cte->(ordSetFocus(1))
     impupago->(ordSetFocus(2))
     while impupago->(!eof() .and. recibo==drec .and. fecha==fecrec)
        if impupago->codop==cod .and. impupago->nrocred==cre
           impupago->(nRLock())
           impupago->(dbDelete())
           impupago->(ndbunlock())
           impupago->(dbCommit())
        endif
        impupago->(dbSkip())
     enddo
     impupago->(ordSetFocus(1))
     arecdol:= {}
     rec_dol->(dbSetOrder(1))
     if rec_dol->(cmpreturn(dtos(myDate())+dRec,,1,.f.))
        while rec_dol->(!Eof() .and. fecha==myDate() .and. recibo==dRec)
           if rec_dol->total<0
              rec_dol->(nrlock())
              rec_dol->(aAdd(arecdol,{fecha2,recibo2,-total}))
              rec_dol->(dbDelete())
           endif
           rec_dol->(dbSkip())
        enddo
     endif
     for rd:= 1 to len(arecdol)
        rec_dol->(cmpreturn(dtos(aRecDol[rd,1])+aRecDol[rd,2],,1,.f.))
        while rec_dol->(!Eof() .and. fecha==aRecDol[rd,1] .and. recibo==aRecDol[rd,2])
           if rec_dol->total>0
              rec_dol->(nrlock())
              rec_dol->tomado:= rec_dol->tomado-aRecDol[rd,3]
              exit
           endif
           rec_dol->(dbSkip())
        enddo
     endfor
     gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
     for gt:= 1 to len(aGastosCER)
        gastoscr->(dbSeek(dtos(aGastosCER[gt,1])+aGastosCER[gt,2]+str(aGastosCER[gt,3],10),.f.))
        while gastoscr->(!Eof() .and. fecha==aGastosCER[gt,1] .and. codop==aGastosCER[gt,2] .and. nrocred==aGastosCER[gt,3])
           if gastoscr->codigo==aGastosCER[gt,5]
              if round(gastoscr->monto,2)==round(aGastosCER[gt,4],2)
                 gastoscr->(nrlock())
                 gastoscr->(dbDelete())
                 exit
              endif
           endif
           gastoscr->(dbSkip())
        enddo
     endfor

     //reconstruyo cuotas adeudadas y
     //reconstruyo cartas en credito
     for xposi:= 1 to len(aCredi)
        xcodaux:= aCredi[xposi,1]
        crediaux:= aCredi[xposi,2]
        if mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
           gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
           gastoscr->(dbSeek(dtos(fecrec)+xcodaux+str(crediaux,10),.f.))
           auxigtojud:= 0
           while gastoscr->(!Eof() .and. fecha==fecrec .and. codop==xcodaux .and. nrocred==crediaux)
              if alltrim(gastoscr->recibo)==alltrim(drec) .and.  gastoscr->codigo==10
                 gastoscr->(nrlock())
                 auxigtojud+= gastoscr->monto
                 gastoscr->(dbDelete())
              endif
              gastoscr->(dbSkip())
           enddo
           Mae_Oper->(cmpReturn(xcodaux,,1,.f.))
           mae_cred->(nRLock())
           Replace mae_cred->Gastos with mae_Cred->Gastos+(aCredi[xposi,3]-auxigtojud)
           mae_cred->(ndbunlock())
           mae_Cred->(dbCommit())
           //ver aca
           cuotasAdeuCtrl:= 0
           For I:= 1 To Mae_Cred->Cuotas
               saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
               if abs(saldCuot)>=0.01
                  cuotasAdeuCtrl++
               endif
           EndFor
           mae_cred->(nRLock())
           Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
           mae_cred->(ndbunlock())
           mae_cred->(dbCommit())
        endif
        if en_ajc(xcodaux,CrediAux)
           caj_cred->(nRLock())
           replace caj_cred->cancela with ctod('')
           caj_cred->(ndbunlock())
           caj_cred->(dbCommit())
        endif
     endfor
     morapag->(dbSetOrder(3))
     morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
     while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
        if morapag->codop==cod .and. morapag->nrocred==cre
           morapag->(nRLock())
           morapag->(dbDelete())
           morapag->(ndbunlock())
           morapag->(dbCommit())
        endif
        morapag->(dbSkip())
     enddo
     moracpag->(dbSetOrder(3))
     moracpag->(dbSeek(dtos(fecrec)+dRec,.f.))
     while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
        if moracpag->codop==cod .and. moracpag->nrocred==cre
           moracpag->(nRLock())
           moracpag->(dbDelete())
           moracpag->(ndbunlock())
           moracpag->(dbCommit())
        endif
        moracpag->(dbSkip())
     enddo
     moracpag->(dbSetOrder(1))
     puntos->(dbSetOrder(2))
     puntos->(dbSeek(dtos(fecrec)+drec,.f.))
     while puntos->(!Eof() .and. fecha==fecrec .and. recibo==drec)
        puntos->(nrLock())
        puntos->(dbDelete())
        puntos->(ndbunlock())
        puntos->(dbCommit())
        puntos->(dbSkip())
        work()
     enddo
     puntos->(dbSetOrder(1))
     //
     rec_Fac->(dbSeek(dtos(fecrec)+drec,.f.))
     while rec_fac->(!Eof() .and. fecha==fecrec .and. recibo==drec)
        if rec_Fac->codop==cod .and. rec_fac->nrocred==cre
           rec_fac->(nrLock())
           rec_fac->(dbDelete())
           rec_fac->(ndbunlock())
           rec_fac->(dbCommit())
        endif
        rec_fac->(dbSkip())
     EndDo
     //promesas
     promesas->(dbSetOrder(2))
     while promesas->(dbSeek(dtos(fecrec)+drec,.f.))
        promesas->(nrLock())
        replace promesas->recibo with ""
        replace promesas->fecrecibo with ctod("")
        promesas->(ndbunlock())
        promesas->(dbCommit())
     endDo
     promesas->(dbSetOrder(1))
     if ventas->(cmpreturn(dtos(fecrec)+drec,,1,.f.))
        ventas->(nrlock())
        monopat->(nrlock())
        monopat->bolso := monopat->bolso + 1
        ventas->(dbDelete())
        dbunlockall()
        dbCommitall()
     endif
     End_TTS()
   endif
enddo
restore screen from scr
Return nil

//-----------------------------------------------------------------------------
// Vencimiento dia 1 de cada mes (papeleria, recibos y facturas)
// Los creditos con dia de vencimiento 7 dados de alta desde FECHA_VTO_DIA1
// imprimen vencimiento el dia 1 de cada mes (sin punitorio hasta el dia 10
// o dia habil anterior). Los anteriores se imprimen como estaban.
// Solo afecta lo impreso: el calculo de mora/punitorios sigue igual (diavenc2).
//-----------------------------------------------------------------------------
#define FECHA_VTO_DIA1  stod("20261210")

Function VtoDia1() //requiere mae_cred posicionado
Return mae_cred->diavenc2==7 .and. mae_cred->fecalta>=FECHA_VTO_DIA1

Function DiaVtoDoc() //dia de vencimiento a imprimir. Requiere mae_cred posicionado
Return iif(VtoDia1(),1,mae_cred->diavenc2)
