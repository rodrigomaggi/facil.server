//#include "scope.ch"
#include "print.ch"
#include "inkey.ch"

PROCEDURE consultaAfip(x)

   LOCAL cJsonFile   // JSON file containing the data
   LOCAL cJsonData   // Variable to store raw JSON data
   LOCAL cData       // Hash map to store parsed data
   LOCAL aCuit       // Hash map to store parsed data
   LOCAL c,d
   Local Scr:= saveScreen()

   Local aRta:= {}
   
   ? "buscando info en Afip"
   //primero ejecuto el php con el dni
   ferase("neofactura/"+alltrim(str(x))+".cuits")
   hb_run("php neofactura/test.php "+alltrim(str(x)))
   ? "esperando respuesta"
   while !file("neofactura/"+alltrim(str(x))+".cuits")
   enddo
   ? "respuesta ok"

   cJsonData:= memoread("/srv/sistema/neofactura/"+alltrim(str(x))+".cuits")
   aCuit := HB_JSONDecode(cJsonData)

   FOR c:= 1 to len(aCuit)
      cJsonFile := "/srv/sistema/neofactura/"+alltrim(str(aCuit[c]))+".cuit"
      if file(cJsonFile)
         // Read JSON file
         cJsonData := MemoRead(cJsonFile)

         // Parse JSON data into a hash map
         hData := HB_JSONDecode(cJsonData)

         // Accessing individual data
         aAdd(aRta, "Cuit: "+alltrim(str(aCuit[c])))
         if hb_HHasKey(hData,"apellido")
            aAdd(aRta, "Apellido: "+hData["apellido"])
         endif 
         if hb_HHasKey(hData,"nombre")
            aAdd(aRta, "Nombre: "+ hData["nombre"])
         endif
         aAdd(aRta, "Tipo Persona: "+ hData["tipoPersona"])
         //aAdd(aRta, "Documento: "+ hData["tipoDocumento"]+ hData["numeroDocumento"])
         aAdd(aRta, hData["tipoClave"]+" "+ str(hData["idPersona"])+" "+ hData["estadoClave"])
         //aAdd(aRta, "Fecha de Nacimiento: "+ hData["fechaNacimiento"])
         if hb_HHasKey(hData,"descripcionActividadPrincipal")
            aAdd(aRta, "Actividad Principal: "+ hData["descripcionActividadPrincipal"])
         endif

         if hb_HHasKey(hData,"domicilio")
            hAddress := hData["domicilio"]
            if hb_HHasKey(hAddress,"calle")
               hAddress:= {hAddress}
            endif       
                  
            // Accessing addresses
            FOR d:= 1 to len(hAddress)
               if hb_HHasKey(hAddress[d],"calle")
                  aAdd(aRta, "Calle: "+ hAddress[d]["calle"])
               endif
               if hb_HHasKey(hAddress[d],"direccion")
                  aAdd(aRta, "Direccion: "+ hAddress[d]["direccion"])
               endif
               if hb_HHasKey(hAddress[d],"numero")
                  aAdd(aRta, "Numero: "+ str(hAddress[d]["numero"]))
               endif
               if hb_HHasKey(hAddress[d],"piso")
                  aAdd(aRta, "Piso: "+ hAddress[d]["piso"])
               end if
               if hb_HHasKey(hAddress[d],"localidad")
                  aAdd(aRta, "Localidad: "+ hAddress[d]["localidad"])
               endif
               if hb_HHasKey(hAddress[d],"descripcionProvincia")
                  aAdd(aRta, "Provincia: "+ hAddress[d]["descripcionProvincia"])
               endif
               if hb_HHasKey(hAddress[d],"codigoPostal")
                  aAdd(aRta, "Codigo Postal: "+ hAddress[d]["codigoPostal"])
               endif
               if hb_HHasKey(hAddress[d],"tipoDomicilio")
                  aAdd(aRta, "Tipo de Domicilio: "+ hAddress[d]["tipoDomicilio"])
               endif
               if hb_HHasKey(hAddress[d],"datoAdicional")
                  aAdd(aRta, "Dato Adicional: "+ hAddress[d]["datoAdicional"])
               endif
               aAdd(aRta, "---------------------------")
            NEXT
         end if
      end if
   end for
   restore screen from scr

RETURN aRta

procedure chequesporentrar()
   local nota
   local bco
   local acre
   local importe
   local asubtot:= 0
   local c
   local aParam
   local xid
   local aRta
   local cheq
   local cantcheques
   local r
   local x
   local aCheques:= {}
   if !n_Login()
      return
   endif
   aParam:= {}
   xid:= qpr("CHEQUESPORENTRAR",aParam)
   //esperar la respuesta.
   mendesde("aguarde hasta recibir respuesta del servidor",time())
   while !file("rta/"+strzero(xid,8)+".txt.rta")
   enddo
   menhasta()
   aRta:= leerrta("rta/"+strzero(xid,8)+".txt.rta")
   cantcheques:= val(respuesta(aRta,"CANTIDADCHEQUES")[2])

   r:= 1
   for c:= 1 to cantcheques
      cheq:= respuesta(aRta,"CH"+alltrim(STR(c)))
      bco:= left(cheq[2],3)
      acre:= substr(cheq[2],5,8)
      nota:= substr(cheq[2],14)
      nota:= left(nota,len(nota)-14)
      importe:= val(right(cheq[2],12))
      aAdd(aCheques,{bco,ctod(acre),nota,importe})
   end for
   aCheques:= aSort(aCheques,,,{|x,y| x[1]+dtos(x[2])<y[1]+dtos(y[2])})
   nRecu(5,4,maxrow()-1,86)
   for c:= 1 to len(aCheques)
      if r>20
         confirm("Seleccione:",{"Continuar"})
         nRecu(5,4,maxrow()-1,86)
         r:= 1
      endif
      @ 5+r,5 Say dtoc(aCheques[c,2])+" "+aCheques[c,3]+" "+str(aCheques[c,4],12,2)
      r++
      aSubTot+= aCheques[c,4]
      if c==len(aCheques) .or. aCheques[c,1]<>aCheques[c+1,1]
         do case
         case aCheques[c,1]=="810"
            _bco:= "Macro"
         case aCheques[c,1]=="840"
            _bco:= "Roela"
         otherwise
            _bco:= aCheques[c,1]+"  "
         end do
         @ 5+r,55 Say "SubTotal "+_bco+": "+str(aSubtot,15,2)
         r++
         asubtot:= 0
      endif      
   end for
   confirm("Seleccione:",{"Continuar"})
return 


procedure ctrlincob()
startprn()
select incob
dbgotop()
while !eof()
	xcod:= codop
	xcre:= nrocred
	xfec3:= fec3
	while !eof() .and. codop==xcod .and. nrocred==xcre
		xfec3:= fec3
		dbskip()
	enddo
	if caj_cred->(dbseek(xcod+str(xcre,10),.f.))
		if xfec3<>caj_cred->fec3
			? xcod,xcre,xfec3,caj_cred->fec3
		endif
	else
		? xcod,xcre,"error 1"
	endif
enddo
endprn()
return

procedure ctrl_cambioabog()
startprn()
cam_abo->(dbsetorder(2))
select caj_cred
dbgotop()
while !eof()
	cr:= codop+str(nrocred)
	ab:= 0
	if cam_abo->(dbseek(cr,.f.))
		pv:= .t.
		ab:= cam_abo->abognue
		while cam_abo->(!eof() .and. codop+str(nrocred)==cr)
			if pv
				pv:= .f.
			else
				if cam_abo->abogant<>ab
					? "error",cr,cam_abo->(recno())
				endif
				ab:= cam_abo->abognue
			endif
			cam_abo->(dbskip())
		enddo
		if abogado<>ab
			? "error 2",cr,caj_cred->(recno())
		endif
	else
		if abogado<>4
			cam_abo->(ndbappend())
			cam_abo->codop:= caj_cred->codop
			cam_abo->nrocred:= caj_cred->nrocred
			cam_abo->fecha:= caj_cred->fecabog
			cam_abo->abogant:= 4
			cam_abo->abognue:= caj_cred->abogado
			cam_abo->userid:= "XXX"
			cam_abo->(dbunlock())
			cam_abo->(dbcommit())
		endif
	endif
	dbskip()
enddo
eject
endprn()
return

procedure infochter()
local rn
if !n_Login()
   return
endif
if !(Autorizado("SUPER") .or. alltrim(n_whoami())=="CRISTIAN")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
xch:= space(10)
xcr:= space(14)
xcuit1:= space(13)
xcuit2:= space(13)
while .t.
    xdv:= space(5)
    nrecu(5,5,21,98)
    @ 6,6 Say "RUTA:" get xcr Picture "999-999-9999-9" valid validv(xcr)
    @ 7,6 Say "CHEQUE:" get xch Picture "99999999-9" valid validv(xch)
    Read
    if lastkey()==27
	exit
    endif
    if ctrlch->(dbseek(left(xch,8)+left(xcr,12),.f.))
	//cheque ya registrado
	Error("cheque "+xch+" "+xcr,"ya registrado")
	rn:= ctrlch->(recno())
	esalta:= .f.
    else
	esalta:= .t.
    endif
    xcuit1:= ctrlch->cuit1
    xcuit2:= ctrlch->cuit2
    xcuit3:= ctrlch->cuit3
    xnombre1:= ctrlch->nombre1
    xnombre2:= ctrlch->nombre2
    xnombre3:= ctrlch->nombre3
    xcuenta:= ctrlch->cuenta
    xdomicilio:= ctrlch->domicilio
    xlocalidad:= ctrlch->localidad
    xprovincia:= ctrlch->provincia
    xcp:= ctrlch->cp
    xobs1:= ctrlch->obs1
    xobs2:= ctrlch->obs2
    xobs3:= ctrlch->obs3
    xobs4:= ctrlch->obs4
    xobs5:= ctrlch->obs5
    xsit:= ctrlch->situacion
    xtelefono1:= ctrlch->telefono1
    xtelefono2:= ctrlch->telefono2
    xtelefono3:= ctrlch->telefono3
    //controles que debo hacer. si esa cuenta esta observada
    //control si el cuit tiene otra cuenta.
    //grabar observaciones sobre el cheque y sobre la cuenta
    @ 8,6 Say "CUIT 1:" get xcuit1 Picture "99-99999999-9" valid ayucuitcht(@xcuit1,@xnombre1,.f.)
    @ 8,30 Say "NOMBRE:" get xnombre1 Picture "@!" valid !empty(xnombre1) 
    @ 9,6 Say "CUIT 2:" get xcuit2 Picture "99-99999999-9" valid ayucuitcht(@xcuit2,@xnombre2,.t.)
    @ 9,30 Say "NOMBRE:" get xnombre2 Picture "@!" valid !empty(xnombre2) when !empty(val(strtran(xcuit2,"-","")))
    @10,6 Say "CUIT 3:" get xcuit3 Picture "99-99999999-9" valid ayucuitcht(@xcuit3,@xnombre3,.t.)
    @10,30 Say "NOMBRE:" get xnombre3 Picture "@!" valid !empty(xnombre3) when !empty(val(strtran(xcuit3,"-","")))
    @11,6 Say "CUENTA:" get xcuenta Picture "@!" valid !empty(xcuenta) when _ctrlctas(xcuit1,xcuit2,xcuit3)
    @12,6 Say "DOMICILIO:" get xdomicilio Picture "@!" valid !empty(xdomicilio)
    @13,6 Say "LOCALIDAD:" get xlocalidad Picture "@!" valid !empty(xlocalidad)   
    @14,6 Say "PROVINCIA:" get xprovincia Picture "@!" valid !empty(xprovincia)
    @14,38 Say "C.P.:" get xcp Picture "@!" valid !empty(xcp)    
    @12,58 Say "TEL1:" get xtelefono1 Picture "@!" valid !empty(xtelefono1)    
    @13,58 Say "TEL2:" get xtelefono2 Picture "@!" valid !empty(xtelefono2)    
    @14,58 Say "TEL2:" get xtelefono3 Picture "@!" valid !empty(xtelefono3)    
    @15,11 Say "Situacion: Bien/Mal/Dudoso:" get xsit Picture "!" valid xsit$"BMD"
    @16,6 Say "OBS:" get xobs1 Picture "@!" valid if(xsit$"MD",!empty(xobs1),.t.)
    @17,11 get xobs2 Picture "@!"
    @18,11 get xobs3 Picture "@!"
    @19,11 get xobs4 Picture "@!"
    @20,11 get xobs5 Picture "@!"
    read
    if lastkey()==27
       loop
    endif
    if esalta
	ctrlch->(ndbappend())
    else
	ctrlch->(dbgoto(rn))
	ctrlch->(nrlock())
    endif
    ctrlch->ruta:= left(xcr,12)
    ctrlch->cheque:= left(xch,8)
    ctrlch->cuenta:= xcuenta
    ctrlch->cuit1:= xcuit1
    ctrlch->cuit2:= xcuit2
    ctrlch->cuit3:= xcuit3
    ctrlch->nombre1:= xnombre1
    ctrlch->nombre2:= xnombre2
    ctrlch->nombre3:= xnombre3
    ctrlch->domicilio:= xdomicilio
    ctrlch->cp:= xcp
    ctrlch->localidad:= xlocalidad
    ctrlch->provincia:= xprovincia
    ctrlch->obs1:= xobs1
    ctrlch->obs2:= xobs2
    ctrlch->obs3:= xobs3
    ctrlch->obs4:= xobs4
    ctrlch->obs5:= xobs5
    ctrlch->situacion:= xsit
    ctrlch->telefono1:= xtelefono1
    ctrlch->telefono2:= xtelefono2
    ctrlch->telefono3:= xtelefono3
    ctrlch->(dbunlock())
    ctrlch->(dbcommit())    
enddo
return

function _ctrlctas(c1,c2,c3)
aCuits:= {}
aListado:= {}
rctrlcta(c1)
rctrlcta(c2)
rctrlcta(c3)
startprn(,1)
aSort(aListado,{|x,y| x[1]<y[1]})
for i:= 1 to len(aListado)
    ctrlch->(dbgoto(aListado[i]))
    ? ctrlch->cheque,ctrlch->ruta,;
      ctrlch->situacion,;
      ctrlch->cuit1,ctrlch->nombre1,;
      ctrlch->cuit2,ctrlch->nombre2,;
      ctrlch->cuit3,ctrlch->nombre3
    ? "    \---->   "+ctrlch->(alltrim(obs1)+" "+alltrim(obs2)+" "+alltrim(obs3)+" "+alltrim(obs4)+" "+alltrim(obs5))
endfor
endprn()
return .t.

function rctrlcta(c)
local rn:= ctrlch->(recno())
local or:= ctrlch->(indexord())
if !empty(val(strtran(c,"-","")))    
    if ascan(aCuits,c)==0
	//cuit no esta controlado
        aAdd(aCuits,c)
	ctrlch->(dbgotop())
        while ctrlch->(!eof())
    	    if ctrlch->cuit1==c
		//controlar este y los otros cuits	
		if aScan(aListado,ctrlch->(recno()))==0
		    aAdd(aListado,ctrlch->(recno()))
		endif
		rctrlcta(ctrlch->cuit2)
		rctrlcta(ctrlch->cuit3)
	    endif
    	    if ctrlch->cuit2==c
		//controlar este y los otros cuits	
		if aScan(aListado,ctrlch->(recno()))==0
		    aAdd(aListado,ctrlch->(recno()))
		endif
		rctrlcta(ctrlch->cuit1)
		rctrlcta(ctrlch->cuit3)
	    endif
    	    if ctrlch->cuit3==c
		//controlar este y los otros cuits	
		if aScan(aListado,ctrlch->(recno()))==0
		    aAdd(aListado,ctrlch->(recno()))
		endif
		rctrlcta(ctrlch->cuit1)
		rctrlcta(ctrlch->cuit2)
	    endif
	    ctrlch->(dbskip())
	enddo
    endif
endif
ctrlch->(dbsetorder(or))
ctrlch->(dbgoto(rn))
return

function ayucuitcht(x,n,e)
local rta:= .f.
local rn:= ctrlch->(recno())
local or:= ctrlch->(indexord())
local _sen:= .f.
if valicuit(x,e)
    rta:= .t.
    if !empty(val(strtran(x,"-","")))    
	//cuit valido no vacio
	//buscar si hay otra cuenta con ese cuit
	//si hay traer nombre y tambien validar la cuenta
	aStr:= {}
	ctrlch->(dbgobottom())
	while ctrlch->(!bof())
	    if ctrlch->cuit1==x
		n:= ctrlch->nombre1
		_sen:= .t.
		exit
	    endif
	    if ctrlch->cuit2==x
		n:= ctrlch->nombre2
		_sen:= .t.
		exit
	    endif
	    if ctrlch->cuit3==x
		n:= ctrlch->nombre3
		_sen:= .t.
		exit
	    endif
	    ctrlch->(dbskip(-1))
	enddo
	if _sen
	    xcuenta:= ctrlch->cuenta
    	    xdomicilio:= ctrlch->domicilio
    	    xlocalidad:= ctrlch->localidad
    	    xprovincia:= ctrlch->provincia
    	    xcp:= ctrlch->cp
    	    xobs1:= ctrlch->obs1
    	    xobs2:= ctrlch->obs2
    	    xobs3:= ctrlch->obs3
    	    xobs4:= ctrlch->obs4
    	    xobs5:= ctrlch->obs5
    	    xsit:= ctrlch->situacion
	    xtelefono1:= ctrlch->telefono1
	    xtelefono2:= ctrlch->telefono2
	    xtelefono3:= ctrlch->telefono3
	    redrawget(getlist)
	endif
    endif
endif
ctrlch->(dbsetorder(or))
ctrlch->(dbgoto(rn))
return rta

function validadv(x)
local rta:= .t.
if strtran(x," ","")<>x
    Error("faltan numeros")
    rta:= .f.
endif
return rta


Function validv(x)
local rta:= .t.
local aux:= strzero(val(strtran(x,"-","")),12,0)
local i
local pond:= {7,1,3,9,7,1,3,9,7,1,3}
local xsuma:= 0
//controlar si todos los digitos estan completos.
if strtran(x," ","")<>x
    Error("numero incompleto")
    rta:= .f.
else
    for i:= 1 to 11
	xsuma+= val(substr(aux,i,1))*pond[i]
    endfor
    xsuma:= val(right(str(xsuma,5),1))
    xsuma:= right(str(10-xsuma,5),1)
    if xsuma<>right(aux,1)
	Error("Error en digito verificador")
        rta:= .f.
    endif
endif
return rta


procedure arrebole()
select boletin
set deleted off
use mb exclusive new
dbgotop()
while !eof()
    if boletin->(dbseek(mb->ntarj,.f.,.t.))
       boletin->(nrlock())
       select boletin
       recall
       select mb
    endif
    dbskip()
enddo
return

procedure arrelt()
use logtarj exclusive new
dbgotop()
while !eof()
   _fec:= fecha
   copy to ('log/lt'+substr(dtos(_fec),3)) while fecha==_fec
enddo
return

procedure nosis()
local CAct
local fh

local fechatope:= ctod("")
local mb:= ""

if !n_Login()
   return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif

CAct:= getcact()

cierres->(dbskip(-1))
fechatope:= cierres->feccierre
cierres->(dbskip())

dano:= cAct[1]
dmes:= cAct[2]

nRecu(4,4,8,50)
@ 5,5 Say "Fecha Cierre:" Get fechatope
@ 6,5 Say "AÃ±o:" Get dano Picture "9999"
@ 7,5 Say "Mes:" Get dmes Picture "99"
Read

if lastkey()==27
    return
endif

cta_tarj->(dbsetorder(1))

tarjetas->(dbsetorder(1))
tarjetas->(dbgotop())

while tarjetas->(!eof())
    titu:= tarjetas->titular
    if en_ajt(tarjetas->titular)
       if t_en_abo()
          tarjetas->(dbskip())
	  loop
       endif
    endif
    mae_cli->(dbseek(tarjetas->dni,,1,.f.))
    _cuil:= getcuil(tarjetas->dni)
    if empty(_cuil)
      xcuil:= 0
      xnomb:= ""
      if mae_cli->sexo$"MF"
         getcuil2(tarjetas->titular,mae_cli->sexo,@xcuil,@xnomb)
      else
         getcuil2(tarjetas->titular,"M",@xcuil,@xnomb)
	 if xcuil==0
            getcuil2(tarjetas->titular,"F",@xcuil,@xnomb)
	 endif
      endif 
      if xcuil>0
         _cuil:= str(xcuil,11)
      endif
    endif
    if empty(_cuil)
       if mae_cli->dni<>0
          xxdni:= mae_cli->dni
       else
          xxdni:= mae_cli->codigo
       endif
       xcuil:= val(_cuil)
       if ctrlcuit(xxdni,@xcuil,mae_cli->sexo,mae_cli->nombre,mae_cli->codigo)
          _cuil:= str(xcuil,11)
       endif
    endif
    if !empty(_cuil)
    
	_activa:= .t.
	if tarjetas->venc<lstday(fechatope)
    	    //vencida. no activa
    	    _activa:= .f.
	else
    	    if boletin->(cmpreturn(tarjetas->ntarj,,1,.f.))
		_activa:= .f.
    	    endif
	endif
	mb+= "070425"
	mb+= "FA"
	mb+= "00000"
        mb+= "   "
	mb+= "  "
        mb+= _cuil
	mb+= padr(mae_cli->nombre,100)
        mb+= padr(tarjetas->ntarj,20)
	if tarjetas->dni<>tarjetas->titular
    	    mb+= "A"
	    //buscar los limites de credito y compra en el titular
	    _rn:= tarjetas->(recno())
    	    tarjetas->(cmpreturn(titu,,1,.f.))
	    _lcr:= tarjetas->limcre
	    _lco:= tarjetas->limcom
    	    tarjetas->(dbgoto(_rn))
	else
	    mb+= " " 
	    _lcr:= tarjetas->limcre
	    _lco:= tarjetas->limcom
	endif
	mb+= dtos(tarjetas->fecalta) //fecha alta tarjeta n(8) aaaammdd
	mb+= dtos(fstday(fechatope))
	if liquida->(cmpreturn(str(tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
	    mb+= strtran(strzero(liquida->((dsald_act+sald_act)*(pagomin/100)),12,2),".","")
	    _saldo:= liquida->(dsald_act+sald_act)
	else
	    mb+= "00000000000" //pago minimo
	    _saldo:= 0
	endif
	_saldo:= 0
	if cta_tarj->(dbseek(str(tarjetas->titular),.f.))
	    while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=fechatope)
		_saldo+= cta_tarj->(debe-haber)
		cta_tarj->(dbskip())
	    enddo
	endif
	mb+= strtran(strzero(_lco,12,2),".","") //limite de compra n(9,2)
	mb+= strtran(strzero(_lcr,12,2),".","") //limite de credito n(9,2)
	mb+= strtran(strzero(_saldo,12,2),".","") //saldo total n(9,2)
	mb+= space(11) //saldo vencido n(9,2) //no es obligatorio
	mb+= space(4) //strzero(xpend,4,0) //cuotas pendientes n(4,0) long 4 no oblig
	mb+= space(11) //strtran(strzero((ttotimp+dttotimp),12,2),".","") //cuotas pendientes monto n(9,2) no oblig
	mb+= if(_activa,"1","0") //Activo Booleano 1 1/0 1 si
	mb+= space(30)
	mb+= space(100)
	mb+= space(100)
	mb+= space(4)
	mb+= space(11)
	mb+= space(8)
	mb+= space(50)
	mb+= " "+chr(13)+chr(10)
    endif
    say(str(tarjetas->titular),5,5)
    tarjetas->(dbskip())
enddo
fh:= fCreate('/datos/sistema/nosis.txt')
fWrite(fh,mb)
fclose(fh)
//error("listo","Archivo Creado","/datos/sistema/nosis.txt")
mailnosis()
return

procedure vienosis()
local CAct
local fh

local fechatope:= ctod("")
local mb:= ""

if !n_Login()
   return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif

CAct:= getcact()

cierres->(dbskip(-1))
fechatope:= cierres->feccierre
cierres->(dbskip())


cta_tarj->(dbsetorder(1))

tarjetas->(dbsetorder(1))
tarjetas->(dbgotop())

while tarjetas->(!eof())
    titu:= tarjetas->titular
    if en_ajt(tarjetas->titular)
       if t_en_abo()
          tarjetas->(dbskip())
	  loop
       endif
    endif
    mae_cli->(dbseek(tarjetas->dni,,1,.f.))
    _cuil:= getcuil(tarjetas->dni)
    if empty(_cuil)
      xcuil:= 0
      xnomb:= ""
      if mae_cli->sexo$"MF"
         getcuil2(tarjetas->titular,mae_cli->sexo,@xcuil,@xnomb)
      else
         getcuil2(tarjetas->titular,"M",@xcuil,@xnomb)
	 if xcuil==0
            getcuil2(tarjetas->titular,"F",@xcuil,@xnomb)
	 endif
      endif 
      if xcuil>0
         _cuil:= str(xcuil,11)
      endif
    endif
    if empty(_cuil)
       if mae_cli->dni<>0
          xxdni:= mae_cli->dni
       else
          xxdni:= mae_cli->codigo
       endif
       xcuil:= val(_cuil)
       if ctrlcuit(xxdni,@xcuil,mae_cli->sexo,mae_cli->nombre,mae_cli->codigo)
          _cuil:= str(xcuil,11)
       endif
    endif
    if !empty(_cuil)
    
	_activa:= .t.
	if tarjetas->venc<date()
    	    //vencida. no activa
    	    _activa:= .f.
	else
    	    if boletin->(cmpreturn(tarjetas->ntarj,,1,.f.))
		_activa:= .f.
    	    endif
	endif
	mb+= "070425"
	mb+= "FA"
	mb+= "00000"
        mb+= "   "
	mb+= "  "
        mb+= _cuil
	mb+= padr(mae_cli->nombre,100)
        mb+= padr(tarjetas->ntarj,20)
	if tarjetas->dni<>tarjetas->titular
    	    mb+= "A"
	    //buscar los limites de credito y compra en el titular
	    _rn:= tarjetas->(recno())
    	    tarjetas->(cmpreturn(titu,,1,.f.))
	    _lcr:= tarjetas->limcre
	    _lco:= tarjetas->limcom
    	    tarjetas->(dbgoto(_rn))
	else
	    mb+= " " 
	    _lcr:= tarjetas->limcre
	    _lco:= tarjetas->limcom
	endif
	mb+= dtos(tarjetas->fecalta) //fecha alta tarjeta n(8) aaaammdd
	mb+= dtos(fstday(date()))
	dano:= cAct[1]
	dmes:= cAct[2]
	if liquida->(cmpreturn(str(tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
	    mb+= strtran(strzero(liquida->((dsald_act+sald_act)*(pagomin/100)),12,2),".","")
	    _saldo:= liquida->(dsald_act+sald_act)
	else
	    mb+= "00000000000" //pago minimo
	    _saldo:= 0
	endif
	_saldo:= 0
	if cta_tarj->(dbseek(str(tarjetas->titular),.f.))
	    while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=fechatope)
		_saldo+= cta_tarj->(debe-haber)
		cta_tarj->(dbskip())
	    enddo
	endif
	mb+= strtran(strzero(_lco,12,2),".","") //limite de compra n(9,2)
	mb+= strtran(strzero(_lcr,12,2),".","") //limite de credito n(9,2)
	mb+= strtran(strzero(_saldo,12,2),".","") //saldo total n(9,2)
	mb+= space(11) //saldo vencido n(9,2) //no es obligatorio
	mb+= space(4) //strzero(xpend,4,0) //cuotas pendientes n(4,0) long 4 no oblig
	mb+= space(11) //strtran(strzero((ttotimp+dttotimp),12,2),".","") //cuotas pendientes monto n(9,2) no oblig
	mb+= if(_activa,"1","0") //Activo Booleano 1 1/0 1 si
	mb+= space(30)
	mb+= space(100)
	mb+= space(100)
	mb+= space(4)
	mb+= space(11)
	mb+= space(8)
	mb+= space(50)
	mb+= " "+chr(13)+chr(10)
    endif
    say(str(tarjetas->titular),5,5)
    tarjetas->(dbskip())
enddo
fh:= fCreate('/datos/sistema/nosis.txt')
fWrite(fh,mb)
fclose(fh)
//error("listo","Archivo Creado","/datos/sistema/nosis.txt")
mailnosis()
return


Procedure mailnosis()

/*
attach:= '"attachment='
attach+= "'file:///datos/sistema/nosis.txt'"
attach+= '"'
to:= '"to='
to+= "'recicard@nosis.com'"
to+= '"'
__run(_mail+" -compose "+to+",subject=Informacion de Facil S.A. "+dtoc(mydate())+",body=ver archivo adjunto,"+attach)
*/

addproceso("NOSIS.TXT","NOSIS mail enviado a recicard@nosis.com desde facilcardsa@gmail.com")
_xp:= procesos->(recno())

@ 1,1 Say ""
__run('php -f /var/www/phpmailer/mailnosistxt.php')

endproceso(,_xp)

error("nosis.txt Enviado a recicard@nosis.com","enviado desde facilcardsa@gmail.com","mailnosistxt.php")

return

Procedure importakaplan()

/* proceso ya realizado 
ikmal->(dbgotop())
while ikmal->(!eof())
        nromen:= actrecurso(61)
        mensajes->(ndbappend())
        mensajes->id:= nromen
        mensajes->codigo:= ikmal->dni
        mensajes->mensaje:= "INFO KAPLAN: "+alltrim(ikmal->observacio) 
        mensajes->fecha:= mydate()
        mensajes->abogado:= 2
	ikmal->(dbskip())
enddo

ikbien->(dbgotop())
while ikbien->(!eof())
    if !empty(ikbien->codop)
      if mae_cred->(cmpreturn(ikbien->(codop+str(nrocred)),,3,.f.))
	if mae_cred->codsolic<>ikbien->dni
	    error(str(mae_cred->codsolic),str(ikbien->dni))
	 else
         nromen:= actrecurso(61)
         mensajes->(ndbappend())
         mensajes->id:= nromen
         mensajes->codigo:= mae_cred->codsolic
         mensajes->mensaje:= "INFO KAPAL:"+alltrim(ikbien->codop)+" "+alltrim(str(ikbien->nrocred)) 
         mensajes->fecha:= mydate()
         mensajes->abogado:= 2
         mensajes->(ndbappend())
         mensajes->id:= nromen
         mensajes->codigo:= mae_cred->codsolic
         mensajes->mensaje:= alltrim(ikbien->observacio)
         mensajes->fecha:= mydate()
         mensajes->abogado:= 2
	endif
      endif
    else
        if tarjetas->(cmpreturn(ikbien->dni,,1,.f.))
            nromen:= actrecurso(61)
            mensajes->(ndbappend())
            mensajes->id:= nromen
            mensajes->codigo:= ikbien->dni
            mensajes->mensaje:= "INFO KAPAL:"+ikbien->ntarj 
            mensajes->fecha:= mydate()
            mensajes->abogado:= 2
            mensajes->(ndbappend())
            mensajes->id:= nromen
            mensajes->codigo:= ikbien->dni
            mensajes->mensaje:= alltrim(ikbien->observacio)
            mensajes->fecha:= mydate()
            mensajes->abogado:= 2
	endif
    endif
    ikbien->(dbskip())
enddo
*/
return


Procedure importaadrian()
adrian->(dbgotop())
while adrian->(!eof())
   if !empty(adrian->cod)
      if mae_cred->(cmpreturn(adrian->(cod+str(cred)),,3,.f.))
         nromen:= actrecurso(61)
         mensajes->(ndbappend())
         mensajes->id:= nromen
         mensajes->codigo:= mae_cred->codsolic
         mensajes->mensaje:= "INFORMA ESTUDIO MAWAS CURI" //35
         mensajes->fecha:= mydate()
         mensajes->abogado:= 17
         mensajes->(ndbappend())
         mensajes->id:= nromen
         mensajes->codigo:= mae_cred->codsolic
         mensajes->mensaje:= adrian->n2
         mensajes->fecha:= mydate()
         mensajes->abogado:= 17
	 if !empty(adrian->n16)
	    xmens:= alltrim(adrian->n16)
	    while .t.
	       xm:= left(xmens,35)
	       xmens:= substr(xmens,36)
	       if !empty(xm)
                  mensajes->(ndbappend())
                  mensajes->id:= nromen
                  mensajes->codigo:= mae_cred->codsolic
                  mensajes->mensaje:= alltrim(xm)
                  mensajes->fecha:= mydate()
                  mensajes->abogado:= 17
	       endif
	       if empty(alltrim(xmens))
	          exit
	       endif
	    enddo
	 endif
	 if !empty(adrian->n17)
            mensajes->(ndbappend())
            mensajes->id:= nromen
            mensajes->codigo:= mae_cred->codsolic
            mensajes->mensaje:= "CUENTA: "+adrian->n17
            mensajes->fecha:= mydate()
            mensajes->abogado:= 17
	 endif
	 if !empty(adrian->n18)
            mensajes->(ndbappend())
            mensajes->id:= nromen
            mensajes->codigo:= mae_cred->codsolic
            mensajes->mensaje:= "EXPEDIENTE: "+adrian->n18
            mensajes->fecha:= mydate()
            mensajes->abogado:= 17
	 endif
      endif
   endif
   adrian->(dbskip())
enddo
return

Procedure ctrlentgj()
startprn()
cheq_ter->(dbsetorder(2))
select ctagjch
set order to 1 //str(entgj_id)+fecha + hora
set filter to tipo=="CHD"
select entgj
set order to 2 //str(cli_id)+str(abogado)+juiciopor
set filter to juiciopor=="CHD"
dbgotop()
while !eof()
   xcli:= cli_id
   while !eof() .and. cli_id==xcli
      xabo:= abogado
      aenti:= {}
      while !eof() .and. cli_id==xcli .and. abogado==xabo
         eid:= id
	 xcli2:= 0
	 xerror:= .f.
	 ctagjch->(dbseek(str(eid,10),.f.))
	 while ctagjch->(!eof() .and. entgj_id==eid)
	    xch:= left(ctagjch->comprob,10)
	    if cheq_ter->(dbseek(xch,.f.))
	       if xcli==cheq_ter->cliente .or. xcli==cheq_ter->cli2
 	          if cheq_ter->cli2==0
		     _cli2:= cheq_ter->cliente
		  else
		     _cli2:= cheq_ter->cli2
		  endif
		  if xcli2==0
		     xcli2:= _cli2
		  else
		     if xcli2<>_cli2
		        ? xch,"Librador:",alltrim(str(_cli2))," Diferente",alltrim(str(xcli2))
			xerror:= .t.
		     endif
		  endif
	       else
		  ? xch,"Error en cliente",alltrim(str(cheq_ter->cliente))," Y deberia ser:",alltrim(str(xcli))
		  xerror:= .t.
	       endif
	    else
	       ? xch,"cheque no encontrado","Cliente:",alltrim(str(xcli))
	       xerror:= .t.
	    endif
	    ctagjch->(dbskip())
	 enddo
	 if !xerror
	    entgj->(nrlock())
	    entgj->cli2:= xcli2
	 endif
	 xpos:= ascan(aenti,{|x| x[1]==xabo .and. x[2]==xcli2 })
	 if xpos==0
   	    aAdd(aenti,{xabo,xcli2,1})
	 else
	    aEnti[xpos,3]++
	    ? xcli,xcli2,xabo,"Existen dos o mas juicios para este cliente y este librador con este abogado"
	 endif
         dbskip()
      enddo
   enddo
enddo
endprn()
return

Procedure ConfParametros()
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
xMinCarta1  := param->MinCarta1 
xMinCarta2  := param->MinCarta2  
xMinCarta3  := param->MinCarta3 
xMinCartB1 := param->MinCartB1
xMinCartB2 := param->MinCartB2
xMinCartB3 := param->MinCartB3
xCartaTarj1  := param->CartaTarj1 
xCartaTarj2  := param->CartaTarj2 
xCartaTarj3  := param->CartaTarj3
xMontoRes   := param->MontoRes  
xDomSegInf  := param->DomSegInf 
xEmpSegInf  := param->EmpSegInf 
xggc1       := param->ggc1
xggc        := param->ggc
xgastojud   := param->gastojud
while .t.
   nRecu(5,5,22,70)
   @ 6,6 say "Minimo Carta Cred Mora 1:" Get xMinCarta1 Picture "9999999.99" valid xMinCarta1>=0
   @ 7,6 say "Minimo Carta Cred Mora 2:" Get xMinCarta2 Picture "9999999.99" valid xMinCarta2>=0
   @ 8,6 say "Minimo Carta Cred Mora 3:" Get xMinCarta3 Picture "9999999.99" valid xMinCarta3>=0
   @ 9,6 say "Minimo Carta Tarj Mora 1:" Get xMinCartB1 Picture "9999999.99" valid xMinCartB1>=0
   @ 9,50 say "Carta:" Get xCartaTarj1 Picture "9999999.99" valid xCartaTarj1>=0
   @10,6 say "Minimo Carta Tarj Mora 2:" Get xMinCartB2 Picture "9999999.99" valid xMinCartB2>=0
   @10,50 say "Carta:" Get xCartaTarj2 Picture "9999999.99" valid xCartaTarj2>=0
   @11,6 say "Minimo Carta Tarj Mora 3:" Get xMinCartB3 Picture "9999999.99" valid xMinCartB3>=0
   @11,50 say "Carta:" Get xCartaTarj3 Picture "9999999.99" valid xCartaTarj3>=0
   @13,6 say "Resumen:" Get xMontoRes Picture "9999999.99" valid xMontoRes>=0
   @15,6 say "Gasto x Informe Domiciliario:" Get xDomSegInf Picture "9999999.99" valid xDomSegInf>=0
   @16,6 say "Gasto x Informe Laboral:" Get xEmpSegInf Picture "9999999.99" valid xEmpSegInf>=0
   @18,6 say "Gasto Gestion de Cobranza Falta Pago Tarjeta 1ra Vez:" Get xGGC1 Picture "9999999.99" valid xGGC1>=0
   @19,6 say "Gasto Gestion de Cobranza Falta Pago Tarjeta:" Get xGGC Picture "9999999.99" valid xGGC>=0
   @21,6 SAY "Gasto pase a Extra Judicial:" Get xGastoJud Picture "9999999.99" valid xGastojud>=0
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma parametros",{"Si","No"})==1
      param->(nrlock())
      param->MinCarta1 := xMinCarta1 
      param->MinCarta2 := xMinCarta2 
      param->MinCarta3 := xMinCarta3 
      param->MinCartB1 := xMinCartB1 
      param->MinCartB2 := xMinCartB2 
      param->MinCartB3 := xMinCartB3 
      param->CartaTarj1 := xCartaTarj1 
      param->CartaTarj2 := xCartaTarj2 
      param->CartaTarj3 := xCartaTarj3 
      param->MontoRes  := xMontoRes 
      param->DomSegInf := xDomSegInf 
      param->EmpSegInf := xEmpSegInf 
      param->GGC       := xGGC
      param->GGC1      := xGGC1
      param->GASTOJUD  := xGastoJud
      param->(dbunlock())
      param->(dbcommit())
      exit
   endif
enddo
Return

Procedure tasasbcra()
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
While .t.
   xPeri:= substr(dtoc(fstday(mydate())-1),4)
   xTasa:= 0
   xComunicacion:= 0
   nRecu(5,5,22,70)
   @ 6,6 Say "Periodo:" Get xPeri Picture "99/9999" valid !empty(ctod("01/"+strtran(xPeri," ","0")))
   @ 7,6 Say "Tasa:" Get xTasa Picture "99.99" valid xTasa>0
   @ 7,30 Say "Comunicacion B:" Get xComunicacion Picture "99999"
   @ 8,6 Say "La tasa se obtiene de www.bcra.com.ar"
   @ 9,6 Say "En la parte de Normativa - Comunicaciones"
   @10,6 Say "Tipo B y click en VER"
   @11,6 Say "Buscar la Comunicacion con fecha cerca del dia 15 que diga"
   @12,6 Say "Ref.: Limite a las tasas de interes por financiaciones vinculadas"
   @13,6 Say "a tarjetas de credito."
   @14,6 Say "y dar click en el boton que esta a la derecha"
   @15,6 Say "Y del archivo pdf que se abre tomar el periodo y la tasa"
   read
   if lastkey()==27
      exit
   endif
   xp:= ctod("01/"+strtran(xPeri," ","0"))
   xm:= month(xp)
   xy:= year(xp)
   xm+= 2
   if xm>12
      xy++
      xm-= 12
   endif
   Error("Esta tasa se va aplicar en el mes de "+str(xm,2)+"/"+str(xy,4),"para los resumenes que se emiten el 21 de ese mes","y se debe informar en transparencias el dia primero de ese mes")
   if confirm("Confirma la tasa "+str(xtasa,5,2)+" "+xPeri,{"Si","No"})==1
      if !cierres->(cmpreturn(str(xy,4)+str(xm,2),,1,.f.))
         Error("Archivo de cierres no registrado","Verifique")
	 Loop
      else
         if cierres->cerrado
	    Error("Archivo de cierres ya cerrado")
	    Loop
         endif
         if cierres->tem<>0
	    if confirm("Tasa ya registrada "+str(cierres->tasabcra,5,2)+" B"+str(cierres->combcra),{"Modifica","Deja como esta"})<>1
	       Loop
	    endif	 
	 endif
	 cierres->(nrlock())
	 //cierres->tem:= (xtasa/12*1.21*1.25)-0.03 //hasta resumen del 21/1/17
	 __TNA:= round((xtasa*1.25)-0.02,2)
	 __TEA:= (((1+((__TNA/100)/12))^12)-1)*100
	 __TPEA:= (((1+(((__TNA/2)/100)/12))^12)-1)*100
	 __TEM:= round(((1+(__TEA/100))^(30/365)-1)*100,4)
	 cierres->tem:= round(__TEM*1.21,4)
	 cierres->tna:= __TNA
	 cierres->combcra:= xcomunicacion
	 cierres->tasabcra:= xtasa
	 cierres->fectasa:= mydate()
	 cierres->usertasa:= n_userid()
	 cierres->(dbunlock())
	 cierres->(dbcommit())
	 //imprimir tasas
	 startprint(,1)
	 ?
	 ?
	 ?
	 xmarg:= space(10)
	 ? xmarg,nEXPANDE("     TASAS DE INTERES")
	 ?
	 ? xmarg,nExpande("     POR FINANCIACION DE TARJETA DE CREDITO")
	 ?
	 ? xmarg,nExpande("     FACIL CARD.")
	 ?
	 ?
	 ?
	 ?
	 ?
	 ?
	 ?
	 xm1:= xm+1
	 xy1:= xy
	 if xm1>12
	    xm1:= 1
	    xy1++
	 endif
	 ? xmarg,nExpande("PERIODO "+TMES(xm)+" "+str(xy,4)+"  VENCIMIENTO: "+TMES(xm1)+" "+str(xy1,4))
	 ?
	 ?
	 ?
	 ? xmarg,nExpande("INTERESES FINANCIEROS:   "+str(round(cierres->tna,2),5,2)  +"% TNA. | "+str(round(__TEA,2),5,2)+"% TEA.")
	 ?
	 ? xmarg,nExpande("INTERESES PUNITORIOS.:   "+str(round(cierres->tna,2)/2,5,2)+"% TNA. | "+str(round(__TPEA,2),5,2)+"% TEA.")
	 ?
	 ? xmarg,nExpande("INTERESES POR ADELANTOS: "+str(round(cierres->tna,2),5,2)  +"% TNA. | "+str(round(__TEA,2),5,2)+"% TEA.")
	 ?
	 ?
	 ?
	 ? xmarg,nExpande("LOS PRESENTES VALORES ESTAN SIN IVA.")
	 ?
	 ? xmarg,nNegrita("VER COMUNICACION BCRA B "+alltrim(str(cierres->COMBCRA)))
	 ?
	 ?
	 ?
	 ? xmarg,""
	 setTimes(.t.,24)
	 ?? "COSTO FINANCIERO TOTAL"
	 ?
	 ?
	 ?
	 ? space(22)+"C.F.T. "+alltrim(str(round(cierres->tna*1.28,2),8,2))+"%" 
	//dijo el contador antes 1.222 el 17/08/2017 cambia a 1.28 por que suma 
	//iibb y muni
	 setTimes(.f.)
	 ?
	 ? xmarg,nNegrita("ATENCION AL USUARIO")
	 ?
	 ? xmarg,nNegrita("CEBALLOS CESAR")
	 ? xmarg,nNegrita("DI SI MARIANA")
	 ? xmarg,nNegrita("BARCUNSKY MAXIMO")
	 ?
	 ? xmarg,nNegrita("LIBRO DE QUEJAS A SU DISPOSICION")
	 ?
	 ?
	 ?
	 ?
	 ?
	 ?
	 ?
	 ?
	 ? "----------------------------------------------------------------------------------"
	 ? xmarg,"Tasa de Interes BCRA: "+str(xtasa,5,2)+"% BCRA B-"+str(xcomunicacion,5)+" "+dtoc(mydate())
	 ?
	 ? xmarg,"Tasas usadas por FACIL:"
	 ? xmarg,nNegrita("TNA: "+str(round(cierres->tna,2),5,2)+"% TNA PUNIT.: "+str(round(cierres->tna,2)/2,5,2)+"%")
	 ? xmarg,"Esta tasa va a ser usada en la liquidacion que cierra el ",nNegrita(dtoc(cierres->feccierre))
	 ? xmarg,"Y vence el ",nNegrita(dtoc(cierres->fecvenc)+".- TEM:"+alltrim(str(cierres->TEM,10,4))+" (IVA INC)")
	 eject
	 endprint()
	 Error("Tasa Registrada correctamente","buscar y guardar papel impreso")
	 exit
      endif
   endif
enddo
   
Return

/*
Procedure tasasbcra()
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
While .t.
   xPeri:= substr(dtoc(fstday(mydate())-1),4)
   xTasa:= 0
   xComunicacion:= 0
   nRecu(5,5,22,70)
   @ 6,6 Say "Periodo:" Get xPeri Picture "99/9999" valid !empty(ctod("01/"+strtran(xPeri," ","0")))
   @ 7,6 Say "Tasa:" Get xTasa Picture "99.99" valid xTasa>0
   @ 7,30 Say "Comunicacion B:" Get xComunicacion Picture "99999"
   @ 8,6 Say "La tasa se obtiene de www.bcra.com.ar"
   @ 9,6 Say "En la parte de Normativa - Comunicaciones"
   @10,6 Say "Tipo B y click en VER"
   @11,6 Say "Buscar la Comunicacion con fecha cerca del dia 15 que diga"
   @12,6 Say "Ref.: Limite a las tasas de interes por financiaciones vinculadas"
   @13,6 Say "a tarjetas de credito."
   @14,6 Say "y dar click en el boton que esta a la derecha"
   @15,6 Say "Y del archivo pdf que se abre tomar el periodo y la tasa"
   read
   if lastkey()==27
      exit
   endif
   xp:= ctod("01/"+strtran(xPeri," ","0"))
   xm:= month(xp)
   xy:= year(xp)
   xm+= 2
   if xm>12
      xy++
      xm-= 12
   endif
   Error("Esta tasa se va aplicar en el mes de "+str(xm,2)+"/"+str(xy,4),"para los resumenes que se emiten el 21 de ese mes","y se debe informar en transparencias el dia primero de ese mes")
   if confirm("Confirma la tasa "+str(xtasa,5,2)+" "+xPeri,{"Si","No"})==1
      if !cierres->(cmpreturn(str(xy,4)+str(xm,2),,1,.f.))
         Error("Archivo de cierres no registrado","Verifique")
	 Loop
      else
         if cierres->cerrado
	    Error("Archivo de cierres ya cerrado")
	    Loop
         endif
         if cierres->tem<>0
	    if confirm("Tasa ya registrada "+str(cierres->tasabcra,5,2)+" B"+str(cierres->combcra),{"Modifica","Deja como esta"})<>1
	       Loop
	    endif	 
	 endif
	 cierres->(nrlock())
	 cierres->tem:= (xtasa/12*1.21*1.25)-0.03 //le quito 3 centavos para no estar al limite
	 cierres->combcra:= xcomunicacion
	 cierres->tasabcra:= xtasa
	 cierres->fectasa:= mydate()
	 cierres->usertasa:= n_userid()
	 cierres->(dbunlock())
	 cierres->(dbcommit())
	 //imprimir tasas
	 startprint(,1)
	 ?
	 ?
	 ?
	 xmarg:= space(10)
	 ? xmarg,nEXPANDE("             TASAS DE INTERES")
	 ?
	 ? xmarg,nExpande("             POR FINANCIACION DE TARJETA DE CREDITO")
	 ?
	 ? xmarg,nExpande("             FACIL CARD.")
	 ?
	 ?
	 ?
	 ?
	 ?
	 ?
	 ?
	 ? xmarg,nExpande("PERIODO "+TMES(xm)+" "+str(xy,4))
	 ?
	 ?
	 ?
	 ? xmarg,nExpande("POR INTERES SALDOS: "+str(round(cierres->tem/1.21,2)*12,5,2)+"% TFA." )
	 ?
	 ? xmarg,nExpande("                                  "+str(round(cierres->tem/1.21,2)*6,5,2)+"% TPA." )
	 ?
	 ?
	 ?
	 ? xmarg,nExpande("POR ADELANTOS:      "+str(round(cierres->tem/1.21,2)*12,5,2)+"% TFA." )
	 ?
	 ?
	 ?
	 ? xmarg,nExpande("LOS PRESENTES VALORES ESTAN SIN IVA.")
	 ?
	 ?
	 ?
	 ?
	 ?
	 ? xmarg,""
	 setTimes(.t.,24)
	 ?? "COSTO FINANCIERO TOTAL"
	 ?
	 ?
	 ?
	 ? space(22)+"C.F.T. "+alltrim(str(round(cierres->tem,2)*12,8,2))+"%"
	 setTimes(.f.)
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
	 ? "----------------------------------------------------------------------------------"
	 ? xmarg,"Tasa de Interes BCRA: "+str(xtasa,5,2)+"% BCRA B-"+str(xcomunicacion,5)+" "+dtoc(mydate())
	 ?
	 ? xmarg,"Tasas usadas por FACIL:"
	 ? xmarg,nNegrita("TFA: "+str(round(cierres->tem/1.21,2)*12,5,2)+"% TPA: "+str(round(cierres->tem/1.21,2)*6,5,2)+"%")
	 ? xmarg,"Esta tasa va a ser usada en la liquidacion que cierra el ",nNegrita(dtoc(cierres->feccierre))
	 ? xmarg,"Y vence el ",nNegrita(dtoc(cierres->fecvenc)+".- TEM:"+alltrim(str(cierres->TEM,10,4))+" (IVA INC)")
	 eject
	 endprint()
	 Error("Tasa Registrada correctamente","buscar y guardar papel impreso")
	 exit
      endif
   endif
enddo
   
Return
*/

Procedure conschxprov()
local xprov:= 0
local xfirma:= space(30)
local xcuit:= 0
xfec1:= xfec2:= mydate()

if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif

While .t.
   nRecu(2,5,24,75)
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= xprov==-1 .or. ayuprov(@xprov),xfirma:=if(xprov==-1,Space(35),proveed->nombre),xcuit:=if(xprov==-1,space(13),proveed->cuit) ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when xprov==-1
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when xprov==-1
   @ 6,6 Say "Fecha desde:" color "W+/B" get xfec1 
   @ 7,6 Say "      hasta:" color "W+/B" get xfec2 valid xfec2>=xfec1
   read
   if lastkey()==27
      exit
   endif
   //buscar todas las ordenes de pago de ese proveedor
   //entre fecha y fecha
   startprn(,1)
   aCH:= {}
   opago->(dbsetorder(2))
   opago->(dbseek(dtos(xfec1),.t.))
   while opago->(!eof() .and. fecha<=xfec2)
      if opago->prov_id==xprov 
         if opago->chterc>0 .or. opago->chprop>0
	    aAdd(aCh,{opago->id,opago->(recno())})
	 endif
      endif
      opago->(dbskip())
   enddo
   opago->(dbsetorder(1))
   ctaprov->(dbsetorder(1))
   ctaprov->(dbseek(str(xprov,10),.f.))
   while ctaprov->(!eof() .and. prov_id==xprov) 
      if ctaprov->fecha>=xfec1 .and. ctaprov->fecha<=xfec2
         if opago->(dbseek(ctaprov->nroop,.f.))
            if opago->chterc>0 .or. opago->chprop>0
	       if aScan(aCh,{|x| x[2]==opago->(recno())})==0
       	          aAdd(aCh,{opago->id,opago->(recno())})
	       endif
   	    endif
	 endif
      endif
      ctaprov->(dbskip())
   enddo   
   mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
   cheq_ter->(dbsetorder(6)) //str(nro_op,5)
   aCH:= aSort(aCH,,,{|x,y| x[1]<y[1]})
   for i:= 1 to len(aCH)
      opago->(dbgoto(aCH[i,2]))
      ? "OP:",opago->id,opago->fecha,alltrim(opago->firma),alltrim(opago->detalle)
      if opago->chterc>0
	 ? "Cheques Terceros $:",opago->chterc
         cheq_ter->(dbseek(str(opago->id,5),.f.))
	 while cheq_ter->(!eof() .and. nro_op==opago->id)
	    ? cheq_ter->nrocheque,cheq_ter->vtocheque,cheq_ter->importe_ch
            ?? " Cli: "+chCli(),"Lib: "+chLib()
	    cheq_ter->(dbskip())
	 enddo
      endif      
      if opago->chprop>0
	 ? "Cheques Propios $:",opago->chprop
         mae_bank->(dbSeek(str(opago->id,5),.f.))
         while mae_bank->(!Eof() .and. nroop==opago->id)
            ? mae_bank->nrocheque,mae_bank->NROCTABAN,mae_bank->importeche,mae_bank->vtocheque
            mae_bank->(dbSkip())
         enddo
      endif
   endfor 
   eject
   endprn()
enddo
return

procedure arreglocarta()
ctrlcart->(dbsetorder(1))
ctrlcart->(dbgobottom())
while ctrlcart->(!bof())
   xsttr:= "AC"
   if ctrlcart->titular<>0
      ast:= statustarj(ctrlcart->titular,ctrlcart->fecha)
      //{xaj,xpase,xjuicio,xjpase,xreactiva}      
      if ast[1]
         xsttr:= "EJ"
      endif	 
      if ast[2]
         xsttr:= "EJ"
      endif	 
      if ast[3]
         xsttr:= "JU"
      endif	 
      if ast[4]
         xsttr:= "JU"
      endif	 
      if ast[5]
         xsttr:= "AC"
      endif	 
      ctrlcart->(nrlock())
      ctrlcart->sttr:= xsttr
   endif
   xstcr:= "AC"
   if !empty(ctrlcart->codop)
      ast:= statuscred(ctrlcart->codop,ctrlcart->nrocred,ctrlcart->fecha)
      //return {enacj,enjuicio,incob}
      if ast[1]
         xstcr:= "EJ"
      endif
      if ast[2]
         xstcr:= "JU"
      endif
      if ast[3]
         xstcr:= "IN"
      endif
   endif
   ctrlcart->(dbskip(-1))
   work()
enddo
return

function statuscred(xcod,xnrocred,xfec)
local enajc:= .f.
local incob:= .f.
local enjuicio:= .f.
enajc:= En_ajc(xcodop,xnrocred)
if enajc
   if caj_cred->fecha>xfec
      enajc:= .f.
   endif
endif
if enajc
   if !empty(caj_cred->fec2) .and. caj_cred->fec2<=fec
      enjuicio:= .t.
   endif
   incob:= !empty(caj_cred->fec3) .and. caj_cred->fec3<=fec
   if !incob
      if incob->(dbseek(caj_cred->codop+str(caj_cred->nrocred),.f.))
         while incob->(!eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
            if incob->fecha<=xfec
               incob:= !empty(incob->fec3)
	    endif
	    incob->(dbskip())
	 enddo
      endif
   endif	       
else
   incob:= .f.
   enjuicio:= .f.
endif
return {enacj,enjuicio,incob}

function statustarj(xtitu,xfec)
   xaj:= En_ajt(xtitu,nil,tarjetas->(cmpreturn(xtitu,{|| ntarj},1,.f.)))
   xpase:= .f.
   xjuicio:= .f.
   xjpase:= .f.
   xreactiva:= .f.
   if xaj
      if !empty(caj_Tarj->fec2)
         if caj_tarj->Fec2 <= xfec
            xjuicio:= .t.
         endif
         if caj_tarj->fec2==xfec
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
                  if cam_abo->fecha <= xfec
                      xjuicio := .t.
                  endif
                  if cam_abo->fecha == xfec
                      xjpase:= .t.
                  endif
			   
  	       endif
            else
               if caj_tarj->fecabog <= xfec
                  xjuicio := .t.
               endif
               if caj_tarj->fecabog  == xfec
                  xjpase:= .t.
               endif
            endif
         endif
      endif
      if caj_tarj->fecha>xfec
         xaj:= .f.
      endif
      if caj_tarj->fecha==xfec
         xpase:= .t.
      endif
   else
      //ver si no es alguien que volvio de EXJud
      if haj_tarj->(dbseek(xtitu,.f.,.t.))
         if haj_tarj->fecpase==xfec
	    //es un pase de extrajudicial a activo
	    xreactiva:= .t.
         else
            if haj_tarj->fecpase>xfec
               //es una reactivacion pero futura
               xaj:= .t.
               if !empty(haj_Tarj->fec2)
                  if haj_tarj->Fec2 <= xfec
                     xjuicio:= .t.
                  endif
                  if haj_tarj->fec2==xfec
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
                           if cam_abo->fecha <= xfec
                              xjuicio := .t.
                           endif
                           if cam_abo->fecha == xfec
                              xjpase:= .t.
                           endif
			   
			endif
                     else
                        if haj_tarj->fecabog <= xfec
                           xjuicio := .t.
                        endif
                        if haj_tarj->fecabog  == xfec
                           xjpase:= .t.
                        endif
                     endif
                  endif
               endif
               if haj_tarj->fecha>xfec
                  xaj:= .f.
               endif
               if haj_tarj->fecha==xfec
                  xpase:= .t.
               endif
            endif
	 endif
      endif
   endif
return {xaj,xpase,xjuicio,xjpase,xreactiva}


procedure rctrlimpu()
aSaldos:= {}
select cta_tarj
set order to 1
xtit:= 18176872
dbseek(str(xtit,8),.f.)
While !Eof() .and. titular==xtit
   xtitu:= titular
   xsaldo:= 0
   xfec:= fecmov
   while !Eof() .and. titular==xtit .and. fecmov==xfec
      if codint<>11
         xsaldo+= debe-haber
      endif
      dbSkip()
   enddo
   aAdd(aSaldos,{xsaldo,xfec,.f.})
enddo
select imputarj
set order to 1
dbseek(str(xtit,8),.f.)
While !Eof() .and. titular==xtit
   xtitu:= titular
   xsaldo:= 0
   xfec:= fecha
   while !Eof() .and. titular==xtit .and. fecha==xfec
      xsaldo+= capital+interes+gastos+punitorios+sellados-acuenta-ajustes
      dbSkip()
   enddo
   xpos:= aScan(aSaldos,{|x| x[2]==xfec})
   if xpos==0
      Error(dtoc(xfec),str(xsaldo,10,4),"*****")
   else
      aSaldos[xpos,3]:= .t.
      if round(xsaldo,2)<>round(aSaldos[xpos,1],2)
         Error(dtoc(xfec),str(xsaldo,10,4),str(asaldos[xpos,1],10,4))
      endif
   endif
enddo
for xpos:= 1 to len(aSaldos)
   if !aSaldos[xpos,3]
      Error(dtoc(xfec),str(asaldos[xpos,1],10,4),"wwwww")
   endif
endfor
return

Procedure agrupa60()
//agrupar movcaja
//agrupar car_caja
//borrar archivo de tiras
/*
select movcaja
dbgotop()
while !eof()
   xfecha:= movcaja->fecha
   imonto:= 0
   ivalores:= 0
   ipesos:= 0
   idolar:= 0
   ibonos:= 0
   ilecop:= 0
   ieuros:= 0
   iultid:= 0
   emonto:= 0
   evalores:= 0
   epesos:= 0
   edolar:= 0
   ebonos:= 0
   elecop:= 0
   eeuros:= 0
   eultid:= 0
   while !eof() .and. fecha==xfecha
      if tipogas==60 
         nrlock()
         if ingegr=="I"
            imonto+= monto
            ivalores+= valores
            ipesos+= pesos
            idolar+= dolar
            ibonos+= bonos
            ilecop+= lecop
            ieuros+= euros
	    iultid:= id
	 else
            emonto+= monto
            evalores+= valores
            epesos+= pesos
            edolar+= dolar
            ebonos+= bonos
            elecop+= lecop
            eeuros+= euros
	    eultid:= id
         endif
	 dbdelete()
      endif
      dbskip()      
   enddo
   rr:= recno()
   if iultid>0
      ndbappend()
      movcaja->id:= iultid
      movcaja->tipogas:= 60
      movcaja->fecha:= xfecha
      movcaja->ingegr:= "I"
      movcaja->descrip:= "A CTA FUTURA RENDICION LE"
      movcaja->monto:= imonto
      movcaja->valores:= ivalores
      movcaja->pesos:= ipesos
      movcaja->dolar:= idolar
      movcaja->bonos:= ibonos
      movcaja->lecop:= ilecop
      movcaja->euros:= ieuros      
   endif
   if eultid>0
      ndbappend()
      movcaja->id:= iultid
      movcaja->tipogas:= 60
      movcaja->fecha:= xfecha
      movcaja->ingegr:= "E"
      movcaja->descrip:= "A CTA FUTURA RENDICION LE"
      movcaja->monto:= emonto
      movcaja->valores:= evalores
      movcaja->pesos:= epesos
      movcaja->dolar:= edolar
      movcaja->bonos:= ebonos
      movcaja->lecop:= elecop
      movcaja->euros:= eeuros      
   endif
   dbgoto(rr)
enddo
*/
/*
select car_caja
dbsetorder(3) //codigo+fecha
dbseek(" 60",.f.)
dbskip()
fin:= .f.
while !fin
   xfecha:= fecha
   xdebe:= 0
   xhaber:= 0
   ui:= 0
   ut:= 0
   while !eof() .and. codigo==60 .and. fecha==xfecha
      xdebe+= debe
      xhaber+= haber
      nrlock()
      dbdelete()
      ui:= interno
      ut:= traspaso
      dbskip()
   enddo
   if !(!eof() .and. codigo==60)
      fin:= .t.
   endif
   nsay(1,1,dtoc(xfecha))
   rr:= recno()
   if xdebe<>0
      ndbappend()
      car_caja->codigo:=60
      car_caja->fecha:= xfecha
      car_caja->debe:= xdebe
      car_caja->nota:= "A CTA FUTURA RENDICION LEGALES"
      car_caja->interno:= ui
      car_caja->traspaso:= ut
   endif
   if xhaber<>0
      ndbappend()
      car_caja->codigo:=60
      car_caja->fecha:= xfecha
      car_caja->haber:= xhaber
      car_caja->nota:= "A CTA FUTURA RENDICION LEGALES"
      car_caja->interno:= ui
      car_caja->traspaso:= ut
   endif
   dbgoto(rr)
enddo
dbunlockall()
dbcommitall()
*/
return

Function cr_ctrlseven()
local rta:= ""
if !empty(mae_cred->ctrlseve)
    do case
    case mae_cred->ctrlseve=="S"
	rta:= "-NCS-"
    case mae_cred->ctrlseve=="G"
        rta:= "-NCG-"
    case mae_cred->ctrlseve=="A"
	rta:= "-NCSG-"
    endcase
endif
Return rta

Function tr_ctrlseven()
local rta:= ""
if tarjetas->ctrlseve=="N" 
    rta:= "-NCS-"
endif
return rta

Procedure nocontrolaseven()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xCod:= space(3)
   xCre:= 0
   xTarj:= space(19)
   xMotivo:= space(60)
   nRecu(5,5,10,70)
   @ 6,6 Say "CODIGO:" Get xCod Picture "@!"
   @ 7,6 Say "CREDITO:" Get xCre Picture "9999999999"
   @ 8,6 Say "TARJETA:" Get xTarj Picture "99-99-99999999-99!!" when empty(xCod) valid !empty(xtarj)
   @ 9,6 Say "MOTIVO:" Get xMotivo Picture "@!" valid !empty(xMotivo)
   Read
   if lastkey()==27
      exit
   endif
   if !empty(xCod) 
      sele Mae_Cred
      set order to 3
      if !dbseek(xcod+str(xCre,10),.f.)
         Error("Credito no encontrado")
         Loop
      endif
      if !empty(mae_cred->ctrlseve)
         do case
         case mae_cred->ctrlseve=="S"
            Error("No controla seven del solicitante")
         case mae_cred->ctrlseve=="G"
            Error("No controla seven del garante")
         case mae_cred->ctrlseve=="A"
            Error("No controla seven del solicitante ni el garante")
         endcase
      endif
      xopc:= confirm("Seleccione:",{"No controlar seven","No controlar Solic","No controlar Garante","Controlar Seven"},5,5,"M")
      if xopc>0
         mae_cred->(nrlock())
         do case 
         case xopc==1
   	    mae_cred->ctrlseve:= "A"
	    xMotivo:= "NO CONTROLAR SEVEN DE SOLICITANTE NI GARANTE. "+xMotivo
         case xopc==2
	    mae_cred->ctrlseve:= "S"
	    xMotivo:= "NO CONTROLAR SEVEN DE SOLICITANTE. "+xMotivo
         case xopc==3
	    mae_cred->ctrlseve:= "G"
	    xMotivo:= "NO CONTROLAR SEVEN DE GARANTE. "+xMotivo
         case xopc==4
	    mae_cred->ctrlseve:= " "
	    xMotivo:= "CONTROLAR SEVEN DE SOLICITANTE Y GARANTE. "+xMotivo
         endcase
         mae_cred->(dbunlock())
         mae_cred->(dbcommit())
         Auditor(n_userid(),xMotivo,,xCOD,xCRE,)
      endif	 
   else
      select tarjetas
      dbsetorder(3)
      if !dbseek(xTarj,.f.)
         Error("Tarjeta No existe")
	 Loop
      endif
      if !empty(tarjetas->ctrlseve)
         if tarjetas->ctrlseve=="N" 
	    Error("No controla esta tarjeta")
	 endif
      endif         
      xopc:= confirm("Seleccione:",{"No controlar seven","Controlar Seven"},5,5,"M")
      if xopc>0
         tarjetas->(nrlock())
         do case 
         case xopc==1
   	    tarjetas->ctrlseve:= "N"
         case xopc==2
	    tarjetas->ctrlseve:= " "
         endcase
         tarjetas->(dbunlock())
         tarjetas->(dbcommit())
         Auditor(n_userid(),if(xopc==1,"NO CONTROLAR SEVEN ","CONTROLAR SEVEN ")+xMotivo,tarjetas->ntarj,,,tarjetas->dni)
      endif	 
   endif
enddo   
return

Procedure ArrePag()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xCod:= space(3)
   xCre:= 0
   xPD:= " "
   xPS:= " "
   nRecu(5,5,10,70)
   @ 6,6 Say "CODIGO:" Get xCod Picture "@!"
   @ 7,6 Say "CREDITO:" Get xCre Picture "9999999999"
   Read
   if lastkey()==27
      exit
   endif
   sele Mae_Cred
   set order to 3
   if !dbseek(xcod+str(xCre,10),.f.)
      Error("Credito no encontrado")
      Loop
   endif
   statpag->(dbsetorder(1))
   if !statpag->(dbseek(xcod+str(xcre,10),.f.))
      Error("Credito no esta destruido")
      Loop
   endif
   if statpag->codint<>2
      Error("Credito no esta destruido")
      Loop
   endif
   if confirm("Pagare destruido",{"Sigue destruido","Anula Destruccion"})==2
   statpag->(nrlock())
   nromen:= statpag->idmens
   mensajes->(dbsetorder(1))
   mensajes->(dbseek(str(mae_cred->codsolic,8),.f.))
   while mensajes->(!eof() .and. codigo==mae_cred->codsolic)
      if mensajes->codint==3 .and. mensajes->id==nromen
         mensajes->(nrlock())
	 mensajes->(dbdelete())
	 exit
      endif
      mensajes->(dbskip())
   enddo
   statpag->(dbdelete())
   dbunlockall()
   dbcommitall()
   endif
enddo
Return


Procedure EntregaPagares()
//entregar solo si esta cancelado
if !n_Login()
   Return
endif
/*
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
*/
xdni:= _UltDni
While .t.
   Cre:= 0
   Cod:= "   "
   xObs:= Space(35)
   nrecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xDni  Valid {|| AyuCli(@xdni), verCredito(xDni,@Cre,@Cod), .t. } Picture "99999999"
   @ 7,6 Say "CODIGO:" Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 8,6 Say "CREDITO:" Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   @ 9,6 Say "OBS:" Get xObs Picture "@!"
   Read
   if LastKey()<>13
      exit
   endif
   //primero ver que el credito
   //este cancelado
   //que no este en legales
   //y que no lo haya entregado antes
   xError:= .f.
   if !(Mae_Cred->Propio$NOPROPIO)
      if Empty(mae_Cred->cancelado)
         if en_ajc(mae_cred->codop,mae_Cred->nrocred)
            if !str(caj_cred->abogado,1)$"0456"
               xError:= .t.
               Error("Credito esta en legales")
            else
               if empty(caj_cred->cancela)
                  xError:= .t.
                  Error("Credito no esta cancelado")
	       endif
            endif
         else
            if mae_cred->CuotAdeu==0
               if str(statusacta(),1)$"12"
                  xError:= .t.
                  Error("Acta sin cancelar")
	       endif
	    else
               xError:= .t.
               Error("Credito no esta cancelado")
            endif
         endif
      endif
   else
      xError:= .t.
      Error("Credito no es de Facil")
   endif
   if !xError
      //buscar si ya esta entregado
      //o destruido
      if statpag->(dbseek(cod+str(cre,10),.f.))
         do case
	 case statpag->codint==1
            xError:= .t.
            Error("Pagare entregado el "+dtoc(statpag->fecha),statpag->obs,n_whoami(statpag->userid))
	 case statpag->codint==2
            xError:= .t.
            Error("Pagare destruido el "+dtoc(statpag->fecha),statpag->obs,n_whoami(statpag->userid))
         otherwise
	    xError:= .t.
	    Error("Error en pagare")	    
	 endcase
      endif
   endif
   if !xError
      nromen:= actrecurso(61)
      mensajes->(ndbAppend())
      mensajes->id:= nromen
      mensajes->FECHA:= myDate()
      mensajes->CODIGO:= mae_cred->codsolic
      mensajes->MENSAJE:= "PAGARE ENTREGADO CRED.: "+alltrim(cod)+"/"+alltrim(str(cre))
      mensajes->CODINT:= 1
      mensajes->userid:= n_UserId()
      if !empty(xObs)
         mensajes->(ndbAppend())
         mensajes->id:= nromen
         mensajes->FECHA:= myDate()
         mensajes->CODIGO:= mae_cred->codsolic
         mensajes->MENSAJE:= xObs
         mensajes->CODINT:= 2
         mensajes->userid:= n_UserId()
      endif
      statpag->(ndbappend())
      statpag->codigo:= mae_cred->codsolic
      statpag->fecha:= mydate()
      statpag->idmens:= nromen
      statpag->obs:= xobs
      statpag->codop:= cod
      statpag->nrocred:= cre
      statpag->codint:= 1 //1 es entregado. 2 es destruido.
      statpag->userid:= n_UserId()
      dbunlockall()
      dbCommitall()
      
      Error("Mensaje Grabado")
   endif
enddo
Return

Procedure DestruPag()
//listado de pagares para destruir por no haberse retirado antes
//como solo tenemos informacion de la entrega de pagares
//a partir del 1/6/2009
//buscar creditos cancelados desde el 1/6/2009 hasta el dia xx (dia de hoy - 60 dias)
//luego ver si estos pagares no fueron destruidos o entregados o sellados
//y en ese caso se procede la destruccion automatica
//y listado 
local narea
local scr:= saveScreen()
conhoj:= 0
ante:= ""
xCS:=' '
/*
select mensajes
dbsetorder(2)
dbseek(dtos(date()),.f.)
while !eof()
   if codint==3
      nrlock()
      dbdelete()   
   endif
   dbskip()
enddo
select statpag
dbgotop()
while !eof()
  if fecha==date() .and. codint==2
      nrlock()
      dbdelete()   
   endif
   dbskip()
enddo     
dbunlockall()
dbcommitall()
*/

fec1:=ctod("01/06/2009") //esto fue la primera vez  
//ahora hay que buscar en mensajes cuando fue la ultima vez que se destruye pagare
mensajes->(dbsetorder(2)) //ordenado por fecha
dbseek(dtos(fec1),.f.)
while !eof()
   if codint==3
      fec1:= fecha
   endif
   dbskip()
   work()
enddo
fec1:= fec1-59
fec2:=myDate()-60
if confirm("Destruccion de pagares Cancelados entre: "+dtoc(fec1)+"-"+dtoc(fec2),{"No","Si"})<>2
   return
endif
    startprn(,1)
    idp:= addproceso("DESTRUCCION DE PAGARES","Cancelados entre:"+dtoc(fec1)+"-"+dtoc(fec2)+".- "+if(prdev(),"POR PANTALLA","POR IMPRESORA"))
    aStru:= {}
    aadd(astru, {"status","N",1,0}) //1 activo $ - 2 ex jud $ - 3 activo u$s - 4 ex.jud u$s - 5 abogado
    aadd(astru, {"codop" ,"C",3,0})
    aadd(astru, {"nrocred","N",10,0})
    aadd(astru, {"codsolic","N",8,0})
    aadd(astru, {"seven","C",2,0})
    aadd(astru, {"destruir","C",1,0})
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
      	if statpag->(dbseek(cta_cte->(codop+str(nrocred,10)),.f.))
         	//pagare destruido o entregado
			cta_cte->(dbskip())
			work()
			loop
      	endif
      	if ctrlpag->(dbseek(cta_cte->(codop+str(nrocred,10)),.f.))
         	//pagare sellado
         	cta_cte->(dbskip())
	 		work()
	 		loop
      	endif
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
        	       xSeven:='  '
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
       if statpag->(dbseek(cobdolar->(codop+str(nrocred,10)),.f.))
          //pagare destruido o entregado
          cobdolar->(dbskip())
 	  work()
	  loop
       endif
       if ctrlpag->(dbseek(cobdolar->(codop+str(nrocred,10)),.f.))
          //pagare sellado
          cobdolar->(dbskip())
 	  work()
	  loop
       endif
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
         if statpag->(dbseek(caj_cred->(codop+str(nrocred,10)),.f.))
            //pagare destruido o entregado
            caj_cred->(dbskip())
   	    work()
	    loop
         endif
         if ctrlpag->(dbseek(caj_cred->(codop+str(nrocred,10)),.f.))
            //pagare sellado
            caj_cred->(dbskip())
 	    work()
	    loop
         endif
         sele mae_cred
         set order to 3
         dbseek(caj_cred->(codop+str(nrocred)),.f.)
         if cuotadeu=0
            if str(caj_cred->abogado,1)$"0456" .or. caj_cred->abogado==30
               xej:= 1
            else
               xej:= 2
            endif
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
            endif
         endif
      endif
      sele caj_cred
      Work()
      skip
    enddo
    //impresion
    Select (narea)
    set filter to status<>5
    Go Top
    tit_canc(.t.)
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
             tit_canc(.t.)
          endif
          sele Mae_Cred
          set order to 3
          seek (narea)->(codop+str(nrocred)+str(codsolic,8))
          ? ncomprime("  "+codop+"   "+str(nrocred,10)+"     "+dtoc(fecalta)+"     "+str(codsolic,8)+"    "+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))+;
            " "+str(impcuota*cuotas,10,2))
	  cod:= mae_cred->codop
	  cre:= mae_cred->nrocred    
          nromen:= actrecurso(61)
          mensajes->(ndbAppend())
          mensajes->id:= nromen
          mensajes->FECHA:= myDate()
          mensajes->CODIGO:= mae_cred->codsolic
          mensajes->MENSAJE:= "PAGARE DESTRUIDO CRED.: "+alltrim(cod)+"/"+alltrim(str(cre))
          mensajes->CODINT:= 3
          mensajes->userid:= n_UserId()
          statpag->(ndbappend())
          statpag->codigo:= mae_cred->codsolic
          statpag->fecha:= mydate()
          statpag->idmens:= nromen
          statpag->obs:= ""
          statpag->codop:= cod
          statpag->nrocred:= cre
          statpag->codint:= 2 //1 es entregado. 2 es destruido.
          statpag->userid:= n_UserId()
          Select (narea)
          Skip
       enddo
    EndDo
    eject
    endproceso()
    endprn()
    dbunlockall()
    dbCommitall()
    Select (narea)
    nuse()
    ferase(tmp)
    ferase(tmpntx)
restore screen from scr
Return 

Function ctacteCE()
startprn()
select cambioch
dbsetorder(0)
set filter to cliente==7598
dbgotop()
? "Listado de Cta Cte de Cobro Expres",mydate()
? "Fecha    Comprobante       Importe Cheque Obs"
while !eof()
    ? CambioCh->Fecha,;
      CambioCh->Compr,;
      CambioCh->TOTAL
   xfact:= cambioch->compr      
   cheq_ter->(dbsetorder(8))
   if cheq_ter->(dbseek(xfact,.f.))          
      ?? "",cheq_ter->nrocheque
      if cheq_ter->cliente<>7598
         ?? "Error en cliente",cheq_ter->cliente
      endif      
      if cheq_ter->importe_ch<>cambioch->total
         ?? "Error en importe",cheq_ter->importe_ch
      endif
   else
      ?? " Sin cobrar"
   endif
   dbskip()
enddo
set filter to
eject()
endprn()
Return

Function _tem(a,m)
if a==nil
   return param->tem
else
   //buscar en archivo de cierres
   cierres->(dbsetorder(1))
   if cierres->(dbseek(str(a,4)+str(m,2),.f.)) .and. cierres->tem<>0
      return cierres->tem/1.21
   else      
      return param->tem
   endif
endif

Function buscarcheque(xCheque,xFact,aCheq_Ter)
local aRta:= {}
local xid
local aParam:= {}
aCheq_Ter:= {}
aAdd(aParam,{"FACTURA",xFact})
aAdd(aParam,{"CHEQUE",xCheque})
xid:= qpr("SEEKCHEQUETER",aParam)
//esperar la respuesta.
mendesde("aguarde hasta recibir respuesta del servidor",time(),str(xid))
while !file("rta/"+strzero(xid,8)+".txt.rta")
   hb_idlestate()
enddo
menhasta()
aRta:= leerrta("rta/"+strzero(xid,8)+".txt.rta")
aCheq_Ter:= aClone(aRta)
return respuesta(aRta,"ENCONTADO")[2]=="SI"

Function buscarcambioch(xFact,aCambioCH)
local aRta:= {}
local xid
local aParam:= {}
aCambioch:= {}
aAdd(aParam,{"FACTURA",xFact})
xid:= qpr("SEEKCAMBIOCH",aParam)
//esperar la respuesta.
mendesde("aguarde hasta recibir respuesta del servidor",time(),str(xid))
while !file("rta/"+strzero(xid,8)+".txt.rta")
   hb_idlestate()
enddo
menhasta()
aRta:= leerrta("rta/"+strzero(xid,8)+".txt.rta")
aCambioch:= aClone(aRta)
return respuesta(aRta,"ENCONTADO")[2]=="SI"

Procedure CobroCE()
local xfact:= "A-1-"+space(11)
local xch:= space(10)
local xbco:= space(3)
local xvto:= mydate()
local aCambioch:= {}
local aCheq_ter:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
Error("Esta opcion es para cobrar a Cobro Express","las comisiones ya facturadas")
While .t.
   nRecu(5,5,14,70,"Cobro Express Cobranza")
   @ 8,6 Say "Factura Nro:" Get xFact Picture "@!" valid cambioch->(cmpreturn(xFact,,1,.f.)) .and. cambioch->mutuo .and. empty(cambioch->fechaop) .and. !cheq_ter->(cmpreturn(left(xFact,12),,8,.f.))
   aCambioch:= {}
   aCheq_ter:= {}
//   @ 8,6 Say "Factura Nro:" Get xFact Picture "@!" valid buscarcambioch(xFact,@aCambioCH) .and. respuesta(aCambioCh,"MUTUO")[2]=="S" .and. empty(ctod(respuesta(aCambioCH,"FECHAOP")[2])) .and. respuesta(aCambioCH,"CHEQUEFACT")[2]=="NO"
   Read
   if lastkey()==27
      exit
   endif
   xtotal:= cambioch->total
   //xtotal:= val(respuesta(aCambioCH,"TOTAL")[2])
   xEfe:= 0
   @ 9,6 Say "Importe de la Factura: "+str(xtotal,10,2)
   @10,6 Say "Efectivo:" Get xEfe Picture "9999999.99" valid xEfe>=0
   @11,6 Say "Cheque:" Get xCh Picture "@!" valid !empty(xCh) .and. !cheq_ter->(cmpreturn(xch,,2,.f.)) when xEfe<xtotal
   //aCheq_ter:= {}
   //@11,6 Say "Cheque:" Get xCh Picture "@!" valid !empty(xCh) .and. !buscarcheque(xCh,"",@aCheq_Ter) when xEfe<xtotal
   @12,6 Say "Vto:" Get xVto valid !empty(xvto) when !empty(xCh)
   @13,6 Say "Bco:" Get xBco Picture "@!" valid ayubco(xBco) when !empty(xCh)
   Read
   if lastkey()==27
      Loop
   endif
   if confirm("Grabar",{"Si","No"})!=1
      loop
   endif
   //////////////////////////
   cambioch->(nrlock())
   if xEfe>0
      xcomp:= xfact
      xdeta:= "TINSA S.A."
      xmonto:= xEfe
      xingegr:= "I"
      xtipo:= 560
      while .t.
         aFP:= FormaPago(xMonto,0,.t.,.t.,.f.,0,.t.)
         if empty(aFP)
            Loop
         else
	    exit
         endif
      enddo
      
      cambioch->fechaop:= mydate()
      /*
      aParam:= {}
      aAdd(aParam,{"REGISTRO",val(respuesta(aCambioCH,"REGISTRO")[2])})
      aAdd(aParam,{"FECHA",mydate()})
      qpr("ACTUCAMBIOCH",aParam)
      */
      
      xid:= ActRecurso(42)
      movcaja->(ndbAppend())
      movcaja->ID         := xid
      movcaja->CAJA       := __caja
      movcaja->TIPOGAS    := xtipo
      movcaja->FECHA      := myDate()
      movcaja->HORA       := time()
      movcaja->INGEGR     := xingegr
      movcaja->NROCOMP    := xcomp
      movcaja->DESCRIP    := xdeta
      movcaja->MONTO      := xmonto
      movcaja->pesos := aFP[3]
      movcaja->dolar := aFP[4]
      movcaja->bonos := aFP[5]
      movcaja->lecop := aFP[14]
      movcaja->userid:= n_userid()
      movcaja->numtira:= prntira(aFP,alltrim(str(movcaja->id)),movcaja->fecha,if(xingegr=="I","ING.","EGR.")+alltrim(xdeta),,.t.,n_userid())
      dbunlockall()
      dbcommitall()
      Error("MOVIMIENTO REGISTRADO N§ "+Str(xid,7))
   endif
   if !empty(xch)   
   /*
      aParam:= {}
      aAdd(aParam,{"REGISTRO",val(respuesta(aCambioCH,"REGISTRO")[2])})
      aAdd(aParam,{"FECHA",mydate()})
      aAdd(aParam,{"CHEQUE",7598,xch,xbco,xvto,xtotal-xefe,xfact})
      qpr("ACTUCAMBIOCH",aParam)*/
      
      cambioch->fechaop:= mydate()
      CHEQ_TER->(ndbappend())
      CHEQ_TER->cliente    := 7598
      CHEQ_TER->cli2       := 7598
      CHEQ_TER->nrocheque  := xch
      CHEQ_TER->codbanco   := xbco
      CHEQ_TER->vtocheque  := xvto
      CHEQ_TER->cond_cheq  := "1"
      CHEQ_TER->importe_ch := xtotal-xEfe
      CHEQ_TER->fechacarga := mydate()
      CHEQ_TER->NroFactura := xFact
      dbcommitall()
      dbunlockall()
   endif    
   
EndDo
Return

Procedure FactCE()
Local xMonto:= 0
Local xIva:= 0
Local xTotal:= 0
Local xPeri:= "       "
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
Error("Esta opcion es para facturar a Cobro Express","las comisiones obtenidas")
while .t.
   nRecu(5,5,14,70,"Cobro Express Facturacion")
   _obs:= "                                              "
   @ 8,6 Say "Monto Neto de Comision:" Get xMonto Picture "9999999.99"
   @ 9,6 Say "                   IVA:" Get xIva when {|| xIva:= round(xMonto*.21,2),.t.} Picture "9999999.99"
   @10,6 Say "                 Total:" Get xTotal when {|| xTotal:= xMonto+xIva,.f.} Picture "9999999.99"
   @11,6 Say "Periodo:" Get xPeri Picture "99/9999" valid !empty(ctod("01/"+xPeri))
   @12,6 Say "Concepto:" Get _obs
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma Factura de Comisiones",{"No","Si"})==2
      dnroFact:= ActRecurso(33)
      dPrefijo:= "A-1-"
      if empty(_obs)
         aLista:= {"en concepto de comisiones ganadas del periodo: "+xperi}
      else
         aLista:= {alltrim(_obs)+" "+xperi}
      endif
      totventa:= 0
      totfg:= 0
      totcomis:= xMonto
      totiva:= xIva
      totivani:= 0
      tipoiva:= 1 //inscripto

      CambioCh->(ndbAppend())
      CambioCh->Fecha:= mydate()
      CambioCh->Compr:= dPrefijo+AllTrim(Str(dNroFact))
      CambioCh->Cliente:= 7598
      CambioCh->Nombre:= "TINSA S.A."
      CambioCh->Cuit:= "30-70758637-7"
      CambioCh->TipoCont:= 1
      CambioCh->Neto := totComis
      CambioCh->IVAINS:= totiva
      CambioCh->TOTAL:= totComis+totIva+totIvaNI
      CambioCh->Capital:= 0
      CambioCh->fondogar:= 0
      CambioCh->mutuo:= .t.
      dbunlockall()
      dbcommitall()
      
      Imprime_CE(pLaser,1,dPrefijo,dNroFact,aLista,totventa,totfg,totcomis,totiva,totivani,tipoiva)
      
   endif
enddo
Return

Function Imprime_CE(lpt,tprn,dPrefijo,xFactura,aListCh,totventa,totfg,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo)
local aComp:= {"ORIGINAL","DUPLICADO","TRIPLICADO","CUADRUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0,copi:= 3,i,iii
Local CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "}
Error("INSERTE FACTURA "+dPrefijo+AllTrim(Str(xfactura,8)),"EN LA LASER")
xsigno:= 1
StartPrint(lpt,tprn)
for i:= 1 to copi
   ?
   ?
   ? Space(57),nNegrita(dtoc(mydate()))
   ? Space(57),nNegrita(dPrefijo+AllTrim(Str(xfactura,8)))
   ?
   ?
   ?
   ? 
   ? nNegrita("                    TINSA S.A.")
   ?
   ? nNegrita("                    BELGRANO 253 - (2300) RAFAELA - SANTA FE")
   ? nNegrita("                    30-70758637-7")
   ? nNegrita("                    RESPONSABLE INSCRIPTO")
   ?
   ?
   ?
   ?
   ?
   ?
   For iii:= 1 to len(aListCh)
      ? nNegrita(aListch[iii])
   EndFor
   For iii:= len(aListCh)+1 to 32
     ?
   EndFor
         ?
         ?
         ?
         ? nNegrita("      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
         ? nNegrita("      Firma, documento y aclaraci¢n.")
         ?
         ? nNegrita("                                                                 "+Str(totcomis,11,2))
         xivains:= totiva
         xivanoins:= totivani
         xtotal:= round(totcomis+totiva+totivani,2)
         ?
         ?
         ?
         ?
         ? nNegrita(" "+Str(totVenta,10,2)+" "+Str(TotComis,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(0,8,2)+" "+Str(0,8,2)+" "+Str(xTotal,13,2))
   Eject
endfor
EndPrint()
Return


Function GetBanco(x)
Return bancos->(cmpreturn(x,{|| denombanco},1,.f.))

Function ArreglaReloj()
local nUserID:= space(8)
local nUsuario:= ""
local dFec:= mydate()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Usuario:" Get nUserId Picture "@!" valid ayuuser(@nUserId,@nUsuario)
   read
   if lastkey()==27
      exit
   endif
   @ 7,6 Say "Nombre: "+nUsuario
   @ 8,6 Say "Fecha:" Get dFec valid !empty(dFec)
   Read
   if lastkey()==27
      loop
   endif
   //buscar el dia en el reloj
   aRec:= {}
   aMarca:= {}
   select reloj
   if dbSeek(nUserID+dtos(dFec),.f.)
      while !eof() .and. userid==nUserID .and. fecha==dFec
         aAdd(aMarca,hora)
         aAdd(aRec,recno())
         dbskip()
      enddo
   endif
   aAdd(aMarca,"Agregar")
   xop:= confirm("Seleccione",aMarca,9,6,"M")
   if xop==0
      Loop
   endif
   if xop==len(aMarca)
      //es un agregado
      cHora:= "  :  :  "
      @ 9,6 Say "Hora:" Get cHora Picture "99:99:99"
      read
      if lastkey()==27
         loop
      endif
      reloj->(ndbappend())
      reloj->userid := nUserID
      reloj->fecha  := dFec
      reloj->hora   := cHora
      dbunlockall()
      dbcommitall()
   else
      //es una modificacion
      reloj->(dbgoto(aRec[xop]))
      cHora:= reloj->hora
      @ 9,6 Say "Hora:" Get cHora Picture "99:99:99"
      read
      if lastkey()==27
         loop
      endif
      reloj->(nrlock())
      reloj->hora:= cHora
      dbunlockall()
      dbcommitall()
   endif
enddo
Return

Function AyuUser(xid,nU)
local rta:= .f.
sl=select()
SetOpenIndex(.f.)
nuse("/datos/login/seg/N_User",{"/datos/login/seg/n_user1"},.t.,.t.,,"N_User")
SetOpenIndex(.t.)
select n_user
set filter to !(password="FALSE")
if empty(xid)
   if ayuda2("CODIGO DESCRIPCION","usuario+'³'+login",,"n_user",{{"Codigo:",1}})
      xid:= n_user->usuario
      rta:= .t.
   else
      rta:= .f.
   endif
else
   rta:= n_user->(dbSeek(xid,.f.))
endif
if rta
   nU:= n_user->login
else
   nU:= ""
endif
select n_user
set filter to
nuse()
select (sl)
return rta



Function PrnTiraAbo(xdni)
local fh
local rn:= mae_cli->(recno())
local acuenta:= {}
local i
if mae_cli->(cmpreturn(xdni,,1,.f.))
   //busco si tiene tarjeta en abogado
   if en_ajt(xdni)
      if t_en_abo()
         aAdd(acuenta,{"TARJETA FACIL CARD",caj_tarj->abogado})
      endif
   endif
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(xdni,.f.))
   While mae_cred->(!Eof() .and. codsolic==xdni)
      if !mae_cred->propio$NOPROPIO
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
	    if !empty(caj_cred->fec2) .and. empty(caj_cred->cancela)
               aAdd(acuenta,{"CREDITO: "+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred)),caj_cred->abogado})
	    endif
	 endif
      endif
      mae_cred->(dbSkip())
   enddo
   mae_cred->(dbSetOrder(2))
   mae_cred->(dbSeek(xdni,.f.))
   While mae_cred->(!Eof() .and. codgara==xdni)
      if !mae_cred->propio$NOPROPIO
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
	    if !empty(caj_cred->fec2) .and. empty(caj_cred->cancela)
               aAdd(acuenta,{"GAR. CREDITO: "+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred)),caj_cred->abogado})
	    endif
	 endif
      endif
      mae_cred->(dbSkip())
   enddo
   mae_cred->(dbSetOrder(1))
   if len(acuenta)>0
      while file(__tiraaux)
      enddo
      fh:= fCreate(__tiraaux)
      fWrite(fh,"********* FACIL S.A. *********"+chr(13)+chr(10))
      fWrite(fh,"CLIENTE: "+alltrim(mae_cli->nombre)+""+chr(13)+chr(10))
      fWrite(fh,"DNI: "+str(mae_cli->codigo)+""+chr(13)+chr(10))
      for i:= 1 to len(acuenta)
         abogado->(cmpreturn(acuenta[i,2],,1,.f.))
         fWrite(fh,"******************************"+chr(13)+chr(10))
         fWrite(fh,"CUENTA: "+acuenta[i,1]+""+chr(13)+chr(10))
         fWrite(fh,"ABOGADO: DR. "+alltrim(abogado->nombre)+""+chr(13)+chr(10))
         fWrite(fh,"DOMICILIO: "+alltrim(abogado->domicilio)+""+chr(13)+chr(10))
         fWrite(fh,"BARRIO: "+alltrim(barrios(abogado->barrio))+""+chr(13)+chr(10))
         fWrite(fh,"LOCALIDAD: "+alltrim(abogado->localidad)+""+chr(13)+chr(10))
         fWrite(fh,"******************************"+chr(13)+chr(10))
         fWrite(fh,""+chr(13)+chr(10))
      endfor
      fClose(fh)
      grabatira(__tiraaux)
      __t:= spooler_tira(__tiraaux,__tira)
   endif
endif
Return

procedure grabatira(__tiraaux,imprime) //imprime falso no sale en el visor de tiras
local ca:= select()
local __txt:= memoread(__tiraaux)
local __reng:= ""
local xid
local xhora:= time()
local xpv:= .t.
ifnil(@imprime,.t.)
tiras->(dbgobottom())
xid:= tiras->id+1
while !empty(__txt)
    __pos:= at(chr(10),__txt)
    if __pos==0
	__reng:= __txt
	__txt:= ""
    else
	__reng:= left(__txt,__pos-3)
	__txt:= substr(__txt,__pos+1)
    endif
    if !empty(__reng)
      tiras->(ndbappend())
      tiras->cab:= xpv
      xpv:= .f.
      tiras->id:= xid
      tiras->fecha:= date()
      tiras->hora:= xhora
      tiras->reng:= __reng
      if !imprime
         tiras->userid_vis:= "RECXBANCO"
         tiras->fecha_vis:= date()
         tiras->hora_vis:= xhora
      endif
      tiras->(dbunlock())
      tiras->(dbcommit())
    endif
enddo
select (ca)
return

Procedure MovVales()
local xCadete:= Space(20)
local xImporte:= 0
local fh:= 0
local xid:= 0
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xCadete:= Space(20)
   xDetalle:= Space(50)
   xImporte:= 0
   nRecu(5,5,10,70)
   @ 7,6 Say "Cadete:" Get xCadete Picture "@!"
   @ 8,6 Say "Importe:" Get xImporte Picture "999999999.99" valid xImporte>0
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma datos:",{"Si","No"})==1
      xid:= ActRecurso(66)
      movvales->(ndbappend())
      movvales->id:= xid
      movvales->fecha:= mydate()
      movvales->hora:= time()
      movvales->Cadete:= xCadete
      movvales->Importe:= xImporte
      movvales->moneda:= "P"
      movvales->caja:= __caja
      movvales->cajero:= n_userid()
      movvales->(dbunlock())
      movvales->(dbcommit())
      menDesde("Aguarde hasta que se imprima la tira")
      while file(__tiraaux)
         hb_idlestate()
      enddo
      fh:= fCreate(__tiraaux)
      fWrite(fh,"VALE N§: "+Str(movvales->id,10)+" CAJA: "+str(movvales->caja,2)+chr(13)+chr(10))
      fWrite(fh,"Fecha:"+dtoc(movvales->fecha)+" "+movvales->hora+""+chr(13)+chr(10))
      fWrite(fh,"Para: "+Alltrim(movvales->Cadete)+""+chr(13)+chr(10))
      fWrite(fh,"Monto: $"+Alltrim(Str(movvales->Importe,12,2))+""+chr(13)+chr(10))
      fWrite(fh,"Cargado Por: "+n_whoami(movvales->cajero)+""+chr(13)+chr(10))
		/*
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
      fWrite(fh,""+chr(13)+chr(10))
		*/
      fWrite(fh,"Firma de:"+Alltrim(movvales->Cadete)+""+chr(13)+chr(10))
      fClose(fh)
      grabatira(__tiraaux)
      __t:= spooler_tira(__tiraaux,__tira)
      menhasta()
   endif
enddo
Return

Procedure ConfVales()
local xID:= 0
local fh:= 0
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xID:= 0
   nRecu(5,5,12,70)
   @ 7,6 Say "Vale Nro:" Get xID Picture "9999999999" valid xid>0
   Read
   if lastkey()==27
      exit
   endif
   movvales->(dbsetorder(1))
   if !movvales->(dbseek(xID,.f.))
      Error("Vale no registrado")
      Loop
   else
      if !empty(movvales->cajerorend)
         Error("Vale ya rendido a:"+n_whoami(movvales->cajerorend))
	 Loop
      Else
         @ 8,6 Say "Cargado por: "+n_whoami(movvales->cajero)
	 @ 9,6 Say "      Fecha: "+dtoc(movvales->fecha)+" "+movvales->hora
         @10,6 Say "       Para: "+movvales->cadete
         @11,6 Say "    Importe: "+str(movvales->importe,10,2)
      endif
   endif

   if confirm("Confirma datos:",{"Si","No"})==1
      movvales->(nrlock())
      movvales->id:= xid
      movvales->fecrend:= mydate()
      movvales->horarend:= time()
      movvales->cajerorend:= n_userid()
      movvales->(dbunlock())
      movvales->(dbcommit())
   endif
enddo
Return



Function ContraAsiento(vInterno,nfecha,nInterno)

Local vRegistro:=Recno(),vBase:=Select(),vOrden:=IndexOrd()
local aParam:= {}
local xxfecha
local xxencontrado

ifnil(@nfecha,myDate())

if vInterno==nil
   aAdd(aParam,{"VINTERNO",0})
else
   aAdd(aParam,{"VINTERNO",vInterno})
endif
if nInterno==nil
   aAdd(aParam,{"NINTERNO",0})
else
   aAdd(aParam,{"NINTERNO",nInterno})
endif
aAdd(aParam,{"NFECHA",nfecha})
qpr("CONTRAASIENTO",aParam)

/*
If vInterno==Nil .Or. Empty(vInterno)
  if (nInterno<>Nil .and. nInterno>0)
     Select Car_Caja
     DbSetOrder(2)
     If !DbSeek(dtos(nfecha))
        Error("Asiento No Encontrado")
        return
     else
        vInterno:= 0
        while !eof() .and. fecha==nFecha
	   if val(nro_rec)==nInterno
	      vInterno:= Interno
	      exit
	   endif
	   dbskip()
	enddo
	if vInterno==0
	   dbsetorder(2)
	   dbgobottom()
	   while !bof()
	      if (val(nro_rec)==nInterno)
  	         vInterno:= Interno
	         exit
	      endif
	      dbskip(-1)
	   enddo
	endif
	if vInterno==0
           Error("Asiento No Encontrado")
           return
	endif
     endif
  else
     Return
  endif
Endif
Select Car_Caja
DbSetOrder(2)
if empty(vInterno)
   Error("Asiento no encontrado")
else
   xxencontrado:= .f.
   If !DbSeek(dtos(nfecha)+str(vInterno,10))	
      dbsetorder(2)
      dbgobottom()
      while !bof()
         if Interno==vInterno
            xxencontrado:= .t.
            xxfecha:= car_Caja->fecha
            DbSeek(dtos(xxfecha)+str(vInterno,10),.f.)
   	 exit
         endif
         dbskip(-1)
      enddo
   else
      xxencontrado:= .t.
   endif
   If !xxencontrado
     Error("Asiento No Encontrado")
   Else
     Base:=GetNomDbfAux("WERWE")
     Copy All To (Base) While Interno==vInterno .and. fecha==nfecha
     Use (Base) Exclusive New
     Go Top
     While !Eof()
       Temp=Debe
       if nfecha<>nil
          Replace Fecha With nFecha
       endif
       Replace Debe  With Haber
       Replace Haber With Temp
       Replace Nota  With "Anul.:"+Nota
       Skip
     Enddo
     Base2:=GetNomDbfAux("WERWE")
     Sort On Haber To (Base2)
     Use
     Select Car_Caja
     Append From (Base2)
     fErase (Base)
   Endif
endif
*/
Select (vBase)
DbSetOrder(vOrden)
DbGoTo(vRegistro)
Return

Procedure MoraInc()
select carinco
dbgotop()
while !Eof()
 if fecha==mydate()
   if !empty(codop)
      cod:= codop
      cre:= nrocred
      moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
      if !moracred->(codop+str(nroCred)==cod+Str(cre,10))
         moracred->(ndbappend())
         moracred->userid_A := "INCOB"
         replace moracred->codop    with codop
         replace moracred->nrocred  with nrocred
         replace moracred->fecha    with fecha
         replace moracred->montoCR  with deuda
         replace moracred->PLANACT  with "A"
         replace moracred->PLAN_A   with deuda
         replace moracred->fecven   with fecha+30
         moracred->(ndbunlock())
         moracred->(dbcommit())
         //veo si hay cobranzas
         cta_cte->(dbsetorder(1))
         cta_cte->(dbSeek(cod+str(cre,10),.f.))
         while cta_cte->(!eof() .and. codop==cod .and. nrocred==cre)
            if cta_cte->codint==2 .and. cta_cte->fecalt>=fecha
               //cargo recibo de moratoria
               moracpag->(ndbAppend())
               replace moracpag->codop   with cod
               replace moracpag->nrocred with cre
               replace moracpag->fecPago with cta_cte->fecalt
               replace moracpag->Recibo  with cta_cte->recibo
               replace moracpag->Monto   with cta_cte->haber
               replace moracpag->Descu   with 0
               replace moracpag->userid  with "INCOB"
               moracpag->(ndbunlock())
               moracpag->(dbcommit())
            endif
            cta_cte->(dbSkip())
         enddo
      else
         error(codop+str(nrocred),"ya esta con moratoria")
      endif
   else
      titu:= titular
      moratarj->(cmpReturn(str(titu,8)+dtos(myDate()),,1,.t.))
      //if !moratarj->(titular==titu)
         moratarj->(ndbappend())
         moratarj->userid_A := "INCOB"
         replace moratarj->titular  with titular
         replace moratarj->fecha    with fecha
         replace moratarj->montoTAR with deuda
         replace moratarj->PLAN_A   with deuda
         replace moratarj->PLANACT  with "A"
         replace moratarj->fecven   with lstday(fecha)+10
         moratarj->(ndbunlock())
         moratarj->(dbcommit())
         cta_tarj->(dbsetorder(1))
         cta_tarj->(dbSeek(str(titu,8)+dtos(carinco->fecha),.t.))
         while cta_tarj->(!eof() .and. titular==titu)
            if cta_tarj->codint==2 .or. cta_tarj->codint==10
               //cargo recibo de moratoria
               moraTPag->(ndbAppend())
               replace moratpag->userid  with "INCOB"
               replace moraTPag->Titular with titu
               replace moraTPag->FECPAGO with cta_tarj->fecmov
               replace moraTPag->RECIBO with cta_tarj->nro_rec
               replace moraTPag->MONTO With cta_tarj->haber
               moraTPag->(ndbunlock())
               moraTPag->(dbCommit())
            endif
            cta_tarj->(dbSkip())
         enddo
      //else
    //     error(str(titular),"tarjeta ya esta con moratoria")
      //endif
   endif
 endif
 dbSkip()
enddo
Return

Procedure CambMon()
local scr:= savescreen()
local aMoneda:= {"Dolares","Bonos Provinciales","Bonos Nacionales","Euros"}
local aMonPor:= {"Dolares","Bonos Provinciales","Bonos Nacionales","Pesos","Euros"}
if !n_Login()
   Return
endif
while .t.
   nRecu(2,2,20,75)
   @ 16,3 Say "MONEDA³ COMPRA³  VENTA³"
   @ 17,3 Say "DOLAR ³"+Str(cot("C",1),7,2)+"³"+Str(cot("V",1),7,2)+"³"
   @ 18,3 Say "EUROS ³"+Str(cot("C",5),7,2)+"³"+Str(cot("V",5),7,2)+"³"
//   @ 18,3 Say "LECOR ³"+Str(cot("C",2),7,4)+"³"+Str(cot("V",2),7,4)+"³"
//   @ 19,3 Say "LECOP ³"+Str(cot("C",3),7,4)+"³"+Str(cot("V",3),7,4)+"³"
   if Autorizado("EXTRASUP")
      xCV:= Confirm("Seleccione:",{"Compra","Venta","Cotizacion"},3,3,"M",.t.)
   else
      xCV:= Confirm("Seleccione:",{"Compra","Venta"},3,3,"M",.t.)
   endif
   if xCV==0
      exit
   endif
   if xCV==3
      C1:= cot("C",1)
      C2:= cot("C",2)
      C3:= cot("C",3)
      C5:= cot("C",5)
      V1:= cot("V",1)
      V2:= cot("V",2)
      V3:= cot("V",3)
      V5:= cot("V",5)
      @ 17,10 Get C1 Picture "9999.99" valid C1 >= 0
      @ 17,18 Get V1 Picture "9999.99" valid V1 >= 0

      @ 18,10 Get C5 Picture "9999.99" valid C5 >= 0
      @ 18,18 Get V5 Picture "9999.99" valid V5 >= 0

      //@ 18,10 Get C2 Picture "99.9999" valid C2 >= 0
      //@ 18,18 Get V2 Picture "99.9999" valid V2 >= 0
      //@ 19,10 Get C3 Picture "99.9999" valid C3 >= 0
      //@ 19,18 Get V3 Picture "99.9999" valid V3 >= 0
      Read
      if lastkey()<>27
         if confirm("Confirma datos",{"Si","No"})==1
            coti->(nrlock())
            coti->CD:= C1
            coti->CB:= C2
            coti->CN:= C3
            coti->CE:= C5
            coti->VD:= V1
            coti->VB:= V2
            coti->VN:= V3
            coti->VE:= V5
            coti->(dbunlock())
            coti->(dbcommit())
            //actualizar datos para cobranzas
            cambio->(dbgotop())
            cambio->(nrlock())
            cambio->EC_DXP:= C1
            cambio->AC_DXP:= C1
            cambio->EC_BXP:= C2
            cambio->AC_BXP:= C2
            cambio->EC_LXP:= C3
            cambio->AC_LXP:= C3
            cambio->EV_DXB:= V2
            cambio->AV_DXB:= V2
            cambio->EV_DXB_CER:= V2
            cambio->AV_DXB_CER:= V2
            cambio->EV_DXL:= V3
            cambio->AV_DXL:= V3
            cambio->EV_DXL_CER:= V3
            cambio->AV_DXL_CER:= V3
            cambio->V_BXP50:= V2
            cambio->C_BXP50:= C2
            cambio->V_LXP50:= V3
            cambio->C_LXP50:= C3
            cambio->AC_DXB:= C1/V2
            cambio->EC_DXB:= C1/V2
            cambio->AC_DXL:= C1/V3
            cambio->EC_DXL:= C1/V3
            cambio->(dbunlock())
            cambio->(dbcommit())
         endif
      endif
      Loop
   endif
   xMoneda:= Confirm("Moneda:",aMoneda,3,30,"M",.t.)
   if xMoneda==0
      Loop
   endif
   if xMoneda==4
      xMoneda:= 5
   endif
   if xcv==1
      if cot("C",xMoneda)==0
         Error("Sin Cotizacion")
         Loop
      endif
   else
      if cot("V",xMoneda)==0
         Error("Sin Cotizacion")
         Loop
      endif
   endif
   xMonPor:= Confirm("x Moneda:",aMonPor,3,50,"M",.t.)
   if xMonPor==0
      Loop
   endif
   if xMonPor<>4
      if xcv==1
         if cot("V",xMonPor)==0
            Error("Sin Cotizacion")
            Loop
         endif
      else
         if cot("C",xMonPor)==0
            Error("Sin Cotizacion")
            Loop
         endif
      endif
   endif

   xaccion:= ""
   if xCV==1 //compra
      do case
      case xMONEDA==1     //1-dolar
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.DOLAR - EGR.DOLAR"
         case xMONPOR==2    //lecor
            xAccion:= "ING.DOLAR - EGR.LECOR"
         case xMONPOR==3    //lecop
            xAccion:= "ING.DOLAR - EGR.LECOP"
         case xMONPOR==4    //pesos
            xAccion:= "ING.DOLAR - EGR.PESOS"
         case xMONPOR==5    //euros
            xAccion:= "ING.DOLAR - EGR.EUROS"
         endcase
      case xMONEDA==2     //2-lecor
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.LECOR - EGR.DOLAR"
         case xMONPOR==2    //lecor
            xAccion:= "ING.LECOR - EGR.LECOR"
         case xMONPOR==3    //lecop
            xAccion:= "ING.LECOR - EGR.LECOP"
         case xMONPOR==4    //pesos
            xAccion:= "ING.LECOR - EGR.PESOS"
         case xMONPOR==5    //euros
            xAccion:= "ING.LECOR - EGR.EUROS"
         endcase
      case xMONEDA==3     //3-lecop
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.LECOP - EGR.DOLAR"
         case xMONPOR==2    //lecor
            xAccion:= "ING.LECOP - EGR.LECOR"
         case xMONPOR==3    //lecop
            xAccion:= "ING.LECOP - EGR.LECOP"
         case xMONPOR==4    //pesos
            xAccion:= "ING.LECOP - EGR.PESOS"
         case xMONPOR==5    //euros
            xAccion:= "ING.LECOP - EGR.EUROS"
         endcase
      case xMONEDA==5     //5-euros
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.EUROS - EGR.DOLAR"
         case xMONPOR==2    //lecor
            xAccion:= "ING.EUROS - EGR.LECOR"
         case xMONPOR==3    //lecop
            xAccion:= "ING.EUROS - EGR.LECOP"
         case xMONPOR==4    //pesos
            xAccion:= "ING.EUROS - EGR.PESOS"
         case xMONPOR==5    //euros
            xAccion:= "ING.EUROS - EGR.EUROS"
         endcase
      endcase
   else
      do case
      case xMONEDA==1     //1-dolar
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.DOLAR - EGR.DOLAR"
         case xMONPOR==2    //lecor
            xAccion:= "ING.LECOR - EGR.DOLAR"
         case xMONPOR==3    //lecop
            xAccion:= "ING.LECOP - EGR.DOLAR"
         case xMONPOR==4    //pesos
            xAccion:= "ING.PESOS - EGR.DOLAR"
         case xMONPOR==5    //euros
            xAccion:= "ING.EUROS - EGR.DOLAR"
         endcase
      case xMONEDA==2     //2-lecor
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.DOLAR - EGR.LECOR"
         case xMONPOR==2    //lecor
            xAccion:= "ING.LECOR - EGR.LECOR"
         case xMONPOR==3    //lecop
            xAccion:= "ING.LECOP - EGR.LECOR"
         case xMONPOR==4    //pesos
            xAccion:= "ING.PESOS - EGR.LECOR"
         case xMONPOR==5    //euros
            xAccion:= "ING.EUROS - EGR.LECOR"
         endcase
      case xMONEDA==3     //3-lecop
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.DOLAR - EGR.LECOP"
         case xMONPOR==2    //lecor
            xAccion:= "ING.LECOR - EGR.LECOP"
         case xMONPOR==3    //lecop
            xAccion:= "ING.LECOP - EGR.LECOP"
         case xMONPOR==4    //pesos
            xAccion:= "ING.PESOS - EGR.LECOP"
         case xMONPOR==5    //euros
            xAccion:= "ING.EUROS - EGR.LECOP"
         endcase
      case xMONEDA==5    //5-euros
         do case
         case xMONPOR==1    //dolar
            xAccion:= "ING.DOLAR - EGR.EUROS"
         case xMONPOR==2    //lecor
            xAccion:= "ING.LECOR - EGR.EUROS"
         case xMONPOR==3    //lecop
            xAccion:= "ING.LECOP - EGR.EUROS"
         case xMONPOR==4    //pesos
            xAccion:= "ING.PESOS - EGR.EUROS"
         case xMONPOR==5    //euros
            xAccion:= "ING.EUROS - EGR.EUROS"
         endcase
      endcase
   endif

   @ 14,3 Say xAccion

   xPesos:= 0
   xImpoPor:= 0
   xImpo:= 0
   xCliente:= space(30)
   //@ 10,3 Say "Pesos:" get xPesos Picture "9999999.99" valid xPesos>=0
   @ 10,3 Say aMonPor[xMonPor]+":" get xImpoPor Picture "9999999.99" valid xImpoPor>=0
   @ 11,3 Say aMoneda[if(xMoneda==5,4,xMoneda)]+":" get xImpo Picture "9999999.99" when xImpoPor==0 valid xImpo>0 .and. if(xmoneda>1,xImpo==int(xImpo),.t.)
   read
   if lastkey()==27
      loop
   endif
   do case
   case xCV==1 //compra
      if xImpoPor>0
         xImpo:= xImpoPor*cot("V",xMonPor)/cot("C",xMoneda)
         if xMoneda>1
            xImpo:= redobono(xImpo)
         endif
         @ 11,3 Say aMoneda[if(xMoneda==5,4,xMoneda)]+": "+str(xImpo,10,2)
      else
         xImpoPor:= xImpo*cot("C",xMoneda)/cot("V",xMonPor)
         if xMonPor>1 .and. xMonPor<>4
            xImpoPor:= redobono(xImpoPor)
         endif
         @ 10,3 Say aMonPor[xMonPor]+": "+str(xImpoPor,10,2)
      endif
   case xCV==2 //venta
      if xImpoPor>0
         xImpo:= xImpoPor*cot("C",xMonPor)/cot("V",xMoneda)
         if xMoneda>1
            xImpo:= redobono(xImpo)
         endif
         @ 11,3 Say aMoneda[if(xMoneda==5,4,xMoneda)]+": "+str(xImpo,10,2)
      else
         xImpoPor:= xImpo*cot("V",xMoneda)/cot("C",xMonPor)
         if xMonPor>1 .and. xMonPor<>4
            xImpoPor:= redobono(xImpoPor)
         endif
         @ 10,3 Say aMonPor[xMonPor]+": "+str(xImpoPor,10,2)
      endif
   endcase
   @ 12,3 Say "CLIENTE:" get xCliente Picture "@!" valid !empty(xCliente)
   read
   if lastkey()==27
      loop
   endif
   if confirm("Confirma operacion",{"Si","No"})==1
      xid:= ActRecurso(59)
      cam_mon->(ndbAppend())
      cam_mon->ID         := xid
      cam_mon->sucursal   := val(__GESUC)
      cam_mon->FECHA      := myDate()
      cam_mon->HORA       := time()
      cam_mon->CV         := xCV
      cam_mon->MONEDA     := xMoneda
      cam_mon->IMPOR1     := xImpo
      cam_mon->MONPOR     := xMonPor
      cam_mon->IMPOR2     := xImpoPor
      cam_mon->CLIENTE    := xCliente
      cam_mon->USERID     := n_userid()
      prnCamMon(cam_mon->ID,cam_mon->CLIENTE,cam_mon->FECHA,cam_mon->HORA,cam_mon->CV,cam_mon->MONEDA,cam_mon->IMPOR1,cam_mon->MONPOR,cam_mon->IMPOR2,cam_mon->USERID,xAccion,cam_mon->SUCURSAL)
      dbunlockall()
      dbcommitall()
   endif
enddo
restore Screen From Scr
Return

Function redobono(x)
local xdeci:= x-int(x)
if xdeci<0.6
   x:= int(x)
else
   x:= int(x)+1
endif
return round(x,2)

Function prnCamMon(xid,xcliente,fec,xHORA,xCV,xMONEDA,xIMPO1,xMONPOR,xIMPO2,xui,xAccion,xsuc)
local fh
dbcommitall()
menDesde("Aguarde hasta que se imprima la tira")
while file(__tiraaux)
   hb_idlestate()
enddo
fh:= fCreate(__tiraaux)
fWrite(fh,xAccion+chr(13)+chr(10))
fWrite(fh,"CM N§: "+Str(xid,10)+" SUC:"+str(xsuc,2)+chr(13)+chr(10))
fWrite(fh,"CAMBIO DE MONEDA  Fecha:"+dtoc(fec)+" "+xHora+""+chr(13)+chr(10))
fWrite(fh,"Sr/a: "+xCliente+""+chr(13)+chr(10))
if xCV==1
   do case
   case xMoneda==1
   fWrite(fh,"COMPRA DOLAR: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   case xMoneda==2
   fWrite(fh,"COMPRA BONOS PROV.: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   case xMoneda==3
   fWrite(fh,"COMPRA BONOS NAC.: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   case xMoneda==5
   fWrite(fh,"COMPRA EUROS: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   endcase
   do case
   case xMonPor==1
   fWrite(fh,"POR DOLAR: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==2
   fWrite(fh,"POR BONOS PROV.: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==3
   fWrite(fh,"POR BONOS NAC.: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==4
   fWrite(fh,"POR PESOS: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==5
   fWrite(fh,"POR EUROS: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   endcase
else
   do case
   case xMoneda==1
   fWrite(fh,"VENTA DOLAR: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   case xMoneda==2
   fWrite(fh,"VENTA BONOS PROV.: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   case xMoneda==3
   fWrite(fh,"VENTA BONOS NAC.: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   case xMoneda==5
   fWrite(fh,"VENTA EUROS: "+Str(xImpo1,10,2)+""+chr(13)+chr(10))
   endcase
   do case
   case xMonPor==1
   fWrite(fh,"POR DOLAR: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==2
   fWrite(fh,"POR BONOS PROV.: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==3
   fWrite(fh,"POR BONOS NAC.: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==4
   fWrite(fh,"POR PESOS: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   case xMonPor==5
   fWrite(fh,"POR EUROS: "+Str(xImpo2,10,2)+""+chr(13)+chr(10))
   endcase
endif
fWrite(fh,"Cargado Por: "+n_whoami(xui)+""+chr(13)+chr(10))
fClose(fh)
grabatira(__tiraaux)
__t:= spooler_tira(__tiraaux,__tira)
menhasta()
Return

Function cot(xmodo,xmoneda)
local xmon:= ""
local rta:= 0
if xmoneda==4
   return 1
endif
do case
case xmoneda==1
   xmon:= "D"
case xmoneda==2
   xmon:= "B"
case xmoneda==3
   xmon:= "N"
case xmoneda==5
   xmon:= "E"
endcase
return coti->(fieldget(fieldpos(xmodo+xmon)))

Function valiIE(xIE)
if xIE=="I"
   @13,6 Say "(2 - Caja)   Destino:"
   @14,6 Say "(0 - Admin)   Origen:"
endif
if xIE=="E"
   @13,6 Say "(2 - Caja)    Origen:"
   @14,6 Say "(0 - Admin)  Destino:"
endif
return xIE$"IE"



Procedure TransfVal()
local scr:= savescreen()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   xIE:= " "
   xP:= 0
   xD:= 0
   xE:= 0
   xB:= 0
   xBN:= 0
   xVP:= 0
   xVD:= 0
   xVB:= 0
   xCH:= 0
   xsuc:= 0
   xdes:= 0
   xO:= Space(30)
   nRecu(5,5,16,70)
   if "^"+upper(alltrim(lnetname()))+"^"$"^:1.0^:2.0^:10.0^"
      @ 6,6 Say "Ingreso/Egreso (I/E):" Get xIE Picture "!" valid valiie(xie)
   else
      @ 6,6 Say "Egreso"
      xIE:= "E"
   endif
   @ 7,6 Say "               Pesos:" Get xP Picture "9999999.99" valid xP>=0
   @ 8,6 Say "               Dolar:" Get xD Picture "9999999.99" valid xD>=0
   @ 9,6 Say "               Euros:" Get xE Picture "9999999.99" valid xE>=0
   @10,6 Say "             Cheques:" Get xCH Picture "9999999.99" valid xCH>=0
   @11,6 Say "          Vale Pesos:" Get xVP Picture "9999999.99" valid xVP>=0
   @12,6 Say "          Vale Dolar:" Get xVD Picture "9999999.99" valid xVD>=0
   if "^"+upper(alltrim(lnetname()))+"^"$"^:1.0^:2.0^:10.0^"
      @13,6 Say "                     " Get xsuc Picture "99" valid xsuc==2 .or. xsuc==4 
      @14,6 Say "                     " Get xdes Picture "99" valid (xdes==0 .or. xdes==2 .or. xdes==4) .and. xsuc<>xdes 
   else
      xsuc:= val(__GESUC)
      if xsuc==2
         xdes:= 4
      else
         xdes:= 2
      endif
   endif
   @15,6 Say "         Observacion:" Get xO Picture "@!"
   read
   if lastkey()==27
      exit
   endif
   xid:= ActRecurso(56)
   transval->(ndbAppend())
   transval->ID         := xid
   transval->FECHA      := myDate()
   transval->HORA       := time()
   transval->INGEGR     := xIE
   transval->PESOS      := xP
   transval->DOLAR      := xD
   transval->EUROS      := xE
   transval->BONOS      := xB
   transval->LECOP      := xBN
   transval->CHEQUES    := xCH
   transval->VALEP      := xVP
   transval->VALED      := xVD
   transval->VALEB      := xVB
   transval->OBS        := xO
   transval->USERID     := n_userid()
   transval->SUCURSAL   := xsuc
   transval->DESTINO    := xdes
   prnTransVal(xid,transval->FECHA,xie,xp,xd,xe,xb,xbn,xCH,xVP,xVD,xVB,xo,transval->USERID,xsuc,xdes)
   dbunlockall()
   dbcommitall()
   Error("MOVIMIENTO REGISTRADO N§ "+Str(xid,7))
enddo
restore Screen From Scr
Return

Procedure ReImpTranVal()
local nmov:= 0
local dFec:= mydate()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "N§ Movimiento:" Get nmov Picture "9999999999" valid !empty(nmov)
   @ 7,6 Say "Fecha:" Get dFec
   read
   if lastkey()==27
      exit
   endif
   transval->(dbSetOrder(1))
   if !transval->(dbSeek(DTOS(dFec)+STR(nmov,10),.f.))
      error("Movimiento no encontrado","o movimiento no es del dia")
   else
      if transval->INGEGR$"CRA"
         error("Movimiento es canje de valores","no se imprime")
      else
         transval->(prnTransVal(id,FECHA,ingegr,pesos,dolar,euros,bonos,lecop,cheques,valep,valed,valeb,obs,USERID,sucursal,destino,.t.))
      endif
   endif
enddo
Return


Function prnTransVal(xid,fec,xie,xp,xd,xe,xb,xbn,xCH,xVP,xVD,xVB,sMotivo,xui,xsuc,xdes,reimpresion,imprime,sbanco)
local fh
	ifnil(@imprime,.t.)
	ifnil(@sbanco,"")
	dbcommitall()
	menDesde("Aguarde hasta que se imprima la tira")
	while file(__tiraaux)
	   hb_idlestate()
	enddo
	fh:= fCreate(__tiraaux)
	ifnil(@reimpresion,.f.)
	if reimpresion
		fWrite(fh,"Reimpresion de tira"+chr(13)+chr(10))
	endif
	fWrite(fh,"Tira: "+Str(xid,10)+""+chr(13)+chr(10))
	if !empty(sbanco)
		fWrite(fh,sbanco+"  Fecha:"+dtoc(fec)+" SUC:"+str(xsuc,2)+""+chr(13)+chr(10))
	else
		fWrite(fh,"PASES  Fecha:"+dtoc(fec)+" SUC:"+str(xsuc,2)+""+chr(13)+chr(10))
	endif
	fWrite(fh,"                      DES:"+str(xdes,2)+""+chr(13)+chr(10))
	If !empty(sMotivo)
		fWrite(fh,sMotivo+""+chr(13)+chr(10))
	endif
	if xie=="I"
		fWrite(fh,"INGRESO Pesos: "+Str(xp,10,2)+""+chr(13)+chr(10))
	else
		fWrite(fh,"EGRESO  Pesos: "+Str(xp,10,2)+""+chr(13)+chr(10))
	endif
	if xd<>0
		fWrite(fh,"        Dolar: "+Str(xd,10,2)+""+chr(13)+chr(10))
	endif
	if xe<>0
		fWrite(fh,"        Euros: "+Str(xe,10,2)+""+chr(13)+chr(10))
	endif
	if xb<>0
		fWrite(fh,"        Bonos: "+Str(xb,10,2)+""+chr(13)+chr(10))
	endif
	if xbn<>0
		fWrite(fh,"        LECOP: "+Str(xbn,10,2)+""+chr(13)+chr(10))
	endif
	if xch<>0
		fWrite(fh,"      Cheques: "+Str(xCH,10,2)+""+chr(13)+chr(10))
	endif
	if xvp<>0
		fWrite(fh,"   Vale Pesos: "+Str(xVP,10,2)+""+chr(13)+chr(10))
	endif
	if xvd<>0
		fWrite(fh,"   Vale Dolar: "+Str(xVD,10,2)+""+chr(13)+chr(10))
	endif
	if xvb<>0
		fWrite(fh,"   Vale Bonos: "+Str(xVB,10,2)+""+chr(13)+chr(10))
	endif
	fWrite(fh,"Cargado Por: "+n_whoami(xui)+""+chr(13)+chr(10))
	/*quitado por que no se imprimen
	fWrite(fh," "+chr(13)+chr(10))
	fWrite(fh," "+chr(13)+chr(10))
	fWrite(fh," "+chr(13)+chr(10))
	fWrite(fh," "+chr(13)+chr(10))
	fWrite(fh," "+chr(13)+chr(10))
	if xie=="I"
		fWrite(fh,"-----------------------"+chr(13)+chr(10))
		fWrite(fh," Firma y Sello de Caja"+chr(13)+chr(10))
	else
		fWrite(fh,"-----------------------"+chr(13)+chr(10))
		fWrite(fh,"  Por Administracion  "+chr(13)+chr(10))
		fWrite(fh," "+chr(13)+chr(10))
		fWrite(fh," "+chr(13)+chr(10))
		fWrite(fh," "+chr(13)+chr(10))
		fWrite(fh," "+chr(13)+chr(10))
		fWrite(fh,"-----------------------"+chr(13)+chr(10))
		fWrite(fh," Firma y Sello de Caja"+chr(13)+chr(10))
	endif
	*/
	fClose(fh)
	grabatira(__tiraaux,imprime)
	t:= spooler_tira(__tiraaux,__tira,imprime)
	menhasta()
Return

Procedure Pedidos()
local scr:= savescreen()
if !n_Login()
   Return
endif
While .t.
   xTema:= space(30)
   nRecu(5,5,20,75,"REQUERIMIENTOS")
   @ 8,6 Say "Tema:" Get xTema Picture "@!"
   read
   if lastkey()==27
      exit
   endif
   xtexto:= ""
   xtexto:= MEMOEDIT(xTEXTO,9,6,19,74,.T.,"EDITMEMO")
   if lastkey()==27
      loop
   endif
   if !empty(xtexto)
      pend->(ndbappend())
      pend->userid  := n_userid()
      pend->fecha   := myDate()
      pend->hora    := time()
      pend->tema    := xtema
      pend->descrip := xtexto
      pend->(dbunlock())
   endif
enddo
restore Screen From Scr
return

Procedure Pendientes()
local scr:= savescreen()
if !n_Login()
   Return
endif
restore Screen From Scr
return

Procedure Confirmacion()
local scr:= savescreen()
if !n_Login()
   Return
endif
While .t.
enddo
restore Screen From Scr
return


Procedure AnulaMov()
local scr:= savescreen()
Local nmov:= 0
Local tmov:= 1
Local aTMov:= {"INGRESO/EGRESO",;
               "DIF.MONEDA EX.",;
               "DEP./EXT. EFE.",;
               "CAMBIO MONEDA.",;
               "PASES DE CAJA."}
if !n_Login()
   Return
endif
if !Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "N§ Movimiento:" Get nmov Picture "9999999999" valid !empty(nmov)
   @ 7,6 Say "    Tipo Mov.:"
   @ 8,20,15,40 Get tmov LISTBOX aTMov SCROLLBAR
   Read
   if lastkey()==27
      exit
   endif
   do case
   case tmov==1
      //ingreso/egreso
      movcaja->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
      if !movcaja->(dbSeek(DTOS(myDate())+str(nmov,7),.f.))
         error("Movimiento no encontrado","o movimiento no es del dia")
      else
         //si el movimiento es de la cuenta 835 borrar el movimiento RM
         @ 10,6 Say "Fecha: "+dtoc(movcaja->fecha)+" "+movcaja->hora
         @ 11,6 Say movcaja->ingegr+" "+movcaja->nrocomp
         @ 12,6 Say movcaja->descrip
         @ 13,6 Say "$"+str(movcaja->monto,10,2)
         if movcaja->numtira>0
            @ 14,6 Say "Tira:"+str(movcaja->numtira)
         endif
         @ 15,6 Say "Codigo Gasto: "+str(movcaja->tipogas)
         if confirm("confirma anulacion",{"No","Si"})==2
	         if movcaja->tipogas==835
	            if movcaja->INGEGR=="I"
                  addmoviRM("",0,0,movcaja->monto,"ANULA DEPOSITO NRO:"+alltrim(str(nmov,10)))
               else	
                  addmoviRM("",0,movcaja->monto,0,"ANULA RETIRO NRO:"+alltrim(str(nmov,10)))
               endif	
	         endif	
            movcaja->(nrlock())
            movcaja->(dbDelete())
            movcaja->(dbunlock())
            movcaja->(dbcommit())
            error("movimiento borrado")
	      endif
      endif
   case tmov==2
      //dif.moneda ex.
      difmon->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
      if !difmon->(dbSeek(DTOS(myDate())+str(nmov,7),.f.))
         error("Movimiento no encontrado","o movimiento no es del dia")
      else
         @ 10,6 Say "Fecha: "+dtoc(difmon->fecha)+" "+difmon->hora
         @ 11,6 Say difmon->nrocomp
         @ 12,6 Say "$"+str(difmon->monto,10,2)
         if confirm("confirma anulacion",{"No","Si"})==2
            difmon->(nrlock())
            difmon->(dbDelete())
            difmon->(dbunlock())
            difmon->(dbcommit())
            error("movimiento borrado")
	      endif
      endif
   case tmov==3
      //deposito / extraccion efectivo banco
      depobco->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
      if !depobco->(dbSeek(DTOS(myDate())+str(nmov,7),.f.))
         error("Movimiento no encontrado","o movimiento no es del dia")
      else
         @ 10,6 Say "Fecha: "+dtoc(depobco->fecha)+" "+depobco->hora
	      @ 11,6 Say depobco->depext+" "+depobco->nrocomp
	      @ 12,6 Say depobco->bco
	      @ 13,6 Say "$"+str(depobco->monto,10,2)
         if confirm("confirma anulacion",{"No","Si"})==2
            depobco->(nrlock())
            //borrar movimientos en banco
            ctaban->(dbSetOrder(4)) //CTABANC+CODMOV+COMPID
            xbuscar:= depobco->(BCO+if(DEPEXT=="D","DEP","EXT")+NROCOMP+" ")
            if ctaban->(dbSeek(xbuscar,.f.))
               While ctaban->(!Eof() .and. CTABANC+CODMOV+COMPID==xbuscar)
                  if ctaban->nromov==depobco->id
                     ctaban->(nrlock())
                     //aca listo
                     if !empty(ctaban->nroint)
			               aParam:= {}
  		                  aAdd(aParam,{"PARAMETROS",ctaban->nroint})
		                  qpr("ANUASIXNROREC",aParam)
                     endif
                     ctaban->(dbDelete())
                  endif
                  ctaban->(dbSkip())
                  work()
               EndDo
            endif
            depobco->(dbDelete())
            depobco->(dbunlock())
            depobco->(dbcommit())
            error("movimiento borrado")
	      endif
      endif
   case tmov==4
      cam_mon->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
      if !cam_mon->(dbSeek(DTOS(myDate())+str(nmov,10),.f.))
         error("Movimiento no encontrado","o movimiento no es del dia")
      else
         @ 10,6 Say "Fecha: "+dtoc(cam_mon->fecha)+" "+cam_mon->hora
         @ 11,6 Say cam_mon->cliente
         @ 12,6 Say str(cam_mon->impor1,10,2)
         @ 13,6 Say str(cam_mon->impor2,10,2)
         if confirm("confirma anulacion",{"No","Si"})==2
            cam_mon->(nrlock())
            cam_mon->(dbDelete())
            cam_mon->(dbunlock())
            cam_mon->(dbcommit())
            error("movimiento borrado")
	      endif
      endif
   case tmov==5
      transval->(dbSetOrder(1))
      if !transval->(dbSeek(DTOS(myDate())+STR(nmov,10),.f.))
         error("Movimiento no encontrado","o movimiento no es del dia")
      else
         @ 10,6 Say "Fecha: "+dtoc(transval->fecha)+" "+transval->hora
         @ 11,6 Say transval->ingegr
         @ 12,6 Say "  $"+str(transval->pesos,10,2)
         @ 13,6 Say "u$s"+str(transval->dolar,10,2)
         @ 14,6 Say "EUR"+str(transval->euros,10,2)
         @ 15,6 Say "OTR"+str(transval->(bonos+lecop+cheques+valep+valed+valeb),10,2)
         @ 16,6 Say transval->obs
         if confirm("confirma anulacion",{"No","Si"})==2
            transval->(nrlock())
            transval->(dbDelete())
            transval->(dbunlock())
            transval->(dbcommit())
            error("movimiento borrado")
	      endif
      endif
   endcase
enddo
restore Screen From Scr
Return

Procedure ReimprimeMov()
local scr:= savescreen()
Local nmov:= 0
Local tmov:= 1
Local xfec:= mydate()
Local aTMov:= {"INGRESO/EGRESO",;
               "VALES DE CAJA ",;
               "CAMBIO MONEDA.",;
               "PASES DE CAJA.",;
	       "TARJETAS      "}
if !n_Login()
   Return
endif
if !Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(4,5,20,70)
   @ 5,6 Say "Fecha:" Get xfec
   @ 6,6 Say "N§ Movimiento:" Get nmov Picture "9999999999" valid !empty(nmov)
   @ 7,6 Say "    Tipo Mov.:"
   @ 8,20,15,40 Get tmov LISTBOX aTMov SCROLLBAR
   
   Read
   if lastkey()==27
      exit
   endif
   if confirm("confirma reimpresion",{"No","Si"})==2
      do case
      case tmov==1
         //ingreso/egreso
         movcaja->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
         if !movcaja->(dbSeek(DTOS(xfec)+str(nmov,7),.f.))
            error("Movimiento no encontrado","o movimiento no es del dia")
         else
	    //reimprimir
            aFP:= {0,0,movcaja->pesos,movcaja->dolar,movcaja->bonos,,,,,,,,,movcaja->lecop}
            prntira(aFP,alltrim(str(movcaja->id)),movcaja->fecha,if(movcaja->INGEGR=="I","ING.","EGR.")+alltrim(movcaja->DESCRIP),movcaja->numtira,.t.,movcaja->userid)
         endif
      case tmov==2
         //vales
         movvales->(dbsetorder(1))
         if !movvales->(dbseek(nmov,.f.))
            error("Vale no encontrado")
	 else
            menDesde("Aguarde hasta que se imprima la tira")
            while file(__tiraaux)
               hb_idlestate()
            enddo
            fh:= fCreate(__tiraaux)
            fWrite(fh,"VALE N§: "+Str(movvales->id,10)+" CAJA: "+str(movvales->caja,2)+chr(13)+chr(10))
            fWrite(fh,"Fecha:"+dtoc(movvales->fecha)+" "+movvales->hora+""+chr(13)+chr(10))
            fWrite(fh,"Para: "+Alltrim(movvales->Cadete)+""+chr(13)+chr(10))
            fWrite(fh,"Importe: $"+Alltrim(Str(movvales->Importe,10,2))+""+chr(13)+chr(10))
            fWrite(fh,"Cargado Por: "+n_whoami(movvales->cajero)+""+chr(13)+chr(10))
			/*
            fWrite(fh,""+chr(13)+chr(10))
            fWrite(fh,""+chr(13)+chr(10))
            fWrite(fh,""+chr(13)+chr(10))
            fWrite(fh,""+chr(13)+chr(10))
            fWrite(fh,""+chr(13)+chr(10))
			*/
            fWrite(fh,"Firma de:"+Alltrim(movvales->Cadete)+""+chr(13)+chr(10))
            fClose(fh)
    	    grabatira(__tiraaux)
            __t:= spooler_tira(__tiraaux,__tira)
            menhasta()
         endif
	 /////////////
      case tmov==3
         cam_mon->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
         if !cam_mon->(dbSeek(DTOS(xfec)+str(nmov,10),.f.))
            error("Movimiento no encontrado","o movimiento no es del dia")
         else
	    //reimprimir
            xaccion:= ""
            xCV:= cam_mon->CV 
            xMoneda:= cam_mon->MONEDA    
            xMonPor:= cam_mon->MONPOR    
   
            if xCV==1 //compra
               do case
               case xMONEDA==1     //1-dolar
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.DOLAR - EGR.DOLAR"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.DOLAR - EGR.LECOR"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.DOLAR - EGR.LECOP"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.DOLAR - EGR.PESOS"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.DOLAR - EGR.EUROS"
                  endcase
               case xMONEDA==2     //2-lecor
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.LECOR - EGR.DOLAR"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.LECOR - EGR.LECOR"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.LECOR - EGR.LECOP"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.LECOR - EGR.PESOS"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.LECOR - EGR.EUROS"
                  endcase
               case xMONEDA==3     //3-lecop
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.LECOP - EGR.DOLAR"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.LECOP - EGR.LECOR"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.LECOP - EGR.LECOP"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.LECOP - EGR.PESOS"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.LECOP - EGR.EUROS"
                  endcase
               case xMONEDA==5     //5-euros
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.EUROS - EGR.DOLAR"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.EUROS - EGR.LECOR"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.EUROS - EGR.LECOP"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.EUROS - EGR.PESOS"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.EUROS - EGR.EUROS"
                  endcase
               endcase
            else
               do case
               case xMONEDA==1     //1-dolar
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.DOLAR - EGR.DOLAR"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.LECOR - EGR.DOLAR"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.LECOP - EGR.DOLAR"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.PESOS - EGR.DOLAR"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.EUROS - EGR.DOLAR"
                  endcase
               case xMONEDA==2     //2-lecor
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.DOLAR - EGR.LECOR"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.LECOR - EGR.LECOR"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.LECOP - EGR.LECOR"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.PESOS - EGR.LECOR"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.EUROS - EGR.LECOR"
                  endcase
               case xMONEDA==3     //3-lecop
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.DOLAR - EGR.LECOP"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.LECOR - EGR.LECOP"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.LECOP - EGR.LECOP"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.PESOS - EGR.LECOP"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.EUROS - EGR.LECOP"
                  endcase
               case xMONEDA==5    //5-euros
                  do case
                  case xMONPOR==1    //dolar
                     xAccion:= "ING.DOLAR - EGR.EUROS"
                  case xMONPOR==2    //lecor
                     xAccion:= "ING.LECOR - EGR.EUROS"
                  case xMONPOR==3    //lecop
                     xAccion:= "ING.LECOP - EGR.EUROS"
                  case xMONPOR==4    //pesos
                     xAccion:= "ING.PESOS - EGR.EUROS"
                  case xMONPOR==5    //euros
                     xAccion:= "ING.EUROS - EGR.EUROS"
                  endcase
               endcase
            endif
            prnCamMon(cam_mon->ID,cam_mon->CLIENTE,cam_mon->FECHA,cam_mon->HORA,cam_mon->CV,cam_mon->MONEDA,cam_mon->IMPOR1,cam_mon->MONPOR,cam_mon->IMPOR2,cam_mon->USERID,xAccion,cam_mon->SUCURSAL)
         endif
      case tmov==4
         transval->(dbSetOrder(1))
         if !transval->(dbSeek(DTOS(xfec)+STR(nmov,10),.f.))
            error("Movimiento no encontrado","o movimiento no es del dia")
         else
	    if transval->INGEGR$"CRA"
	       error("Movimento es canje de valores","no se imprime")
	    else
  	       transval->(prnTransVal(id,FECHA,ingegr,pesos,dolar,euros,bonos,lecop,cheques,valep,valed,valeb,obs,USERID,sucursal,destino,.t.))
	    endif
         endif
      case tmov==5
         //TARJETAS
	 enviost->(dbsetorder(1))
	 if !enviost->(dbseek(str(nmov,10),.f.))
	    Error("Movimiento no registrado") 
	 else
            entuserid:= enviost->userid
	    mendesde("Aguarde hasta que se imprima la tira")
            while file(__tiraaux)
               hb_idlestate()
            enddo
            fh:= fCreate(__tiraaux)
            fWrite(fh,"Comprobante N§: "+alltrim(Str(nmov,10))+""+chr(13)+chr(10))
            fWrite(fh,"ENTREGA DE TARJETAS:"+dtoc(enviost->fecha)+""+chr(13)+chr(10))
            fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÂÄÄÄ¿"+chr(13)+chr(10))
            fWrite(fh,"Reci. Tarjeta           Venc. ³Ent³Dev³"+chr(13)+chr(10))
            fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÅÄÄÄ´"+chr(13)+chr(10))

            while enviost->(!eof() .and. tira==nmov)
               enviost->(fWrite(fh,str(recibo_id,5)+" "+alltrim(ntarj)+" "+strzero(month(venc),2)+"/"+right(str(year(venc),4),2)+" ³   ³   ³"+chr(13)+chr(10)))
               enviost->(dbSkip())
            enddo
            fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"+chr(13)+chr(10))
            fWrite(fh,"Reparte: "+n_whoami(entuserid)+""+chr(13)+chr(10))
            fWrite(fh," "+chr(13)+chr(10))
            fWrite(fh," "+chr(13)+chr(10))
            fWrite(fh," "+chr(13)+chr(10))
            fWrite(fh," "+chr(13)+chr(10))
            fWrite(fh," "+chr(13)+chr(10))
            fWrite(fh,"-------------------- --------------------"+chr(13)+chr(10))
            fWrite(fh," Control de Entrega   Control de Recepc. "+chr(13)+chr(10))
            fClose(fh)
    	    grabatira(__tiraaux)
            __t:= spooler_tira(__tiraaux,__tira)
	    menhasta()
	 endif
      endcase
   endif
enddo
restore Screen From Scr
Return



Procedure PromesaPago()
Local Scr:= SaveScreen()
Local xdni:= 0
Local GetList:= {}
Local rn
Local io
Local i
Local cierradbf:= .t.
Local ca:= select()
FOR I:= 1 TO 255
    IF !EMPTY(ALIAS(I))
       cierradbf:= .f.
       exit
    ENDIF
ENDFOR
rn:= mae_cli->(recno())
io:= mae_cli->(indexord())
if n_login()
   xdni:= _ultdni
   xpro:= ctod("")
   while .t.
      nRecu(5,5,8,70)
      @ 6,6 Say "Cliente......:" Get xdni Picture "99999999" Valid AyuCli(@xdni) //.and. CtrlDni(xdni,.f.)
      @ 7,6 Say "Promete venir:" Get xpro Picture "@!" Valid xpro>=myDate() .and. xPro<=myDate()+60 When {|| nSay(6,35,mae_cli->nombre),.t.}
      Read
      if lastkey()!=K_ENTER
         exit
      endif
      promesas->(ndbAppend())
      promesas->CODIGO:= xdni
      promesas->FECHA:= myDate()
      promesas->FECPAGO:= xpro
      promesas->userid:= n_UserId()
      promesas->(ndbunlock())
      promesas->(dbCommit())
      CLEAR TYPEAHEAD
      KEYBOARD(CHR(0))
      CLEAR TYPEAHEAD
      exit
   endDo
endif
mae_cli->(dbSetOrder(io))
mae_cli->(dbGoto(rn))
if cierradbf
   close data
else
   select (ca)
endif

Restore Screen From Scr
Return

Function Conc()
Local xpos
xpos:= aScan(aRecConc,{|x| x[1]==Recno()})
if xpos>0
   rta:= aRecConc[xpos,2]
else
   rta:= " "
endif
if Empty(FecConc)
   rta+= " "
else
   rta+= "+"
endif
Return rta

Procedure changeConc()
local xpos
xpos:= aScan(aRecConc,{|x| x[1]==Recno()})
if xpos>0
   aRecConc[xpos,1]:= 0
   if aRecConc[xpos,2]=="+"
      xTotConc-= debe-haber
   else
      xTotConc+= debe-haber
   endif
else
   if Empty(FecConc)
      aAdd(aRecConc,{Recno(),"+"})
      xTotConc+= debe-haber
   else
      aAdd(aRecConc,{Recno(),"-"})
      xTotConc-= debe-haber
   endif
endif
TotConc()
Return

Procedure TotConc()
@ 1,1 Say "Saldo Conc: "+Str(xTotConc,10,2)
Return

********************
Procedure ConcBco()
local scr:= saveScreen()
local xid:= 0
local xbanco:= space(10)
local xNroRes:= space(10)
local aDatos:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif


aAdd(aDatos,{"??"                  ,"F","CONC()"           ,"@!"        ,".T.",".T."           ,Nil   })
aAdd(aDatos,{"FECHA"               ,"V","FECACRE"          ,"@!"        ,".F.",".T."           ,Nil   })
aAdd(aDatos,{"COD"                 ,"V","CODMOV"           ,"@!"        ,".T.",".T."           ,Nil   })
aAdd(aDatos,{"N§CHEQUE"            ,"V","COMPID"           ,"@!"        ,".T.",".T."           ,Nil   })
aAdd(aDatos,{"DEBE"                ,"V","DEBE"             ,"9999999.99",".T.",".T."           ,Nil   })
aAdd(aDatos,{"HABER"               ,"V","HABER"            ,"9999999.99",".T.",".T."           ,Nil   })

while .t.
   xTotConc:= 0
   aRecConc:= {}
   nRecu(5,5,20,70,"CONCILIACION BANCARIA")
   @ 8,6 Say "BANCO.....:" get xbanco  Picture "@!" valid ayuBancos(@xbanco)
   @ 9,6 Say "N§ RESUMEN:" get xNroRes Picture "@!" valid !Empty(xNroRes)
   Read
   if lastkey()==27
      exit
   endif

   set key K_F5 to changeconc()

   Select ctaban
   dbSetOrder(3)
//scope   set scope to xbanco
   ordscope(0,xbanco)
   ordscope(1,xbanco)
   sum all debe-haber to xTotConc for !Empty(fecconc)
   TotConc()
   go top
   ctaban->(abmTabla(4,,,,aDatos,0,{|| .f.}, ,{|| .f.} , ,))
   ordscope(0,nil)
   ordscope(1,nil)
//scope   set scope to
   if Confirm("Confirma Conciliacion?",{"Si","No"})==1
      For i:= 1 to len(aRecConc)
         if aRecConc[i,1]>0
            dbGoto(aRecConc[i,1])
            nrlock()
            if aRecConc[i,2]=="+"
               ctaban->fecconc:= myDate()
               ctaban->HojaConc:= xNroRes
            else
               ctaban->fecconc:= ctod('')
               ctaban->HojaConc:= ""
            endif
         endif
      endfor
   endif
EndDo
Restore Screen From Scr
Return

********************
Procedure ModiTiraOP()
local scr:= saveScreen()
local xid:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,20,70,"MODIFICACION DE TIRA O.PAGO")
   @ 8,6 Say "O.Pago:" get xid Picture "9999999999" valid opago->(cmpreturn(xid,,1,.f.)) .and. xid>0 .and. !opago->anulada .and. !empty(opago->efectivo)
   Read
   if lastkey()==27
      exit
   endif
   xrn:= opago->(recno())
   xtotefe:= 0
   opago->(dbsetorder(1))
   opago->(dbSeek(xid,.f.))
   while opago->(!eof() .and. id==xid)
      xtotefe+= opago->efectivo
      opago->(dbSkip())
   enddo
   opago->(dbgoto(xrn))
   if opago->codint==5
      @12,6 Say "Rec.Ch.Dev.: "+str(opago->ingchqdev,10,2)
      @13,6 Say "Rec.Gastos.: "+str(opago->recgas,10,2)
      @14,6 Say "Cob.en Efe.: "+str(opago->ingefec,10,2)
      @15,6 Say "Cob.Bonos..: "+str(opago->ingbono,10,2)
      @16,6 Say "Dep.en Bco.: "+str(opago->ingbanco,10,2)
      @17,6 Say "Otros......: "+str(opago->ingotros,10,2)
   else
      @ 9,6 Say "Efectivo: "+str(xtotefe,10,2)
      @10,6 Say "Ch.Prop.: "+str(opago->chprop,10,2)
      @11,6 Say "Ch.Terc.: "+str(opago->chterc,10,2)
   endif

   aFP:= FormaPago(xtotefe,0,.t.,.t.,.f.,0,.t.)
   if empty(aFP)
      Loop
   endif

   if confirm("Confirma modificacion:",{"Si","No"})==1
      opago->(nrlock())
      opago->pesos := aFP[3]
      opago->dolar := aFP[4]
      opago->bonos := aFP[5]
      opago->lecop := aFP[14]
      opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:",,.t.)
      dbUnLockAll()
      dbCommitAll()
      Error("Tira Impresa N§"+Str(opago->numtira))
      exit
   endif
enddo
restore Screen From scr
Return

Function AyuOP(xid)
local rta:= .f.
local xop:= 0
if xid>0 .and. opago->(cmpreturn(xid,,1,.f.)) 
   if opago->anulada 
      Error("ORDEN ANULADA")
   else
      if opago->codint<>7
         if empty(opago->tipogas) 
            Error("Orden no tiene tipo de gastos definido")    
	 else
	    rta:= .t.
	 endif
      else
         aop:= {}
	 astr:= {}
         while opago->(!eof() .and. id==xid)
            if !empty(opago->tipogas) 
	       aadd(aop,opago->(recno()))
	       aadd(astr,opago->(alltrim(firma)+"-"+alltrim(compr)+"-"+alltrim(detalle)))
	    endif	    
	    opago->(dbskip())
	 enddo
	 if len(aop)==0
	    Error("Orden no tiene tipo de gastos definido")
	 else
	    if len(aop)==1
	       opago->(dbgoto(aop[1]))
	       rta:= .t.
	    else
	       xop:= confirm("Seleccione Comprobante",astr,5,5,"M")
	       if xop>0
  	          opago->(dbgoto(aop[xop]))
  	          rta:= .t.
	       endif			   
	    endif
	 endif
      endif
   endif    
else
  Error("ORDEN NO ENCONTRADA")
endif
return rta

********************
Procedure ModiImputaOP()
local scr:= saveScreen()
local xid:= 0
local xtipo:= 0
local xconc:= space(25)
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,20,70,"MODIFICACION DE IMPUTACION O.PAGO")
   @ 8,6 Say "O.Pago:" get xid Picture "9999999999"  valid AyuOP(xid)  // valid opago->(cmpreturn(xid,,1,.f.)) .and. xid>0 .and. !opago->anulada .and. !empty(opago->tipogas) .and. opago->codint<>7
   @ 9,6 Say "Tipo:" get xTipo Picture "99999" valid {|| xx:= ayugastos(xTipo,"E"), xconc:= padr(tipogas->descrip,25),xconc:= opago->detalle,xx} when {|| xTipo:= opago->tipogas,xconc:= opago->detalle,.t.}
   @10,6 Say "Concepto:" get xconc Picture "@!" valid !Empty(xconc)
   Read
   if lastkey()==27
      exit
   endif

   if confirm("Confirma modificacion:",{"Si","No"})==1
      opago->(nrlock())
      xoptgant:= opago->tipogas
      opago->tipogas:= xtipo
      opago->detalle:= xconc
      if opago->codint==7
         // buscar compra
	 compras->(dbsetorder(4))
	 compras->(dbseek(str(opago->id),.f.))
	 while compras->(!eof() .and. opago==opago->id)
	    if compras->prov_id==opago->prov_id .and. ;
	       alltrim(compras->(letra+"-"+strzero(prefijo,5)+"-"+strzero(nrocomp,8)))==alltrim(opago->compr) .and. ;
               compras->tipogas==xoptgant .and. ;
	       compras->total==opago->efectivo
               compras->(nrlock())
	       xtipoant:= compras->tipogas
	       compras->tipogas:= xtipo	    
	       //agregar aqui el cambio de imputacion en la tesoreria si esta traspasado
	       if compras->interno<>0
	          ////desde aca
	    	  //posicionar el car_caja
 		  aParam:= {}
  		  aAdd(aParam,{"PARAMETROS",compras->interno,xtipoant,xtipo})
		  qpr("MODIIMPU",aParam)
	          xxok:= .f.
		  /*
	          car_caja->(dbsetorder(1))
		  if car_caja->(dbseek(str(xtipoant,3),.f.,.t.))
		     while car_caja->(!bof() .and. codigo==xtipoant)
		        if car_caja->interno==compras->interno
			   xxok:= .t.
			   exit
			endif
		        car_caja->(dbskip(-1))
			work()
		     enddo
		  endif
		  if xxok      
                     fechas:=car_caja->fecha
                     de:=car_caja->debe
                     ha=car_caja->haber
                     notas=car_caja->nota
                     mNro_op=car_caja->Nro_Op
                     mNro_Rec=Val(car_caja->Nro_Rec)
                     fecacred=car_caja->FechaAcre
                     ActuCaja(xtipo,fechas,de,ha,Notas,mNro_op,mNro_Rec,.T.,.F.,Fecacred)
		  else
		     Error("Asiento no encontrado en la tesoreria")
		  endif     
		  */
	       endif
  	       exit
	    endif
	    compras->(dbskip())
	 enddo     
	 compras->(dbsetorder(1))
      endif
      dbUnLockAll()
      dbCommitAll()
      exit
   endif
enddo
restore Screen From scr
Return

********************
Procedure AnulaOP()
local scr:= saveScreen()
local xid:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,20,70,"ANULACION DE O.PAGO")
   @ 8,6 Say "O.Pago:" get xid Picture "9999999999" valid opago->(cmpreturn(xid,,1,.f.)) .and. xid>0 .and. (empty(opago->fecegr) .or. opago->fecegr==myDate())
   Read
   if lastkey()==27
      exit
   endif

   astr:= {}
   arec:= {}
   xrn:= opago->(recno())
   while opago->(!eof() .and. id==xid)
      if !opago->anulada 
		aadd(astr,opago->compr)
		aadd(arec,opago->(recno()))
      endif
      opago->(dbskip())
   enddo
   if len(arec)==0
      Error("OP Anulada")
      loop
   endif
   if len(arec)==1
      opago->(dbgoto(arec[1]))
   else
      auxop:= confirm("seleccione para anular",astr,3,5,"M")
      if auxop==0
         loop
      endif
      opago->(dbgoto(arec[auxop]))
   endif
   //////////////
   if !empty(opago->fecegr)
      Error("Orden de pago ya confirmada")
      if confirm("Continua anulacion",{"No","Si"})<>2
         exit
      endif
      opago->(dbsetorder(1))
      opago->(nrlock())
      opago->fecegr:= ctod("")
      opago->cajero:= ""
      opago->(dbCommit())
      opago->(dbunlock())
      //confirmar mov. de banco
      ctaban->(dbSetOrder(1)) //por numero de op
      if ctaban->(dbSeek(xid,.f.))
         While ctaban->(!Eof() .and. nroop==xid)
            ctaban->(nrlock())
            ctaban->fecconf:= ctod("")
            ctaban->(dbSkip())
            work()
         EndDo
         ctaban->(dbCommit())
         ctaban->(dbunlock())
      endif
   endif
   //////////////

   xtotefe:= 0
   //opago->(dbsetorder(1))
   //opago->(dbSeek(xid,.f.))
   //while opago->(!eof() .and. id==xid)
      xtotefe+= opago->efectivo
      //opago->(dbSkip())
   //enddo
   //opago->(dbgoto(xrn))
   if opago->codint==5
      @12,6 Say "Rec.Ch.Dev.: "+str(opago->ingchqdev,10,2)
      @13,6 Say "Rec.Gastos.: "+str(opago->recgas,10,2)
      @14,6 Say "Cob.en Efe.: "+str(opago->ingefec,10,2)
      @15,6 Say "Cob.Bonos..: "+str(opago->ingbono,10,2)
      @16,6 Say "Dep.en Bco.: "+str(opago->ingbanco,10,2)
      @17,6 Say "Otros......: "+str(opago->ingotros,10,2)
   else
      @ 9,6 Say "Efectivo: "+str(xtotefe,10,2)
      @10,6 Say "Ch.Prop.: "+str(opago->chprop,10,2)
      @11,6 Say "Ch.Terc.: "+str(opago->chterc,10,2)
   endif
   xxrecno:= 0
   xxcant:= 0
   if compras->(cmpreturn(str(xid,10),,4,.f.))
      //es la entrega de una factura de compras
      //anulo la factura y los saldos en cta.cte. si es que no hay otros pagos
      //
      xxcant:= 0
      xxok:= .f.
      compras->(dbsetorder(4))
      while compras->(!eof() .and. opago==xid)
         xxFact:= compras->(str(prov_id)+letra+'-'+strzero(prefijo,5)+'-'+strzero(nrocomp,8))
         if xxfact==opago->(str(prov_id)+compr) .and. if(opago->codint==7,abs(compras->total-opago->(chprop+chterc+efectivo+anticipo+reten+retiibb))<=0.01,.t.)
	    xxok:= .t.
	    exit	    
	 endif
	 compras->(dbskip())
      enddo
      if xxok 
         ctaprov->(dbSetOrder(1)) 
         ctaprov->(dbSeek(xxFact,.f.))
         while ctaprov->(!Eof() .and. str(prov_id)+nrocomp==xxfact)
            xxrecno:= ctaprov->(recno())
            xxcant++
            ctaprov->(dbSkip())
            work()
         enddo
         do case
         case xxcant==0
            //no es de cuenta corriente
         case xxcant==1
            //es de cuenta cte
         case xxcant>1
            //es de cuenta corriente y registra otros pagos
            Error("esta factura es de cuenta corriente","y registra pagos","anular primero los pagos")
            Loop
         endcase
      endif
   endif
   if confirm("Confirma anulacion:",{"Si","No"})==1
      opago->(nrlock())
      opago->anulada:= .t.
      if opago->codint==4
         ctagjch->(dbsetorder(3))
	 ctagjch->(dbseek(dtos(opago->fecha-60),.t.))
	 while ctagjch->(!eof())
	     if ctagjch->nroop==xid
                ctagjch->(nrlock())
                ctagjch->nroop:= 0
	     endif
	     ctagjch->(dbskip())
	 enddo
         ctagjch->(dbsetorder(1))
      endif
      //anular gastos de abogado
      gastoscr->(dbSetOrder(3))
      while gastoscr->(dbSeek(opago->id,.f.))
         gastoscr->(nrlock())
         gastoscr->nroop := 0
         gastoscr->forma := " "
         work()
      endDo
      gastoscr->(dbSetOrder(1))
      gastostr->(dbSetOrder(3))
      while gastostr->(dbSeek(opago->id,.f.))
         gastostr->(nrlock())
         gastostr->nroop := 0
         gastostr->forma := " "
         work()
      endDo
      gastostr->(dbSetOrder(1))
      cheq_ter->(dbSetorder(2))
      dev_fg->(dbSetOrder(1))
      dev_fg->(dbSeek(opago->id,.f.))
      while dev_fg->(!Eof() .and. op==opago->id)
         dev_fg->(nrlock())
         if cheq_ter->(dbSeek(dev_fg->nrocheque,.f.))
            cheq_ter->(nrlock())
            cheq_ter->dev_fg:= 0
            cheq_ter->opfg:= 0
         endif
         dev_fg->(dbDelete())
         dev_fg->(dbSkip())
         work()
      endDo
      cheq_ter->(dbSetorder(1))
      //borrar movimientos en banco
      ctaban->(dbSetOrder(1)) //por numero de op
      if ctaban->(dbSeek(xid,.f.))
         While ctaban->(!Eof() .and. nroop==xid)
            ctaban->(nrlock())
            //aca listo
            if !empty(ctaban->nroint)
	       //aca
	       /*
               car_caja->(dbSetOrder("CAJA_RC")) // NRO_REC
               car_caja->(dbSeek(str(ctaban->nroint,8),.f.))
               While car_Caja->(!Eof() .and. nro_rec==str(ctaban->nroint,8))
                  codi:=car_caja->codigo
                  fechas:=car_caja->Fecha
                  Notas:="Anu.>"+car_caja->Nota
                  mNro_op:=car_caja->Nro_Op
                  mNro_Rec:=val(car_caja->Nro_Rec)
                  xxrn:= car_Caja->(recno())
                  ActuCaja(codi,fechas,0,0,Notas,mNro_op,mNro_Rec,.T.,.F.)
                  car_caja->(dbSetOrder("CAJA_RC")) // NRO_REC
                  car_Caja->(dbGoto(xxrn))
                  car_Caja->(dbSkip())
                  work()
               Enddo
               car_caja->(dbSetOrder(1))
	       */
	       aParam:= {}
  	       aAdd(aParam,{"PARAMETROS",ctaban->nroint})
	       qpr("ANUASIXNROREC",aParam)
            endif
            if opago->codint==6 //orden de pago por cambio de cheque
               if ctaban->codmov == "CAM"
                  if mae_bank->(cmpreturn(left(ctaban->compid,10),,2,.f.))
                     mae_bank->(nrlock())
                     mae_bank->opcambio:= 0
		     aParam:= {}
		     aAdd(aParam,{"PARAMETROS",left(ctaban->compid,10)})
		     qpr("ANULACHEQUE",aParam)
                  endif
               endif
            endif
            ctaban->(dbDelete())
            ctaban->(dbSkip())
            work()
         EndDo
      endif
      if opago->codint==1 .or. opago->codint==9 //orden de pago por operaciones a3
         //anulo las operaciones a3
         cambioch->(cmpreturn(opago->compr,,1,.f.))
         cambioch->(nrlock())
         cambioch->nroop:= 0
         cambioch->fechaop:= ctod('')
      endif
      mae_bank->(dbSetOrder("OPFIL"))
      if mae_bank->(dbSeek(str(xid,5),.f.))
         While mae_bank->(!Eof() .and. nroop==xid)
            mae_bank->(nrlock())
            mae_bank->(dbDelete())
            mae_bank->(dbSkip())
            work()
         EndDo
	 aParam:= {}
	 aAdd(aParam,{"PARAMETROS",xid})
	 qpr("ANUCHEOP",aParam)
      endif
      //anulo salida cheques de terceros
      select cheq_ter
      dbSetOrder("OPOP")
      if dbSeek(str(xid,5),.f.)
         While !Eof() .and. nro_op==xid
            cheq_ter->(dbSkip())
            rn:= cheq_ter->(recno())
            cheq_ter->(dbSkip(-1))
            cheq_ter->(nrlock())
            if cheq_ter->pagoacta<>0
               if chtpac->(dbSeek(str(xid,10)+cheq_ter->nrocheque,.f.))
                  cheq_ter->pagoacta:= cheq_ter->pagoacta - chtpac->importe
                  chtpac->(nrlock())
                  chtpac->(dbDelete())
	       endif
            endif
            cheq_ter->depos_cta:= ""
            cheq_Ter->egreso_che:= ctod('')
            cheq_ter->nro_op:= 0
            cheq_ter->(dbGoto(rn))
         enddo
      endif
      xtot:= 0
      dbSetOrder("CHEQ_TE3")
      if dbSeek(xid,.f.)
         While !Eof() .and. dev_nroop==xid
            cheq_ter->(dbSkip())
            rn:= cheq_ter->(recno())
            cheq_ter->(dbSkip(-1))
            cheq_ter->(nrlock())
            if cheq_ter->pagoacta<>0
               if chtpac->(dbSeek(str(xid,10)+cheq_ter->nrocheque,.f.))
                  cheq_ter->pagoacta:= cheq_ter->pagoacta - chtpac->importe
                  chtpac->(nrlock())
                  chtpac->(dbDelete())
	       endif
            endif
            cheq_ter->dev_fecout:= ctod('')
            cheq_Ter->dev_nroop:= 0
            cheq_ter->(dbGoto(rn))
         enddo
      endif
      if chtpac->(dbSeek(str(xid,10),.f.))
         While chtpac->(!Eof() .and. nroop==xid)
            xError:= .t.
            cheq_ter->(dbSetOrder("CHEQ"))
            if cheq_ter->(dbSeek(chtpac->nrocheque,.f.))
               if cheq_ter->pagoacta<>0
                  cheq_ter->(nrlock())
                  cheq_ter->pagoacta:= cheq_ter->pagoacta - chtpac->importe
                  chtpac->(nrlock())
                  chtpac->(dbDelete())
                  xError:= .f.
               endif
            endif
            if xError
               Error("Error en anulacion de Pago a Cuenta","Consulte con Administrador del Sistema")
            endif
            chtpac->(dbSkip())
            work()
         enddo
      endif
      if compras->(cmpreturn(str(xid,10),,4,.f.))
         //aca un loop
         xxok:= .f.
         compras->(dbsetorder(4))
         while compras->(!eof() .and. opago==xid)
            xxFact:= compras->(str(prov_id)+letra+'-'+strzero(prefijo,5)+'-'+strzero(nrocomp,8))        
            if xxfact==opago->(str(prov_id)+compr) .and. if(opago->codint==7,abs(compras->total-opago->(chprop+chterc+efectivo+anticipo+reten+retiibb))<=0.01,.t.)
   	       xxok:= .t.
	       exit	    
	    endif
	    compras->(dbskip())
         enddo
         if xxok
            compras->(nrlock())
            compras->(dbDelete())
            if xxrecno>0
               ctaprov->(dbGoto(xxrecno))
               ctaprov->(nrlock())
               ctaprov->(dbDelete())
	    endif
         endif
      endif
      ctaprov->(dbSetOrder(2))
      if ctaprov->(cmpreturn(str(xid,10),,2,.f.))
         //borrar movimiento de pago de cta cte proveedores
         while ctaprov->(!Eof() .and. nroop==xid)
            ctaprov->(nrlock())
            ctaprov->(dbDelete())
            ctaprov->(dbSkip())
            work()
         enddo
      endif
      ctaprov->(dbSetOrder(1))
      dbCommitAll()
      dbUnLockAll()
      Error("Anulacion ok")
   endif
enddo
restore Screen From scr
Return

********************
Function nCierre(f,n)
local rta:= f,rn,or
or:= cierres->(indexOrd())
rn:= cierres->(recno())
cierres->(dbSetOrder(2))
cierres->(dbSeek(f,.t.)) // me da el proximo cierre
cierres->(dbSkip(n))
if cierres->(Eof() .or. Bof())
   rta:= f
else
   rta:= cierres->feccierre
endif
cierres->(dbGoto(rn))
cierres->(dbSetOrder(or))
Return rta


Function ayuBancos(x)
local rta:= .f.
if empty(x)
   if ayuda2("CODIGO DESCRIPCION","TB_CODIGO+'³'+TB_DENOM",,"TAB_BANC",{{"Nombre:",2},{"Codigo:",1}})
      x:= tab_banc->tb_Codigo
      rta:= .t.
   else
      rta:= .f.
   endif
else
   rta:= tab_Banc->(cmpreturn(x,,1,.f.))
endif
if rta
   Say(tab_Banc->tb_Denom,row(),col()+3)
endif
Return rta

Function ayuMotRech(x)
local rta:= .f.
if empty(x)
   if ayuda2("CODIGO DESCRIPCION","str(id)+'³'+descrip",,"MOTRECH",{{"Codigo:",1}})
      x:= MOTRECH->ID
      rta:= .t.
   else
      rta:= .f.
   endif
else
   rta:= motrech->(cmpreturn(x,,1,.f.))
endif
if rta
   Say(motrech->descrip,row(),col()+3)
endif
Return rta

Function ayuBco2(x)
local rta:= .f.
if empty(x)
   if ayuda2("CODIGO DESCRIPCION","CODBANCO+'³'+DENOMBANCO",,"BANCOS",{{"Nombre:",2},{"Codigo:",1}})
      x:= BANCOS->CODBANCO
      rta:= .t.
   else
      rta:= .f.
   endif
else
   rta:= BANCOS->(cmpreturn(x,,1,.f.))
endif
if rta
   Say(BANCOS->DENOMBANCO,row(),col()+3)
endif
Return rta

Function ayuBancos2(x)
local rta:= .f.
if empty(x)
   ayuda2("CODIGO DESCRIPCION","TB_CODIGO+'³'+TB_DENOM","TB_CODIGO","TAB_BANC",{{"Nombre:",2},{"Codigo:",1}})
else
   rta:= tab_Banc->(cmpreturn(x,,1,.f.))
endif
Return rta

Procedure ConfOPago()
local scr:= saveScreen()
local xid:= 0
if !n_Login()
   Return
endif
while .t.
   nRecu(5,5,20,70,"PAGO DE O.PAGO")
   @ 8,6 Say "O.Pago:" get xid Picture "9999999999" valid opago->(cmpreturn(xid,,1,.f.)) .and. xid>0 
   Read
   if lastkey()==27
      exit
   endif
   xrn:= opago->(recno())
   xtotefe:= 0
   xchprop:= 0
   xchterc:= 0
   xanulada:= .f.
   xparcial:= .f.
   xcomppago:= ""
   xcompnopago:= ""
   xconfirmada:= .f.
   xsinconf:= .f.
   opago->(dbsetorder(1))
   opago->(dbSeek(xid,.f.))
   while opago->(!eof() .and. id==xid)
      if !opago->anulada 
         xtotefe+= opago->efectivo
		   xchprop+= opago->chprop
		   xchterc+= opago->chterc
		   xcomppago+= alltrim(opago->compr)+" "
		   xparcial:= .t.
         if !empty(opago->fecegr)
		      xconfirmada:= .t.
		   else
		      xsinconf:= .t.
         endif
      else
		   xcompnopago+= alltrim(opago->compr)+" "
         xanulada:= .t.
      endif
      opago->(dbSkip())
   enddo
   opago->(dbgoto(xrn))
   if xanulada
      if xparcial
         error("Anulacion parcial","solo pagar:"+xcomppago,"no pagar:"+xcompnopago)
      else
         Error("La orden fue anulada")
		 Loop
      endif
    endif
    if xconfirmada
       if xsinconf
          Error("Confirmada en forma parcial","Verifique")
       else
          Error("Orden ya confirmada")
	  Loop
       endif
    endif
      
   if opago->codint==5
      @12,6 Say "Rec.Ch.Dev.: "+str(opago->ingchqdev,14,2)
      @13,6 Say "Rec.Gastos.: "+str(opago->recgas,14,2)
      @14,6 Say "Cob.en Efe.: "+str(opago->ingefec,14,2)
      @15,6 Say "Cob.Bonos..: "+str(opago->ingbono,14,2)
      @16,6 Say "      Total: "+str(opago->(ingefec+ingbono+recgas+ingchqdev),14,2)
      @17,6 Say "Dep.en Bco.: "+str(opago->ingbanco,14,2)
      @18,6 Say "Otros......: "+str(opago->ingotros,14,2)
   else
      @ 9,6 Say "Efectivo: "+str(xtotefe,14,2)
      @10,6 Say "Ch.Prop.: "+str(xchprop,14,2)
      @11,6 Say "Ch.Terc.: "+str(xchterc,14,2)
   endif
   if confirm("Confirma pago:",{"Si","No"})==1
      opago->(dbsetorder(1))
      opago->(dbSeek(xid,.f.))
      while opago->(!eof() .and. id==xid)
         if !opago->anulada 
            opago->(nrlock())
            opago->fecegr:= myDate()
            opago->cajero:= n_userid()
		   endif
         opago->(dbSkip())
      enddo
      opago->(dbCommit())
      opago->(dbunlock())
      //confirmar mov. de banco
      ctaban->(dbSetOrder(1)) //por numero de op
      if ctaban->(dbSeek(xid,.f.))
         While ctaban->(!Eof() .and. nroop==xid)
            ctaban->(nrlock())
            ctaban->fecconf:= myDate()
            if ctaban->nroint==0 .and. alltrim(ctaban->codmov)$"DCT^ACT"
               //deposito / anulacion de dep. de ch. de terceros: va por asiMovBco con debe o haber segun corresponda
               xnota:= "CH.TERC. "+alltrim(ctaban->compid)+" O.P."+alltrim(str(xid))+"/"+alltrim(ctaban->detalle)
               xxInterno:= asiMovBco(xnota,ctaban->ctabanc,ctaban->fecemis,ctaban->debe,ctaban->haber,xid,ctaban->fecacre,.t.)
               CtaBan->NroInt := xxInterno
            elseif ctaban->nroint==0
               //generar el asiento asiBco
               aParam:= {}
               aAdd(aParam,{"CHEQUE",ctaban->ctabanc,alltrim(ctaban->compid),ctaban->fecacre,ctaban->fecemis,ctaban->haber,xid,ctaban->detalle})
               aAdd(aParam,{"CTABAN",xid,ctaban->detalle,ctaban->ctabanc,ctaban->fecemis,ctaban->fecacre,"CHQ",alltrim(ctaban->compid),ctaban->haber})
               xnota:= "CH:"+alltrim(ctaban->compid)+" O.P."+alltrim(str(xid))+"/"+alltrim(ctaban->detalle)
               xxInterno:= asiBco(xnota,ctaban->ctabanc,ctaban->fecemis,ctaban->haber,xid,ctaban->fecacre,,aParam)
               CtaBan->NroInt := xxInterno
               //fin generar asiento
            endif
            ctaban->(dbSkip())
            work()
         EndDo
         ctaban->(dbCommit())
         ctaban->(dbunlock())
      endif
   endif
enddo
restore Screen From scr
Return

Procedure DifMoneda()
local scr:= saveScreen()
While .t.
   xcomp:= space(14)
   xbanco:= space(10)
   xmonto:= 0
   nRecu(5,5,20,70,"DIFERENCIA DE MONEDA")
   @ 8,6 Say "RECIBO:" get xcomp Picture "@!" valid !empty(xcomp)
   @ 9,6 Say "MONTO..:" get xmonto Picture "9999999.99" valid xmonto>0
   read
   if lastkey()==27
      exit
   endif
   xid:= ActRecurso(44)
   difmon->(ndbAppend())
   difmon->ID         := xid
   difmon->FECHA      := myDate()
   difmon->HORA       := time()
   difmon->NROCOMP    := xcomp
   difmon->MONTO      := xmonto
   dbunlockall()
   dbcommitall()
   Error("MOVIMIENTO REGISTRADO N§ "+Str(xid,7))
enddo
restore Screen From Scr
Return


Procedure anulapagacta()

Local xCh:= space(10)

if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP")) 
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

while .t.
   cheq_ter->(dbsetorder(2))
   nRecu(5,5,10,70)
   @ 6,6 Say "Cheque:" Get xCh valid cheq_ter->(cmpreturn(xCh,,2,.f.))
   read
   if lastkey()==27
      exit
   endif
   
   chtpac->(dbsetorder(2))
   if !chtpac->(dbseek(xCh,.f.))
      Error("Cheque sin pagos a cuenta")
      Loop
   endif
   ximporte:= 0
   while chtpac->(!eof() .and. nrocheque==xCh)
      ximporte+= chtpac->importe
      chtpac->(dbskip())
   enddo
   if round(ximporte,2)<=0
      Error("pagos ya anulados")
      Loop
   endif
   
   xingchqdev:= 0
   xingefec:= 0
   xingbono:= 0
   xingbanco:= 0
   xingotros:= 0
   xfirma:= ""
   xconc:= "EGRESO DE CH.TERC. POR VARIOS"
   xComp:= "ANULA PAG.A CTA"
   xFirma:= ""
   xConc:= "CH: "+xCh
   
   cheq_ter->(nrlock())

   xid:= ActRecurso(45)
 
   opago->(ndbAppend())
   opago->supervisor:= n_userid()
   opago->codint:= 5 //orden de pago por egreso de cheques
   opago->id:= xid
   opago->compr:= xComp
   opago->fecha:= myDate()
   opago->firma:= xfirma
   opago->detalle:= xconc
   opago->efectivo:= 0
   opago->chprop:= 0
   opago->chterc:= -xImporte
   opago->recgas:= 0
 
   chtpac->(ndbAppend())
   chtpac->nrocheque := cheq_ter->nrocheque
   chtpac->nroop     := xid
   chtpac->fecha     := myDate()
   chtpac->importe   := -xImporte
   chtpac->pagosant  := xImporte
   
   cheq_ter->pagoacta:= 0
   cheq_ter->depos_cta:= ""
   cheq_Ter->egreso_che:= ctod("") 
   cheq_ter->nro_op:= 0 

   if cheq_ter->dev_che
      opago->ingchqdev   :=  -xImporte
   else
      opago->ingefec    :=  -xImporte
   endif
   
   opago->ingbono    :=  0
   opago->ingbanco   :=  0
   opago->ingotros   :=  0   

   StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "En concepto:",alltrim(xconc)
      ? "Comprobante:",xcomp
      ?
      ? "Total Cheques de Terceros:",str(-xImporte,14,2)
      ? "Recupero de Gastos.......:",str(0,14,2)
      ?
      ? "Detalle de Cheques de Terceros:"
      ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,getbanco(cheq_ter->codbanco),cheq_ter->nrofactura
      if cheq_ter->dev_che
         ?? " (Cheque Devuelto)"
      endif
      ? "                     Pago a cuenta"
      ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
      ? "  Pagos anteriores:",Str(xImporte,16,2)
      ? "     Pago a Cuenta:",Str(-xImporte,16,2)
      ? "             Saldo:",str(cheq_ter->importe_ch,16,2)
      ?
      ? "Composicion del Egreso:"
      ? "      Cheques Egresados por valor de:",str(0,16,2)
      ?
      ? "Composicion del Ingreso:"
      if cheq_ter->dev_che
         ? "        Cobro en Efectivo:",str(-xImporte,16,2)," (por cheque devuelto)"
      else
         ? "        Cobro en Efectivo:",str(-xImporte,16,2)
      endif
      ?
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "                                   ------------------------------"
      ? "                                            Rendido por"
      ? "- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -"
      ?
      ? nNegrita("TALON PARA CAJA                   O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Composicion de Ingreso de Caja:"
      if cheq_ter->dev_che
         ? "        Cobro en Efectivo:",str(-ximporte,16,2)," (por cheque devuelto)"
      else
         ? "        Cobro en Efectivo:",str(-ximporte,16,2)
      endif
      ?
      ? "                    Total:",str(-ximporte,16,2)
      ?
      ? "Composicion de Egreso de Caja.:"
      ? "      Cheques Egresados por valor de:",str(0,16,2)
      eject
   EndPrn(1,.f.)
   dbunlockall()
   dbcommitall()
   Error("PAGOS A CUENTA ANULADOS")
   
enddo
   
return


Procedure opBanco()
//emision de ordenes de pago al banco
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP") .or. "^"+alltrim(n_WhoAmi())+"^"$"^MAXIMO^DAMIAN^CRISTIAN^")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif
cCH:= space(10)
xFirma:= space(20)
xConc:= space(25)
xbanco:= space(10)
xComp:= space(14)
nGasto:= 0
while .t.
   nRecu(5,5,20,70)
   @ 7,6 Say "Chq.Ter.:" get nCHTerc Picture "9999999.99" valid chTerc(@nCHTerc,0,@aChTerc,1)
   @ 8,6 Say "Rec.Gas.:" get nGasto Picture "9999999.99" valid nGasto>=0
   @ 9,6 Say "Comprob.:" get xComp Picture "@!" valid !empty(xComp)
   read
   if lastkey()==27
      exit
   endif
   if nChTerc<>0 .and. confirm("Confirma operacion:",{"Si","No"})==1
      xingchqdev:= 0
      xingefec:= 0
      xingbono:= 0
      xingbanco:= 0
      xingotros:= 0
      xfirma:= ""
      xconc:= "EGRESO DE CH.TERC. POR VARIOS"
      //grabo e imprimo la op de un gasto varios
      xid:= ActRecurso(45)
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      opago->codint:= 5 //orden de pago por egreso de cheques
      opago->id:= xid
      opago->compr:= xComp
      opago->fecha:= myDate()
      opago->firma:= xfirma
      opago->detalle:= xconc
      opago->efectivo:= 0
      opago->chprop:= 0
      opago->chterc:= nChTerc
      opago->recgas:= nGasto
      if nchterc<>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            xpagoacta:= .f.
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            cheq_ter->(nrlock())
	         chst:= chtstatus()
            xPAC:= 0
	         if left(alltrim(aChTerc[i,6]),1)<>"8" .or. cheq_ter->dev_che
               if abs(aChTerc[i,2]-aChTerc[i,8])<=0.01
  	               aChTerc[i,8]:= 0
	            endif
               if aChTerc[i,8]<>0 //pago a cuenta
                  ximpo:= aChTerc[i,8]
                  xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
                  xPAC:= aChTerc[i,8]
               else
                  xImpo:= aChTerc[i,2]
                  if cheq_Ter->pagoacta<>0
                     xpac:= xImpo
                  endif
               endif
               if xPAC <> 0
                  //registrar el pago a cuenta
                  chtpac->(ndbAppend())
                  chtpac->nrocheque := cheq_ter->nrocheque
                  chtpac->nroop     := xid
                  chtpac->fecha     := myDate()
                  chtpac->importe   := xPAC
                  chtpac->pagosant  := cheq_ter->pagoacta
                  cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
               endif
      	   endif   
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
               //agregado
               do case
               case alltrim(aChTerc[i,6])=="EFE" .or. chst==6
                  xingchqdev+= xImpo
               case left(alltrim(aChTerc[i,6]),1)=="8"
                  xingbanco+= cheq_ter->importe_ch
                  ctaban->(ndbAppend())
                  ctaban->nroop   := xid
                  ctaban->codmov  := "DCT"
                  ctaban->detalle := "DEP.CH.TERC."+xcomp
                  ctaban->ctabanc := aChTerc[i,6]
                  ctaban->fecemis := myDate()
                  ctaban->fecacre := myDate()
                  ctaban->compid  := cheq_Ter->nrocheque
                  ctaban->debe    := cheq_ter->importe_ch
		            //aca123
                  xNota:= "DEP."+xcomp+" CH.TERC. "+cheq_Ter->nrocheque+"-"+chcli()
                  nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,xid,myDate(),.t.)
                  CtaBan->NroInt := nInterno
               otherwise
                  xingchqdev+= xImpo
               endcase
               //fin de agregado
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= aChTerc[i,6]
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
                  do case
                  case alltrim(aChTerc[i,6])=="EFE"
                     xingefec+= ximpo
                  case alltrim(aChTerc[i,6])=="BONOS"
                     xingbono+= ximpo
                  case left(alltrim(aChTerc[i,6]),1)=="8"
                     xingbanco+= cheq_ter->importe_ch
                     ctaban->(ndbAppend())
                     ctaban->nroop   := xid
                     ctaban->codmov  := "DCT"
                     ctaban->detalle := "DEP.CH.TERC."+xcomp
                     ctaban->ctabanc := aChTerc[i,6]
                     ctaban->fecemis := myDate()
                     ctaban->fecacre := myDate()
                     ctaban->compid  := cheq_Ter->nrocheque
                     ctaban->debe    := cheq_ter->importe_ch
                     //aca
                     xNota:= "DEP."+xcomp+" CH.TERC. "+cheq_Ter->nrocheque+"-"+chcli()
                     nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,xid,myDate(),.t.)
                     CtaBan->NroInt := nInterno
                  otherwise
                     xingotros+= ximpo
                  endcase
               else
                  xingefec+= ximpo
               endif
            endif
         endfor
      endif
      opago->ingchqdev  :=  xingchqdev
      opago->ingefec    :=  xingefec
      opago->ingbono    :=  xingbono
      opago->ingbanco   :=  xingbanco
      opago->ingotros   :=  xingotros
      dbunlockall()
      dbcommitall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "En concepto:",alltrim(xconc)
      ? "Comprobante:",xcomp
      ?
      ? "Total Cheques de Terceros:",str(nchterc,12,2)
      ? "Recupero de Gastos.......:",str(nGasto,12,2)
      ?
      xegresoch:= 0
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            xpac:= 0
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
	    if left(alltrim(aChTerc[i,6]),1)=="8"
	       //es un deposito en el banco
	       xpac:= 0
	    endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,getbanco(cheq_ter->codbanco),comp_int(cheq_ter->nrofactura,.t.)
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0 .or. cheq_Ter->PagoACta>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
               ? "     Pago a Cuenta:",Str(xPAC,16,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
	       if round(cheq_Ter->(importe_ch-PagoACta),2)<=0.01
	          xegresoch+= cheq_Ter->importe_ch
	       endif
	    else
	       xegresoch+= cheq_Ter->importe_ch
            endif
         endfor
      endif
      ?
      ? "Composicion del Egreso:"
      ? "      Cheques Egresados por valor de:",str(xegresoch,16,2)
      ?
      ? "Composicion del Ingreso:"
      if xingchqdev<>0
         ? "        Cobro en Efectivo:",str(xingchqdev,16,2)," (por cheque devuelto)"
      endif
      if nGasto<>0
         ? "      Rec.Gastos Cheq.Dev:",str(nGasto,16,2)
      endif
      if xingefec<>0
         ? "        Cobro en Efectivo:",str(xingefec  ,16,2)
      endif
      if xingbono<>0
         ? "           Cobro en Bonos:",str(xingbono  ,16,2)
      endif
      if xingbanco<>0
         ? "        Deposito en Banco:",str(xingbanco ,16,2)
      endif
      if xingotros<>0
         ? "                    Otros:",str(xingotros ,16,2)
      endif
      ?
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "                                   ------------------------------"
      ? "                                            Rendido por"
      ? "- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -"
      ?
      ? nNegrita("TALON PARA CAJA                   O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Composicion de Ingreso de Caja:"
      if xingchqdev<>0
         ? "        Cobro en Efectivo:",str(xingchqdev,16,2)," (por cheque devuelto)"
      endif
      if nGasto<>0
         ? "      Rec.Gastos Cheq.Dev:",str(nGasto,16,2)
      endif
      if xingefec<>0
         ? "        Cobro en Efectivo:",str(xingefec  ,16,2)
      endif
      if xingbono<>0
         ? "           Cobro en Bonos:",str(xingbono  ,16,2)
      endif
      ?
      ? "                    Total:",str(xingefec+xingbono+nGasto+xingchqdev  ,16,2)
      ?
      ? "Composicion de Egreso de Caja.:"
      ? "      Cheques Egresados por valor de:",str(xegresoch,16,2)
      eject
      EndPrn(1,.f.)
   else
      if Confirm("Seleccione:",{"Continuar","Salir"})==1
         Loop
      endif
   endif
   exit
enddo
restore Screen From Scr
Return

Procedure ConfopBanco()
//emision de ordenes de pago al banco
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
cCH:= space(10)
xFirma:= space(20)
xConc:= space(25)
xbanco:= space(10)
nOp:= 0
while .t.
   nRecu(5,5,20,70)
   @ 7,6 Say "N§ Op.:" get nOP Picture "9999999999" valid opago->(cmpreturn(nop,,1,.f.)) .and. opago->codint==5 //.and. empty(opago->fecegr)
   read
   if lastkey()==27
      exit
   endif
   //antes solo se podia con ordenes que no estaban confirmadas
   //ahora el asiento de banco es solo cuando se confirma la orden
   if !empty(opago->fecegr)
      if confirm("Atencion OP ya fue confirmada por el cajero",{"Continuar","volver"})<>1
         loop
      endif
   endif
   nChTerc:= 0
   aChTerc:= {}

   if select("FCLI")==0
      FACIL:= "/datos/sistema/facil/"
      nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   endif
   cheq_ter->(dbsetorder(6))
   //cheq_ter->(ordSetFocus("opop.ntx")) //6
   cheq_ter->(dbSeek(str(nOp,5),.f.))
   while cheq_Ter->(!Eof() .and. NRO_OP==nOp)

      cheq_Ter->(aAdd(aChTerc,{NROCHEQUE,IMPORTE_CH,RECNO(),chCli(),chCli(),DEPOS_CTA," ",0,""}))

      cheq_Ter->(dbSkip())
   enddo

   cheq_ter->(dbsetorder(8))
   //cheq_ter->(ordSetFocus("cheq_te3.ntx")) //8
   cheq_ter->(dbSeek(nOp,.f.))
   while cheq_Ter->(!Eof() .and. dev_NROOP==nOp)

      cheq_Ter->(aAdd(aChTerc,{NROCHEQUE,IMPORTE_CH,RECNO(),chCli(),chCli(),""," ",0,""}))

      cheq_Ter->(dbSkip())
   enddo

   fcli->(nuse())

   chTerc(@nCHTerc,0,@aChTerc,2)

   //acciones elegidas en la grilla: A=anular egreso, C=cambiar cuenta (con CTA.NUEVA)
   xcontcamb:= 0
   aResumen:= {}
   aCambios:= {}
   for i:= 1 to len(aChTerc)
      do case
      case aChTerc[i,7]=="A"
         xcontcamb++
         aAdd(aResumen,"Ch "+alltrim(aChTerc[i,1])+" $"+alltrim(str(aChTerc[i,2],12,2))+" : ANULA EGRESO")
      case aChTerc[i,7]=="C"
         if empty(aChTerc[i,9]) .or. alltrim(aChTerc[i,9])==alltrim(aChTerc[i,6])
            aChTerc[i,7]:= " "
            aAdd(aResumen,"Ch "+alltrim(aChTerc[i,1])+" : SIN CTA. NUEVA, SE IGNORA")
         else
            xcontcamb++
            aAdd(aCambios,{aChTerc[i,3],aChTerc[i,9]})
            aAdd(aResumen,"Ch "+alltrim(aChTerc[i,1])+" $"+alltrim(str(aChTerc[i,2],12,2))+" : CTA "+alltrim(aChTerc[i,6])+" -> "+alltrim(aChTerc[i,9]))
         endif
      endcase
   end for
   xopc:= 0
   if xcontcamb>0
      nRecu(4,5,21,74,"CAMBIOS A REALIZAR O.P. "+alltrim(str(nOp)))
      for i:= 1 to min(len(aResumen),14)
         @ 5+i,7 Say left(aResumen[i],66)
      endfor
      if len(aResumen)>14
         @ 20,7 Say "... y "+alltrim(str(len(aResumen)-14))+" mas"
      endif
      xopc:= confirm("Confirma operacion:",{"Si","No"})
   elseif len(aResumen)>0
      Error("Ningun cambio valido (falta la cuenta nueva)")
   endif
   if xopc==1
      oPago->(nrlock())
      ngasto:= 0
      xingchqdev:= 0
      xingefec:= 0
      xingbono:= 0
      xingbanco:= 0
      xingotros:= 0
      xfirma:= ""
      xconc:= "EGRESO DE CH.TERC. POR VARIOS"
      xid:= nOp
      xFec:= oPago->fecha
      for i:= 1 to len(aChTerc)
         if aChTerc[i,7]=="A" .or. aChTerc[i,7]=="C"
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            cheq_ter->(nrlock())
            auxpos:= ascan(aCambios,{|x| x[1] == cheq_ter->(recno()) })
            if auxpos<>0
               //modifica cuenta
               _auxcta:= cheq_Ter->depos_cta
               cheq_Ter->depos_cta := aCambios[auxpos,2]
               newcuenta:= cheq_Ter->depos_cta
              
               if left(_auxcta,1)=="8" 

                  ctaban->(ndbAppend())
                  ctaban->nroop   := nop
                  ctaban->codmov  := "ACT"
                  ctaban->detalle := "ANULA DEP."+cheq_Ter->nrocheque
                  ctaban->ctabanc := _auxcta
                  ctaban->fecemis := myDate()
                  ctaban->fecacre := myDate()
                  ctaban->compid  := cheq_Ter->nrocheque
                  ctaban->haber   := cheq_ter->importe_ch

                  if !empty(opago->fecegr) //si esta confirmado el egreso debo anular el egreso
                     if select("FCLI")==0
                        FACIL:= "/datos/sistema/facil/"
                        nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
                     endif                     
                     xNota:= "ANULA.DEP.CH.TERC. "+cheq_Ter->nrocheque+"-"+chcli()
                     nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,nop,myDate(),.t.)
                     CtaBan->NroInt := nInterno
                     fcli->(nuse())
                  endif
               endif

               if left(newcuenta,1)=="8"

                  ctaban->(ndbAppend())
                  ctaban->nroop   := nop
                  ctaban->codmov  := "DCT"
                  ctaban->detalle := "DEP."+cheq_Ter->nrocheque
                  ctaban->ctabanc := newcuenta
                  ctaban->fecemis := myDate()
                  ctaban->fecacre := myDate()
                  ctaban->compid  := cheq_Ter->nrocheque
                  ctaban->debe    := cheq_ter->importe_ch

                  if !empty(opago->fecegr) //si esta confirmado debo volver a crear el asiento
                     if select("FCLI")==0
                        FACIL:= "/datos/sistema/facil/"
                        nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
                     endif
                     
                     xNota:= "DEP.CH.TERC. "+cheq_Ter->nrocheque+"-"+chcli()
                     nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,nop,myDate(),.t.)
                     CtaBan->NroInt := nInterno

                     fcli->(nuse())
                  endif
               endif

               if cheq_ter->dev_che
                  xingchqdev+= cheq_ter->importe_ch
               else
                  do case
                  case alltrim(cheq_ter->depos_cta)=="EFE"
                     xingefec+= cheq_ter->importe_ch
                  case alltrim(cheq_ter->depos_cta)=="BONOS"
                     xingbono+= cheq_ter->importe_ch
                  case left(alltrim(cheq_ter->depos_cta),1)=="8"
                     xingbanco+= cheq_ter->importe_ch
                  otherwise
                     xingotros+= cheq_ter->importe_ch
                  endcase
               endif
            else
               //es baja
               _auxcta:= cheq_Ter->depos_cta
               ch_audit->(ndbAppend())
               ch_audit->nrocheque:= cheq_Ter->nrocheque
               ch_audit->importe_ch:= cheq_Ter->importe_ch
               if cheq_ter->dev_che
                  ch_audit->dev_che:= .t.
                  ch_audit->dev_fecout:= cheq_Ter->dev_fecout
                  ch_audit->dev_nroop:= cheq_Ter->dev_nroop
                  cheq_ter->dev_fecout:= ctod('')
                  cheq_Ter->dev_nroop:= 0
               else
                  ch_audit->dev_che:= .f.
                  ch_audit->egreso_che:= cheq_Ter->egreso_che
                  ch_audit->nro_op:= cheq_Ter->nro_op
                  ch_audit->depos_cta:= cheq_Ter->depos_cta
                  cheq_ter->depos_cta:= ""
                  cheq_Ter->egreso_che:= ctod('')
                  cheq_ter->nro_op:= 0
               endif

               if left(_auxcta,1)=="8"

                  ctaban->(ndbAppend())
                  ctaban->nroop   := nop
                  ctaban->codmov  := "ACT"
                  ctaban->detalle := "ANULA DEP."+cheq_Ter->nrocheque
                  ctaban->ctabanc := _auxcta
                  ctaban->fecemis := myDate()
                  ctaban->fecacre := myDate()
                  ctaban->compid  := cheq_Ter->nrocheque
                  ctaban->haber   := cheq_ter->importe_ch

                  if !empty(opago->fecegr) //si esta confirmado debo volver a crear el asiento
                     if select("FCLI")==0
                        FACIL:= "/datos/sistema/facil/"
                        nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
                     endif                    
                     xNota:= "ANULA.DEP.CH.TERC. "+cheq_Ter->nrocheque+"-"+chcli()
                     nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,nop,myDate(),.t.)
                     CtaBan->NroInt := nInterno
                     fcli->(nuse())
                  endif
               endif
            endif
         else
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            cheq_ter->(nrlock())
            if cheq_ter->dev_che
               xingchqdev+= cheq_ter->importe_ch
            else
               do case
               case alltrim(cheq_ter->depos_cta)=="EFE"
                  xingefec+= cheq_ter->importe_ch
               case alltrim(cheq_ter->depos_cta)=="BONOS"
                  xingbono+= cheq_ter->importe_ch
               case left(alltrim(cheq_ter->depos_cta),1)=="8"
                  xingbanco+= cheq_ter->importe_ch
               otherwise
                  xingotros+= cheq_ter->importe_ch
               endcase
            endif
         endif
      end for

      opago->chterc     :=  nChTerc
      opago->ingchqdev  :=  xingchqdev
      opago->ingefec    :=  xingefec
      opago->ingbono    :=  xingbono
      opago->ingbanco   :=  xingbanco
      opago->ingotros   :=  xingotros

      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                     Modificacion O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(xfec))
      ?
      ? "En concepto:",alltrim(xconc)
      ?
      ? "Total Cheques de Terceros:",str(nchterc,12,2)
      ?
      ? "Detalle de Cheques de Terceros:"
      for i:= 1 to len(aChTerc)
         if aChTerc[i,7]<>"A"
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,cheq_Ter->importe_ch,cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if aChTerc[i,7]=="C"
               ?? " (cambio cta. "+alltrim(aChTerc[i,6])+" -> "+alltrim(cheq_ter->depos_cta)+")"
            endif
         endif
      endfor
      ?
      ? "Composicion del Egreso:"
      if xingchqdev<>0
         ? "        Cobro en Efectivo:",str(xingchqdev,12,2)," (por cheque devuelto)"
      endif
      if nGasto<>0
         ? "      Rec.Gastos Cheq.Dev:",str(nGasto,12,2)
      endif
      if xingefec<>0
         ? "        Cobro en Efectivo:",str(xingefec  ,12,2)
      endif
      if xingbono<>0
         ? "           Cobro en Bonos:",str(xingbono  ,12,2)
      endif
      if xingbanco<>0
         ? "        Deposito en Banco:",str(xingbanco ,12,2)
      endif
      if xingotros<>0
         ? "                    Otros:",str(xingotros ,12,2)
      endif
      ?
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "                                   ------------------------------"
      ? "                                            Rendido por"
      ? "- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -"
      ?
      ? nNegrita("TALON PARA CAJA                   O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ? "Composicion del Egreso:"
      if xingchqdev<>0
         ? "        Cobro en Efectivo:",str(xingchqdev,12,2)," (por cheque devuelto)"
      endif
      if nGasto<>0
         ? "      Rec.Gastos Cheq.Dev:",str(nGasto,12,2)
      endif
      if xingbono<>0
         ? "           Cobro en Bonos:",str(xingbono  ,12,2)
      endif
      if xingbanco<>0
         ? "        Deposito en Banco:",str(xingbanco ,12,2)
      endif
      if xingotros<>0
         ? "                    Otros:",str(xingotros ,12,2)
      endif
      eject
      EndPrn(1,.f.)
      dbunlockall()
      dbcommitall()
   else
      if Confirm("Seleccione:",{"Continuar","Salir"})==1
         Loop
      endif
   endif
   exit
enddo
restore Screen From Scr
Return

Procedure OPGasAboEGJ(xAlq)
//emision de ordenes de pago de gastos JUDICIALES por EGJ o ALQ
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
local xmodo
local aParam:= {}

ifnil(@xAlq,.f.)

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xModo:= confirm("PAGO DE GASTOS:",{"AL ABOGADO","EN EL BANCO"})
if xmodo==0
   return
endif
if xAlq
   openalq()
else
   if select("FCLI")==0
      FACIL:= "/datos/sistema/facil/"
      nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   endif
endif

cCH:= space(10)
xFirma:= space(20)
xConc:= space(25)
xAbog:= 0
xNroInt:= 0
xFecCar:= mydate()
while .t.
   aRec:= {}
   nRecu(3,5,20,70,"PAGO DE GASTOS "+If(xmodo==1,"AL ABOGADO","EN EL BANCO"))
   @ 6,6 Say "Abogado:" get xabog Picture "999" valid AyuAbogado(@xAbog)
   if xAlq
      @ 7,6 Say "Fecha de Carga" get xFecCar valid totgastAlqLeg(xAbog,@opTotal,@xFecCar,@aRec,xmodo)
   else
      //Cheques en Gestion Judicial
      @ 7,6 Say "Fecha de Carga" get xFecCar valid totgastEGJ(xAbog,@opTotal,@xFecCar,@aRec,xmodo)
   endif
   @ 7,35 Say "N§ Compr.:" get cFact Picture "@!" valid !Empty(cFact) when xmodo==1
   @ 8,6 Say "Total:" get opTotal    Picture "999999999.99" valid opTotal>0 when .f.
   @ 9,6 Say "Chq.Prop:" get nCHProp Picture "999999999.99"  when {|| nChProp:= opTotal-(nEfec+nChTerc),.t.} valid nChProp>=0
   @ 9,30 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh)   
   @10,6 Say "Chq.Ter.:" get nCHTerc Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,opTotal-(nEfec+nChProp),@aChTerc) when {|| nChTerc:= opTotal-(nEfec+nChProp),.t.}
   @11,6 Say "Efectivo:" get nEfec   Picture "999999999.99" when {|| nEfec:= opTotal-(nChTerc+nChProp),.t.}
   read
   if lastkey()==27
      exit
   endif
   if abs((nchprop+nEfec+nchTerc)-optotal)>0.001
      Error("En montos","verifique")
      Loop
   endif
   if nEfec<>0
      aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
   else
      aFP:= {}
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      if xmodo==1
         xfirma:= abogado->(cmpReturn(xAbog,{|| nombre },1,.f.))
         xconc:= "GASTOS JUD "+dtoc(xfeccar)
      else
         xfirma:= "BCO PROV.CBA. / "+abogado->(cmpReturn(xAbog,{|| nombre },1,.f.))
         xconc:= "DEPOSITO GASTOS JUDICIALES"
         cfact:= "DPO.BCO.PROV."
      endif
      //grabo e imprimo la op de un gasto varios
      xid:= ActRecurso(45)
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      opago->codint:= 4 //orden de pago por gastos varios judicales
      opago->id:= xid
      opago->compr:= cFact
      opago->fecha:= myDate()
      opago->firma:= xfirma
      opago->detalle:= xconc
      if nEfec<>0
         opago->efectivo:= nEfec
         opago->pesos := aFP[3]
         opago->dolar := aFP[4]
         opago->bonos := aFP[5]
         opago->lecop := aFP[14]
         //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
      endif
      opago->chprop:= nchprop
      opago->chterc:= nChTerc
      opago->abogado:= xabog
      if xalq
         For i:= 1 to len(aRec)
            gastosju->(dbGoto(aRec[i]))
            gastosju->(nrlock())
            gastosju->op:= xid
         end for
      else
         For i:= 1 to len(aRec)
            ctagjch->(dbGoto(aRec[i]))
            ctagjch->(nrlock())
            ctagjch->nroop:= xid
         end for
      endif
      if nchprop>0
         if !empty(cCH)
            aChProp:= {}
            aAdd(aChProp,{cCh,"810       ",nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
	         aParam:= {}
            aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,xfirma})
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := xfirma
	         aAdd(aParam,{"CTABAN",xid,xfirma,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := xfirma
            ctaban->ctabanc := aChProp[i,2]
            ctaban->fecemis := myDate()
            ctaban->fecacre := aChProp[i,4]
            ctaban->codmov  := "CHQ"
            ctaban->compid  := aChProp[i,1]
            ctaban->haber   := aChProp[i,3]
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
            //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
            //CtaBan->NroInt := nInterno
            //cambio a confirmacion de orden de pago
         endFor
      endif
      if nchterc>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            xpagoacta:= .f.
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPAC:= 0
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
               xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
               xPAC:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
            endif
            cheq_ter->(nrlock())
            if xPAC <> 0
               //registrar el pago a cuenta
               chtpac->(ndbAppend())
               chtpac->nrocheque := cheq_ter->nrocheque
               chtpac->nroop     := xid
               chtpac->fecha     := myDate()
               chtpac->importe   := xPAC
               chtpac->pagosant  := cheq_ter->pagoacta
               cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
            endif
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= "300"
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
               endif
            endif
         endfor
      endif
      dbcommitall()
      dbunlockall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Paguese a:",xfirma
      ?
      ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
      if xalq
         ? "Gastos por Contrato de Alquiler en Gestion Judicial"
         ? "cargados el",xfeccar
      else
         ? "Gastos de Cheques en Gestion Judicial cargados el",xfeccar
      endif
      if xmodo==2
         if xalq
            ? "Detalle de Contratos de Alquiler: "
            For i:= 1 to len(aRec)
               gastosju->(dbgoto(aRec[i]))
               contrato->(dbseek(gastosju->contrato,.f.))
               apersonas->(dbseek(contrato->locador,.f.))
               ? padr(left(alltrim(apersonas->nombre)+"/"+alltrim(gastosju->tipo),68),68)+" "+str(gastosju->monto,10,2)
               if prow() > 60
                  ? "*** continua ***"
               endif
            end for
         else
            ? "Detalle de Creditos/Tarjeta: "
            //listar creditos y tarjetas que estoy pagando
            For i:= 1 to len(aRec)
               ctagjch->(dbGoto(aRec[i]))
               entgj->(dbSeek(ctagjch->(entgj_id),.f.))	    
               fcli->(dbseek(entgj->cli_id,.f.))
               ? padr(left(alltrim(fcli->nombre)+"/"+alltrim(ctagjch->comprob)+"/"+alltrim(ctagjch->obs),68),68)+" "+str(ctagjch->(debe-haber),10,2)
               if prow() > 60
                  ? "*** continua ***"
               endif
            end for
         endif
      endif
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,12,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,12,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,12,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,12,2)
      endif
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                    Total:",str(nEfec+nchprop+nchterc,12,2)
      ?
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xpac:= 0
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,Str(cheq_Ter->importe_ch),ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
               ? "     Pago a Cuenta:",Str(xPAC,16,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
            endif
         end for
      endif
      if nchprop<>0
         ? "Detalle de Cheques Propios:"
         for i:= 1 to len(aChProp)
            ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],round(aChProp[i,3],2)
         end for
      endif
      ?
      ? "     Tira N§",Str(opago->numtira,10)
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "           Rendido Por                 Firma y Sello del Cajero"
      eject
      EndPrn(1,.f.)
   endif
   exit
enddo
restore Screen From Scr
Return

Function totgastAlqLeg(xAbog,opTotal,xFecCar,aRec,xmodo)
local xa
local xadd:= .f.
local aLista:= {}
local aDatosAux:= {}
local aRta:= {}
local ca:= select()
opTotal:= 0
aRec:= {}
select gastosju
set filter to abogado==xabog .and. fecha==xfeccar .and. empty(op)
dbgotop()
while !Eof()
   if xmodo==2
      contrato->(dbseek(gastosju->contrato,.f.))
      apersonas->(dbseek(contrato->locador,.f.))
      aAdd(aLista,padr(left(alltrim(apersonas->nombre)+"/"+alltrim(gastosju->tipo),69),69)+" "+str(gastosju->monto,10,0)+" ")
      aAdd(aDatosAux,{ctagjch->(recno()),"X",gastosju->monto})
   else
      opTotal+= gastosju->monto
      aAdd(aRec,gastosju->(recno()))
      xadd:= .t.
   endif
   dbSkip()
   work()
endDo
set filter to
select (ca)
if xmodo==2
   if len(aLista)>0
      aRta:= nPickLst(aLista,5,0)
      For i:= 1 to len(aRta)
         xpos:= aRta[i]
         opTotal+= aDatosAux[xpos,3]
         xadd:= .t.
         aAdd(aRec,aDatosAux[xpos,1])
      EndFor
   endif
endif
@ 8,6 Say "Total: "+str(opTotal,10,0)
return xadd

Function totgastEGJ(xAbog,opTotal,xFecCar,aRec,xmodo)
local xa
local xadd:= .f.
local aLista:= {}
local aDatosAux:= {}
local aRta:= {}
opTotal:= 0
aRec:= {}
ctagjch->(dbSetOrder(3))
ctagjch->(dbSeek(dtos(xFecCar),.f.))
while ctagjch->(!Eof() .and. fecha==xFecCar)
   if ctagjch->tipo == "GTO" .and. ctagjch->nroop==0
      if entgj->(dbSeek(ctagjch->(entgj_id),.f.)) .and. entgj->abogado==xAbog
         if xmodo==2
            fcli->(dbseek(entgj->cli_id,.f.))
            aAdd(aLista,padr(left(alltrim(fcli->nombre)+"/"+alltrim(ctagjch->comprob)+"/"+alltrim(ctagjch->obs),69),69)+" "+str(ctagjch->(debe-haber),10,0)+" ")
            aAdd(aDatosAux,{ctagjch->(recno()),"X",ctagjch->(debe-haber)})
         else
            opTotal+= ctagjch->(debe-haber)
            aAdd(aRec,ctagjch->(recno()))
            xadd:= .t.
         endif
      endif
   endif
   ctagjch->(dbSkip())
   work()
endDo
ctagjch->(dbSetOrder(1))
if xmodo==2
   if len(aLista)>0
      aRta:= nPickLst(aLista,5,0)
      For i:= 1 to len(aRta)
         xpos:= aRta[i]
         opTotal+= aDatosAux[xpos,3]
         xadd:= .t.
         aAdd(aRec,aDatosAux[xpos,1])
      EndFor
   endif
endif
@ 8,6 Say "Total: "+str(opTotal,10,0)
return xadd
   
Procedure OPGasAbo()
//emision de ordenes de pago de gastos JUDICIALES
//esta opcion sirve para registrar las ordenes de pago a pagar por el cajero
//tambien sirve para pagar cheques devueltos
//y devolver cheques. (es decir, pagar con cheques devueltos)
//esta opcion no sirve para registrar la devolucion del cheque
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
local xmodo
local aParam:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xModo:= confirm("PAGO DE GASTOS:",{"AL ABOGADO","EN EL BANCO"})
if xmodo==0
   return
endif
cCH:= space(10)
xFirma:= space(20)
xConc:= space(25)
xAbog:= 0
xNroInt:= 0
while .t.
   aNroInt:= {}
   aRecCR:= {}
   aRecTR:=  {}
   nRecu(3,5,20,70,"PAGO DE GASTOS "+If(xmodo==1,"AL ABOGADO","EN EL BANCO"))
   @ 6,6 Say "Abogado:" get xabog Picture "999" valid AyuAbogado(@xAbog)
   @ 7,6 Say "N§ Int:" get xNroInt Picture "99999999" valid totgast(xAbog,@opTotal,@xNroInt,@aRecCR,@aRecTR,@aNroInt,xmodo)
   @ 7,35 Say "N§ Compr.:" get cFact Picture "@!" valid !Empty(cFact) when xmodo==1
   @ 8,6 Say "Total:" get opTotal    Picture "999999999.99" valid opTotal>0 when .f.
   @ 9,6 Say "Chq.Prop:" get nCHProp Picture "999999999.99"  when {|| nChProp:= opTotal-(nEfec+nChTerc),.t.} valid nChProp>=0
   @ 9,30 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh)
   @10,6 Say "Chq.Ter.:" get nCHTerc Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,opTotal-(nEfec+nChProp),@aChTerc) when {|| nChTerc:= opTotal-(nEfec+nChProp),.t.}
   @11,6 Say "Efectivo:" get nEfec   Picture "999999999.99" when {|| nEfec:= opTotal-(nChTerc+nChProp),.t.}
   read
   if lastkey()==27
      exit
   endif
   if abs((nchprop+nEfec+nchTerc)-optotal)>0.001
      Error("En montos","verifique")
      Loop
   endif
   if nEfec<>0
      aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
   else
      aFP:= {}
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      if xmodo==1
         xfirma:= abogado->(cmpReturn(xAbog,{|| nombre },1,.f.))
         xconc:= "GASTOS JUDICIALES"
      else
         xfirma:= "BCO PROV.CBA. / "+abogado->(cmpReturn(xAbog,{|| nombre },1,.f.))
         xconc:= "DEPOSITO GASTOS JUDICIALES"
         cfact:= "DPO.BCO.PROV."
      endif
      //grabo e imprimo la op de un gasto varios
      xid:= ActRecurso(45)
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      opago->codint:= 4 //orden de pago por gastos varios judicales
      opago->id:= xid
      opago->compr:= cFact
      opago->fecha:= myDate()
      opago->firma:= xfirma
      opago->detalle:= xconc
      if nEfec<>0
         opago->efectivo:= nEfec
         opago->pesos := aFP[3]
         opago->dolar := aFP[4]
         opago->bonos := aFP[5]
         opago->lecop := aFP[14]
         //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
      endif
      opago->chprop:= nchprop
      opago->chterc:= nChTerc
      opago->abogado:= xabog
      For i:= 1 to len(aRecCR)
         gastoscr->(dbGoto(aRecCr[i]))
         gastoscr->(nrlock())
         gastoscr->nroop:= xid
         gastoscr->forma:= if(xmodo==1,"A","B")
      endfor
      For i:= 1 to len(aRecTR)
         gastostr->(dbGoto(aRecTr[i]))
         gastostr->(nrlock())
         gastostr->nroop:= xid
         gastostr->forma:= if(xmodo==1,"A","B")
      endfor
      if nchprop>0
         if !empty(cCH)
            aChProp:= {}
            aAdd(aChProp,{cCh,"810       ",nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
	         aParam:= {}
            aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,xfirma})
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := xfirma
	         aAdd(aParam,{"CTABAN",xid,xfirma,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := xfirma
            ctaban->ctabanc := aChProp[i,2]
            ctaban->fecemis := myDate()
            ctaban->fecacre := aChProp[i,4]
            ctaban->codmov  := "CHQ"
            ctaban->compid  := aChProp[i,1]
            ctaban->haber   := aChProp[i,3]
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
            //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
            //CtaBan->NroInt := nInterno
            //cambio a confirmacion de orden de pago
         end For
      endif
      if nchterc>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            xpagoacta:= .f.
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPAC:= 0
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
               xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
               xPAC:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
            endif
            cheq_ter->(nrlock())
            if xPAC <> 0
               //registrar el pago a cuenta
               chtpac->(ndbAppend())
               chtpac->nrocheque := cheq_ter->nrocheque
               chtpac->nroop     := xid
               chtpac->fecha     := myDate()
               chtpac->importe   := xPAC
               chtpac->pagosant  := cheq_ter->pagoacta
               cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
            endif
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= "300"
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
               endif
            endif
         endfor
      endif
      dbcommitall()
      dbunlockall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Paguese a:",xfirma
      ?
      ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
      for xi:= 1 to len(aNroInt)
         ? "     N§ Int:",alltrim(str(anroint[xi],10))
      endfor
      if xmodo==2
         ? "Detalle de Creditos/Tarjeta: "
         //listar creditos y tarjetas que estoy pagando
         For i:= 1 to len(aRecCR)
            gastoscr->(dbGoto(aRecCr[i]))
            mae_cred->(cmpreturn(gastoscr->(CODOP+STR(NROCRED)),,3,.f.))
            mae_cli->(cmpReturn(mae_Cred->codsolic,,1,.f.))
            ? gastoscr->codop+"/"+str(gastoscr->nrocred)+" "+mae_cli->nombre+str(gastoscr->monto,10,2),;
              "Juz.",vernjuzgado(space(19)+gastoscr->(codop+Str(nrocred)))
            if prow() > 60
               ? "*** continua ***"
            endif
         endfor
         For i:= 1 to len(aRecTR)
            gastostr->(dbGoto(aRecTr[i]))
            caj_tarj->(cmpReturn(gastostr->(titular),,1,.f.))
            mae_cli->(cmpReturn(gastostr->titular,,1,.f.))
            ? str(gastostr->titular)+" "+mae_cli->nombre+str(gastostr->monto,10,2),;
              "Juz.",vernjuzgado(caj_tarj->ntarj+space(3)+str(0,10))
            if prow() > 60
               ? "*** continua ***"
            endif
         endfor
         ?
      endif
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,12,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,12,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,12,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,12,2)
      endif
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                    Total:",str(nEfec+nchprop+nchterc,12,2)
      ?
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xpac:= 0
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
               ? "     Pago a Cuenta:",Str(xPAC,16,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
            endif
         endfor
      endif
      if nchprop<>0
         ? "Detalle de Cheques Propios:"
         for i:= 1 to len(aChProp)
            ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
         endfor
      endif
      ?
      ? "     Tira N§",Str(opago->numtira,10)
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "           Rendido Por                 Firma y Sello del Cajero"
      eject
      EndPrn(1,.f.)
   endif
   exit
enddo
restore Screen From Scr
Return

Function totgast(xAbog,opTotal,xNroInt,aRecCR,aRecTR,aNroInt,xmodo)
local xa
local xComprob:= StrTran(Str(xAbog,3)+"-"+Str(xNroInt,8)," ","0")
local xadd:= .f.
local aLista:= {}
local aDatosAux:= {}
local aRta:= {}
if len(aNroInt)==0
   opTotal:= 0
   aRecCR:= {}
   aRecTR:= {}
endif
if xNroInt==-1
   Return len(aNroInt)>0
endif
if aScan(aNroInt,xNroInt)>0
   Error("Numero Interno ya procesado")
   xNroInt:= -1
   Return .f.
endif
gastoscr->(dbSetOrder(4))
gastoscr->(dbSeek(xcomprob,.f.))
while gastoscr->(!Eof() .and. nroint==xcomprob)
   if gastoscr->codigo<>5 .and. gastoscr->nroop==0
      caj_cred->(dbSeek(gastoscr->(CODOP+STR(NROCRED)),.f.))
      xa:= caj_Cred->abogado
      if xa==0
         xa:= 4
      endif
      if xa==xAbog
         if xmodo==2
            mae_cred->(cmpreturn(gastoscr->(CODOP+STR(NROCRED)),,3,.f.))
            mae_cli->(cmpReturn(mae_Cred->codsolic,,1,.f.))
            aAdd(aLista,"CR."+gastoscr->(padr(alltrim(CODOP)+"/"+alltrim(STR(NROCRED)),10))+"-"+mae_cli->nombre+"->"+str(gastoscr->monto,10,0)+" ")
            aAdd(aDatosAux,{gastoscr->(recno()),"C",gastoscr->monto})
         else
            opTotal+= gastoscr->monto
            aAdd(aRecCR,gastoscr->(recno()))
            xadd:= .t.
         endif
      endif
   endif
   gastoscr->(dbSkip())
   work()
endDo
gastoscr->(dbSetOrder(1))
gastostr->(dbSetOrder(4))
gastostr->(dbSeek(xcomprob,.f.))
while gastostr->(!Eof() .and. nroint==xcomprob)
   if gastostr->codigo<>5 .and. gastostr->nroop==0
      caj_tarj->(dbSeek(gastostr->titular,.f.))
      xa:= caj_tarj->abogado
      if xa==0
         xa:= 4
      endif
      if xa==xAbog
         if xmodo==2
            mae_cli->(cmpReturn(gastostr->titular,,1,.f.))
            aAdd(aLista,"TA."+gastostr->(str(titular,10))+"-"+mae_cli->nombre+"->"+str(gastostr->monto,10,0)+" ")
            aAdd(aDatosAux,{gastostr->(recno()),"T",gastostr->monto})
         else
            opTotal+= gastostr->monto
            aAdd(aRecTR,gastostr->(recno()))
            xadd:= .t.
         endif
      endif
   endif
   gastostr->(dbSkip())
   work()
endDo
gastostr->(dbSetOrder(1))
if xmodo==2
   if len(aLista)>0
      aRta:= nPickLst(aLista,5,5)
      For i:= 1 to len(aRta)
         xpos:= aRta[i]
         opTotal+= aDatosAux[xpos,3]
            xadd:= .t.
         if aDatosAux[xpos,2]=="C"
            aAdd(aRecCR,aDatosAux[xpos,1])
         else
            aAdd(aRecTR,aDatosAux[xpos,1])
         endif
      EndFor
   endif
endif
if xadd
   aAdd(aNroInt,xNroInt)
endif
@ 8,6 Say "Total: "+str(opTotal,10,0)
xNroInt:= -1
return .f.

Procedure OPCambioCh()
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local aCambio:= {}
local i
local aParam:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
cCH:= space(10)
xFirma:= space(20)
xConc:= space(25)
cNroCh:= space(10)
while .t.
   aCambio:= {}
   nRecu(5,5,20,70)
   @ 6,6 Say "Firma:" get xfirma Picture "@!" valid !Empty(xfirma)
   @ 7,6 Say "Concepto:" get xconc Picture "@!" valid !Empty(xconc)
   @ 8,6 Say "N§ Ch.:" get cNroCH Picture "@!" valid ValiCambioCh(@cNroCH,@opTotal,@aCambio)
   @ 8,40 Say "Total:" get opTotal   Picture "999999999.99" when .f.
   @ 9,6 Say "Chq.Prop:" get nCHProp Picture "999999999.99"  when {|| nChProp:= opTotal-(nEfec+nChTerc),.t.} valid nChProp>=0
   @ 9,40 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh)
   @10,6 Say "Chq.Ter.:" get nCHTerc Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,opTotal-(nEfec+nChProp),@aChTerc) when {|| nChTerc:= opTotal-(nEfec+nChProp),.t.}
   @11,6 Say "Efectivo:" get nEfec   Picture "999999999.99" when {|| nEfec:= opTotal-(nChTerc+nChProp),.t.}
   read
   if lastkey()==27
      exit
   endif
   if abs((nchprop+nEfec+nchTerc)-optotal)>0.001
      Error("En montos","verifique")
      Loop
   endif
   if nEfec<>0
      aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
   else
      aFP:= {}
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      //grabo e imprimo la op de un gasto varios
      xid:= ActRecurso(45)
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      opago->codint:= 6 //orden de pago cambio de ch
      opago->id:= xid
      opago->compr:= "CAMBIO CHEQUES"
      opago->fecha:= myDate()
      opago->firma:= xfirma
      opago->detalle:= xconc
      if nEfec<>0
         opago->efectivo:= nEfec
         opago->pesos := aFP[3]
         opago->dolar := aFP[4]
         opago->bonos := aFP[5]
         opago->lecop := aFP[14]
         //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
      endif
      opago->chprop:= nchprop
      opago->chterc:= nChTerc
      for xpos:= 1 to len(aCambio)
         if !empty(aCambio[xpos])
            cNroCh:= aCambio[xpos]
            mae_bank->(cmpreturn(cNroch,,2,.f.))
            mae_bank->(nrlock())
            mae_bank->opcambio:= xid
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := xfirma
            ctaban->ctabanc := mae_bank->NROCTABAN
            ctaban->fecemis := myDate()
            ctaban->fecacre := mae_bank->VTOCHEQUE
            ctaban->codmov  := "CAM"
            ctaban->compid  := mae_bank->NROCHEQUE
            ctaban->debe    := mae_bank->IMPORTECHE
            xNota:= "CAMBIO CH. "+mae_bank->nrocheque+"/"+xfirma
            nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,xid,ctaban->fecacre,.t.)
            CtaBan->NroInt := nInterno
            aParam:= {}
	    aAdd(aParam,{"PARAMETROS",cNroch,xid})
	    qpr("OPCAMCHE",aParam)
         endif
      endfor
      if nchprop>0
         if !empty(cCh)
            aChProp:= {}
            aAdd(aChProp,{cCh,"810       ",nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
	         aParam:= {}
            aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,xfirma})
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := xfirma
	         aAdd(aParam,{"CTABAN",xid,xfirma,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := xfirma
            ctaban->ctabanc := aChProp[i,2]
            ctaban->fecemis := myDate()
            ctaban->fecacre := aChProp[i,4]
            ctaban->codmov  := "CHQ"
            ctaban->compid  := aChProp[i,1]
            ctaban->haber   := aChProp[i,3]
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
            //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
            //CtaBan->NroInt := nInterno
            //cambio a confirmacion de orden de pago
         end For
      endif
      if nchterc>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            xpagoacta:= .f.
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPAC:= 0
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
               xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
               xPAC:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
            endif
            cheq_ter->(nrlock())
            if xPAC <> 0
               //registrar el pago a cuenta
               chtpac->(ndbAppend())
               chtpac->nrocheque := cheq_ter->nrocheque
               chtpac->nroop     := xid
               chtpac->fecha     := myDate()
               chtpac->importe   := xPAC
               chtpac->pagosant  := cheq_ter->pagoacta
               cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
            endif
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= "300"
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
               endif
            endif
         endfor
      endif
      dbunlockall()
      dbcommitall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Paguese a:",xfirma
      ?
      ? "En concepto de Cambio de Cheque(S): "
      for xpos:= 1 to len(aCambio)
         if !empty(aCambio[xpos])
            cNroCh:= aCambio[xpos]
            if pcol()+len(alltrim(cNroCH)+" - ")>75
               ?
            endif
            ?? alltrim(cNroCH)+" - "
         endif
      endfor
      ? "Obs:",alltrim(xconc)
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,12,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,12,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,12,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,12,2)
      endif
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                    Total:",str(nEfec+nchprop+nchterc,12,2)
      ?
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            xpac:= 0
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
               ? "     Pago a Cuenta:",Str(xPAC,16,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
            endif
         endfor
      endif
      if nchprop<>0
         ? "Detalle de Cheques Propios:"
         for i:= 1 to len(aChProp)
            ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
         endfor
      endif
      ?
      ? "     Tira N§",Str(opago->numtira,10)
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "           Rendido Por                 Firma y Sello del Cajero"
      eject
      EndPrn(1,.f.)
   endif
   exit
enddo
restore Screen From Scr
Return

Function ValiCambioCh(cNroCH,opTotal,aCambio)
local rta:= .f.
if empty(cNroCh)
   if opTotal>0
      return .t.
   else
      return .f.
   endif
else
   rta:= mae_bank->(cmpreturn(cNroch,,2,.f.)) .and. empty(mae_bank->opcambio)
   if rta
      xpos:= aScan(aCambio,cNroCh)
      if xpos == 0
         opTotal+= mae_bank->IMPORTECHE
         aAdd(aCambio,cNroCh)
      else
         opTotal-= mae_bank->IMPORTECHE
         aCambio[xpos]:= ""
      endif
   endif
   cNroCh:= space(10)
   @ 8,40 Say "Total: "+str(opTotal,10,2)
endif
Return .f.


Function AyuGastos(x,xtpo,aTipoGto,sTipoGto)
local rta,xr:= row(),xc:= col()
local ca:= select()
local i
local c:= 0
local posmax:= 0
local max:= 0
stg:= aClone(sTipoGto)
if empty(x) .and. aTipoGto<>nil .and. len(aTipoGto)>0
    for i:= 1 to len(aTipoGto) 
	if atipoGto[i,2]>max
	    max:= atipoGto[i,2]
	    posmax:= i
	endif
	c+= atipoGto[i,2]
    endfor
    for i:= 1 to len(aTipoGto) 
	stg[i]+= "%"+str(100*atipoGto[i,2]/c,6,2)
    endfor
    aAdd(stg,padc("OTRA CUENTA",len(stipogto[1])))
    i:= confirm("seleccione:",stg,5,5,"M",,posmax)
    if !(i==0 .or. i==len(stg))
	//continuar con ayuda 
	x:= aTipoGto[i,1]
        tipogas->(dbseek(x,.f.))
	KeyBoard Chr(K_CTRL_U)+str(tipogas->codint)+chr(13)
	return .f.
    endif
endif
xtpogas:= xtpo
if xtpo<>nil
   select tipogas
   set filter to ingegr$xtpogas+"A"
   dbgotop()
endif
if empty(x)
   ayuda2("Codigo³Descripcion","STR(CODINT)+'³'+DESCRIP","STR(CODINT)","TIPOGAS",{{"Nombre:",2},{"Codigo:",1}})
   rta:= .f.
else
   rta:= tipogas->(cmpreturn(x,,1,.f.))
endif
say(tipogas->descrip,xr,xc+2)
if xtpo<>nil
   set filter to
   select (ca)
endif
return rta

Procedure OPGastos()
//emision de ordenes de pago de gastos varios
//esta opcion sirve para registrar las ordenes de pago a pagar por el cajero
//tambien sirve para pagar cheques devueltos
//y devolver cheques. (es decir, pagar con cheques devueltos)
//esta opcion no sirve para registrar la devolucion del cheque
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
local aParam:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   cFact:= space(15)
   nEfec:= 0
   nChProp:= 0
   nChTerc:= 0
   nDescuento:= 0
   opTotal:= 0
   aChProp:= {}
   aChTerc:= {}
   cCH:= space(10)
   xFirma:= space(20)
   xConc:= space(25)
   cCta:= "810       "
   xtipo:= 0
   nRecu(5,5,20,70)
   @ 6,6 Say "Firma:" get xfirma Picture "@!" valid !Empty(xfirma)
   @ 6,40 Say "Tipo:" get xTipo Picture "99999" valid {|| xx:= ayugastos(xTipo,"E"), xconc:= padr(tipogas->descrip,25),xx}
   @ 7,6 Say "Concepto:" get xconc Picture "@!" valid !Empty(xconc)
   @ 8,6 Say "N§ Compr.:" get cFact Picture "@!" valid !Empty(cFact)
   @ 8,40 Say "Total:" get opTotal   Picture "999999999.99" valid opTotal>0
   @ 9,6 Say "Chq.Prop:" get nCHProp Picture "999999999.99"  when {|| nChProp:= opTotal-(nEfec+nChTerc+nDescuento),.t.} valid nChProp>=0
   @ 9,40 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh,@cCta)
   @10,40 Say "  Cta:" get cCta Picture "@!" valid ayuBancos(@cCta) when nchprop>0 .and. !empty(cCh)
   @10,6 Say "Chq.Ter.:" get nCHTerc Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,opTotal-(nEfec+nChProp+nDescuento),@aChTerc) when {|| nChTerc:= opTotal-(nEfec+nChProp),.t.}
   @11,6 Say "Efectivo:" get nEfec   Picture "999999999.99" when {|| nEfec:= opTotal-(nChTerc+nChProp+nDescuento),.t.}
   @12,6 Say "Descuento:" get nDescuento Picture "999999999.99" when {|| nDescuento:= opTotal-(nChTerc+nChProp+nEfec),.t.} valid ndescuento>=0
   read
   if lastkey()==27
      exit
   endif
   if abs((nchprop+nEfec+nchTerc+nDescuento)-optotal)>0.001
      Error("En montos","verifique")
      Loop
   endif
   if nEfec<>0
      aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
   else
      aFP:= {}
   endif
   esmt:= Confirm("Es MonoTributo",{"No","Si"})==2
   if lastkey()==27
      loop
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      //grabo e imprimo la op de un gasto varios
      xid:= ActRecurso(45)
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      opago->codint:= 2 //orden de pago por gastos varios
      opago->tipogas:= xtipo
      opago->id:= xid
      opago->compr:= cFact
      opago->monotrib:= esmt
      opago->fecha:= myDate()
      opago->firma:= xfirma
      opago->detalle:= xconc
      if nEfec<>0
         opago->efectivo:= nEfec
         opago->pesos := aFP[3]
         opago->dolar := aFP[4]
         opago->bonos := aFP[5]
         opago->lecop := aFP[14]
         //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
      endif
      opago->chprop:= nchprop
      opago->chterc:= nChTerc
      opago->descuento:= nDescuento
      if nchprop>0
         if !empty(cCh)
            aChProp:= {}
            aAdd(aChProp,{cCh,cCta,nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
		      aParam:= {}
            aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,xfirma})
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := xfirma
		      aAdd(aParam,{"CTABAN",xid,xfirma,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := xfirma
            ctaban->ctabanc := aChProp[i,2]
            ctaban->fecemis := myDate()
            ctaban->fecacre := aChProp[i,4]
            ctaban->codmov  := "CHQ"
            ctaban->compid  := aChProp[i,1]
            ctaban->haber   := aChProp[i,3]
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
            //cambio a confirmacion de orden de pago
            //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
            //CtaBan->NroInt := nInterno
         end For
      endif
      if nchterc>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xpagoacta:= .f.
            xPAC:= 0
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
               xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
               xPAC:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
            endif
            cheq_ter->(nrlock())
            if xPAC <> 0
               //registrar el pago a cuenta
               chtpac->(ndbAppend())
               chtpac->nrocheque := cheq_ter->nrocheque
               chtpac->nroop     := xid
               chtpac->fecha     := myDate()
               chtpac->importe   := xPAC
               chtpac->pagosant  := cheq_ter->pagoacta
               cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
            endif
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= "300"
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
               endif
            endif
         endfor
      endif
      dbunlockall()
      dbcommitall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Paguese a:",xfirma
      ?
      ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
      ?
      ? "(Codigo Interno de Gasto:",str(xtipo,5),alltrim(tipogas->descrip)+")"
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,12,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,12,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,12,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,12,2)
      endif
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                 Subtotal:",str(nEfec+nchprop+nchterc+nDescuento,12,2)
      ? "               Descuentos:",str(nDescuento,12,2)
      ? "                    Total:",str(nEfec+nchprop+nchterc,12,2)
      ?
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            xpac:= 0
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
               ? "     Pago a Cuenta:",Str(xPAC,16,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
            endif
         end for
      endif
      if nchprop<>0
         ? "Detalle de Cheques Propios:"
         for i:= 1 to len(aChProp)
            ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
         endfor
      endif
      ?
      ? "     Tira N§",Str(opago->numtira,10)
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "           Rendido Por                 Firma y Sello del Cajero"
      eject
      EndPrn(1,.f.)
   endif
enddo
restore Screen From Scr
Return

Procedure OPFondoGar()
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
local aParam:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   cFact:= space(15)
   nEfec:= 0
   nChProp:= 0
   nChTerc:= 0
   opTotal:= 0
   aChProp:= {}
   aChTerc:= {}
   aFondoGar:= {}
   cCH:= space(10)
   xFirma:= space(20)
   xConc:= space(25)
   cCta:= "810       "
   xtipo:= 0
   nRecu(5,5,20,70)
   xtipo:= 70
   xconc:= "DEV.FONDO GARANTIA"
   //GRILLA DE CHEQUES
   @ 6,6 Say "Firma:" get xfirma Picture "@!" valid !Empty(xfirma)
   @ 7,6 Say "Fondo Gar.:" get opTotal Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@opTotal,0,@aFondoGar,3)
   @ 9,6 Say "Chq.Prop:" get nCHProp   Picture "999999999.99"  when {|| nChProp:= opTotal-(nEfec+nChTerc),.t.} valid nChProp>=0
   @ 9,40 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh,@cCta)
   @10,40 Say "  Cta:" get cCta Picture "@!" valid ayuBancos(@cCta) when nchprop>0 .and. !empty(cCh)
   @10,6 Say "Chq.Ter.:" get nCHTerc   Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,opTotal-(nEfec+nChProp),@aChTerc) when {|| nChTerc:= opTotal-(nEfec+nChProp),.t.}
   @11,6 Say "Efectivo:" get nEfec     Picture "999999999.99" when {|| nEfec:= opTotal-(nChTerc+nChProp),.t.}
   read
   if lastkey()==27
      exit
   endif
   if abs((nchprop+nEfec+nchTerc)-optotal)>0.001
      Error("En montos","verifique")
      Loop
   endif
   if nEfec<>0
      aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
   else
      aFP:= {}
   endif
   esmt:= .F.
   if lastkey()==27
      loop
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      //grabo e imprimo la op de un gasto varios
      xid:= ActRecurso(45)
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      opago->codint:= 2 //orden de pago por fondos de garantia
      opago->tipogas:= xtipo
      opago->id:= xid
      opago->compr:= cFact
      opago->monotrib:= esmt
      opago->fecha:= myDate()
      opago->firma:= xfirma
      opago->detalle:= xconc
      if nEfec<>0
         opago->efectivo:= nEfec
         opago->pesos := aFP[3]
         opago->dolar := aFP[4]
         opago->bonos := aFP[5]
         opago->lecop := aFP[14]
         //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
      endif
      opago->chprop:= nchprop
      opago->chterc:= nChTerc

      for i:= 1 to len(aFondoGar)
         if !empty(aFondoGar[i,3])
            ximpo:= aFondoGar[i,9]
            cheq_Ter->(dbGoto(aFondoGar[i,3]))
            cheq_ter->(nrlock())
            cheq_ter->dev_fg:= ximpo
            cheq_ter->opfg:= xid
            dev_fg->(ndbAppend())
            dev_fg->op:= xid
            dev_fg->fecha:= myDate()
            dev_fg->nrocheque:= cheq_ter->nrocheque
            dev_fg->importe:= ximpo
         endif
      endfor

      if nchprop>0
         if !empty(cCh)
            aChProp:= {}
            aAdd(aChProp,{cCh,cCta,nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
	    aParam:= {}
            aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,xfirma})
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := xfirma
	         aAdd(aParam,{"CTABAN",xid,xfirma,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := xfirma
            ctaban->ctabanc := aChProp[i,2]
            ctaban->fecemis := myDate()
            ctaban->fecacre := aChProp[i,4]
            ctaban->codmov  := "CHQ"
            ctaban->compid  := aChProp[i,1]
            ctaban->haber   := aChProp[i,3]
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
            //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
            //CtaBan->NroInt := nInterno
            //cambio a confirmacion de orden de pago
         end For
      endif
      if nchterc>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            xpagoacta:= .f.
            xPAC:= 0
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
               xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
               xPAC:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
            endif
            cheq_ter->(nrlock())
            if xPAC <> 0
               //registrar el pago a cuenta
               chtpac->(ndbAppend())
               chtpac->nrocheque := cheq_ter->nrocheque
               chtpac->nroop     := xid
               chtpac->fecha     := myDate()
               chtpac->importe   := xPAC
               chtpac->pagosant  := cheq_ter->pagoacta
               cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
            endif
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= "300"
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
               endif
            endif
         endfor
      endif
      dbunlockall()
      dbcommitall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Paguese a:",xfirma
      ?
      ? "En concepto de",xconc
      ?
      ? "Detalle de Fondos de Garantias:"
      for i:= 1 to len(aFondoGar)
         if !empty(aFondoGar[i,3])
            ximpo:= aFondoGar[i,9]
            ? "     N§",cheq_ter->nrocheque,"$"+str(ximpo,12,2)
         endif
      endfor
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,12,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,12,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,12,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,12,2)
      endif
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                    Total:",str(nEfec+nchprop+nchterc,12,2)
      ?
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            xpac:= 0
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
               ? "     Pago a Cuenta:",Str(xPAC,16,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
            endif
         end for
      endif
      if nchprop<>0
         ? "Detalle de Cheques Propios:"
         for i:= 1 to len(aChProp)
            ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
         endfor
      endif
      ?
      ? "     Tira N§",Str(opago->numtira,10)
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "           Rendido Por                 Firma y Sello del Cajero"
      eject
      EndPrn(1,.f.)
   endif
enddo
restore Screen From Scr
Return
Function AyuCasa(nCasa)
Return casa->(cmpreturn(nCasa,,1,.f.))

Procedure Alquiler()
local scr:= saveScreen()
local cCh:= space(10)
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif
while .t.
   nCasa:= 1
   cConc:= Space(25)
   nMonto:= Casa->monto
   nEfec:= 0
   nValores:= 0
   aCtrl:= {}
   nCliente:= 0
   nCli2:= 0
   cCh:= space(10)
   cBco:= space(3)
   nImporte:= 0
   dVto:= myDate()
   cNota:= space(30)
   nRecu(5,5,20,70,"RECIBO DE ALQUILER")
   @ 8,6 Say "    Casa:" Get nCasa    Picture "999" Valid AyuCasa(@nCasa)
   @ 9,6 Say "Concepto:" Get cConc    Picture "@!" valid !empty(cConc)
   @10,6 Say "   Monto:" Get nMonto   Picture "9999999.99" Valid nMonto > 0
   @12,6 Say "Efectivo:" Get nEfec    Picture "9999999.99"
   @13,6 Say " Valores:" Get nValores Picture "9999999.99" Valid Round(nValores+nEfec,2)==Round(nMonto,2) When {|| nValores:= nMonto-nEfec,.t.}
   Read
   if lastkey()==27
      exit
   endif
   nCliente:= Casa->Cli
   if nValores>0
      nImporte:= nValores
      @15,6 Say " Librador:" Get nCli2    Picture "99999999" Valid FAyuCliCarga(@nCli2,"LIBRADOR")
      @16,6 Say "N§ Cheque:" Get cCh Picture "@!" valid !cheq_ter->(cmpreturn(cCh,,2,.f.))
      @17,6 Say "    Banco:" Get cBco Picture "@!" valid ayubco(cBco)
      @18,6 Say "  Importe:" Get nImporte Picture "9999999.99" when .f.
      @19,6 Say "  Vencim.:" Get dVto Valid !Empty(dVto)
      read
      if lastkey()==27
         Loop
      endif
   EndIf
   if confirm("Confirma datos",{"Si","No"})==1
      //imprimo recibo
      xxRec:= ActRecurso(42)
      StartPrint(pLaser,1)
      cInq:= AllTrim(casa->inquilino)
      cNombre:= fcli->(cmpreturn(nCliente,{|| nombre},1,.f.))
      cLib:= fcli->(cmpreturn(nCli2,{|| nombre},1,.f.))
      p1:= ""
      p2:= ""
      p3:= ""
      getnumlet(nMonto,2,60,77,77,"*",@p1,@p2,@p3,"")
      For ii:= 1 to 2
         ?
         ? nExpande(empresa),"                                    Recibo:",strzero(xxRec,6)
         ? "Cordoba,",strfec
         if ii==1
            ?? "        ORIGINAL"
         else
            ?? "        DUPLICADO"
         endif
         ?
         ? "RECIBI DE",cInq,"  ("+alltrim(str(nCliente,8))+")"
         ? "LA SUMA DE PESOS:",p1
         if !empty(p2)
            ? p2
         endif
         if !empty(p3)
            ? p3
         endif
         ? "PARA SER APLICADO A ALQUILER DE INMUEBLE:",ALLTRIM(CASA->DIRECCION)
         ? "DETALLE:",cConc
         ?
         ? "FORMA DE PAGO:"
         IF nEfec>0
            ? "EN EFECTIVO:",Str(nEfec,10,2)
         endif
         if nValores>0
            ? "CON VALORES QUE SE DETALLAN:"
            ? "----------------------------"
            ? "  BCO:",cBco,bancos->(cmpreturn(cBco,{|| denombanco},1,.f.)),"CH:",cCh,"VTO:",dVto,"$"+AllTrim(Str(nImporte,10,2))+".-"
            ? "  LIBRADOR:",str(nCli2,8),cLib
            ? "QUE UNA VEZ HECHO EFECTIVO SE ACREDITARAN A SU DEUDA ORIGINADA POR ALQUILER"
            ? "DE INMUEBLE",ALLTRIM(CASA->DIRECCION)
         endif
         ?
         ?
         ?
         if ii==1
            ? "                                               ------------------"
            ? "                                                  Por",empresa
         else
            ? "                                               ------------------"
            ? "                                                  Por Cliente"
         endif
         eject
      endfor
      EndPrint()
      movcaja->(ndbAppend())
      movcaja->ID         := xxREC
      movcaja->CAJA       := __caja
      movcaja->TIPOGAS    := 345 //CUENTA DE ALQUILERES
      movcaja->FECHA      := myDate()
      movcaja->HORA       := time()
      movcaja->INGEGR     := "I"
      movcaja->NROCOMP    := StrZero(xxRec,6)
      movcaja->DESCRIP    := "Det. "+AllTrim(cConc)+"/"+AllTrim(cInq)+" ALQ.INM. "+AllTrim(casa->direccion)
      movcaja->MONTO      := nEfec
      movcaja->VALORES    := nValores
      If nValores>0
         cheq_ter->(ndbAppend())
         cheq_ter->CLIENTE:= nCliente
         cheq_ter->CLI2:= nCli2
         cheq_ter->NRORECIBO:= StrZero(xxRec,6)
         cheq_ter->FECHACARGA:= myDate()
         cheq_ter->NROCHEQUE:= cCh
         cheq_ter->CODBANCO:= cBco
         cheq_ter->VTOCHEQUE:= dVto
         cheq_ter->COND_CHEQ:= "1"
         cheq_ter->IMPORTE_CH:= nImporte
         cheq_ter->COMENTARIO:= "Det. "+AllTrim(cConc)+"/"+AllTrim(cInq)+" ALQ.INM. "+AllTrim(casa->direccion)
      endif
   endif
enddo
fcli->(nuse())
restore Screen From Scr
Return

Procedure ChCambEst()
//carga un cheque.
local scr:= saveScreen()
local cCh:= space(10)
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif
while .t.
   cCh:= space(10)
   nRecu(5,5,20,70,"CHEQUES DE MOST. X CHQ.TERC.")
   @ 8,6 Say "N§ Cheque:" Get cCh Picture "@!" valid cheq_ter->(cmpreturn(cCh,,2,.f.)) .and. !empty(cCh) .and. ((cheq_ter->NRODEOP==1 .and. empty(cheq_ter->egreso_che)) .or. (cheq_ter->NRODEOP==2 .and. !empty(cheq_ter->egreso_che)))
   read
   if lastkey()==27
      exit
   endif
   @ 9,6 Say "  Cliente: "+chCli()
   @10,6 Say " Librador: "+chLib()
   @11,6 Say "  Vencim.: "+dtoc(cheq_ter->vtocheque)
   @12,6 Say "  Importe: "+str(cheq_ter->importe_ch)
   if confirm("Confirma Cambio de Estado",{"Si","No"})==1
      do case
      case cheq_ter->nrodeop==1
         cheq_ter->(nRLock())
         cheq_ter->NRODEOP := 2
         cheq_ter->FECCAMB := myDate()
         xInterno:= ActRecurso(47)
         xNota:= "CH:"+cheq_ter->nrocheque+" Pend. x "+AllTrim(cheq_ter->COMENTARIO)
         //xActuCaja(29,myDate(),0,cheq_ter->importe_ch,xnota,,,.F.,,cheq_ter->vtocheque,xInterno)
         //xActuCaja(893,myDate(),cheq_ter->importe_ch,0,xnota,,,.F.,,cheq_ter->vtocheque,xInterno)
         cheq_ter->INTCAMB := xInterno
	 aParam:= {}
	 aAdd(aParam,{"PARAMETROS",mydate(),cheq_ter->importe_ch,xnota,cheq_ter->vtocheque,xinterno})
         qpr("CHMOSTCHTER",aParam)
         dbunlockall()
         dbCommitall()
      case cheq_ter->nrodeop==2
         cheq_ter->(nRLock())
         cheq_ter->NRODEOP := 3
         cheq_ter->FECAPLIC:= myDate()
         xInterno:= ActRecurso(47)
         xNota:= "CH:"+cheq_ter->nrocheque+" Aplicado a "+AllTrim(cheq_ter->COMENTARIO)
         //xActuCaja(893,myDate(),0,cheq_ter->importe_ch,xnota,,,.F.,,cheq_ter->vtocheque,xInterno)
         cheq_ter->INTAPLIC:= xInterno
	 aParam:= {}
	 aAdd(aParam,{"PARAMETROS",mydate(),cheq_ter->importe_ch,xnota,cheq_ter->vtocheque,xinterno})
         qpr("CHMOSTAPLIC",aParam)
         dbunlockall()
         dbCommitall()
      endcase
   endif
enddo
fcli->(nuse())
restore Screen From Scr
Return

Procedure IngCh()
//carga un cheque.
local scr:= saveScreen()
local cCh:= space(10)
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif
while .t.
   aCtrl:= {}
   nCliente:= 0
   nCli2:= 0
   cCh:= space(10)
   cBco:= space(3)
   nImporte:= 0
   dVto:= myDate()
   cNota:= space(30)
   nRecu(5,5,20,70,"CARGA DE CHEQUES")
   @ 8,6 Say "  Cliente:" Get nCliente Picture "99999999" Valid FAyuCliCarga(@nCliente,"CLIENTE")
   @ 9,6 Say " Librador:" Get nCli2    Picture "99999999" Valid FAyuCliCarga(@nCli2,"LIBRADOR")
   @10,6 Say "N§ Cheque:" Get cCh Picture "@!" valid !cheq_ter->(cmpreturn(cCh,,2,.f.)) .and. !empty(cCh)
   @11,6 Say "    Banco:" Get cBco Picture "@!" valid ayubco(cBco)
   @12,6 Say "  Importe:" Get nImporte Picture "9999999.99"
   @13,6 Say "  Vencim.:" Get dVto Valid !Empty(dVto)
   @14,6 Say "Aplicar a:" Get cNota Picture "@!" Valid !empty(cNota)
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      //imprimo recibo
      xxRec:= ActRecurso(48)
      StartPrint(pLaser,1)
      cNombre:= fcli->(cmpreturn(nCliente,{|| nombre},1,.f.))
      cLib:= fcli->(cmpreturn(nCli2,{|| nombre},1,.f.))
      p1:= ""
      p2:= ""
      p3:= ""
      getnumlet(nImporte,2,60,77,77,"*",@p1,@p2,@p3,"")
      For ii:= 1 to 2
         ?
         ? nExpande(empresa),"                                    Recibo:",strzero(xxRec,6)
         ? "Cordoba,",strfec
         if ii==1
            ?? "        ORIGINAL"
         else
            ?? "        DUPLICADO"
         endif
         ?
         ? "RECIBI DE",cNombre,"  ("+alltrim(str(nCliente,8))+")"
         ? "LA SUMA DE PESOS:",p1
         if !empty(p2)
            ? p2
         endif
         if !empty(p3)
            ? p3
         endif
         ? "CON VALORES QUE SE DETALLAN:"
         ? "----------------------------"
         ? "  BCO:",cBco,bancos->(cmpreturn(cBco,{|| denombanco},1,.f.)),"CH:",cCh,"VTO:",dVto,"$"+AllTrim(Str(nImporte,10,2))+".-"
         ? "  LIBRADOR:",str(nCli2,8),cLib
         ? "QUE UNA VEZ HECHO EFECTIVO SE ACREDITARAN A SU DEUDA ORIGINADA POR OPERACION"
         ? cNota,".-"
         ? "DEJANDO CONSTANCIA QUE LA RECEPCION DE LOS VALORES NO SIGNIFICA QUITA, ESPERA"
         ? "NI NOVACION DE LAS OBLIGACIONES DE LA DEUDORA, NI SUSPENDE ACCIONES JUDICIA-"
         ? "LES, IMPUTANDO LO PRIMERO A GASTOS JUDICIALES, Y POR ULTIMO A REMANENTE DE LA"
         ? "DEUDA CAPITAL."
         ?
         ?
         ?
         if ii==1
            ? "                                               ------------------"
            ? "                                                  Por",empresa
         else
            ? "                                               ------------------"
            ? "                                                  Por Cliente"
            ?
            ? "Egreso del Cheque:"
            ?
            ? "       Fecha: ___/___/_____"
            ?
            ? "    Cuenta de Egreso: _____________________"
            ?
            ? "    Boleta de Deposito: ___________________"
            ?
            ? "    Cheque devuelto: ___/___/_____      Motivo: ___________"
            ?
            ? "                                        Gastos: ___________"
            ?
            ? "    Cheque recuperado: ___/___/_____    Obs: ______________"
            ?
            ? "    Cheques Acreditado: ___/___/_____   Obs: ______________"
            ?
            ? "    Observaciones: ________________________________________"
            ?
            ? "    _______________________________________________________"
            ?
            ? "    _______________________________________________________"
         endif
         eject
      endfor
      EndPrint()
      cheq_ter->(ndbAppend())
      cheq_ter->CLIENTE:= nCliente
      cheq_ter->CLI2:= nCli2
      cheq_ter->NRORECIBO:= StrZero(xxRec,6)
      cheq_ter->NRODEOP:= 1
      cheq_ter->FECHACARGA:= myDate()
      cheq_ter->NROCHEQUE:= cCh
      cheq_ter->CODBANCO:= cBco
      cheq_ter->VTOCHEQUE:= dVto
      cheq_ter->COND_CHEQ:= "1"
      cheq_ter->IMPORTE_CH:=nImporte
      cheq_ter->COMENTARIO:= cNota
   endif
enddo
fcli->(nuse())
restore Screen From Scr
Return

function ayubco(codbanco)
if empty(codbanco)
   Ayuda2("CODIGO  NOMBRE             ","CODBANCO+'³'+DENOMBANCO","CODBANCO","BANCOS",{{"Nombre:",2},{"Codigo:",1}})
   return .f.
else
   return bancos->(cmpreturn(codbanco,,1,.f.))
endif

Function FAyuCliCarga(x,TITU,Fila,Columna,Modo)
local rta:= FAyuCli(@x)
local xr:= row(),xc:= col()
if !rta
   rta:= FCarga_cli(@X,TITU)
endif
if rta
   if !empty(fcli->obsche)
      Clear TypeAhead
      Error("Atencion:",alltrim(fcli->obsche))
   endif
   if buscaemp(fcli->nombre,fcli->codigo)
      Error("Atencion cliente con problemas",alltrim(empresas->nombre),alltrim(empresas->obs))
   endif
endif
say(fcli->nombre,xr,xc+2)
setpos(xr,xc)
Return rta

Function FAyuCli(x)
local rta
local ca:= select()
if Empty(x)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"fcli",{{"NOMBRE:",2},{"DNI...:",1}})
      x:= fcli->CODIGO
      return .t.
   else
      return .f.
   endif
else
   rta:= fcli->(cmpReturn(x,,1,.f.))
   if !rta
	if x>100000
	    select fcli
	    locate for dni==x
	    rta:= found()
	    if rta
    		x:= fcli->CODIGO
	    endif
	    select (ca)
	endif
   endif
endif
return rta

************************
Function FCarga_Cli(x,titu)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dBarrio:= 0
Local dDomicilio:= SPACE(20)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dLocalidad:= Space(20)
Local dEmpleo:= 0
Local dTipoDoc:= 3
Local dSexo:= " "
if !empty(x)
   if fcli->(cmpReturn(X,,1,.f.)) .and. x<>999
      Return FModi_cli(@x,TITU)
   endif
else
   Return .f.
endif
nRecu(10,10,20,70)
@ 10,12 Say Titu color nGetColor(6)
@ 11,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@ 12,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
Read
if (LastKey()!=27 .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1)
   if x==999
      numauto->(nrlock())
      x:= numauto->numero+1
      numauto->numero++
      numauto->(ndbunlock())
   endif
   fcli->(ndbAppend())
   replace fcli->codigo     with X
   replace fcli->nombre     with dNombre
   fCli->(ndbunlock())
   fcli->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta


************************
Function FModi_Cli(x,TITU)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dBarrio:= 0
Local dDomicilio:= SPACE(20)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dLocalidad:= Space(20)
Local dTipoDoc:= 0
Local dSexo:= " "
if empty(x)
   Return .f.
endif
if !fcli->(cmpReturn(X,,1,.f.))
   Return .f.
endif
dNombre:= fcli->nombre
dBarrio:= fcli->barrio
dDomicilio:= fcli->domicilio
dCodPost:= fcli->codpost
dTelefono:= fcli->Telefono
dLocalidad:= fcli->Localidad
dEmpleo:= fcli->EmpreCod
dSexo:= fcli->SEXO
dTipoDoc:= fcli->TIPODOC
nRecu(10,10,20,70)
@ 10,12 Say Titu color nGetColor(6)
@ 11,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@ 12,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
Read
if LastKey()!=27 .and. Confirm("CONFIRMA DATOS?",{"SI","NO"})==1
   fcli->(nRlock())
   replace fcli->codigo     with X
   replace fcli->nombre     with dNombre
   fcli->(ndbunlock())
   fcli->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

Function buscaemp(e,x)
//retorna si una empresa esta con problemas o no
local xpos
local rta
if !empty(e)
   xpos:= aScan(aCtrl,{|z| z[1]==x })
   if xpos==0
      if empresas->(cmpreturn(e,,2,.f.))
         rta:= !Empty(empresas->obs)
      else
         //empresa no encontrada
         //filtar mostrar similares
         rta:= filtroemp(e)
      endif
      aAdd(aCtrl,{x,empresas->(recno()),rta})
      return rta
   else
      empresas->(dbGoto(aCtrl[xpos,2]))
      return aCtrl[xpos,3]
   endif
endif
return .f.

Function filtroemp(e)
local aW:= {}
local xe:= alltrim(e)
local xx:= ""
local xp
local xcount
local ca:= select()
local rta

mendesde("controlando empresas con problemas")

while !empty(xe)
   xp:= at(" ",xe)
   if xp==0
      xx:= xe
      xe:= ""
   else
      xx:= left(xe,xp-1)
      xe:= alltrim(substr(xe,xp+1))
   endif
   aAdd(aw,xx)
enddo

Select empresas

Set Filter To  !empty(obs) .and. matchemp(aw)>70

count to xcount

go top

if xcount == 0
   rta:= .f.
else
   if xcount == 1
      rta:= .t.
   else
      if ayuda2("EMPRESA OBS","NOMBRE+'³'+OBS",,"EMPRESAS",{{"Nombre:",2},{"Codigo:",1}})
         rta:= .t.
      else
         rta:= .f.
      endif
   endif
endif

set filter to
menhasta()
select (ca)
return rta

Function matchemp(aw)
local rta:= 0
For i:= 1 to len(aw)
   if aw[i]$nombre
      rta++
   endif
EndFor
Return 100/len(aw)*rta


Procedure chDev()
//carga un cheque devuelto.
local scr:= saveScreen()
local cCh:= space(10)
local nGasto:= 0
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local aParam:= {}
if !n_Login()
   Return
endif
if !Autorizado({"EXTRASUP","AUDITOR"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif
while .t.
   nRecu(5,5,20,70,"CHEQUE DEVUELTO/CON PROBLEMAS")
   @ 8,6 Say "N§ Cheque:" Get cCh Picture "@!" valid cheq_ter->(cmpreturn(cCh,,2,.f.)) .and. !cheq_ter->dev_che
   read
   if lastkey()==27
      exit
   endif

   if left(alltrim(cheq_ter->depos_cta),1)=="8"
      //fue depositado en el banco
      //ver que no este conciliado el movimiento
      aParam:= {}
      
      aAdd(aParam,{"CUENTA",cheq_ter->depos_cta})
      aAdd(aParam,{"EGRESO",cheq_ter->egreso_che})
      aAdd(aParam,{"IMPORTE",cheq_ter->importe_ch})
      aAdd(aParam,{"NROOP",cheq_ter->nro_op})
      aAdd(aParam,{"CHEQUE",cheq_ter->nrocheque})
      
      xid:= qpr("SICONCILIA",aParam)
      //esperar la respuesta.
      mendesde("aguarde hasta recibir respuesta del servidor",time())
      while !file("rta/"+strzero(xid,8)+".txt.rta")
      enddo
      menhasta()
      aRta:= leerrta("rta/"+strzero(xid,8)+".txt.rta")
      
      registrado:= respuesta(aRta,"REGISTRADO")[2]
      if registrado=="N"
         error("deposito no encontrado, en mayor de banco")
      endif
      concilia:= respuesta(aRta,"CONCILIA")[2]
      if concilia=="S"
         error("deposito ya conciliado en el banco")
      endif
   endif   

   @10,6 Say "Fecha de Egreso.: "+dtoc(cheq_ter->egreso_che)
   @11,6 Say "Cuenta de Egreso: "+cheq_ter->depos_cta
   @12,6 Say "Importe.........: "+str(cheq_Ter->importe_ch)
   if alltrim(cheq_ter->depos_cta)=="300" .or. alltrim(cheq_ter->depos_cta)=="400" .or. alltrim(cheq_ter->depos_cta)=="EFE" .or. alltrim(cheq_ter->depos_cta)=="BONOS"
      @ 9,6 Say "Gasto....:" Get nGasto Picture "999999999.99" valid nGasto>=0 when alltrim(cheq_ter->depos_cta)=="300" .or. alltrim(cheq_ter->depos_cta)=="400" .or. alltrim(cheq_ter->depos_cta)=="EFE" .OR. alltrim(cheq_ter->depos_cta)=="BONOS"
      read
      if lastkey()==27
         exit
      endif
      cChP:= Space(10)
      nEfec:= 0
      nChProp:= 0
      nChTerc:= 0
      opTotal:= 0
      aChProp:= {}
      aChTerc:= {}
      xTotal:= cheq_Ter->importe_ch+nGasto
      @14,6 Say "Chq.Prop:" get nCHProp Picture "999999999.99"  when {|| nChProp:= xTotal-(nEfec+nChTerc),.t.} valid nChProp>=0
      @14,30 Say "N§ Ch:" get cChP Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cchp)
      @15,6 Say "Chq.Ter.:" get nCHTerc Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,xTotal-(nEfec+nChProp),@aChTerc) when {|| nChTerc:= xTotal-(nEfec+nChProp),.t.}
      @16,6 Say "Efectivo:" get nEfec   Picture "999999999.99" when {|| nEfec:= xTotal-(nChTerc+nChProp),.t.}
      read
      if lastkey()==27
         exit 
      endif
      if abs((nchprop+nEfec+nchTerc)-xTotal)>0.001
         Error("En montos","verifique")
         Loop
      endif
      if nEfec<>0
         aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
         if empty(aFP)
            Loop
         endif
      else
         aFP:= {}
      endif
   endif
   if select("FCLI")==0
      FACIL:= "/datos/sistema/facil/"
      nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   endif
   cheq_ter->(cmpreturn(cCh,,2,.f.))   
   xobs1:= ""
   xobs2:= ""
   xr:= .f.
   if cheq_Ter->cliente<>0
      fcli->(dbSeek(cheq_Ter->cliente,.f.))
      xobs1:= fcli->obsche
      @ 18,6 Say "CLIENTE.: "+PadR(AllTrim(fCli->NOMBRE)+if(empty(fcli->obsche),""," /"+alltrim(xobs1)),50)
      @ 18,17+len(alltrim(fcli->nombre)) Get xobs1 Picture "@S15@!"
      xr:= .t.
   endif
   if cheq_Ter->(cli2<>0 .and. cli2<>cliente)
      fcli->(dbSeek(cheq_Ter->cli2,.f.))
      xobs2:= fcli->obsche
      @ 19,6 Say "LIBRADOR: "+PadR(AllTrim(fCli->NOMBRE)+if(empty(fcli->obsche),""," /"+alltrim(fcli->obsche)),50)
      @ 19,17+len(alltrim(fcli->nombre)) Get xobs2 Picture "@S15@!"
      xr:= .t.
   endif
   if xr
      read
      if lastkey()==27
         loop
      endif
   endif
   
   if empty(cheq_ter->depos_cta) .and. empty(cheq_Ter->egreso_che)
      xmodo:= 1
      xok:= confirm("Registra Cambios?",{"Si","No"})==1
   else
      xok:= confirm("Confirma Devolucion de cheque?",{"Si","No"})==1
      xmodo:= 2
   endif
   if xok
      cheq_ter->(nrlock())
      xregcheq:= cheq_ter->(recno())
      if xmodo==2
         cheq_ter->dev_fecin := myDate()
         cheq_Ter->dev_che := .T.
      else
         cheq_ter->sinfondos := myDate()
         cheq_ter->dev_fecin := myDate()
         cheq_Ter->dev_che := .T.
      endif
      if xr
         if cheq_Ter->cliente<>0
            fcli->(dbSeek(cheq_Ter->cliente,.f.))
            fcli->(nrlock())
            fcli->obsche:= xobs1
         endif
         if cheq_Ter->(cli2<>0 .and. cli2<>cliente)
            fcli->(dbSeek(cheq_Ter->cli2,.f.))
            fcli->(nrlock())
            fcli->obsche:= xobs2
         endif
      endif
      //opciones
      do case
      case empty(cheq_ter->depos_cta) .and. empty(cheq_Ter->egreso_che)
         //cheque que nunca egreso
      case alltrim(cheq_ter->depos_cta)=="EFE" .or. alltrim(cheq_ter->depos_cta)=="BONOS" .or. empty(cheq_ter->depos_cta)
         //se cobro en efectivo
         //genera un egreso de caja que contrapone con el ingreso
         //y habilita el cheque para ser cobrado a quien nos lo dio
         //registrar el egreso en la caja del dia
         if cheq_ter->nrodeop<>1
            //se canjeo el cheque por efectivo y el mismo vino devuelta
            //se emite una orden de pago por el efectivo que se le paga a quien
            //nos lo canjeo.
            //y habilito al cheque para ser cobrado a quien nos lo dio
            xfirma:= "PROVEEDORES VARIOS."
            xid:= ActRecurso(45)
            opago->(ndbAppend())
            opago->supervisor:= n_userid()
            opago->codint:= 3 //orden de pago por gastos de devol. cheque
            opago->id:= xid
            opago->compr:= "CH."+cCh
            opago->fecha:= myDate()
            opago->firma:= xfirma
            opago->detalle:= "DEV.CH."+cCh
            if nEfec<>0
               opago->efectivo:= nEfec
               opago->pesos := aFP[3]
               opago->dolar := aFP[4]
               opago->bonos := aFP[5]
               opago->lecop := aFP[14]
               //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
            endif
            opago->recgas:= 0 //nGasto
            opago->chprop:= nchprop
            opago->chterc:= nChTerc
            if nchprop>0
               if !empty(cChP)
                  aChProp:= {}
                  aAdd(aChProp,{cChP,"810       ",nchprop,myDate()})
               endif
               //grabo cheques propios
               for i:= 1 to len(aChProp)
	          aParam:= {}
                  aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,xfirma})
                  mae_bank->(ndbAppend())
                  mae_bank->NROCTABAN       := aChProp[i,2]
                  mae_bank->NROCHEQUE       := aChProp[i,1]
                  mae_bank->VTOCHEQUE       := aChProp[i,4]
                  mae_bank->FECEMISION      := myDate()
                  mae_bank->IMPORTECHE      := aChProp[i,3]
                  mae_bank->NROOP           := xid
                  mae_bank->FIRMA           := xfirma
   	            aAdd(aParam,{"CTABAN",xid,xfirma,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
                  ctaban->(ndbAppend())
                  ctaban->nroop   := xid
                  ctaban->detalle := xfirma
                  ctaban->ctabanc := aChProp[i,2]
                  ctaban->fecemis := myDate()
                  ctaban->fecacre := aChProp[i,4]
                  ctaban->codmov  := "CHQ"
                  ctaban->compid  := aChProp[i,1]
                  ctaban->haber   := aChProp[i,3]
                  xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
                  //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
                  //CtaBan->NroInt := nInterno
                  //cambio a confirmacion de orden de pago
               end For
            endif
            if nchterc>0
               //grabo salida cheques terc
               for i:= 1 to len(aChTerc)
                  cheq_Ter->(dbGoto(aChTerc[i,3]))
                  xpagoacta:= .f.
                  xPAC:= 0
                  if abs(aChTerc[i,2]-aChTerc[i,8])<=0.01
		               aChTerc[i,8]:= 0
		            endif
                  if aChTerc[i,8]<>0
                     ximpo:= round(aChTerc[i,8],2)
                     xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
                     xPAC:= round(aChTerc[i,8],2)
                  else
                     xImpo:= round(aChTerc[i,2],2)
                     if cheq_Ter->pagoacta<>0
                        xpac:= xImpo
                     endif
                  endif
                  cheq_ter->(nrlock())
                  if xPAC <> 0
                     //registrar el pago a cuenta
                     chtpac->(ndbAppend())
                     chtpac->nrocheque := cheq_ter->nrocheque
                     chtpac->nroop     := xid
                     chtpac->fecha     := myDate()
                     chtpac->importe   := xPAC
                     chtpac->pagosant  := cheq_ter->pagoacta
                     cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
                  endif
                  cheq_Ter->(dbGoto(aChTerc[i,3]))
                  cheq_ter->(nrlock())
                  if cheq_ter->dev_che
                     if !xpagoacta
                        cheq_ter->dev_fecout:= myDate()
                        cheq_Ter->dev_nroop:= xid
                     endif
                  else
                     if !xpagoacta
                        cheq_ter->depos_cta:= "400"
                        cheq_Ter->egreso_che:= myDate()
                        cheq_ter->nro_op:= xid
                     endif
                  endif
               endfor
            endif
            dbunlockall()
            dbcommitall()
            StartPrn(.f.,1)
            ? nExpande(empresa)
            ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
            ? nNegrita("                                      Fecha "+dtoc(myDate()))
            ?
            ? "Paguese a:",xfirma
            ?
            ? "En concepto de pago de Ch.Devuelto:",alltrim(cCh),"y gastos varios."
            ?
            ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
            if !empty(opago->pesos)
               ? "                         -> En Pesos:",str(opago->pesos,12,2)
            endif
            if !empty(opago->dolar)
               ? "                         -> En Dolar:",str(opago->dolar,12,2)
            endif
            if !empty(opago->bonos)
               ? "                         -> En LECOR:",str(opago->bonos,12,2)
            endif
            if !empty(opago->lecop)
               ? "                         -> En LECOP:",str(opago->lecop,12,2)
            endif
            ? "          Cheques Propios:",str(nchprop,12,2)
            ? "      Cheques de Terceros:",str(nchterc,12,2)
            ? "                    Total:",str(nEfec+nchprop+nchterc,12,2)
            ?
            if nchterc<>0
               ? "Detalle de Cheques de Terceros:"
               for i:= 1 to len(aChTerc)
                  cheq_Ter->(dbGoto(aChTerc[i,3]))
                  xPagoaCta:= .f.
                  if aChTerc[i,8]<>0
                     ximpo:= aChTerc[i,8]
                  else
                     xImpo:= aChTerc[i,2]
                  endif
                  xpac:= 0
                  if cheq_Ter->pagoacta<>0
                     xpac:= xImpo
                  endif
                  ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
                  if cheq_ter->dev_che
                     ?? " (Cheque Devuelto)"
                  endif
                  if xPAC<>0
                     ? "                     Pago a cuenta"
                     ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
                     ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
                     ? "     Pago a Cuenta:",Str(xPAC,16,2)
                     ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
                  endif
               endfor
            endif
            if nchprop<>0
               ? "Detalle de Cheques Propios:"
               for i:= 1 to len(aChProp)
                  ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
               endfor
            endif
            ?
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,cheq_Ter->importe_ch,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            ? "Gastos:",Str(nGasto,16,2)
            ?
            ? "     Tira N§",Str(opago->numtira,10)
            ?
            ?
            ?
            ? "      ---------------------        ------------------------------"
            ? "         Autorizado Por                   Recibi Conforme"
            ? "       ",n_whoami()
            ?
	    ?
            ? "      ---------------------        ------------------------------"
            ? "           Rendido Por                 Firma y Sello del Cajero"
            eject
            EndPrn(1,.f.)
         endif
      case alltrim(cheq_ter->depos_cta)=="300" .or. alltrim(cheq_ter->depos_cta)=="400"
         //se pago a proveedores (op gastos)
         //habilita el cheque para ser cobrado a quien nos lo dio
         //emitir orden de pago al proveedor
         if !empty(cheq_ter->nro_op) .and. opago->(cmpreturn(cheq_ter->nro_op,,1,.f.))
            xfirma:= opago->firma
         else
            xfirma:= "PROVEEDORES VARIOS."
         endif
         xid:= ActRecurso(45)
         opago->(ndbAppend())
         opago->supervisor:= n_userid()
         opago->codint:= 3 //orden de pago por gastos de devol. cheque
         opago->id:= xid
         opago->compr:= "CH."+cCh
         opago->fecha:= myDate()
         opago->firma:= xfirma
         opago->detalle:= "DEV.CH."+cCh
         if nEfec<>0
            opago->efectivo:= nEfec
            opago->pesos := aFP[3]
            opago->dolar := aFP[4]
            opago->bonos := aFP[5]
            opago->lecop := aFP[14]
            //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
         endif
         opago->recgas:= 0 //nGasto
         opago->chprop:= nchprop
         opago->chterc:= nChTerc
         if nchprop>0
            if !empty(cChP)
               aChProp:= {}
               aAdd(aChProp,{cChP,"810       ",nchprop,myDate()})
            endif
            //grabo cheques propios
            for i:= 1 to len(aChProp)
	       aParam:= {}
               aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,xfirma})
               mae_bank->(ndbAppend())
               mae_bank->NROCTABAN       := aChProp[i,2]
               mae_bank->NROCHEQUE       := aChProp[i,1]
               mae_bank->VTOCHEQUE       := aChProp[i,4]
               mae_bank->FECEMISION      := myDate()
               mae_bank->IMPORTECHE      := aChProp[i,3]
               mae_bank->NROOP           := xid
               mae_bank->FIRMA           := xfirma
  	            aAdd(aParam,{"CTABAN",xid,xfirma,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
               ctaban->(ndbAppend())
               ctaban->nroop   := xid
               ctaban->detalle := xfirma
               ctaban->ctabanc := aChProp[i,2]
               ctaban->fecemis := myDate()
               ctaban->fecacre := aChProp[i,4]
               ctaban->codmov  := "CHQ"
               ctaban->compid  := aChProp[i,1]
               ctaban->haber   := aChProp[i,3]
               xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
               //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
               //CtaBan->NroInt := nInterno
               //cambio a confirmacion de orden de pago
            endFor
         endif
         if nchterc>0
            //grabo salida cheques terc
            for i:= 1 to len(aChTerc)
               cheq_Ter->(dbGoto(aChTerc[i,3]))
               xpagoacta:= .f.
               xPAC:= 0
               if aChTerc[i,8]<>0
                  ximpo:= aChTerc[i,8]
                  xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
                  xPAC:= aChTerc[i,8]
               else
                  xImpo:= aChTerc[i,2]
                  if cheq_Ter->pagoacta<>0
                     xpac:= xImpo
                  endif
               endif
               cheq_ter->(nrlock())
               if xPAC <> 0
                  //registrar el pago a cuenta
                  chtpac->(ndbAppend())
                  chtpac->nrocheque := cheq_ter->nrocheque
                  chtpac->nroop     := xid
                  chtpac->fecha     := myDate()
                  chtpac->importe   := xPAC
                  chtpac->pagosant  := cheq_ter->pagoacta
                  cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
               endif
               cheq_Ter->(dbGoto(aChTerc[i,3]))
               cheq_ter->(nrlock())
               if cheq_ter->dev_che
                  if !xpagoacta
                     cheq_ter->dev_fecout:= myDate()
                     cheq_Ter->dev_nroop:= xid
                  endif
               else
                  if !xpagoacta
                     cheq_ter->depos_cta:= "400"
                     cheq_Ter->egreso_che:= myDate()
                     cheq_ter->nro_op:= xid
                  endif
               endif
            endfor
         endif
         dbunlockall()
         dbcommitall()
         StartPrn(.f.,1)
         ? nExpande(empresa)
         ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
         ? nNegrita("                                      Fecha "+dtoc(myDate()))
         ?
         ? "Paguese a:",xfirma
         ?
         ? "En concepto de pago de Ch.Devuelto:",alltrim(cCh),"y gastos varios."
         ?
         ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
         if !empty(opago->pesos)
            ? "                         -> En Pesos:",str(opago->pesos,12,2)
         endif
         if !empty(opago->dolar)
            ? "                         -> En Dolar:",str(opago->dolar,12,2)
         endif
         if !empty(opago->bonos)
            ? "                         -> En LECOR:",str(opago->bonos,12,2)
         endif
         if !empty(opago->lecop)
            ? "                         -> En LECOP:",str(opago->lecop,12,2)
         endif
         ? "          Cheques Propios:",str(nchprop,12,2)
         ? "      Cheques de Terceros:",str(nchterc,12,2)
         ? "                    Total:",str(nEfec+nchprop+nchterc,12,2)
         ?
         if nchterc<>0
            ? "Detalle de Cheques de Terceros:"
            for i:= 1 to len(aChTerc)
               cheq_Ter->(dbGoto(aChTerc[i,3]))
               xPagoaCta:= .f.
               if aChTerc[i,8]<>0
                  ximpo:= aChTerc[i,8]
               else
                  xImpo:= aChTerc[i,2]
               endif
               xpac:= 0
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
               ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_Ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
               if cheq_ter->dev_che
                  ?? " (Cheque Devuelto)"
               endif
               if xPAC<>0
                  ? "                     Pago a cuenta"
                  ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
                  ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
                  ? "     Pago a Cuenta:",Str(xPAC,16,2)
                  ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
               endif
            endfor
         endif
         if nchprop<>0
            ? "Detalle de Cheques Propios:"
            for i:= 1 to len(aChProp)
               ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
            endfor
         endif
         ?
         ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,cheq_Ter->importe_ch,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
         ? "Gastos:",Str(nGasto,16,2)
         ?
         ? "     Tira N§",Str(opago->numtira,10)
         ?
         ?
         ?
         ? "      ---------------------        ------------------------------"
         ? "         Autorizado Por                   Recibi Conforme"
         ? "       ",n_whoami()
         ?
	 ?
         ? "      ---------------------        ------------------------------"
         ? "           Rendido Por                 Firma y Sello del Cajero"
         eject
         EndPrn(1,.f.)
      /*
      case alltrim(cheq_ter->depos_cta)=="400"
         //se renovo con operacion a3
         //habilita el cheque para ser cobrado a quien nos lo dio
      */
      case left(alltrim(cheq_ter->depos_cta),1)=="8"
         //salio por banco
         //habilita el cheque para ser cobrado a quien nos lo dio
         //y aumenta el saldo de banco por cheque devuelto
         //y aumenta el saldo de cheques devueltos.
         if cheq_ter->nrodeop<>1
            ctaban->(ndbAppend())
            ctaban->detalle := "CH.DEVUELTO"
            ctaban->ctabanc := cheq_ter->depos_cta
            ctaban->fecemis := myDate()
            ctaban->fecconf := myDate()
            ctaban->fecacre := cheq_ter->egreso_che
            ctaban->compid  := cheq_Ter->nrocheque
            ctaban->codmov  := "CHD"
            ctaban->haber   := cheq_ter->importe_ch
            //aca
            xNota:= "CH.DEV."+cheq_ter->nrocheque+" CTA:"+cheq_ter->depos_cta+"-"+chlib()
            nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,29)
            CtaBan->NroInt := nInterno
         endif
      otherwise
      endcase
      if cheq_ter->nrodeop==1
         //es un cheque para imputar a algo
         cheq_ter->dev_fecin := myDate()
         cheq_ter->dev_fecout:= myDate()
         cheq_Ter->dev_che := .T.
         cheq_ter->sinfondos := myDate()
      endif
      if xmodo==2
         cheq_ter->(dbgoto(xregcheq))
      endif      
      dbunlockall()
      dbcommitAll()
      exit
   endif
enddo
fcli->(nuse())
restore Screen From Scr
Return


Procedure OPA3()
//emision de ordenes de pago de operaciones A3
local scr:= saveScreen()
local cFact:= space(15)
local aParam:= {}
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
cCH:= space(10)
nGasto:= 0
while .t.
   cFact:= space(15)
   nEfec:= 0
   nChProp:= 0
   nChTerc:= 0
   opTotal:= 0
   aChProp:= {}
   aChTerc:= {}
   cCH:= space(10)
   nGasto:= 0
   nRecu(5,5,20,70)
   @ 6,6 Say "N§ Interno de Factura:" get cFact Picture "@!" valid {|| xx:= (!Empty(cFact) .and. cambioch->(cmpreturn(cFact,,1,.f.))) .and. empty(cambioch->nroop) .and. !cambioch->anulada, opTotal:= if(cambioch->mutuo,-cambioch->(capital+total),cambioch->(capital-total)),xx}
   @ 7,6 Say "Chq.Prop:" get nCHProp  Picture "999999999.99"  when {|| nChProp:= opTotal-(nEfec+nChTerc),.t.} valid nChProp>=0  
   @ 7,30 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh)
   @ 8,6 Say "Chq.Ter.:" get nCHTerc  Picture "999999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,opTotal-(nEfec+nChProp),@aChTerc) when {|| nChTerc:= opTotal-(nEfec+nChProp),.t.}
   @ 9,6 Say "Gas.Varios:" get nGasto Picture "999999999.99" valid nGasto>=0
   @10,6 Say "Efectivo:" get nEfec    Picture "999999999.99" when {|| nEfec:= opTotal-(nChTerc+nChProp+nGasto),.t.}
   read
   if lastkey()==27
      exit
   endif
   if abs((nchprop+nEfec+nchTerc+nGasto)-optotal)>0.001
      Error("En montos","verifique")
      Loop
   endif
   if nEfec<>0
      aFP:= FormaPago(abs(nEfec),0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
      if nEfec<0
         aFP[1] := -aFP[1]
         aFP[1] := -aFP[2]
         aFP[1] := -aFP[3]
         aFP[1] := -aFP[4]
         aFP[1] := -aFP[5]
         aFP[1] := -aFP[6]
         aFP[1] := -aFP[8]
         aFP[1] := -aFP[13]
         aFP[1] := -aFP[14]
         aFP[1] := -aFP[15]
      endif
   else
      aFP:= {}
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      //grabo e imprimo la op de una operacion a3
      cambioch->(nrlock())
      if cambioch->fecha>cambioch->date
	      xid:= ActRecurso(82) //un numero mayor a 9000000 nueve millones
      else
	      xid:= ActRecurso(45)
	   endif
      cambioch->nroop:= xid
      cambioch->fechaop:= myDate()
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      if cambioch->fecha>cambioch->date
	      opago->codint:= 9 //orden de pago por operaciones a3
	   else
          opago->codint:= 1
	   endif
      opago->id:= xid
      opago->compr:= cFact
      opago->firma:= cambioch->nombre
      opago->fecha:= myDate()
      if nEfec<>0
         opago->efectivo:= nEfec
         opago->pesos := aFP[3]
         opago->dolar := aFP[4]
         opago->bonos := aFP[5]
         opago->lecop := aFP[14]
      endif
      opago->recgas:= nGasto
      opago->chprop:= nchprop
      opago->chterc:= nChTerc
      if nchprop>0
         if !empty(cCh)
            aChProp:= {}
            aAdd(aChProp,{cCh,"810       ",nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
		      aParam:= {}
            aAdd(aParam,{"CHEQUE",aChProp[i,2],aChProp[i,1],aChProp[i,4],mydate(),aChProp[i,3],xid,cambioch->nombre})
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := cambioch->nombre
		      aAdd(aParam,{"CTABAN",xid,cambioch->nombre,aChProp[i,2],mydate(),aChProp[i,4],"CHQ",aChProp[i,1],aChProp[i,3]})
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := cambioch->nombre
            ctaban->ctabanc := aChProp[i,2]
            ctaban->fecemis := myDate()
            ctaban->fecacre := aChProp[i,4]
            ctaban->codmov  := "CHQ"
            ctaban->compid  := aChProp[i,1]
            ctaban->haber   := aChProp[i,3]
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
            //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE,,aParam)
            //CtaBan->NroInt := nInterno
            //cambio a confirmacion de orden de pago
         end For
      endif
      if nchterc>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xpagoacta:= .f.
            xPAC:= 0
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
               xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
               xPAC:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
            endif
            cheq_ter->(nrlock())
            if xPAC <> 0
               //registrar el pago a cuenta
               chtpac->(ndbAppend())
               chtpac->nrocheque := cheq_ter->nrocheque
               chtpac->nroop     := xid
               chtpac->fecha     := myDate()
               chtpac->importe   := xPAC
               chtpac->pagosant  := cheq_ter->pagoacta
               cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
            endif
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            cheq_ter->(nrlock())
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= "400"
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
               endif
            endif
         endfor
      endif
      dbunlockall()
      dbcommitall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(cambioch->fecha))
      ?
      ? "Paguese a:",cambioch->nombre
      ?
      if cambioch->fecha>cambioch->date
	      ? "En concepto de pago de Mutuo:",cFact
	  else
	      ? "En concepto de pago de Factura:",cFact
	  endif
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,12,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,12,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,12,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,12,2)
      endif
      ? "                   Gastos:",Str(nGasto,12,2)
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                    Total:",str(nEfec+nchprop+nchterc+nGasto,12,2)
      ?
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            xpac:= 0
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,16,2)
               ? "     Pago a Cuenta:",Str(xPAC,16,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),16,2)
            endif
         endfor
      endif
      if nchprop<>0
         ? "Detalle de Cheques Propios:"
         for i:= 1 to len(aChProp)
            ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
         endfor
      endif
      ?
      ? "     Tira N§",Str(opago->numtira,10)
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "           Rendido Por                 Firma y Sello del Cajero"

      if cambioch->fecha>cambioch->date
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
         ? '---------------------------------------------------------'
         ? '*                                                       *' 
         ? '*Pase a Caja 2             Nro',str(xid,5),'   Fecha:',cambioch->date,'*'
         ? '*Total:',str(opago->(efectivo+chterc+chprop+recgas),16,2),' V.',cambioch->fecha,'                 *'
         if opago->dolar<>0
            ? '*Dolar: '+str(opago->dolar,16,2)+'                               *' 
         endif
         if opago->bonos<>0
            ? '*Bonos: '+str(opago->bonos,16,2)+'                               *' 
         endif
         if opago->lecop<>0
            ? '*Lecop: '+str(opago->lecop,16,2)+'                               *' 
         endif
         ? '*                                                       *' 
         ? '---------------------------------------------------------'
      endif
      eject
      EndPrn(1,.f.)
   endif
enddo
restore Screen From Scr
Return

Function cambiofg()
local scr := saveScreen()
local rta:= .f.
local xdif:= 0
if chqtmp->registro<>0
   cheq_ter->(dbgoto(chqtmp->registro))
   if cheq_ter->fondogar <> chqtmp->fondogar 
      if cheq_ter->(importe_ch-fondogar)+chqtmp->fondogar>0 .and. chqtmp->fondogar>0
         if confirm("Cambiar el fondo de garantia y el Valor del Documento?",{"No","Si"})==2
            xdif:= cheq_Ter->fondogar - chqtmp->fondogar
	         ximpoant:= cheq_ter->importe_ch
	         xfgant:= cheq_ter->fondogar
            cheq_ter->(nrlock())
            cheq_ter->importe_ch := cheq_ter->(importe_ch-fondogar)+chqtmp->fondogar
            cheq_ter->fondogar:= chqtmp->fondogar
            chqtmp->importe:= cheq_ter->importe_ch
            cheq_ter->(dbunlock())
            cheq_ter->(dbcommit())
            //ajustar asiento
            xInterno:= ActRecurso(47)
            xnota:= "CAMBIO FONDO GARANTIA. CH:"+nrocheque
	         aParam:= {}
	         aAdd(aParam,{"PARAMETROS",mydate(),xdif,xnota,xinterno})
            qpr("CAMFONGAR",aParam)
	         //auditoria
            cambios := "IMPORTE Y FG. (FG ANT:"+alltrim(str(xfgant,10,2))+")"
            audich->(ndbappend())
            audich->estacion:= lnetname()
            audich->usuario:= n_userid()
            audich->fecha:= date()
            audich->hora:= time()
            audich->nrocheque:= cheq_ter->nrocheque
            audich->importe:= ximpoant
            audich->cambios:= cambios
            audich->(dbunlock())
            audich->(dbcommit())
            rta:= .t.
         else
            rta:= .f.
         endif
      else
         rta:= .f.
      endif
   else
      rta:= .t.
   endif
endif
restore Screen From scr
Return rta

Function chTerc(nCHTerc,st,aChTerc,xmodo)
Local rta:= .t.
Local GetList:= {}
Local scr:= SaveScreen()
Local aStru:= {}
Local auxdbf
Local aDatos:= {}
local cerrarfcli:= .f.
local chrn:= cheq_ter->(recno())
local chor:= cheq_ter->(indexord())

ifnil(@xmodo,0)

if xmodo==0
   if st<=0 .or. nChTerc==0
      aChTerc:= {}
      nChTerc:= 0
      return .t.
   endif
endif

if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   cerrarfcli:= .t.
endif

if xmodo==2
   aAdd(aStru, {"accion","C",1,0})
   aAdd(aStru, {"ctanue","C",10,0})
endif
aAdd(aStru, {"nrocheque","C",10,0})
aAdd(aStru, {"registro" ,"N", 7,0})
aAdd(aStru, {"importe"  ,"N",12,2})
aAdd(aStru, {"pagoacta" ,"N",12,2})
aAdd(aStru, {"cuenta"   ,"C",10,0})
aAdd(aStru, {"obs1"     ,"C",50,0})
aAdd(aStru, {"obs2"     ,"C",50,0})
aAdd(aStru, {"fondogar" ,"N",12,2})

auxdbf:= getnomdbfaux("chq",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"CHQTMP")
For i:= 1 to len(aChTerc)
   chqtmp->(ndbappend())
   chqtmp->nrocheque:= aChTerc[i,1]
   chqtmp->importe:= aChTerc[i,2]
   chqtmp->pagoacta:= aChTerc[i,8]
   chqtmp->registro:= aChTerc[i,3]
   chqtmp->obs1    := aChTerc[i,4]
   chqtmp->obs2    := aChTerc[i,5]
   if xmodo==1 .or. xmodo==2
      chqtmp->cuenta    := aChTerc[i,6]
   endif
   if xmodo==2
      chqtmp->accion   := aChTerc[i,7]
      chqtmp->ctanue   := aChTerc[i,9]
   endif
   if xmodo==3
      chqtmp->fondogar := aChTerc[i,9]
   endif
EndFor
if xmodo<>2
   For i:= 1 to 35
      chqtmp->(ndbappend())
   endfor
endif
chqtmp->(dbGoTop())

//            titulo                      campo

if xmodo==2
   aAdd(aDatos,{"ACC"                 ,"M","ACCION"           ,"!"         ,".T.","chAccVal()"    ,Nil   })
   aAdd(aDatos,{"NROCHEQUE"           ,"V","NROCHEQUE"        ,"@!"        ,".T.",".T."           ,Nil   })
else
   if xmodo==3
      aAdd(aDatos,{"NROCHEQUE"           ,"M","NROCHEQUE"        ,"@!"        ,".T.","valifgchter()"           ,Nil   })
   else
      aAdd(aDatos,{"NROCHEQUE"           ,"M","NROCHEQUE"        ,"@!"        ,".T.","valichter()"           ,Nil   })
   endif
endif
if xmodo==1
   aAdd(aDatos,{"CUENTA"              ,"M","CUENTA"           ,"@!"        ,".T.","ayuBancos2(CUENTA)"                   ,Nil   })
endif
if xmodo==2
   aAdd(aDatos,{"CUENTA"              ,"V","CUENTA"           ,"@!"        ,".T.",".T."                   ,Nil   })
   aAdd(aDatos,{"CTA.NUEVA"           ,"M","CTANUE"           ,"@!"        ,"ACCION=='C'","chValCta()"    ,Nil   })
endif
aAdd(aDatos,{"IMPORTE"             ,"V","IMPORTE"          ,"999999999.99",".T.",".T."                   ,Nil   })
if xmodo==3
   aAdd(aDatos,{"PAGO CTA."           ,"V","PAGOACTA"         ,"999999999.99",".T.",".T.",Nil   })
   aAdd(aDatos,{"FONDO GAR"           ,"V","FONDOGAR"         ,"999999999.99",".T.",".T.",Nil   })
else
   aAdd(aDatos,{"PAGO CTA."           ,"M","PAGOACTA"         ,"999999999.99",".T.","valipac()",Nil   }) //aca modifica
   aAdd(aDatos,{"FONDO GAR"           ,"M","FONDOGAR"         ,"999999999.99",".T.","cambiofg()",Nil   })
endif
aAdd(aDatos,{"OBS."                ,"V","PadR(Alltrim(OBS1)+'/'+AllTrim(OBS2),50)"             ,"@!"        ,".T.",".T."                   ,Nil   })

if xmodo==2
   @ 3,1 Say "ACC: A=Anular egreso  C=Cambiar cuenta (cargar CTA.NUEVA, vacio=ayuda)  ESC=terminar"
endif
chqtmp->(abmTabla(5,,,,aDatos,0,{|| .f.}, ,{|| .f.} , , {|| verobs()}))
nCHTerc:= 0
aChTerc:= {}
chqtmp->(dbGoTop())
while chqtmp->(!Eof())
   if chqtmp->registro<>0
      if chqtmp->pagoacta<>0
         if abs(chqtmp->importe-chqtmp->pagoacta)<= 0.01
	    chqtmp->pagoacta:= 0
	 endif
      endif
      do case
      case xmodo==3
         aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,,,chqtmp->pagoacta,chqtmp->fondogar})
         nCHTerc+= chqtmp->fondogar
      case xmodo==2
            aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,chqtmp->cuenta,chqtmp->accion,chqtmp->pagoacta,chqtmp->ctanue})
            if chqtmp->accion<>"A"
               if chqtmp->pagoacta<>0
                  nCHTerc+= chqtmp->pagoacta
               else
                  nCHTerc+= chqtmp->importe
               endif
            endif
      case xmodo==1
            if !empty(chqtmp->cuenta)
               aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,chqtmp->cuenta,,chqtmp->pagoacta})
               if chqtmp->pagoacta<>0
                  nCHTerc+= chqtmp->pagoacta
               else
                  nCHTerc+= chqtmp->importe
               endif
            endif
      case xmodo==0
         aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,,,chqtmp->pagoacta})
         if chqtmp->pagoacta<>0
            nCHTerc+= chqtmp->pagoacta
         else
            nCHTerc+= chqtmp->importe
         endif
      endcase
   endif
   chqtmp->(DbSkip())
enddo
CHQTMP->(Nuse())
ferase(auxdbf)
if cerrarfcli
   fcli->(nuse())
endif
cheq_ter->(dbgoto(chrn))
cheq_ter->(dbsetorder(chor))
restore Screen From Scr
Return .t. //nChTerc<=st

Function chAccVal()
//chTerc modo 2: " "=sin cambio, A=anula egreso, C=cambia cuenta
local rta:= ACCION$" AC"
if rta .and. ACCION=="C" .and. empty(CUENTA)
   Error("Cheque devuelto: solo se puede anular")
   rta:= .f.
endif
if rta .and. ACCION<>"C"
   CHQTMP->CTANUE:= space(len(CHQTMP->CTANUE))
endif
Return rta

Function chValCta()
//chTerc modo 2: valida la cuenta nueva (EFE o cuenta de tab_banc, distinta de la actual)
local rta
if empty(CTANUE)
   ayuBancos2(CTANUE)
   Return .f.
endif
if alltrim(CTANUE)=="EFE"
   rta:= .t.
else
   rta:= ayuBancos2(CTANUE)
endif
if rta .and. alltrim(CTANUE)==alltrim(CUENTA)
   Error("La cuenta nueva es igual a la actual")
   rta:= .f.
endif
Return rta

Function valipac()
local rta
if chtStatus()==6 //en abogado
   rta:= PAGOACTA>=0
else
   rta:= PAGOACTA<=IMPORTE
endif
return rta

Procedure verobs()
local r:= row()
local c:= col()
@ 1,1 Say obs1
@ 2,1 Say obs2
setpos(r,c)
return

Procedure ModiVto(xch)
Local scr:= saveScreen()
Local nCH:= Space(10)
Local dVto:= ctod('')
Local nImpo:= 0
Local nCliente:= 0
Local nCli2:= 0

if xch==nil
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
endif
if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif

While .t.
   nRecu(5,5,14,70,"CAMBIO DE VENCIMIENTO DE CH.TERC.")
   xCI:= "N"
   xCV:= "N"
   xCC:= "N"
   xCL:= "N"
   xObs:= space(60)
   if xch==nil
      @ 8,6 Say "N§ de Cheque:" Get nCh Picture "@!" valid {|| rta:= cheq_ter->(cmpreturn(nCh,,2,.f.)), nImpo:= cheq_ter->importe_ch, say(str(nImpo,10,2),9,20), dVto := cheq_ter->vtocheque, say(dtoc(dvto),10,20), say(chCli(),12,32), say(chLib(),13,32),rta}
   else
      nCH:= xch
      cheq_ter->(cmpreturn(nCh,,2,.f.))
      nImpo:= cheq_ter->importe_ch
      say(str(nImpo,15,2),9,20)
      dVto := cheq_ter->vtocheque
      say(dtoc(dvto),10,20)
      say(chCli(),12,32)
      say(chLib(),13,32)
      @ 8,6 Say "N§ de Cheque: "+nCh
   endif
   @ 9,31 Get xCI Picture "!" valid xCI$"SN"
   @ 9,6 Say "     Importe:" Get nImpo When {|| nImpo:= cheq_ter->importe_ch,xCI=="S"} Picture "999999999999.99"
   @10,29 Get xCV Picture "!" valid xCV$"SN"
   @10,6 Say " Vencimiento:" Get dVto  When {|| dVto := cheq_ter->vtocheque,xCV=="S"} Valid !Empty(dVto)
   @11,6 Say "Observaciones:" Get xobs Picture "@!@S30" When {|| xobs := cheq_ter->observ,.t.}

   @12,30 Get xCC Picture "!" valid xCC$"SN"
   @12,6 Say "      Cliente:" Get nCliente When {|| nCliente:= cheq_ter->cliente,xCC=="S"} Picture "99999999" Valid {|| rta:= fayucli(@nCliente), say(chCli(nCliente),12,32), rta}

   @13,30 Get xCL Picture "!" valid xCL$"SN"
   @13,6 Say "     Librador:" Get nCli2 When {|| nCli2:= cheq_ter->cli2,xCL=="S"} Picture "99999999" Valid {|| rta:= fayucli(@nCli2), say(chLib(nCli2,nCliente),13,32), rta}
   Read
   if lastkey()==27
      exit
   endif
   if (nCliente<>cheq_ter->cliente .or. nCli2<>cheq_ter->cli2 .or. dVto<>cheq_ter->vtocheque .or. nImpo<>cheq_ter->importe_ch .or. cheq_ter->observ<>xobs) .and. confirm("Confirma cambios:",{"Si","No"})==1
      xvto:= ctod("")
      xvtonue:= ctod("")
      cheq_ter->(nrlock())
      fcambios:= ""
      if (dVto<>cheq_ter->vtocheque)
         fcambios += "VTO "+dtoc(cheq_ter->vtocheque)+" x "+dtoc(dvto)
	      xvto:= cheq_ter->vtocheque
	      xvtonue:= dvto
      endif
      if (nImpo<>cheq_ter->importe_ch) 
         fcambios += " IMPORTE "+alltrim(str(cheq_ter->importe_ch))+" x "+alltrim(str(nImpo,15,2))
      endif
      if (nCliente<>cheq_ter->cliente) 
         fcambios += " CLI "+alltrim(str(cheq_ter->cliente))+" x "+alltrim(str(nCliente))
      endif
      if (nCli2<>cheq_ter->cli2) 
         fcambios += " LIB "+alltrim(str(cheq_ter->cli2))+" x "+alltrim(str(nCli2))
      endif
      fcambios:= alltrim(fcambios)
      audich->(ndbappend())
      audich->estacion:= lnetname()
      audich->usuario:= n_userid()
      audich->fecha:= myDate()
      audich->hora:= time()
      audich->nrocheque:= cheq_ter->nrocheque
      audich->importe:= cheq_ter->importe_ch
      audich->cambios:= fcambios
      audich->vto:= xvto
      audich->vtonue:= xvtonue
      audich->observ:= xobs
      audich->cliente:= cheq_ter->cliente
      audich->cli2:= cheq_ter->cli2
      audich->(dbunlock())
      audich->(dbcommit())
      cheq_Ter->importe_ch:= nImpo
      cheq_Ter->vtocheque:= dVto
      cheq_ter->observ:= xobs
      cheq_ter->visto:= .f.
      cheq_ter->cliente:= nCliente
      cheq_ter->cli2:= nCli2
      cheq_Ter->(dbunlock())
      cheq_Ter->(dbcommit())
      Error("Cambio Realizado")
   endif
Enddo
restore Screen From Scr
Return

Function consuchp()
Local Scr:= SaveScreen()
Local cCh:= Space(10)
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,10,70)
   mae_bank->(dbSetOrder(2))
   @ 6,6 Say "N§ Cheque:" Get cCh Picture "@!" Valid !Empty(cCh) .and. mae_bank->(dbSeek(cCh,.f.))
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   ? "Ch:",cCh
   ? "Cta Banc: ",mae_bank->nroctaban
   ? "Carga:",mae_bank->fecEmision
   ? "Vto:",mae_bank->VTOCHEQUE," $",mae_bank->importeche
   ? "Firma:",mae_bank->firma
   if !empty(mae_bank->nroop)
      ? "OP.",mae_bank->nroop
   endif
   if !empty(mae_bank->opcambio)
      ? "CHEQUE CAMBIADO EN OP.",mae_bank->opcambio
   endif
   CheqCom->(dbSetOrder(2))
   if CheqCom->(dbSeek(cCh,.f.))
      ? "Ordenes de Pago a Comercio:"
      while CheqCom->(!Eof() .and. nrocheque==cCH)
         ? "Op:",CheqCom->oPago,"$",CheqCom->importe
         CheqCom->(dbSkip())
      enddo
   endif
   CheqCom->(dbSetOrder(1))
   Eject
   endPrn()
enddo
Restore Screen From Scr
Return

Procedure modichp()
Local Scr:= SaveScreen()
Local cCh:= Space(10)
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

While .t.
   nRecu(5,5,10,70)
   mae_bank->(dbSetOrder(2))
   @ 6,6 Say "N§ Cheque:" Get cCh Picture "@!" Valid !Empty(cCh) .and. mae_bank->(dbSeek(cCh,.f.))
   Read
   if lastkey()==27
      exit
   endif
   xCta:= mae_bank->nroctaban
   cCta:= xCta
   xNro:= cCh
   xfec:= mae_bank->fecemision
   xop:= mae_bank->nroop
   xvto:= mae_bank->vtocheque
   ximporte:= mae_bank->importeche
   cctacaj:= val(tab_Banc->(cmpreturn(xCta,{|| TB_CODCAJA},1,.f.)))
   xrec:= mae_bank->(recno())
 
   @ 7,6 Say "Nuevo Numero:" Get xNro Picture "@!" Valid cCh==xNro .or. (!Empty(xNro) .and. !mae_bank->(dbSeek(xNro,.f.)))
   @ 8,6 Say "Cuenta:" Get xCta valid val(tab_Banc->(cmpreturn(xCta,{|| TB_CODCAJA},1,.f.)))>0
   Read
   if lastkey()==27
      loop
   endif

   xctacaj:= val(tab_Banc->(cmpreturn(xCta,{|| TB_CODCAJA},1,.f.)))
   
   if confirm("Confirma cambio de numero y/o cuenta",{"Si","No"})==1
      
      mae_bank->(dbgoto(xrec))
      
      rcb:= 0      
      ctaban->(dbsetorder(4)) //ctabanc+codmov+compid
      ctaban->(dbseek(padr(cCta,10)+"CHQ"+padr(cCH,15),.f.))
      while ctaban->(!eof() .and. ctabanc==padr(cCta,10) .and. codmov=="CHQ" .and. compid==padr(cCh,15))
         if ctaban->fecemis==xfec .and. ctaban->fecacre==xvto .and. round(ctaban->haber,2)==round(ximporte,2)
	         rcb:= ctaban->(recno())
	         exit
	      endif	 
         ctaban->(dbskip())
      enddo
      if rcb==0
         Error("Error movimiento no esta registrado","correctamente")
	      Loop      
      endif
      
      mae_bank->(nrlock())
      mae_bank->nroctaban:= xCta
      mae_bank->nrocheque:= xNro

      CheqCom->(dbSetOrder(2))
      if CheqCom->(dbSeek(cCh,.f.))
         arec:= {}
         while CheqCom->(!Eof() .and. nrocheque==cCH)
	         aAdd(arec,cheqcom->(recno()))
            CheqCom->(dbSkip())
         enddo
	      for r:= 1 to len(arec)
	         cheqcom->(dbgoto(arec[r]))
	         cheqcom->(nrlock())
            cheqcom->NROCHEQUE:= xNro
	         cheqcom->CTABAN:= xCta
	      endfor
      endif
      CheqCom->(dbSetOrder(1))

      ctaban->(nrlock())
      ctaban->ctabanc := xcta
      ctaban->compid := xNro
      auxint:= ctaban->nroint
      
      //cambio remoto
      aParam:= {}
      aAdd(aParam,{"PARAMETROS",cctacaj,xctacaj,xnro,auxint,ximporte})
      qpr("CAMBIOCUENTA",aParam)
           
      dbunlockall()
      dbcommitall()     
      
      error("cambio realizado")
      
      
   endif
enddo
Restore Screen From Scr
Return

Function consucht(xch,soloborrar)
Local Scr:= SaveScreen()
Local cCh:= Space(10)
local xop
local rn:= 0
local or:= 0
local aStatus:= {"EN CARTERA","EN TRANSITO","EGRESADO","DEVUELTO","RECUPERADO","EN ABOGADO","RECUP.ABOGADO"}
local eliminarCheque:= {}
ifnil(@soloborrar,.f.)
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
FACIL:= "/datos/sistema/facil/"
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
While .t.
   if xch==nil
      if soloborrar
         nRecu(5,5,25,70)
         for iii:= 1 to len(eliminarCheque)
            @ 6+iii,6 say eliminarCheque[iii]
         end for
      else
         nRecu(5,5,25,70)
      endif
      cheq_ter->(dbSetOrder(2))
      @ 6,6 Say "N§ Cheque:" Get cCh Picture "@!" Valid {|| cheq_ter->(dbSetOrder(2)),xrta:= !Empty(cCh) .and. cheq_ter->(dbSeek(cCh,.f.)),if(!xrta,ayuCheq(),nil),xrta}
      Read
      if lastkey()==27
         exit
      endif
      if !soloborrar
         startprn(,1)
      else
         StartPrint('/srv/sistema/cht.txt',4)
      endif      
   else
      cCh:= xCh
      rn:= cheq_ter->(recno())
      or:= cheq_ter->(indexord())
      cheq_ter->(dbSetOrder(2))
      cheq_ter->(dbSeek(cCh,.f.))
   endif
   xop:= 0
   ? "Ch:",cCh
   cheq_ter->(dbSetOrder(2))
   chExiste:= .f.
   if cheq_ter->(dbSeek(cCh,.f.))
      chExiste:= .t.
      xop:= cheq_ter->nro_op
      ? "Banco:",bancos->(cmpreturn(cheq_ter->CodBanco,{|| denombanco},1,.f.))
      ? "Carga:",cheq_ter->fechaCarga
      ? "Fac.",cheq_ter->nrofactura
      ? "Vto:",cheq_ter->VTOCHEQUE," $",cheq_ter->importe_ch
      if cheq_ter->fondogar<>0
         ?? " Fondo Gar.:",cheq_ter->fondogar
	      ?? " Neto:",str(cheq_ter->(importe_ch-fondogar),10,2)
      endif
      ? " Cliente:",chCli()
      ? "Librador:",chLib()
      fe:= ctod("")
      fia:= ctod("")
      sabo:= ""
      chs:= chtStatus(@fe,@sabo,@fia)
      ? "Estado Actual:",aStatus[chs]
      if !empty(fe)
         ?? " EGRESO:",fe
      endif
      if !empty(sabo)
         ?? " ABOGADO:",sabo,"ING.ABOGADO:",fia
      endif
      if cheq_ter->nrodeop==1
         if !empty(fe)
            ? "Cheque para ser aplicado: "+cheq_ter->comentario
            ? "egresado el "+dtoc(cheq_ter->egreso_che),"Obs:"+alltrim(cheq_ter->observ)
         else
            ? "Cheque es de un cliente","Para ser aplicado: "+cheq_ter->comentario
         endif
      else
         if !empty(cheq_ter->observ)
            ? "Obs:"+alltrim(cheq_ter->observ)
	      endif

         if cheq_ter->dev_che
            if cheq_Ter->dev_nroop==0
               ? "cheque devuelto el dia:",cheq_ter->dev_fecin
               sProv:= ""
               if cheq_ter->nro_op<>0
                  opago->(dbSeek(cheq_ter->nro_op,.t.))
                  sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
                  ? "Cheque devuelto egreso el",cheq_ter->egreso_che,"en OP:"+AllTrim(Str(cheq_Ter->nro_op,10)),sprov
               endif
            else
               sProv:= ""
               if cheq_ter->nro_op<>0
                  opago->(dbSeek(cheq_ter->nro_op,.t.))
                  sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
                  ? "Cheque devuelto egreso el",cheq_ter->egreso_che,"en OP:"+AllTrim(Str(cheq_Ter->nro_op,10)),sprov
               endif
               sProv:= ""
               if cheq_ter->dev_nroop<>0
                  opago->(dbSeek(cheq_ter->dev_nroop,.t.))
                  sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
                  ? "y se recupero el",cheq_ter->dev_fecout,"en OP:"+AllTrim(Str(cheq_Ter->dev_nroop,10)),sprov
               endif
            endif
         else
            sProv:= ""
            if cheq_ter->nro_op<>0
               opago->(dbSeek(cheq_ter->nro_op,.t.))
               sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
               ? "Cheque ya egreso el",cheq_ter->egreso_che,"en OP:"+AllTrim(Str(cheq_Ter->nro_op,10)),sprov
            endif
         endif
      endif
      if cheq_Ter->PagoACta<>0
         xtotal:= 0
         ? "Pagos a cuenta"
         chtpac->(dbSetOrder(2))
         chtpac->(dbSeek(cheq_ter->nrocheque,.f.))
         While chtpac->(!Eof() .and. nrocheque==cheq_ter->nrocheque)
            ? "OP:"+str(chtpac->nroop)+" Fecha:"+dtoc(chtpac->fecha)+" $"+Str(chtpac->importe,10,2)
            xtotal+= chtpac->importe
            chtpac->(dbSkip())
         EndDo
         chtpac->(dbSetOrder(1))
         ? "                       Total $"+Str(xtotal,10,2)
      endif
   endif
   audich->(dbsetorder(1))
   if audich->(dbseek(cCh,.f.))
      while audich->(!eof() .and. nrocheque==cCh)
         ? audich->fecha,n_whoami(audich->usuario),alltrim(audich->cambios),alltrim(audich->observ)
         audich->(dbskip())
      enddo
   endif
   if xch==nil
      if !soloborrar
         Eject
         endPrn()
         if xop>0
            impop(xop)
         endif
      else
         endprint()
         buff_scr:= saveScreen()
         buff_ch:= memoread(getlstarch())
         ch_reng:= 1
         nRecu(ch_reng,29,maxrow()-1,maxcol()-1)
         while !empty(buff_ch)
            buff_pos:= at(chr(10),buff_ch)
            if buff_pos>0
               buff_reng:= left(buff_ch,buff_pos-1)
               buff_ch:= substr(buff_ch,buff_pos+2)
            else
               buff_reng:= buff_ch
               buff_ch:= ""
            endif
            if ch_reng>1
               @ ch_reng,30 Say padr(buff_reng,68) color nGetColor(6)
            endif
            ch_reng++
         enddo
      endif
   else
      ? "----------------------------------------------------------------"
      cheq_ter->(dbgoto(rn))
      cheq_ter->(dbsetorder(or))
      exit
   endif      
   if chExiste
      if !soloborrar
         auxopc:= confirm("Cheque: "+cCh,{"Continuar","Modificar","Eliminar"})
      else
         auxopc:= confirm("Cheque: "+cCh,{"Continuar","Eliminar"})
         if auxopc==2
            auxopc:= 3
         endif
      endif
      if soloborrar
         restore screen from buff_scr
      endif
      if auxopc==2
         ModiVto(cch)
      endif
      if auxopc==3
         if aScan(eliminarCheque,cch)==0
            aAdd(eliminarCheque,cch)
         else
            Error("Cheque "+cch,"Ya esta seleccionado para eliminar")
         endif
         //BorrarCH(cch)
      endif
   else
      Error("Cheque "+cCh,"No encontrado")
   endif
enddo
if len(eliminarCheque)>0
   nRecu(1,1,28,15,"Eliminar estos cheques")
   for _c:= 1 to len(eliminarCheque)
      @ _c+3,2 Say eliminarCheque[_c]
   end for
   if confirm("Esta seguro de eliminar estos "+alltrim(str(len(eliminarCheque)))+" cheques",{"Si","No"})==1
      for _c:= 1 to len(eliminarCheque)
         BorrarCH(eliminarCheque[_c],.f.)
      end for
   endif
endif
fcli->(nuse())
Restore Screen From Scr
Return

Function BorrarCH(cCh,withConf)
   local rn
   local _ok
   ifnil(@withConf,.t.)
   cheq_ter->(cmpreturn(cCH,,2,.f.))
   if withConf
      _ok:= confirm("Confirma baja del cheque",{"No","Si"})==2
   else
      _ok:= .t.
   endif
   if _ok
      cheq_ter->(nrlock())
      audich->(ndbappend())
      audich->estacion:= lnetname()
      audich->usuario:= n_userid()
      audich->fecha:= date()
      audich->hora:= time()
      audich->nrocheque:= cheq_ter->nrocheque
      audich->importe:= cheq_ter->importe_ch
      audich->cambios:= cheq_ter->("BAJA - VTO:"+dtoc(vtocheque)+" $"+str(importe_ch,10,2))
      audich->(dbunlock())
      audich->(dbcommit())
      cheq_ter->(dbdelete())
      cheq_ter->(dbunlock())
      cheq_ter->(dbcommit())
      if withConf
         Error("Cheque "+cCh,"Eliminado")
      endif
   endif
return
   

Function valiFGchter()
local rta,rrr,xtotal,aLista
local getlist:= {}
local xobs:= space(60)
local scr:= saveScreen()
cheq_ter->(dbSetOrder(2))
if cheq_ter->(dbSeek(chqtmp->nrocheque,.f.))
   if cheq_ter->fondogar>0
      if round(cheq_ter->fondogar-cheq_ter->dev_fg,2)<=0
         Error("Fondo de Garantia ya devuelto")
         rta:= .f.
      else
         rta:= .t.
      endif
   else
      Error("Cheque no tiene fondo de garantia")
      rta:= .f.
   endif
else
   Error("Error en N§ de cheque","Cheque no encontrado")
   AyuCheq()
   rta:= .f.
endif
if rta
   rrr:= chqtmp->(recno())
   select chqtmp
   locate for registro == cheq_ter->(recno()) .and. recno()<>rrr
   if found()
      Error("Este cheque ya lo cargo en esta orden")
      rta:= .f.
   endif
   dbgoto(rrr)
endif
if rta
   if cheq_Ter->PagoACta<>0
      xtotal:= 0
      aLista:= {}
      aAdd(aLista,"CH:"+cheq_ter->nrocheque+" Fecha:"+dtoc(cheq_ter->vtocheque)+" $"+str(cheq_ter->importe_ch))
      aAdd(aLista,"---------------------------------------------")
      chtpac->(dbSetOrder(2))
      chtpac->(dbSeek(cheq_ter->nrocheque,.f.))
      While chtpac->(!Eof() .and. nrocheque==cheq_ter->nrocheque)
         aAdd(aLista,"OP:"+str(chtpac->nroop)+" Fecha:"+dtoc(chtpac->fecha)+" $"+Str(chtpac->importe,10,2))
         xtotal+= chtpac->importe
         chtpac->(dbSkip())
      EndDo
      chtpac->(dbSetOrder(1))
      aAdd(aLista,"                       Total $"+Str(xtotal,10,2))
      Confirm("Cheque con pagos a cuenta",aLista,5,5,"M")
   endif
   chqtmp->registro:= cheq_ter->(recno())
   chqtmp->importe:= cheq_ter->(importe_Ch-PagoACta)
   chqtmp->fondogar:= cheq_ter->fondogar-cheq_ter->dev_fg
   chqtmp->obs1:= chCli()
   chqtmp->obs2:= chLib()
else
   chqtmp->fondogar:= 0
   chqtmp->registro:= 0
   chqtmp->importe:= 0
   chqtmp->pagoacta:= 0
   chqtmp->obs1:= ""
   chqtmp->obs2:= ""
endif
restore Screen From Scr
return rta


Function valichter()
local rta,rrr,xtotal,aLista
local getlist:= {}
local xobs:= space(60)
local scr:= saveScreen()
cheq_ter->(dbSetOrder(2))
if cheq_ter->(dbSeek(chqtmp->nrocheque,.f.))
   if cheq_ter->nrodeop==1
      if !empty(cheq_ter->egreso_che)
         Error("Cheque para ser aplicado: "+cheq_ter->comentario,"egresado el "+dtoc(cheq_ter->egreso_che),"Obs:"+alltrim(cheq_ter->observ))
      else
         Error("Cheque es de un cliente","Para ser aplicado: "+cheq_ter->comentario)
         if confirm("Desea registrar la salida del cheque?",{"No","Si"})==2
            @ 1,1 Say "Observaciones:" Get xobs Picture "@!@S30"
            read
            if lastkey()==13
               cheq_ter->(nrlock())
               cheq_ter->egreso_che := myDate()
               cheq_ter->observ := xobs
               cheq_ter->(dbunlock())
               cheq_ter->(dbCommit())
            endif
         endif
      endif
      rta:= .f.
   else
      if empty(cheq_Ter->egreso_che) .and. empty(cheq_Ter->depos_cta)
         rta:= .t.
      else
         if cheq_ter->dev_che
            if cheq_Ter->dev_nroop==0
               Error("Atencion","Este es un cheque devuelto")
               sProv:= ""
               if cheq_ter->nro_op<>0
                  opago->(dbSeek(cheq_ter->nro_op,.t.))
                  sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
                  Error("Cheque devuelto egreso en OP:"+AllTrim(Str(cheq_Ter->nro_op,10)),sprov)
               else
                  Error("Atencion","Este es un cheque devuelto")
               endif
               rta:= .t.
            else
               sProv:= ""
               if cheq_ter->nro_op<>0
                  opago->(dbSeek(cheq_ter->nro_op,.t.))
                  sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
                  Error("Cheque devuelto egreso en OP:"+AllTrim(Str(cheq_Ter->nro_op,10)),sprov)
               endif
               sProv:= ""
               opago->(dbSeek(cheq_ter->dev_nroop,.t.))
               sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
               Error("Recuperado en OP:"+AllTrim(Str(cheq_Ter->dev_nroop,10)),sprov)
               rta:= .f.
            endif
         else
            sProv:= ""
            if cheq_ter->nro_op<>0
               opago->(dbSeek(cheq_ter->nro_op,.t.))
               sProv:= AllTrim(opago->firma)+"/"+AllTrim(opago->detalle)
            endif
            Error("Cheque ya egreso en OP:"+AllTrim(Str(cheq_Ter->nro_op,10)),sprov)
            rta:= .f.
         endif
      endif
   endif
else
   Error("Error en N§ de cheque","Cheque no encontrado")
   AyuCheq()
   rta:= .f.
endif
if rta
   rrr:= chqtmp->(recno())
   select chqtmp
   locate for registro == cheq_ter->(recno()) .and. recno()<>rrr
   if found()
      Error("Este cheque ya lo cargo en esta orden")
      rta:= .f.
   endif
   dbgoto(rrr)
endif
if rta
   if cheq_Ter->PagoACta<>0
      xtotal:= 0
      aLista:= {}
      aAdd(aLista,"CH:"+cheq_ter->nrocheque+" Fecha:"+dtoc(cheq_ter->vtocheque)+" $"+str(cheq_ter->importe_ch))
      aAdd(aLista,"---------------------------------------------")
      chtpac->(dbSetOrder(2))
      chtpac->(dbSeek(cheq_ter->nrocheque,.f.))
      While chtpac->(!Eof() .and. nrocheque==cheq_ter->nrocheque)
         aAdd(aLista,"OP:"+str(chtpac->nroop)+" Fecha:"+dtoc(chtpac->fecha)+" $"+Str(chtpac->importe,10,2))
         xtotal+= chtpac->importe
         chtpac->(dbSkip())
      EndDo
      chtpac->(dbSetOrder(1))
      aAdd(aLista,"                       Total $"+Str(xtotal,10,2))
      Confirm("Cheque con pagos a cuenta",aLista,5,5,"M")
   endif
   chqtmp->registro:= cheq_ter->(recno())
   chqtmp->importe:= cheq_ter->(importe_Ch-PagoACta)
   chqtmp->fondogar:= cheq_ter->fondogar-cheq_ter->dev_fg
   chqtmp->obs1:= chCli()
   chqtmp->obs2:= chLib()
else
   chqtmp->registro:= 0
   chqtmp->importe:= 0
   chqtmp->pagoacta:= 0
   chqtmp->fondogar:= 0
   chqtmp->obs1:= ""
   chqtmp->obs2:= ""
endif
restore Screen From Scr
return rta

Function ayuCheq()
//Buscar cheque por vencimiento,
//              por cliente
//              por librador
//              por fecha de carga
//              por numero aprox.
//              en cartera (si,no)
//              devuelto (si/no)
//              por importe
Local scr:= SaveScreen()
Local ca:= select()
Local GetList:= {}
Local li
ven1:= ven2:= ctod('')
car1:= car2:= ctod('')
cli:= -1
lib:= -1
imp1:= imp2:= 0
numap:= space(10)
enCartera:= "S"
fin:= .f.
While !fin
   nRecu(5,5,20,70)
   @ 6,6 Say "Vencimiento desde:" get ven1
   @ 7,6 Say "            hasta:" get ven2 valid ven2>=ven1 when !empty(ven1)
   @ 8,6 Say "      Carga desde:" get car1
   @ 9,6 Say "            hasta:" get car2 valid car2>=car1 when !empty(car1)
   @10,6 Say "    Importe desde:" get imp1 Picture "9999999.99"
   @11,6 Say "            hasta:" get imp2 valid imp2>=imp1 when !empty(imp1) Picture "9999999.99"
   @12,6 Say "          Cliente:" get cli Picture "99999999" valid cli==-1 .or. fayucli(@cli)
   @13,6 Say "         Librador:" get lib Picture "99999999" valid lib==-1 .or. fayucli(@lib)
   @14,6 Say "         N§ Aprox:" get numap
   @15,6 Say "En cartera(S/N/T):" get encartera Picture "!" valid encartera$"SNT"
   read
   if lastkey()==27
      exit
   endif
   if cli==-1
      cli:= 0
   endif
   if lib==-1
      lib:= 0
   endif
   sFiltro:= ""
   if !Empty(ven1)
      sFiltro+= " .and. (vtocheque>=ven1 .and. vtocheque<=ven2)"
   endif
   if !Empty(car1)
      sFiltro+= " .and. (fechacarga>=car1 .and. fechacarga<=car2)"
   endif
   if !Empty(imp1)
      sFiltro+= " .and. (importe_ch>=imp1 .and. importe_ch<=imp2)"
   endif
   if !Empty(cli)
      sFiltro+= " .and. (cliente==cli)"
   endif
   if !Empty(lib)
      sFiltro+= " .and. (cli2==lib)"
   endif
   if !Empty(numap)
      sFiltro+= " .and. (alltrim(numap)$nrocheque)"
   endif
   do case
   case encartera=="S"
      sFiltro+= " .and. (str(chtStatus(),1)$'124')"
   case encartera=="N"
      sFiltro+= " .and. (str(chtStatus(),1)$'35')"
   endcase
   sFiltro:= subStr(sFiltro,7)
   if empty(sFiltro)
      sFiltro:= ".t."
   endif
   select cheq_ter
   li:=IndexLst()
   ntxtmp:= getnomdbfaux("CHT",".NTX")
   do case
   case !empty(ven1)
      dbSetOrder("VENCIMTO")
      dbSeek(Dtos(ven1),.t.)
      Index On nrocheque to (ntxtmp) for &(sFiltro) While vtocheque<=ven2
   case !empty(car1)
      dbSetOrder("FECHACAR")
      dbSeek(Dtos(car1),.t.)
      Index On nrocheque to (ntxtmp) for &(sFiltro) While fechacarga<=car2 Eval Work()
   otherwise
      Index On nrocheque to (ntxtmp) for &(sFiltro) Eval Work()
   endcase
   if Eof()
      Error("No hay datos")
   else
      aStatus:= {"CART","TRAN","EGRE","DEV.","REC.","ABO.","RE.A"}
      if Ayuda2("Cheque   Vto     Importe    Pago a Cta Fondo Gar. Obs","NroCheque+'³'+dtoc(vtocheque)+'³'+str(importe_ch,10,2)+'³'+str(pagoacta,10,2)+'³'+str(fondogar,10,2)+'³'+aStatus[chtstatus()]+ObsCh()",,"CHEQ_TER",1)
         KeyBoard Chr(K_CTRL_U)+NroCheque
         fin:= .t.
      endif
   endif
   dbClearIndex()
   fErase(ntxtmp)
   For cont:=1 to len(li)
     ldbSetIndex(li[cont])
   endFor
enddo
Select (ca)
Restore Screen From Scr
return .t.

Function CuadroCliCHT()
local xcli:= 0
FACIL:= "/datos/sistema/facil/"
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
xFec1:= xFec2:= ctod("")
While .t.
    nrecu(5,5,10,70)
    @ 6,6 say "Cliente:" Get xCli Picture "99999999" valid fayucli(@xcli)
    read
    if lastkey()==27
       exit
    endif
    aVencCli2:= {}
    aVenc:= {}
    aGrilla:= {}
    cheq_ter->(dbsetorder(1))
    cheq_ter->(dbseek(str(xcli,8),.f.))
    while cheq_ter->(!eof() .and. cliente==xcli)
       xpos:= ascan(agrilla,{|x| x[1]==fstday(cheq_ter->fechacarga)})
       if xpos==0
          aAdd(agrilla,{fstday(cheq_ter->fechacarga),0,0,0,0,0,0,0})
	  xpos:= len(aGrilla)
       endif
       aGrilla[xpos,2]+= cheq_ter->importe_ch
       fe:= ctod("")
       fia:= ctod("")
       sabo:= ""
       chs:= chtStatus(@fe,@sabo,@fia)
       
       if str(chs,1)$"4567" //cheq_ter->dev_che
          //devuelto 
          xdev:= ascan(agrilla,{|x| x[1]==fstday(cheq_ter->dev_fecin)})
          if xdev==0
             aAdd(agrilla,{fstday(cheq_ter->dev_fecin),0,0,0,0,0,0,0})
   	     xdev:= len(aGrilla)
          endif       
          aGrilla[xdev,5]+= cheq_ter->importe_ch
	  if chs==5
             xdev:= ascan(agrilla,{|x| x[1]==fstday(cheq_ter->dev_fecout)})
             if xdev==0
                aAdd(agrilla,{fstday(cheq_ter->dev_fecout),0,0,0,0,0,0,0})
      	        xdev:= len(aGrilla)
             endif       
             aGrilla[xdev,6]+= cheq_ter->importe_ch
	  endif
	  if str(chs,1)$"67" //en abogado
             xdev:= ascan(agrilla,{|x| x[1]==fstday(fia)})
             if xdev==0
                aAdd(agrilla,{fstday(fia),0,0,0,0,0,0,0})
      	        xdev:= len(aGrilla)
             endif       
             aGrilla[xdev,7]+= cheq_ter->importe_ch
	  endif
	  if chs==7 //recup abog
             xdev:= ascan(agrilla,{|x| x[1]==fstday(fe)})
             if xdev==0
                aAdd(agrilla,{fstday(fe),0,0,0,0,0,0,0})
      	        xdev:= len(aGrilla)
             endif       
             aGrilla[xdev,8]+= cheq_ter->importe_ch
	  endif
       endif
       
       if !empty(fe)
          xpos:= ascan(agrilla,{|x| x[1]==fstday(fe)})
          if xpos==0
             aAdd(agrilla,{fstday(fe),0,0,0,0,0,0,0})
   	     xpos:= len(aGrilla)
          endif
       else     
          cl2:= cheq_ter->cli2
	  if cheq_ter->cli2==0 .or. cheq_ter->cliente==cheq_ter->cli2
	     cl2:= 0
	  endif 
          xv2:= ascan(avencCli2,{|x| x[1]==cl2})
          if xv2==0
             aAdd(avencCli2,{cl2,0,0,0,0})
   	     xv2:= len(avencCli2)
          endif
          xv:= ascan(avenc,{|x| x[1]==cheq_ter->vtocheque})
          if xv==0
             aAdd(avenc,{cheq_ter->vtocheque,0,0,0,0})
   	     xv:= len(avenc)
          endif
	  do case
	  case chs==1 
	     //en cartera
	     avenc[xv,2]+= cheq_ter->importe_ch
	     avencCli2[xv2,2]+= cheq_ter->importe_ch
	  case chs==2
	     //en transito
	     avenc[xv,3]+= cheq_ter->importe_ch
	     avencCli2[xv2,3]+= cheq_ter->importe_ch
	  case chs==4
	     //devuelto
	     avenc[xv,4]+= cheq_ter->importe_ch
	     avencCli2[xv2,4]+= cheq_ter->importe_ch
	  case chs==6
	     //abogado
	     avenc[xv,5]+= cheq_ter->importe_ch
	     avencCli2[xv2,5]+= cheq_ter->importe_ch
	  endcase     
       endif

       if str(chs,1)$'1246'
          //el cheque esta en cartera
          aGrilla[xpos,4]+= cheq_ter->importe_ch
       else      
          //el cheque egreso
          aGrilla[xpos,3]+= cheq_ter->importe_ch
       endif    

       cheq_ter->(dbskip())
    enddo
    
    aGrilla:= aSort(aGrilla,,,{|x,y| x[1]<=y[1]})
    aVenc:= aSort(aVenc,,,{|x,y| x[1]<=y[1]})
    aVencCli2:= aSort(aVencCli2,,,{|x,y| x[1]<=y[1]})
    
    startprn(,1)
    ? "Cuenta:",str(xcli,8),fcli->nombre,date(),time()
    setcomp(.t.)
    ? "Periodo      Ingresos      Egresos        Saldo Ing.En Cart. Ch.Devueltos Ch Recupera.   Ch.Abogado Ch Recup.Abo.       Saldo" 
    ? "-----------------------------------------------------------------------------------------------------------------------------"
     //12 12 12 123456789012 123456789012 123456789012 123456789012 123456789012 123456789012 123456789012 123456789012 123456789012
    xsaldo:= 0
    xsaldodev:= 0
    xtot1:= xtot2:= xtot3:= xtot4:= xtot5:= xtot6:= xtot7:= 0
    for xpos:= 1 to len(aGrilla)
       xsaldo+= aGrilla[xpos,2]
       xsaldo-= aGrilla[xpos,3]
       xsaldodev+= aGrilla[xpos,5]
       xsaldodev-= aGrilla[xpos,6]
       xsaldodev-= aGrilla[xpos,8]
       ? aGrilla[xpos,1],str(aGrilla[xpos,2],12,2),str(aGrilla[xpos,3],12,2),str(xsaldo,12,2),str(aGrilla[xpos,4],12,2),str(aGrilla[xpos,5],12,2),str(aGrilla[xpos,6],12,2),str(aGrilla[xpos,7],12,2),str(aGrilla[xpos,8],12,2),str(xsaldodev,12,2)
       xtot1+= aGrilla[xpos,2]
       xtot2+= aGrilla[xpos,3]
       xtot3+= aGrilla[xpos,4]
       xtot4+= aGrilla[xpos,5]
       xtot5+= aGrilla[xpos,6]
       xtot6+= aGrilla[xpos,7]
       xtot7+= aGrilla[xpos,8]
    endfor
    ? "------------------------------------------------------------------------"
    ? "Total:  ",str(xtot1,12,2),str(xtot2,12,2),space(12),str(xtot3,12,2),str(xtot4,12,2),str(xtot5,12,2),str(xtot6,12,2),str(xtot7,12,2),str(xtot4-xtot5-xtot7,12,2)
    setcomp(.f.)
    eject
    ? "Cuenta:",str(xcli,8),fcli->nombre,date(),time()
    ? "Vencim.    En Cartera  En Transito Dev.S/Recup.   En Abogado        Total        Saldo" 
    // 12 12 12 123456789012 123456789012 123456789012 123456789012 123456789012 123456789012
    ? "-------------------------------------------------------------------------------------"
    xsaldo:= 0
    xtot1:= xtot2:= xtot3:= xtot4:= 0
    for xpos:= 1 to len(aVenc)
       xsaldo+= aVenc[xpos,2]+aVenc[xpos,3]+aVenc[xpos,4]+aVenc[xpos,5]
       ? aVenc[xpos,1],str(aVenc[xpos,2],12,2),str(aVenc[xpos,3],12,2),str(aVenc[xpos,4],12,2),str(aVenc[xpos,5],12,2),str(aVenc[xpos,2]+aVenc[xpos,3]+aVenc[xpos,4]+aVenc[xpos,5],12,2),str(xsaldo,12,2)
       xtot1+= aVenc[xpos,2]
       xtot2+= aVenc[xpos,3]
       xtot3+= aVenc[xpos,4]
       xtot4+= aVenc[xpos,5]
    endfor
    ? "------------------------------------------------------------------------"
    ? "Total:  ",str(xtot1,12,2),str(xtot2,12,2),str(xtot3,12,2),str(xtot4,12,2),str(xtot1+xtot2+xtot3+xtot4,12,2)
    eject
    ? "Cuenta:",str(xcli,8),fcli->nombre,date(),time()
    ? "Librador                                   En Cartera  En Transito Dev.S/Recup.   En Abogado        Total        Saldo" 
    // 12 12 12 123456789012 123456789012 123456789012 123456789012 123456789012
    ? "------------------------------------------------------------------------"
    xsaldo:= 0
    xtot1:= xtot2:= xtot3:= xtot4:= 0
    for xpos:= 1 to len(aVencCli2)
       xsaldo+= aVencCli2[xpos,2]+aVencCli2[xpos,3]+aVencCli2[xpos,4]
       fcli->(cmpreturn(aVencCli2[xpos,1],,1,.f.))
       ? fcli->nombre,str(aVencCli2[xpos,2],12,2),str(aVencCli2[xpos,3],12,2),str(aVencCli2[xpos,4],12,2),str(aVencCli2[xpos,5],12,2),str(aVencCli2[xpos,2]+aVencCli2[xpos,3]+aVencCli2[xpos,4]+aVencCli2[xpos,5],12,2),str(xsaldo,12,2)
       xtot1+= aVencCli2[xpos,2]
       xtot2+= aVencCli2[xpos,3]
       xtot3+= aVenccli2[xpos,4]
       xtot4+= aVenccli2[xpos,5]
    endfor
    ? "Total:                                  ",str(xtot1,12,2),str(xtot2,12,2),str(xtot3,12,2),str(xtot4,12,2),str(xtot1+xtot2+xtot3+xtot4,12,2)
    eject

    endprn()
enddo

Return

Function ObsCh()
local r:= row()
local c:= col()
@ 1,1 Say " Cliente: "+chCli()
@ 2,1 Say "Librador: "+chLib()
setpos(r,c)
Return ""

Function chCli(x)
ifnil(@x,Cheq_Ter->cliente)
If fCli->(DbSeek(x,.F.)) .and. x<>0
  Return PadR((Str(x,8)+"-"+AllTrim(fCli->NOMBRE))+if(empty(fcli->obsche),""," /"+alltrim(fcli->obsche)),50)
Endif
Return PadR(Str(x,8)+"-No Registrado ",50)

Function chLib(x,c)
ifnil(@x,Cheq_Ter->cli2)
ifnil(@c,Cheq_Ter->cliente)
if c<>x .and. x<>0
   If fCli->(DbSeek(x,.F.))
     Return PadR((Str(x,8)+"-"+AllTrim(fCli->NOMBRE))+if(empty(fcli->obsche),""," /"+alltrim(fcli->obsche)),50)
   Else
     Return PadR((Str(x,8)+"-No Registrado "),50)
   Endif
endif
return Space(50)


Function chProp(nCHProp,aChProp,cCh,cCta)
Local rta:= .t.
Local GetList:= {}
Local scr:= SaveScreen()
Local aStru:= {}
Local auxdbf
Local aDatos:= {}
Local nTotal:= 0

if nChProp<=0
   aChProp:= {}
   nChProp:= 0
   return .t.
endif

if cCH<>nil
   if !empty(cch)
      if mae_bank->(cmpreturn(cch,,2,.f.))
         Error("Cheque ya registrado")
         aChProp:= {}
         nChProp:= 0
         return .f.
      else
         xop:= confirm("Cuenta Bancaria",{"Elija una","810-Bisel","840-Roela","815-Roela Imp","870-Mercado Pago"})
         if xop<2
            aChProp:= {}
            nChProp:= 0
            return .f.
         endif
         if cCta==nil
            aChProp:= {}
            do case
            case xop==5
               _auxCta:= "870       "
            case xop==4
               _auxCta:= "815       "
            case xop==2
               _auxCta:= "810       "
            otherwise
               _auxCta:= "840       "
            endcase
            aAdd(aChProp,{cch,_auxcta,nChProp,mydate(),nChProp})
            cch:= space(10)
            return .t.
         else
            aChProp:= {}
            do case
            case xop==5
               cCta:= "870       "
            case xop==4
               cCta:= "815       "
            case xop==2
               cCta:= "810       "
            otherwise
               cCta:= "840       "
            endcase
            return .t.
         endif
      endif
   endif
endif

aAdd(aStru, {"ctabanc"  ,"C",10,0})
aAdd(aStru, {"nrocheque","C",10,0})
aAdd(aStru, {"importe"  ,"N",12,2})
aAdd(aStru, {"vencim"   ,"D", 8,0})

auxdbf:= getnomdbfaux("chq",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"CHQTMP")
For i:= 1 to len(aChProp)
   chqtmp->(ndbappend())
   chqtmp->nrocheque:= aChProp[i,1]
   chqtmp->ctabanc  := aChProp[i,2]
   chqtmp->importe  := aChProp[i,3]
   chqtmp->vencim   := aChProp[i,4]
EndFor
For i:= 1 to 20
   chqtmp->(ndbappend())
endfor
chqtmp->(dbGoTop())

//            titulo                      campo
aAdd(aDatos,{"CTA.BANC."           ,"M","CTABANC"        ,"@!"        ,".T.","ayuBancos2(CTABANC)",Nil   })
aAdd(aDatos,{"NROCHEQUE"           ,"M","NROCHEQUE"      ,"@!"        ,".T.","valichProp()"       ,Nil   })
aAdd(aDatos,{"IMPORTE"             ,"M","IMPORTE"        ,"999999999.99",".T.",".T."                ,Nil   })
aAdd(aDatos,{"VENCIMIENTO"         ,"M","VENCIM"         ,""          ,".T.",".T."                ,Nil   })

chqtmp->(abmTabla(,,,,aDatos,0,,))
nTotal:= 0
aChProp:= {}
chqtmp->(dbGoTop())
while chqtmp->(!Eof())
   if !empty(chqtmp->ctabanc) .and. !Empty(chqtmp->nrocheque) .and. !Empty(chqtmp->importe) .and. !Empty(chqtmp->vencim)
      aAdd(aChProp,{chqtmp->nrocheque,chqtmp->ctabanc,chqtmp->importe,chqtmp->vencim})
      nTotal+= chqtmp->importe
   endif
   chqtmp->(DbSkip())
enddo
CHQTMP->(Nuse())
ferase(auxdbf)
restore Screen From Scr
Return Round(nChProp,2)==Round(nTotal,2)

Function valichProp()
local rta
//se valida que no exista en el maestro de cheques
mae_bank->(dbSetOrder(2))
if mae_bank->(dbSeek(chqtmp->nrocheque,.f.))
   rta:= .f.
else
   rta:= .t.
endif
return rta


Function asiMovBco(xnota,xctaban,fec,xde,xha,xid,xvto,xconf,xcta2,xiva,xretgan,xivaadi,xnromov,xibmuni,xperc_ret,xctatemp)
local aParam:= {}
Local nInterno:= 0
Local xcta:= val(tab_Banc->(cmpreturn(xctaban,{|| TB_CODCAJA},1,.f.)))
ifnil(@xctatemp,0) //940
ifnil(@xiva,0)
ifnil(@xnromov,0)
nInterno:= ActRecurso(46)
xInterno:= ActRecurso(47)
aAdd(aParam,{"NINTERNO",nInterno})
aAdd(aParam,{"XINTERNO",xInterno})
ifnil(@xcta2,0)
ifnil(@xretgan,0)
ifnil(@xivaadi,0)
ifnil(@xibmuni,0)
ifnil(@xperc_ret,0)
aAdd(aParam,{"PARAMETROS",xnota,xctaban,fec,xde,xha,xid,xvto,xconf,xcta2,xiva,xretgan,xivaadi,xnromov,xibmuni,xperc_ret,xctatemp})
qpr("ASIMOVBCO",aParam)
Return nInterno

Function asiTempoBco(xnota,xctaban,fec,ximporte)
local aParam:= {}
Local nInterno:= 0
nInterno:= ActRecurso(46)
xInterno:= ActRecurso(47)
aAdd(aParam,{"NINTERNO",nInterno})
aAdd(aParam,{"XINTERNO",xInterno})
aAdd(aParam,{"PARAMETROS",xnota,xctaban,fec,ximporte})
qpr("ASITEMPOBCO",aParam)
Return nInterno


Function asiBco(xnota,xctaban,fec,ximpo,xid,xvto,xnota2,aParam)
Local nInterno:= 0
Local xcta:= val(tab_Banc->(cmpreturn(xctaban,{|| TB_CODCAJA},1,.f.)))
if aParam==nil
   aParam:= {}
endif
ifnil(@xnota2,"(ET)"+xnota)
nInterno:= ActRecurso(46)
xInterno:= ActRecurso(47)
aAdd(aParam,{"NINTERNO",nInterno})
aAdd(aParam,{"XINTERNO",xInterno})
aAdd(aParam,{"PARAMETROS",xnota,xctaban,fec,ximpo,xid,xvto,xnota2})
qpr("ASIBCO",aParam)
//xActuCaja(xcta,fec,ximpo,0,xnota,xid,nInterno,.F.,,xvto,xInterno)
//xActuCaja(897,fec,0,ximpo,xnota2,xid,nInterno,.F.,,xvto,xInterno) //cheque en transito
Return nInterno

FUNCTION xActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
local ca:= select()
if !(codi==0 .or. de+ha==0)
   ifnil(@mNro_Op,0)
   ifnil(@mNro_Rec,0)
   ActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
   select (ca)
endif
return nil

Function AyuCheqCli(nCheq)
Local rta
if empty(nCheq)
   rta:= .t.
else
   if cheq_ter->(cmpreturn(ncheq,,2,.f.))
      if cheq_ter->nrodeop==1
         if empty(cheq_ter->egreso_che)
            rta:= .t.
         else
            Error("cheque ya egreso el dia "+dtoc(cheq_ter->egreso_che))
            rta:= .f.
         endif
      else
         Error("cheque no es de un cliente","para ser aplicado a una cuenta")
         rta:= .f.
      endif
   else
      Error("cheque no registrado")
      rta:= .f.
   endif
endif
Return rta

Procedure CargaTransf()
   local scr:= saveScreen()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
      xcomp:= space(14)
      xbanco1:= space(10)
      xbanco2:= space(10)
      xmonto:= 0
      nRecu(5,5,20,70,"TRANSFERENCIAS A CUENTAS PROPIAS")
      @ 8,6 Say "COMPROB..:" get xcomp     Picture "@!" valid !empty(xcomp)
      @ 9,6 Say "B.Origen.:" get xbanco1   Picture "@!" valid ayuBancos(@xbanco1)
      @10,6 Say "B.Destino:" get xbanco2   Picture "@!" valid ayuBancos(@xbanco2)
      @11,6 Say "MONTO....:" get xmonto    Picture "999999999.99" valid xmonto>0
      read
      if lastkey()==27
         exit
      endif

      xid1:= ActRecurso(43)

      ctaban->(ndbAppend())
      ctaban->nromov  := xid1
      ctaban->ctabanc := xbanco1
      ctaban->fecemis := myDate()
      ctaban->fecacre := myDate()
      ctaban->fecconf := myDate()
      ctaban->compid  := xcomp
      ctaban->codmov  := "T.O"
      ctaban->haber    := xmonto
      ctaban->detalle := "TRANSFERENCIA A "+xbanco2
      xnota:= "TR.a "+alltrim(xbanco2)+" "+alltrim(xcomp)

      nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,,,,,ctaban->nromov)
      CtaBan->NroInt := nInterno

      xid2:= ActRecurso(43)

      ctaban->(ndbAppend())
      ctaban->nromov  := xid2
      ctaban->ctabanc := xbanco2
      ctaban->fecemis := myDate()
      ctaban->fecacre := myDate()
      ctaban->fecconf := myDate()
      ctaban->compid  := xcomp
      ctaban->codmov  := "T.D"
      ctaban->debe   := xmonto
      ctaban->detalle := "TRANSFERENCIA DESDE "+xbanco1
      xnota:= "TR.desde "+alltrim(xbanco1)+" "+alltrim(xcomp)

      nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,,,,,ctaban->nromov)
      CtaBan->NroInt := nInterno

      dbunlockall()
      dbcommitall()

      Error("MOVIMIENTO REGISTRADO N§ "+Str(xid1,7)+"/"+str(xid2,7))
   enddo
   restore Screen From Scr
   Return
   

Procedure CargaDepos()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xcomp:= space(14)
   xbanco:= space(10)
   xmonto:= 0
   xdepext:= " "
   nCheq:= space(10)
   nRecu(5,5,20,70,"DEPOSITOS EN EFECTIVO/EXTRACCIONES")
   @ 8,6 Say "COMPROB:" get xcomp Picture "@!" valid !empty(xcomp)
   @ 9,6 Say "BANCO..:" get xbanco Picture "@!" valid ayuBancos(@xbanco)
   @10,6 Say "MONTO..:" get xmonto Picture "99999999999.99" valid xmonto>0
   @11,6 Say "DEP./EXTR.:" get xdepext Picture "!" valid xdepext$"DE"
   @12,6 Say "CHEQ.CLIENTES:" get nCheq Picture "@!" when xdepext$"D" valid AyuCheqCli(nCheq)
   read
   if lastkey()==27
      exit
   endif
   if !empty(ncheq)
      if cheq_ter->(cmpreturn(nCheq,,2,.f.))
         if round(cheq_ter->importe_ch,2)<>round(xmonto,2)
            Error("Error en monto","monto del cheque: "+str(cheq_ter->importe_ch))
            Loop
         endif
         cheq_ter->(nrlock())
         cheq_ter->egreso_che:= myDate()
         cheq_ter->depos_cta:= xbanco
      endif
   endif
   xid:= ActRecurso(43)
   depobco->(ndbAppend())
   depobco->ID         := xid
   depobco->FECHA      := myDate()
   depobco->HORA       := time()
   depobco->NROCOMP    := xcomp
   depobco->MONTO      := xmonto
   depobco->BCO        := xbanco
   depobco->DEPEXT     := xdepext
   depobco->MONEDA     := tab_banc->tb_moneda
   ctaban->(ndbAppend())
   ctaban->nromov  := xid
   ctaban->ctabanc := xbanco
   ctaban->fecemis := myDate()
   ctaban->fecacre := myDate()
   ctaban->fecconf := myDate()
   ctaban->compid  := xcomp
   if xdepext=="D"
      ctaban->codmov  := "DEP"
      ctaban->debe    := xmonto
      do case
      case tab_banc->tb_moneda=="D"
         ctaban->detalle := "DEPOSITO EN DOLARES "+ncheq
      case tab_banc->tb_moneda=="B"
         ctaban->detalle := "DEPOSITO EN BONOS "+ncheq
      otherwise
         ctaban->detalle := "DEPOSITO EN EFECTIVO "+ncheq
      endcase
      xnota:= "DEP.EF. "+xcomp
      if !empty(ncheq)
         xnota+= "/CH:"+ncheq
      endif
   else
      ctaban->codmov  := "EXT"
      ctaban->haber   := xmonto
      do case
      case tab_banc->tb_moneda=="D"
         ctaban->detalle := "EXTRACCION PARA CAJA DOLARES"
      case tab_banc->tb_moneda=="B"
         ctaban->detalle := "EXTRACCION PARA CAJA BONOS"
      otherwise
         ctaban->detalle := "EXTRACCION PARA CAJA EFECTIVO"
      endcase
      xnota:= "EXTR.EF. "+xcomp
   endif
   nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,,,,,ctaban->nromov)
   CtaBan->NroInt := nInterno
   dbunlockall()
   dbcommitall()
   Error("MOVIMIENTO REGISTRADO N§ "+Str(xid,7))
enddo
restore Screen From Scr
Return

Procedure CambioMoneda()
local scr:= saveScreen()
local ip:= 0
local id:= 0
local ib:= 0
local ep:= 0
local ed:= 0
local eb:= 0
local xid:= 0
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP") .or. Autorizado("SUPER"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
enadmin:= .f.
Accesototal:= Autorizado("EXTRASUP")
if accesototal
   enadmin:= confirm("Canje de Valores en:",{"Administracion","Caja"})==1
   if lastkey()==27
      return
   endif
endif
While .t.
   sMotivo:= Space(40)
   ip:= 0
   id:= 0
   ib:= 0
   ibn:= 0
   ie:= 0
   ep:= 0
   ed:= 0
   eb:= 0
   ebn:= 0
   ee:= 0
   nRecu(5,5,20,70,"CAMBIO MONEDA")
   @ 8,6 Say "          INGRESO     EGRESO"
   if Accesototal
      @ 9,6 Say "PESOS:" Get iP Picture "9999999.99" valid iP>=0
      @10,6 Say "DOLAR:" Get iD Picture "9999999.99" valid iD>=0
   endif
   if enadmin
      @11,6 Say "EUROS:" Get iE Picture "9999999.99" valid iE>=0
   endif
   @ 9,25 Get eP Picture "9999999.99" valid eP>=0
   if Accesototal
      @10,25 Get eD Picture "9999999.99" valid eD>=0
      if enadmin
         @11,25 Get eE Picture "9999999.99" valid eE>=0
      endif
   endif
   @13,6 Say "Obs:" Get sMotivo Picture "@!"
   read
   if lastkey()==27
      exit
   endif
   if !AccesoTotal
      if round(iB+IBN,2)<Round(eP,2)
         Error("Error en Cotizacion","verifique")
         Loop
      endif
   endif
   if round(ip+id+ib+ibn+ie,2)<>round(ep+ed+eb+ebn+ee,2)
      error("Diferencia de Cotizacion",Str(round(ip+id+ib+ibn+ie,2)-round(ep+ed+eb+ebn+ee,2),10,2))
   endif
   if confirm("Confirma operacion",{"Si","No"})==1
      if enadmin
         xid:= ActRecurso(56)
         transval->(ndbAppend())
         transval->ID         := xid
         transval->FECHA      := myDate()
         transval->HORA       := time()
         transval->INGEGR     := "C"
         transval->PESOS      := iP-eP
         transval->DOLAR      := iD-eD
         transval->EUROS      := iE-eE
         transval->BONOS      := iB-eB
         transval->LECOP      := iBN-eBN
         transval->OBS        := sMotivo
         transval->USERID     := n_userid()
         transval->SUCURSAL   := 0
         transval->DESTINO    := 0
      else
         transf->(ndbAppend())
         xid:= actRecurso(55)
         transf->id         := xid
         transf->FECHA      := myDate()
         transf->HORA       := time()
         transf->ipesos     := ip
         transf->idolar     := id
         transf->ibonos     := ib
         transf->ilecop     := ibn
         transf->epesos     := ep
         transf->edolar     := ed
         transf->ebonos     := eb
         transf->elecop     := ebn
         transf->motivo     := smotivo
         transf->userid     := n_userid()
         prnCambio(xid,transf->FECHA,transf->ipesos,transf->idolar,transf->ibonos,transf->ilecop,transf->epesos,transf->edolar,transf->ebonos,transf->elecop,transf->motivo,transf->userid)
      endif
      dbunlockall()
      dbcommitall()
      Error("MOVIMIENTO REGISTRADO N§ "+Str(xid,7))
   endif
enddo
restore Screen From Scr
Return

Function prnCambio(xid,fec,ip,id,ib,ibn,ep,ed,eb,ebn,smotivo,xui)
local fh
dbcommitall()
menDesde("Aguarde hasta que se imprima la tira")
while file(__tiraaux)
   hb_idlestate()
enddo
fh:= fCreate(__tiraaux)
fWrite(fh,"Tira: "+Str(xid,10)+""+chr(13)+chr(10))
fWrite(fh,"TRANSFERENCIA  Fecha:"+dtoc(fec)+""+chr(13)+chr(10))
If !empty(sMotivo)
   fWrite(fh,sMotivo+""+chr(13)+chr(10))
endif
fWrite(fh,"INGRESO Pesos: "+Str(ip,10,2)+""+chr(13)+chr(10))
fWrite(fh,"        Dolar: "+Str(id,10,2)+""+chr(13)+chr(10))
//fWrite(fh,"        Bonos: "+Str(ib,10,2)+""+chr(13)+chr(10))
//fWrite(fh,"        LECOP: "+Str(ibn,10,2)+""+chr(13)+chr(10))
fWrite(fh,"EGRESO  Pesos: "+Str(ep,10,2)+""+chr(13)+chr(10))
fWrite(fh,"        Dolar: "+Str(ed,10,2)+""+chr(13)+chr(10))
//fWrite(fh,"        Bonos: "+Str(eb,10,2)+""+chr(13)+chr(10))
//fWrite(fh,"        LECOP: "+Str(ebn,10,2)+""+chr(13)+chr(10))
if round(ip+id+ib+ibn,2)<>round(ep+ed+eb+ebn,2)
   fWrite(fh,"CAMBIO COTIZA: "+Str(round(ip+id+ib+ibn,2)-round(ep+ed+eb+ebn,2),10,2)+""+chr(13)+chr(10))
endif
fWrite(fh,"Cargado Por: "+n_whoami(xui)+""+chr(13)+chr(10))
fClose(fh)
grabatira(__tiraaux)
__t:= spooler_tira(__tiraaux,__tira)
menhasta()
Return

Procedure IngEgr()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xcomp:= space(14)
   xdeta:= space(25)
   xmonto:= 0
   xingegr:= " "
   xtipo:= 0
   nRecu(5,5,20,70,"INGRESOS/EGRESOS VARIOS")
   @ 8,6 Say "ING/EGR:" get xingegr Picture "!" valid xingegr$"IE"
   @ 9,6 Say "TIPO...:" get xTipo Picture "99999" valid {|| xx:= ayugastos(xTipo,xingegr), xdeta:= padr(tipogas->descrip,25),xx}
   @10,6 Say "COMPROB." get xcomp Picture "@!"
   @11,6 Say "DETALLE:" get xdeta Picture "@!" valid !empty(xdeta)
   @12,6 Say "MONTO..:" get xmonto Picture "9999999.99" valid xmonto>0
   read
   if lastkey()==27
      exit
   endif
   aFP:= FormaPago(xMonto,0,.t.,.t.,.f.,0,.t.)
   if empty(aFP)
      Loop
   endif
   xid:= ActRecurso(42)
   if xtipo==835
      //cuenta de roman
      if xingegr=="I"
         addmoviRM("",0,xmonto,0,"DEPOSITO NRO:"+alltrim(str(xid,10)))
      else	
         addmoviRM("",0,0,xmonto,"RETIRO NRO:"+alltrim(str(xid,10)))
      endif	
   endif
   xacumula:= .f.
   if xtipo==60 .and. xingegr=="I"
      movcaja->(dbseek(dtos(mydate()),.f.))
      while movcaja->(!eof() .and. fecha==mydate())
         if movcaja->tipogas==60 .and. movcaja->INGEGR=="I" .and. movcaja->CAJA==__caja
	    xacumula:= .t.
	    exit
	 endif
	 movcaja->(dbskip())
      enddo
      if xacumula
         movcaja->(nrlock())
      else
         movcaja->(ndbAppend())
      endif
   else
      movcaja->(ndbAppend())
   endif
   movcaja->ID         := xid
   movcaja->CAJA       := __caja
   movcaja->TIPOGAS    := xtipo
   movcaja->FECHA      := myDate()
   movcaja->HORA       := time()
   movcaja->INGEGR     := xingegr
   movcaja->NROCOMP    := xcomp
   movcaja->DESCRIP    := xdeta
   movcaja->MONTO      := movcaja->MONTO+xmonto
   movcaja->pesos := movcaja->pesos+aFP[3]
   movcaja->dolar := movcaja->dolar+aFP[4]
   movcaja->bonos := movcaja->bonos+aFP[5]
   movcaja->lecop := movcaja->lecop+aFP[14]
   movcaja->userid:= n_userid()
   movcaja->numtira:= prntira(aFP,alltrim(str(movcaja->id)),movcaja->fecha,if(xingegr=="I","ING.","EGR.")+alltrim(xdeta),,.t.,n_userid())
   dbunlockall()
   dbcommitall()
   Error("MOVIMIENTO REGISTRADO N§ "+Str(xid,7))
enddo
restore Screen From Scr
Return

Procedure GastosBanc()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xFecha:= myDate()
   xcomp:= 0
   xdeta:= space(25)
   xcomi:= 0
   xmonto:= 0
   xexento:= 0
   xibmuni:= 0
   xretgan:= 0
   xleyche:= 0
   xingbru:= 0
   xivaadi:= 0
   xperc_ret:= 0
   xneto:= 0
   xiva:= 0
   xDebCre:= " "
   xBanco:= space(10)
   nRecu(5,5,22,70,"GASTOS/DEBITOS E INT.GANADOS BANCARIOS")
   @ 8,6 Say "BANCO..:" get xbanco Picture "@!" valid ayuBancos(@xbanco)
   //@ 9,6 Say "COMPROB." get xcomp Picture "99999999" Valid !Empty(xcomp)
   @10,6 Say "FECHA..." get xFecha Valid !Empty(xFecha)
   @11,6 Say "DETALLE:" get xdeta Picture "@!" valid !empty(xdeta)
   @12,6 Say "NETO...:" get xneto  Picture "9999999.99" valid xneto>=0
   @13,6 Say "IVA....:" get xiva Picture "9999999.99" valid xiva>=0
   @14,6 Say "EXENTO.:" get xexento Picture "9999999.99" valid xexento>=0
   @15,6 Say "PER.RET:" get xperc_ret Picture "9999999.99" valid xperc_ret>=0
   //@15,6 Say "IVA ADI:" get xivaadi Picture "9999999.99" valid xivaadi>=0 //no se usa mas 24/07/2019
   @16,6 Say "RET.GAN:" get xretgan Picture "9999999.99" valid xretgan>=0
   @17,6 Say "COMI...:" get xcomi   Picture "9999999.99" valid xcomi>=0
   @18,6 Say "LEY CH.:" get xleyche Picture "9999999.99" valid xleyche>=0
   @19,6 Say "ING.BRU:" get xingbru Picture "9999999.99" valid xingbru>=0
   @20,6 Say "I.B.MUN:" get xibmuni Picture "9999999.99" valid xibmuni>=0
   @21,6 Say "DEB/CRE:" get xDebCre Picture "!" valid xDebCre$"DC"
   read
   if lastkey()==27
      exit
   endif
	tab_Banc->(cmpreturn(xbanco,,1,.f.))
	proveed->(cmpreturn(tab_banc->tb_proveed,,1,.f.))
	//armar el comprobante
	xcomp:= 0
	xpref:= val(right(str(year(xfecha)),2))
	//xnum:= day(xfecha)
   xnum:= val(strzero(month(xfecha),2)+strzero(day(xfecha),2))
   auxnum:= xnum
	_rep:= 0
	while .t.
		xnum:= val(strzero(_rep,2)+strzero(month(xfecha),2)+strzero(day(xfecha),2))
		xcomp:= val(strzero(_rep,2)+strzero(xpref,2)+strzero(auxnum,4))
		if !compras->(cmpreturn(str(proveed->id)+"A"+str(xpref,5)+str(xnum,8),,1,.f.))
			exit
		endif
		_rep++
	enddo
   amsg:= {}
   if xcomi<>0
      xneto+= xcomi
      xiva+= xcomi*.21
      xneto:= round(xneto,2)
      xiva:= round(xiva,2)
   endif
   if xleyche<>0
      xid:= ActRecurso(43)
      decrbco->(ndbAppend())
      decrbco->ID         := xid
      decrbco->FECHA      := myDate()
      decrbco->HORA       := time()
      decrbco->FECCOMP    := xfecha
      decrbco->NROCOMP    := alltrim(str(xcomp))
      decrbco->MONTO      := xleyche
      decrbco->BCO        := xbanco
      decrbco->DETALLE    := "LCH.> "+xdeta
      decrbco->DEBCRE     := xDebCre
      ctaban->(ndbAppend())
      ctaban->nromov  := xID
      ctaban->ctabanc := xBanco
      ctaban->fecemis := xfecha
      ctaban->fecacre := xfecha
      ctaban->fecconf := myDate()
      ctaban->compid  := alltrim(str(xComp))
      ctaban->detalle := xDeta
      if xDebCre=="D"
         ctaban->codmov  := "LCH"
         ctaban->haber   := xLeyChe
         xnota:= "LCH.>"+alltrim(str(xComp))+"/"+xDeta
      else
         ctaban->codmov  := "ALC"
         ctaban->debe    := xLeyChe
         xnota:= "ANU.LCH.>"+alltrim(str(xComp))+"/"+xDeta
      endif
      xcta:= 924
      xsigno:= 1
      xtc:= 1                                                                                               
      nInterno:= asiMovBco(xnota,ctaban->ctabanc,xFecha,ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,xcta,0,0,0,ctaban->nromov)
      CtaBan->NroInt := nInterno

      dbunlockall()
      dbcommitall()
      //Error("MOVIMIENTO REGISTRADO "+Str(xid,10))
      aAdd(amsg,"MOV LEY DE CHEQUES "+Str(xid,10))

   endif
   if xingbru<>0
      xid:= ActRecurso(43)
      decrbco->(ndbAppend())
      decrbco->ID         := xid
      decrbco->FECHA      := myDate()
      decrbco->HORA       := time()
      decrbco->FECCOMP    := xfecha
      decrbco->NROCOMP    := alltrim(str(xcomp))
      decrbco->MONTO      := xingbru
      decrbco->BCO        := xbanco
      decrbco->DETALLE    := "IBR.> "+xdeta
      decrbco->DEBCRE     := xDebCre
      ctaban->(ndbAppend())
      ctaban->nromov  := xID
      ctaban->ctabanc := xBanco
      ctaban->fecemis := xfecha
      ctaban->fecacre := xfecha
      ctaban->fecconf := myDate()
      ctaban->compid  := alltrim(str(xComp))
      ctaban->detalle := xDeta
      if xdebcre=="D"
         ctaban->codmov  := "IBR"
         ctaban->haber   := xIngBru
         xnota:= "IBR.>"+alltrim(str(xComp))+"/"+xDeta
      else
         ctaban->codmov  := "AIB"
         ctaban->debe    := xIngBru
         xnota:= "ANU.IBR.>"+alltrim(str(xComp))+"/"+xDeta
      endif
      xcta:= 925
      xsigno:= 1
      xtc:= 1
      nInterno:= asiMovBco(xnota,ctaban->ctabanc,xFecha,ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,xcta,0,0,0,ctaban->nromov)
      CtaBan->NroInt := nInterno

      dbunlockall()
      dbcommitall()
      //Error("MOVIMIENTO REGISTRADO "+Str(xid,10))
      aAdd(amsg,"MOV ING.BRUTOS "+Str(xid,10))

   endif

   if xneto+xiva+xexento+xibmuni+xretgan+xivaadi+xperc_ret<=0
      loop
   endif
   xmonto:= xneto+xiva+xexento+xibmuni+xretgan+xivaadi+xperc_ret
   if xiva+xivaadi+xretgan+xibmuni+xperc_ret<>0
      xperi:= strtran(str(month(xFecha),2)+"/"+str(year(xFecha),4)," ","0")
      if fstday(xFecha) <= param->cierrecomp
         //si el libro esta cerrado
         //poner en el libro abierto
         xfecic:= lstday(param->cierrecomp)+1
         xperi:= strtran(str(month(xFecic),2)+"/"+str(year(xFecic),4)," ","0")
         //Error("Cargando para libro IVA Compras "+xperi)
      	 aAdd(amsg,"IMPUESTOS CARGADOS EN LIBRO IVA "+xperi)
      endif
   endif
   xid:= ActRecurso(43)
   decrbco->(ndbAppend())
   decrbco->ID         := xid
   decrbco->FECHA      := myDate()
   decrbco->HORA       := time()
   decrbco->FECCOMP    := xfecha
   decrbco->NROCOMP    := alltrim(str(xcomp))
   decrbco->MONTO      := xmonto
   decrbco->RETGAN     := xretgan
   decrbco->RETIVA     := xperc_ret
   decrbco->IVAADI     := xivaadi
   decrbco->IBMUNI     := xibmuni
   decrbco->BCO        := xbanco
   decrbco->DETALLE    := xdeta
   decrbco->DEBCRE     := xdebcre
   ctaban->(ndbAppend())
   ctaban->nromov  := xID
   ctaban->ctabanc := xBanco
   ctaban->fecemis := xfecha
   ctaban->fecacre := xfecha
   ctaban->fecconf := myDate()
   ctaban->compid  := alltrim(str(xComp))
   ctaban->detalle := xDeta
   if xDebCre=="D"
      ctaban->codmov  := "DEB"
      ctaban->haber   := xMonto
      xnota:= "DEB.>"+alltrim(str(xComp))+"/"+xDeta
      xcta:= 911
      xsigno:= 1
      xtc:= 1
   else
      ctaban->codmov  := "CRE"
      ctaban->debe    := xMonto
      xnota:= "CRED.>"+alltrim(str(xComp))+"/"+xDeta
      xcta:= 434
      xtc:= 2
      xsigno:= -1
   endif
   if xiva+xivaadi+xretgan+xibmuni+xperc_ret<>0
      tab_Banc->(cmpreturn(xbanco,,1,.f.))
      proveed->(cmpreturn(tab_banc->tb_proveed,,1,.f.))
      compras->(ndbAppend())
      compras->prov_id:= tab_banc->tb_proveed //90 //banco bisel    239 societe suquia 34 265 CORDOBA 266 NACION
      compras->razonsoc:= proveed->nombre
      compras->cuit:= proveed->cuit
      compras->tipogas:= xcta
      compras->banco:= xbanco
      compras->deta:= xdeta
      compras->PERIODO:= ctod("01/"+xperi)
      compras->FECHA:= xfecha
      compras->TIPOCOM_ID:= xtc
      compras->LETRA:= "A"
      compras->PREFIJO:= xpref
      compras->NROCOMP:= xnum
      compras->NETO:= xneto*xsigno
      compras->IVA:= xiva*xsigno
      compras->EXENTO:= xexento*xsigno
      compras->IBMUNI:= xibmuni*xsigno
      compras->IVA_ADI:= xivaadi*xsigno
      compras->PERC_RET:= xperc_ret*xsigno
      compras->TOTAL:= (xmonto-xretgan)*xsigno
      compras->USERID:= n_userid()
      compras->date:= myDate()
      compras->time:= time()
      if fstday(compras->date)<>fstday(compras->periodo)
         //hay que asentar la compra con fecha del periodo del libro iva compras
         xfecha:= lstday(compras->periodo)
      endif
      aAdd(amsg,"IVA COMPRAS A-"+strzero(xpref,5)+"-"+strzero(xnum,8))
   endif
   nInterno:= asiMovBco(xnota,ctaban->ctabanc,xFecha,ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,xcta,xiva,xretgan,xivaadi,ctaban->nromov,xibmuni,xperc_ret)
   if xiva+xivaadi+xretgan+xibmuni+xperc_ret<>0
      compras->interno:= nInterno
   endif
   CtaBan->NroInt := nInterno
   
   dbunlockall()
   dbcommitall()
   //Error("MOVIMIENTO REGISTRADO "+Str(xid,10))
   aAdd(amsg,"MOV IMPUESTOS "+Str(xid,10))
	aError(amsg)

enddo
restore Screen From Scr
Return


Function AnulaDCBco()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif

   xid:= 0
   astr:= {}
   arec:= {}
   xfecha:= mydate()
   nRecu(5,5,10,70)
   @ 6,6 say "Fecha del Debito/Credito:" Get xFecha valid !empty(xfecha)
   Read
   if lastkey()==27
      return
   endif
   decrbco->(dbsetorder(1))
   if decrbco->(dbseek(dtos(xfecha),.f.))
      while decrbco->(!eof() .and. fecha==xfecha)
         decrbco->(aAdd(astr,hora+" "+nrocomp+" "+str(monto)+" "+bco+" "+debcre+" "+detalle+" "+str(id)))
         aAdd(arec,decrbco->(recno()))
         decrbco->(dbskip())
      enddo
   endif

   if len(astr)==0
      return
   endif
   xpos:= confirm("Seleccione",astr,5,5,"M")
   if xpos==0
      return
   endif
   decrbco->(dbgoto(arec[xpos]))
   xid:= decrbco->id
   xfeccomp:= decrbco->feccomp

   //xop:= confirm("Seleccione:",{"Modificar","Anular"})
   xop:= confirm("Seleccione:",{"Anular"})
   if xop==0
      return
   endif
   if xop==1
      xop:= 2
   endif
   if xop==1 //no se usa mas
      xCta:= decrbco->bco
      cctacaj:= val(tab_Banc->(cmpreturn(xCta,{|| TB_CODCAJA},1,.f.)))
      nRecu(5,5,10,70)
      @ 6,6 Say "Cuenta:" Get xCta valid val(tab_Banc->(cmpreturn(xCta,{|| TB_CODCAJA},1,.f.)))>0 .and. xCta<>decrbco->bco
      Read
      if lastkey()==27
         return
      endif   
      xctacaj:= tab_banc->tb_codcaja
   endif

   decrbco->(dbsetorder(1))
   decrbco->(nrlock())
   xbco:= decrbco->bco
   xinterno:= 0
   ctaban->(dbsetorder(2))
   if ctaban->(dbseek(xbco+dtos(xfeccomp),.f.))
      while ctaban->(!eof() .and. ctabanc==xbco .and. fecemis==xfeccomp)
         if ctaban->nromov==xid
            ctaban->(nrlock())
            xinterno:= ctaban->nroint

            if xop==1 //no se usa mas
               //cambiar la cuenta de banco
               auxint:= ctaban->nroint
      
               car_caja->(dbsetorder(5))
               car_caja->(dbseek(str(auxint,8),.f.))
               while car_caja->(!eof() .and. nro_rec==str(auxint,8))
                  if car_caja->codigo==cctacaj
                     car_caja->(nrlock())
                     car_caja->codigo:= xctacaj
         	      endif
                  car_caja->(dbskip())
               enddo
               car_caja->(dbsetorder(1))
	         else	    
  	            contraasiento(0,xfeccomp,xinterno) 
	         endif

            compras->(dbsetorder(3))
            if compras->(dbseek(dtos(xfecha),.f.))
               while compras->(!eof() .and. date<=xfecha)
                  if compras->interno==xinterno
                     compras->(nrlock())
                     if xop==1 //no se usa mas
	                     //cambiar la cuenta de banco
    		   	         tab_Banc->(cmpreturn(xcta,,1,.f.))
		                  proveed->(cmpreturn(tab_banc->tb_proveed,,1,.f.))
    			            compras->prov_id:= tab_banc->tb_proveed //90 //banco bisel    239 societe suquia 34 265 CORDOBA 266 NACION
    			            compras->razonsoc:= proveed->nombre
    			            compras->cuit:= proveed->cuit
    			            compras->banco:= xcta
	                  else	    
		                  compras->(dbdelete())
		               endif
		               exit
		            endif
	               compras->(dbskip())
	            enddo
	         endif
            if xop==1
	            //cambiar la cuenta de banco
	            ctaban->ctabanc:= xcta	       
	         else	    
	            ctaban->(dbdelete())
	         endif
	         exit
	      endif
         ctaban->(dbskip())
      enddo
   endif
   if xop==1
      decrbco->bco:= xcta
   else
      decrbco->(dbdelete())
   endif    
   dbunlockall()
   dbcommitall()
   if xop==1
      Error("Cuenta Cambiada")
   else
      Error("Movimiento Borrado")
   endif

Return

Function AnulaDepoEfe()
local aparam:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

xfecha:= mydate()
while .t.
    xid:= 0
    astr:= {}
    arec:= {}
    nRecu(5,5,7,60)
    @ 6,6 Say "Fecha:" get xfecha valid !empty(xfecha)
    read
    if lastkey()==27
		exit
    endif

    depobco->(dbsetorder(1))
    if depobco->(dbseek(dtos(xfecha),.f.))
		while depobco->(!eof() .and. fecha==xfecha)
	    	depobco->(aAdd(astr,hora+" "+nrocomp+" "+str(monto)+" "+bco+" "+depext+" "+str(id)))
	    	aAdd(arec,depobco->(recno()))
	    	depobco->(dbskip())
		enddo
    endif

    if len(astr)==0
		error("sin movimientos")
		loop
    endif
    xpos:= confirm("Seleccione",astr,5,5,"M")
    if xpos==0
		loop
    endif
    depobco->(dbgoto(arec[xpos]))
    xid:= depobco->id

    xop:= confirm("Seleccione:",{"Modificar","Anular"})
    if xop==0
		loop
    endif
    if xop==1
		xCta:= depobco->bco
		cctacaj:= val(tab_Banc->(cmpreturn(xCta,{|| TB_CODCAJA},1,.f.)))
		nRecu(5,5,10,70)
		@ 6,6 Say "Cuenta:" Get xCta valid val(tab_Banc->(cmpreturn(xCta,{|| TB_CODCAJA},1,.f.)))>0 .and. xCta<>decrbco->bco
		Read
		if lastkey()==27
	    	loop
		endif   
		xctacaj:= tab_banc->tb_codcaja
    endif

    depobco->(dbsetorder(1))
    depobco->(nrlock())
    xbco:= depobco->bco
    xinterno:= 0
    ctaban->(dbsetorder(2))
    if ctaban->(dbseek(xbco+dtos(xfecha),.f.))
		while ctaban->(!eof() .and. ctabanc==xbco .and. fecemis==xfecha)
	    	if ctaban->nromov==xid
				ctaban->(nrlock())
				xinterno:= ctaban->nroint

				if xop==1
		    		//cambiar la cuenta de banco
		    		//acaaaa
		    		auxint:= ctaban->nroint
		    		aAdd(aParam,{"AUXINT",auxint})
		    		aAdd(aParam,{"CCTACAJ",cctacaj})
		    		aAdd(aParam,{"XCTACAJ",xctacaj})
		    		qpr("MODICTABANC",aParam)
				else
		    		contraasiento(0,xfecha,xinterno) 
				endif

				if xop==1
		    		//cambiar la cuenta de banco
		    		ctaban->ctabanc:= xcta	       
				else
		    		ctaban->(dbdelete())
				endif
				exit
	    	endif
	    	ctaban->(dbskip())
		enddo
    endif
    if xop==1
		depobco->bco:= xcta
    else
		depobco->(dbdelete())
    endif    
    dbunlockall()
    dbcommitall()
    if xop==1
		Error("Cuenta Cambiada")
    else
		Error("Movimiento Borrado")
    endif
enddo
Return

function ayudaCredSinJuicio(xabog)
caj_cred->(dbgotop())
while caj_cred->(!eof())
    if caj_cred->abogado==xAbog .and. empty(caj_cred->cancela) .and. !empty(caj_cred->fec2) .and. caj_cred->fec2>date()-365
	xcargado:= .f.
	Gastoscr->(dbSetOrder(2))
	Gastoscr->(dbSeek(caj_cred->(codop+Str(nrocred,10)),.f.))
	While Gastoscr->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
    	    if Gastoscr->codigo==2 .or. Gastoscr->codigo==20
		xcargado:= .t.
    	    endif
    	    Gastoscr->(dbSkip())
	EndDo
	if !xcargado
	    CrSinGto->(ndbappend())
	    CrSinGto->codop:= caj_cred->codop
	    CrSinGto->nrocred:= caj_cred->nrocred
	    mae_cred->(cmpReturn(caj_cred->(codop+str(nrocred)),,3,.f.))
	    mae_cli->(cmpReturn(mae_Cred->codsolic,,1,.f.))
	    CrSinGto->titular:= mae_Cred->codsolic
	    CrSinGto->nombre:= mae_cli->nombre
	    CrSinGto->(dbunlock())
	    CrSinGto->(dbcommit())
	endif
    endif
    caj_cred->(dbskip())
enddo
Return

function ayudacrsingto(cod,cre)
if ayuda2("CREDITO DNI DEUDOR","codop+' '+str(nrocred)+'³'+str(titular)+'³'+nombre",,"crsingto",{{"Nombre:",1}})
    cod:= crsingto->codop
    cre:= crsingto->nrocred
endif
return .t.



***********************
function carga_judic()
local scr:= saveScreen()
if !n_Login()
	Return
endif
if !Autorizado("ACJUD")
	Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	Return
endif
xMora:= mMora:= 0
xAbog:= 0
xComprob:= 0
nRecu(9,01,14,70)
@11,02 Say "Abogado:" get xabog Picture "999" valid AyuAbogado(@xAbog)
read
if lastkey()==27
	restore screen From scr
	return
endif
abogado->(nrlock())
arn:= abogado->(recno())
xComprob:= abogado->nroint
if Confirm("N§ Int:"+AllTrim(str(xComprob,10))+". Iniciar nueva carga",{"Si","No"})==1
	xComprob++
endif

/*
aStru:= {}
aadd(astru, {"codop" ,"C",3,0})
aadd(astru, {"nrocred","N",10,0})
aadd(astru, {"titular","N",8,0})
aadd(astru, {"nombre","C",40,0})
tmp:=getnomdbfaux("crsg")
dbcreate(tmp,astru)
nuse(tmp,{},.f.,.t.,,"CRSINGTO")
tmpntx:=getnomdbfaux("crsg",".NTX")
index on nombre to (tmpntx)

ayudaCredSinJuicio(xabog)
*/

While .t.
	pdni:= 0
	strCreditos:= ""
	Cod:='   '
	Cre:= 0
	xCod:= 2 //gastos de iniciacion de juicio
	tMonto:= 0
	nRecu(9,01,18,70)
	//ok5:= setkey(K_F5,{|| ayudacrsingto(@cod,@cre) })
	@09,25 Say "N§ Int:"+AllTrim(str(xComprob,10))
	@10,02 Say "DNI:" Get pDNI Picture "99999999" valid dnibuscacred2(xabog,@pDNI,@strCreditos)
	@11,02 Say "Abogado: "+Str(xabog,3)+" "+abogado->nombre
	Read
	//setkey(K_F5,ok5)
	if LastKey()==27
		Restore Screen From Scr
		/*
		crsingto->(nuse())
		ferase(tmp)
		ferase(tmpntx)
		*/
		abogado->(dbCommit())
		abogado->(dbunlock())
		Return
	endif
	@12,02 Say "Creditos: "+strCreditos

	aCreditos:= str2cred(strcreditos) //array con todos los creditos

	if len(aCreditos)==0
		//no hay creditos en abogado
		Error("Sin creditos en este abogado")
		Loop
	endif

	axjuzgado:= 0
	fxjuzgado:= ctod("")
	xexpediente:= space(12)

	for cr:= 1 to len(aCreditos)
		cod:= aCreditos[cr,1]
		cre:= aCreditos[cr,2]
	
		mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
		
		ultrec:= 0
		axjuzgado:= 0
		fxjuzgado:= ctod("")
		xexpediente:= space(12)
		xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
		infabog->(dbSetOrder(1))
		if infabog->(dbSeek(xbuscar,.f.))
			while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
				if !empty(infabog->nrosecreta) .and. infabog->(recno())>ultrec
					axjuzgado:= infabog->nrosecreta
					fxjuzgado:= infabog->fecha
					xexpediente:= infabog->expediente
					ultrec:= infabog->(recno())
				endif
				infabog->(dbSkip())
			enddo
		endif
	endfor
	cod:= aCreditos[1,1]
	cre:= aCreditos[1,2]
	
	mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.)) //posiciono en el primero de los creditos
	
	if axjuzgado<>0
		SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
		@ 02,12 Say "JUZGADO:"+secretar->(STR(JUZGADO)+'-'+alltrim(SECRETARIA))+" "+xexpediente
	else
		Error("Juzgado sin cargar")
		fxjuzgado:= mydate()
		xexpediente:= space(12)
		//////
		@ 15,2 Say "Fecha Informe.........:" get fxjuzgado
		@ 16,2 Say "Juzgado / Secretaria..:" get axjuzgado picture "9999" valid {|| rta:= ayuJuzgado(axjuzgado),say(secretar->(STR(JUZGADO)+'-'+SECRETARIA),16,50),rta}
		@ 17,2 Say "Expediente............:" get xexpediente picture "@!" valid !empty(xexpediente)
		read
		if lastkey()==27
			Loop
		endif	 

		infabog->(ndbappend())
		infabog->fecha     := fxjuzgado
		infabog->dni       := mae_cred->codsolic
		infabog->codop     := cod
		infabog->nrocredito:= cre
		infabog->nrosecreta:= axjuzgado
		infabog->expediente:= xexpediente
		infabog->(dbunlock())
		infabog->(dbcommit())
      
	endif
	xGastDolar:= .f.
	xError:= .f.
	for cr:= 1 to len(aCreditos)
		cod:= aCreditos[cr,1]
		cre:= aCreditos[cr,2]
	
		mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))

		Gastoscr->(dbSetOrder(2))
		Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
		While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
			if Gastoscr->codigo==xCod
				Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha),Cod+str(cre))
				xerror:= .t.
			endif
			Gastoscr->(dbSkip())
		EndDo
	endfor
	if xError
		if !n_Login()
			Loop
		endif
		if !Autorizado("SUPER")
			Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
			Loop
		endif
		xError:= .f.
	endif
	xErrorDI:= .f.
	tMonto:= 0
	for cr:= 1 to len(aCreditos)
		cod:= aCreditos[cr,1]
		cre:= aCreditos[cr,2]
		
		Cuentas->(dbSetOrder(2))
		if !Cuentas->(dbSeek(cod+"/"+str(cre,10),.f.,.t.))
			Cuentas->(dbSetOrder(1))
			xErrorDI:= .t.
		endif
		tMonto+= Cuentas->Saldo
		Cuentas->(dbSetOrder(1))
	endfor
	if xErrorDI
		Error("Error en archivo de deudas iniciales")
		Loop
	endif

	cod:= aCreditos[1,1]
	cre:= aCreditos[1,2]
	
	mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.)) //posiciono en el primero de los creditos
	
	tTasa:= 0
	tAporte:= 0
	tColegio:= 0
	if xcod==2
		Do Case
		Case tMonto<=parleg->Min1 //  515
   
			if "%"$parleg->Tasa1
				_p:= val(strtran(strtran(parleg->Tasa1,"%","")," ",""))/100
				tTasa:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Tasa1," ",""))
				tTasa:= _p //0
			endif
      
			if "%"$parleg->Aporte1
				_p:= val(strtran(strtran(parleg->Aporte1,"%","")," ",""))/100
				tAporte:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Aporte1," ",""))
				tAporte:= _p //42
			endif

			if "%"$parleg->Colegio1
				_p:= val(strtran(strtran(parleg->Colegio1,"%","")," ",""))/100
				tColegio:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Colegio1," ",""))
				tColegio:= _p //30
			endif
      
		Case tMonto<=parleg->Min2 // 1500

			if "%"$parleg->Tasa2
				_p:= val(strtran(strtran(parleg->Tasa2,"%","")," ",""))/100
				tTasa:= tMonto*_p //  *0.02
			else	
				_p:= val(strtran(parleg->Tasa2," ",""))
				tTasa:= _p
			endif
      
			if "%"$parleg->Aporte2
				_p:= val(strtran(strtran(parleg->Aporte2,"%","")," ",""))/100
				tAporte:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Aporte2," ",""))
				tAporte:= _p //42
			endif

			if "%"$parleg->Colegio2
				_p:= val(strtran(strtran(parleg->Colegio2,"%","")," ",""))/100
				tColegio:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Colegio2," ",""))
				tColegio:= _p //30
			endif

		OtherWise

			if "%"$parleg->Tasa3
				_p:= val(strtran(strtran(parleg->Tasa3,"%","")," ",""))/100
				tTasa:= tMonto*_p //  *0.02
			else	
				_p:= val(strtran(parleg->Tasa3," ",""))
				tTasa:= _p
			endif
      
			if "%"$parleg->Aporte3
				_p:= val(strtran(strtran(parleg->Aporte3,"%","")," ",""))/100
				tAporte:= tMonto*_p //0.02
			else	
				_p:= val(strtran(parleg->Aporte3," ",""))
				tAporte:= _p 
			endif

			if "%"$parleg->Colegio3
				_p:= val(strtran(strtran(parleg->Colegio3,"%","")," ",""))/100
				tColegio:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Colegio3," ",""))
				tColegio:= _p //30
			endif

		EndCase

		if tTasa>0 .and. tTasa<parleg->TasaMin //15
			tTasa:= parleg->TasaMin //15
		endif
		if tAporte>0 .and. tAporte<parleg->AporteMin //42
			tAporte:= parleg->AporteMin //42
		endif
	endif
	tTotal:= 0
	@13,02 Say "Total Gasto Ini.Juicio:" get tTotal Picture "9999999.99" Valid tTotal>0
	@14,02 Say "Deuda Inicial: "+str(tMonto,10,2)
	Read
	if lastkey()==27
		Loop
	endif
	if xcod==2
		if tTotal>(tTasa+tAporte+tColegio+.50)
			Error("Gasto no corresponde","Gasto Estimado: "+Str(tTasa+tAporte+tColegio,10,2),"Ingrese clave de supervisor")
			if !n_Login()
				Loop
			endif
			if !Autorizado("EXTRASUP")
				Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
				Loop
			endif
		endif
	endif
	if Confirm("Confirma Carga",{"Si","No"})==1
		Start_TTS()
		for cr:= 1 to len(aCreditos)
			cod:= aCreditos[cr,1]
			cre:= aCreditos[cr,2]
			
			if cr==1
				parcial:= tTotal-((len(aCreditos)-1)/100)
			else
				parcial:= 0.01
			endif
	
			mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
			
			gastoscr->(ndbAppend())
			Replace gastoscr->userid with n_UserId()
			Replace gastoscr->codop with cod
			Replace gastoscr->nrocred with cre
			Replace gastoscr->monto with parcial
			if cr==1
				if xcod==2
					Replace gastoscr->montocal with tTasa+tAporte+tColegio
				endif
			endif
			Replace gastoscr->fecha with myDate()
			Replace gastoscr->codigo with xcod
			Replace gastoscr->gxij with .t.
			Replace gastoscr->nroint with strTran(str(xabog,3)+"-"+str(xComprob,8)," ","0")
			gastoscr->(ndbunlock())
			gastoscr->(dbCommit())
			mae_cred->(nRLock())
			if mae_cred->codop=="RM "
				mae_cred->(addmoviRM(codop,nrocred,0,parcial,"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
			endif	
			Replace mae_cred->Gastos with mae_cred->Gastos+parcial
			mae_cred->(ndbunlock())
			mae_cred->(dbCommit())
		endfor
		abogado->(dbgoto(arn))
		abogado->(nrlock())
		abogado->nroint:= xComprob
		abogado->(ndbunlock())
		abogado->(dbCommit())
		End_TTS()
	endif
EndDo
abogado->(dbCommit())
abogado->(dbunlock())
Restore Screen From Scr
Return

***********************
function carga_judic_old()
local scr:= saveScreen()
if !n_Login()
	Return
endif
if !Autorizado("ACJUD")
	Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	Return
endif
xMora:= mMora:= 0
xAbog:= 0
xComprob:= 0
nRecu(9,01,14,70)
@11,02 Say "Abogado:" get xabog Picture "999" valid AyuAbogado(@xAbog)
read
if lastkey()==27
	restore screen From scr
	return
endif
abogado->(nrlock())
arn:= abogado->(recno())
xComprob:= abogado->nroint
if Confirm("N§ Int:"+AllTrim(str(xComprob,10))+". Iniciar nueva carga",{"Si","No"})==1
	xComprob++
endif
aStru:= {}
aadd(astru, {"codop" ,"C",3,0})
aadd(astru, {"nrocred","N",10,0})
aadd(astru, {"titular","N",8,0})
aadd(astru, {"nombre","C",40,0})
tmp:=getnomdbfaux("crsg")
dbcreate(tmp,astru)
nuse(tmp,{},.f.,.t.,,"CRSINGTO")
tmpntx:=getnomdbfaux("crsg",".NTX")
index on nombre to (tmpntx)

ayudaCredSinJuicio(xabog)

While .t.
	Cod:='   '
	Cre:= 0
	xCod:= 2
	tMonto:= 0
	nRecu(9,01,18,70)
	ok5:= setkey(K_F5,{|| ayudacrsingto(@cod,@cre) })
	@09,25 Say "F5 Ayuda. N§ Int:"+AllTrim(str(xComprob,10))
	@10,02 Say "Codigo:      Cr‚dito: "
	@10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
	@10,22 Get Cre Picture "9999999999" Valid {|| xx:= ayudaCred(@Cre,@Cod,2),mae_cli->(cmpReturn(mae_Cred->codsolic,,1,.f.)),Say(mae_cli->nombre,10,35),xx}
	@11,02 Say "Abogado: "+Str(xabog,3)+" "+abogado->nombre
	Read
	setkey(K_F5,ok5)
	if LastKey()==27
		Restore Screen From Scr
		crsingto->(nuse())
		ferase(tmp)
		ferase(tmpntx)
		abogado->(dbCommit())
		abogado->(dbunlock())
		Return
	endif
	if !en_ajc(cod,cre)
		Error("credito no esta en legales")
		Loop
	endif
	if !empty(caj_cred->cancela)
		Error("Credito cancelado","verifique!!!")
		Loop
	endif
	if empty(caj_cred->fec2)
		Error("Credito no esta en juicio","verifique!!!")
		Loop
	endif
	if caj_cred->abogado<>xAbog
		Error("Credito no esta en abogado "+Str(xAbog,4),"verifique!!!")
		Loop
	endif
	axjuzgado:= 0
	fxjuzgado:= ctod("")
	xexpediente:= space(12)
	xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
	infabog->(dbSetOrder(1))
	if infabog->(dbSeek(xbuscar,.f.))
		while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
			if !empty(infabog->nrosecreta)
				axjuzgado:= infabog->nrosecreta
				fxjuzgado:= infabog->fecha
				xexpediente:= infabog->expediente
			endif
			infabog->(dbSkip())
		enddo
	endif
	if axjuzgado<>0
		SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
		@ 02,12 Say "JUZGADO:"+secretar->(STR(JUZGADO)+'-'+alltrim(SECRETARIA))+" "+xexpediente
	else
		Error("Juzgado sin cargar")
		fxjuzgado:= mydate()
		xexpediente:= space(12)
		//////
		@ 15,2 Say "Fecha Informe.........:" get fxjuzgado
		@ 16,2 Say "Juzgado / Secretaria..:" get axjuzgado picture "9999" valid {|| rta:= ayuJuzgado(axjuzgado),say(secretar->(STR(JUZGADO)+'-'+SECRETARIA),16,50),rta}
		@ 17,2 Say "Expediente............:" get xexpediente picture "@!" valid !empty(xexpediente)
		read
		if lastkey()==27
			Loop
		endif	 

		infabog->(ndbappend())
		infabog->fecha     := fxjuzgado
		infabog->dni       := mae_cred->codsolic
		infabog->codop     := cod
		infabog->nrocredito:= cre
		infabog->nrosecreta:= axjuzgado
		infabog->expediente:= xexpediente
		infabog->(dbunlock())
		infabog->(dbcommit())
      
	endif
	xGastDolar:= .f.
	xError:= .f.
	Gastoscr->(dbSetOrder(2))
	Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
	While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
		if Gastoscr->codigo==xCod
			Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha))
			xerror:= .t.
		endif
		if Gastoscr->codigo==20
			Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha),"de Gastos de Actualizacion en U$S")
			xerror:= .t.
			xGastDolar:= .t.
		endif
		Gastoscr->(dbSkip())
	EndDo
	if xError
		if xGastDolar
			if !n_Login()
				Loop
			endif
			if !Autorizado("SUPER")
				Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
				Loop
			endif
		else
			mae_oper->(cmpreturn(cod,,1,.f.))
			if mae_oper->moneda==2
				if confirm("Credito en Dolar Carga Gasto de Act. U$S",{"No","Si"})==2
					xcod:= 20
				else
					Loop
				endif
			else
				if !n_Login()
					Loop
				endif
				if !Autorizado("SUPER")
					Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
					Loop
				endif
			endif
		endif
		xError:= .f.
	endif
	Cuentas->(dbSetOrder(2))
	if !Cuentas->(dbSeek(cod+"/"+str(cre,10),.f.,.t.))
		Cuentas->(dbSetOrder(1))
		Error("Error en archivo de deudas iniciales")
		Loop
	endif
	Cuentas->(dbSetOrder(1))
	tTasa:= 0
	tAporte:= 0
	tColegio:= 0
	tMonto:= Cuentas->Saldo
	if xcod==2
		Do Case
		Case tMonto<=parleg->Min1 //  515
   
			if "%"$parleg->Tasa1
				_p:= val(strtran(strtran(parleg->Tasa1,"%","")," ",""))/100
				tTasa:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Tasa1," ",""))
				tTasa:= _p //0
			endif
      
			if "%"$parleg->Aporte1
				_p:= val(strtran(strtran(parleg->Aporte1,"%","")," ",""))/100
				tAporte:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Aporte1," ",""))
				tAporte:= _p //42
			endif

			if "%"$parleg->Colegio1
				_p:= val(strtran(strtran(parleg->Colegio1,"%","")," ",""))/100
				tColegio:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Colegio1," ",""))
				tColegio:= _p //30
			endif
      
		Case tMonto<=parleg->Min2 // 1500

			if "%"$parleg->Tasa2
				_p:= val(strtran(strtran(parleg->Tasa2,"%","")," ",""))/100
				tTasa:= tMonto*_p //  *0.02
			else	
				_p:= val(strtran(parleg->Tasa2," ",""))
				tTasa:= _p
			endif
      
			if "%"$parleg->Aporte2
				_p:= val(strtran(strtran(parleg->Aporte2,"%","")," ",""))/100
				tAporte:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Aporte2," ",""))
				tAporte:= _p //42
			endif

			if "%"$parleg->Colegio2
				_p:= val(strtran(strtran(parleg->Colegio2,"%","")," ",""))/100
				tColegio:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Colegio2," ",""))
				tColegio:= _p //30
			endif

		OtherWise

			if "%"$parleg->Tasa3
				_p:= val(strtran(strtran(parleg->Tasa3,"%","")," ",""))/100
				tTasa:= tMonto*_p //  *0.02
			else	
				_p:= val(strtran(parleg->Tasa3," ",""))
				tTasa:= _p
			endif
      
			if "%"$parleg->Aporte3
				_p:= val(strtran(strtran(parleg->Aporte3,"%","")," ",""))/100
				tAporte:= tMonto*_p //0.02
			else	
				_p:= val(strtran(parleg->Aporte3," ",""))
				tAporte:= _p 
			endif

			if "%"$parleg->Colegio3
				_p:= val(strtran(strtran(parleg->Colegio3,"%","")," ",""))/100
				tColegio:= tMonto*_p 
			else	
				_p:= val(strtran(parleg->Colegio3," ",""))
				tColegio:= _p //30
			endif

		EndCase

		if tTasa>0 .and. tTasa<parleg->TasaMin //15
			tTasa:= parleg->TasaMin //15
		endif
		if tAporte>0 .and. tAporte<parleg->AporteMin //42
			tAporte:= parleg->AporteMin //42
		endif
	endif
	tTotal:= 0
	@13,02 Say "Total Gasto Ini.Juicio:" get tTotal Picture "9999999.99" Valid tTotal>0
	@14,02 Say "Deuda Inicial: "+str(tMonto,10,2)
	Read
	if lastkey()==27
		Loop
	endif
	if xcod==2
		if tTotal>(tTasa+tAporte+tColegio+.50)
			Error("Gasto no corresponde","Gasto Estimado: "+Str(tTasa+tAporte+tColegio,10,2),"Ingrese clave de supervisor")
			if !n_Login()
				Loop
			endif
			if !Autorizado("EXTRASUP")
				Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
				Loop
			endif
		endif
	endif
	if Confirm("Confirma Carga",{"Si","No"})==1
		Start_TTS()
		gastoscr->(ndbAppend())
		Replace gastoscr->userid with n_UserId()
		Replace gastoscr->codop with cod
		Replace gastoscr->nrocred with cre
		Replace gastoscr->monto with tTotal
		if xcod==2
			Replace gastoscr->montocal with tTasa+tAporte+tColegio
		endif
		Replace gastoscr->fecha with myDate()
		Replace gastoscr->codigo with xcod
		Replace gastoscr->gxij with .t.
		Replace gastoscr->nroint with strTran(str(xabog,3)+"-"+str(xComprob,8)," ","0")
		gastoscr->(ndbunlock())
		gastoscr->(dbCommit())
		mae_cred->(nRLock())
		if mae_cred->codop=="RM "
			mae_cred->(addmoviRM(codop,nrocred,0,tTotal,"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
		endif	
		Replace mae_cred->Gastos with mae_cred->Gastos+tTotal
		mae_cred->(ndbunlock())
		mae_cred->(dbCommit())
		abogado->(dbgoto(arn))
		abogado->(nrlock())
		abogado->nroint:= xComprob
		abogado->(ndbunlock())
		abogado->(dbCommit())
		End_TTS()
	endif
EndDo
abogado->(dbCommit())
abogado->(dbunlock())
Restore Screen From Scr
Return

***********************
function carga_gas_Leg()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xMora:= mMora:= 0
xAbog:= 0
xComprob:= 0
nRecu(9,01,14,70)
@11,02 Say "Abogado:" get xabog Picture "999" valid AyuAbogado(@xAbog) When {|| mae_cli->(cmpReturn(mae_Cred->codsolic,,1,.f.)),Say(mae_cli->nombre,10,35),.t.}
read
if lastkey()==27
   restore screen From scr
   return
endif
abogado->(nrlock())
xComprob:= abogado->nroint
if Confirm("N§ Int:"+AllTrim(str(xComprob,10))+". Iniciar nueva carga",{"Si","No"})==1
   xComprob++
endif
While .t.
   Cod:='   '
   Cre:= 0
   xCod:= 0
   tMonto:= 0
   nRecu(9,01,14,70)
   @10,02 Say "Codigo:      Credito: "
   @10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) .and. en_ajc(cod,cre) .and. empty(caj_cred->cancela) .and. caj_cred->abogado==xabog
   @12,02 Say "Monto:" Get tMonto Picture "999999.99" Valid tMonto>=-mae_cred->Gastos
   @13,02 Say "Codigo:" Get xCod Picture "99" Valid ayuMotGast(xCod) .and. xCod<>2
   Read
   if LastKey()==27
      Restore Screen From Scr
      Return
   endif
   if confirm("Confirma datos?",{"No","Si"})!=2
      Restore Screen From Scr
      return
   endif
   enleg:= .t.
   if tMonto<=0
      if !n_Login()
         Restore Screen From Scr
         Return
      endif
      if !Autorizado("SUPER")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Restore Screen From Scr
         Return
      endif
   endif
   Start_TTS()
   gastoscr->(ndbAppend())
   Replace gastoscr->userid with n_UserId()
   Replace gastoscr->codop with cod
   Replace gastoscr->nrocred with cre
   Replace gastoscr->monto with tmonto
   Replace gastoscr->fecha with myDate()
   Replace gastoscr->codigo with xcod
   Replace gastoscr->nroint with strTran(str(xabog,3)+"-"+str(xComprob,8)," ","0")
   gastoscr->(ndbunlock())
   gastoscr->(dbCommit())
   mae_cred->(nRLock())
   if mae_cred->codop=="RM "
      mae_cred->(addmoviRM(codop,nrocred,0,tMonto,"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
   endif	
   Replace mae_cred->Gastos with mae_cred->Gastos+tMonto
   mae_cred->(ndbunlock())
   mae_cred->(dbCommit())
   abogado->nroint:= xComprob
   abogado->(dbCommit())
   End_TTS()
EndDo
abogado->(dbCommit())
abogado->(dbunlock())
Restore Screen From Scr
Return

***********************
function carga_gastos()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xMora:= mMora:= 0
While .t.
   Cod:='   '
   Cre:= 0
   xCod:= 0
   tMonto:= 0
   nRecu(9,01,14,70)
   @10,02 Say "Codigo:      Cr‚dito: "
   @10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) .and. if(en_ajc(cod,cre),str(caj_cred->abogado,1)$"045",.t.)
   @12,02 Say "Monto:" Get tMonto Picture "999999.99" Valid tMonto>=-mae_cred->Gastos
   @13,02 Say "Codigo:" Get xCod Picture "99" Valid ayuMotGast(xCod) .and. mot_Gast->legales!="L"
   Read
   if LastKey()==27
      Restore Screen From Scr
      Return
   endif
   if confirm("Confirma datos?",{"No","Si"})!=2
      Restore Screen From Scr
      return
   endif
   if tMonto<=0
      if !n_Login()
         Restore Screen From Scr
         Return
      endif
      if !Autorizado("SUPER")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Restore Screen From Scr
         Return
      endif
   endif
   Start_TTS()
   gastoscr->(ndbAppend())
   Replace gastoscr->userid with n_UserId()
   Replace gastoscr->codop with cod
   Replace gastoscr->nrocred with cre
   Replace gastoscr->monto with tmonto
   Replace gastoscr->fecha with myDate()
   Replace gastoscr->codigo with xcod
   gastoscr->(ndbunlock())
   gastoscr->(dbCommit())
   mae_cred->(nRLock())
   if mae_cred->codop=="RM "
      mae_cred->(addmoviRM(codop,nrocred,0,tMonto,"ANULA GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
   endif	
   Replace mae_cred->Gastos with mae_cred->Gastos+tMonto
   mae_cred->(ndbunlock())
   mae_cred->(dbCommit())
   End_TTS()
EndDo
Restore Screen From Scr
Return

***********************
function gas_ij_fc()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xMora:= mMora:= 0
xAbog:= 0
xComprob:= 0
nRecu(9,01,14,70)
@11,02 Say "Abogado:" get xabog Picture "999" valid AyuAbogado(@xAbog)
read
if lastkey()==27
   restore screen From scr
   return
endif
abogado->(nrlock())
xComprob:= abogado->nroint
if Confirm("N§ Int:"+AllTrim(str(xComprob,10))+". Iniciar nueva carga",{"Si","No"})==1
   xComprob++
endif
While .t.
   dDNI:=0
   xCod:= 2
   Tarj:= space(19)
   tMonto:= 0
   nRecu(9,01,18,70)
   @10,02 Say "DNI:" Color nGetColor(6) Get dDNI  Picture "99999999" valid {|| xx:= ayuTarj(@dDNI,@Tarj), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
   @11,02 Say "Abogado: "+Str(xabog,3)+" "+abogado->nombre
   Read
   if LastKey()==27
      Restore Screen From Scr
      Return
   endif
   if !en_ajt(tarjetas->titular,,tarjetas->ntarj)
      Error("tarjeta no esta en legales")
      Loop
   endif
   if !t_en_abo()
      Error("tarjeta esta en extrajudiciales")
      Loop
   endif
   if !empty(caj_tarj->cancela)
      Error("Tarjeta cancelada","verifique!!!")
      Loop
   endif
   if empty(caj_tarj->fec2)
      Error("Tarjeta no esta en juicio","verifique!!!")
      Loop
   endif
   if caj_tarj->abogado<>xAbog
      Error("Tarjeta no esta en abogado "+Str(xAbog,4),"verifique!!!")
      Loop
   endif
   axjuzgado:= 0
   fxjuzgado:= ctod("")
   xexpediente:= space(12)
   xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
   infabog->(dbSetOrder(1))
   if infabog->(dbSeek(xbuscar,.f.))
      while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
         if !empty(infabog->nrosecreta)
            axjuzgado:= infabog->nrosecreta
            fxjuzgado:= infabog->fecha
	    xexpediente:= infabog->expediente
         endif
         infabog->(dbSkip())
      enddo
   endif
   if axjuzgado<>0
      SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
      @ 02,12 Say "JUZGADO:"+secretar->(STR(JUZGADO)+'-'+alltrim(SECRETARIA))+" "+xexpediente
   else
      Error("Juzgado sin cargar")
      fxjuzgado:= mydate()
      //////
      @ 15,2 Say "Fecha Informe.........:" get fxjuzgado
      @ 16,2 Say "Juzgado / Secretaria..:" get axjuzgado picture "9999" valid {|| rta:= ayuJuzgado(axjuzgado),say(secretar->(STR(JUZGADO)+'-'+SECRETARIA),14,50),rta}
      @ 17,2 Say "Expediente............:" get xexpediente Picture "@!" valid !empty(xexpediente)
      read
      if lastkey()==27
         Loop
      endif	 

      infabog->(ndbappend())
      infabog->fecha     := fxjuzgado
      infabog->dni       := tarjetas->titular
      infabog->tarjeta   := tarjetas->ntarj
      infabog->nrosecreta:= axjuzgado
      infabog->expediente:= xexpediente
      infabog->(dbunlock())
      infabog->(dbcommit())
      
      //////
   endif
   //control
   xError:= .f.
   GastosTr->(dbSetOrder(2))
   GastosTr->(dbSeek(Str(dDni,8),.f.))
   While GastosTr->(!Eof() .and. titular==dDni)
      if GastosTr->codigo==xCod
         Error("Existen $"+Str(GastosTr->monto),"Cargados el "+dtoc(GastosTr->fecha))
         if !n_Login()
            xError:= .t.
            exit
         endif
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            xError:= .t.
         endif
         exit
      endif
      GastosTr->(dbSkip())
   EndDo
   if xError
      Loop
   endif
   Cuentas->(dbSetOrder(2))
   if !Cuentas->(dbSeek(PadR(tarjetas->ntarj,20),.f.,.t.))
      Cuentas->(dbSetOrder(1))
      Error("Error en archivo de deudas iniciales")
      Loop
   endif
   Cuentas->(dbSetOrder(1))
   tTasa:= 0
   tAporte:= 0
   tColegio:= 0
   tMonto:= Cuentas->Saldo
   Do Case
   Case tMonto<=parleg->Min1 //  515
   
      if "%"$parleg->Tasa1
         _p:= val(strtran(strtran(parleg->Tasa1,"%","")," ",""))/100
         tTasa:= tMonto*_p 
      else	
         _p:= val(strtran(parleg->Tasa1," ",""))
         tTasa:= _p //0
      endif
      
      if "%"$parleg->Aporte1
         _p:= val(strtran(strtran(parleg->Aporte1,"%","")," ",""))/100
         tAporte:= tMonto*_p 
      else	
         _p:= val(strtran(parleg->Aporte1," ",""))
         tAporte:= _p //42
      endif

      if "%"$parleg->Colegio1
         _p:= val(strtran(strtran(parleg->Colegio1,"%","")," ",""))/100
         tColegio:= tMonto*_p 
      else	
         _p:= val(strtran(parleg->Colegio1," ",""))
         tColegio:= _p //30
      endif
      
   Case tMonto<=parleg->Min2 // 1500

      if "%"$parleg->Tasa2
         _p:= val(strtran(strtran(parleg->Tasa2,"%","")," ",""))/100
         tTasa:= tMonto*_p //  *0.02
      else	
         _p:= val(strtran(parleg->Tasa2," ",""))
         tTasa:= _p
      endif
      
      if "%"$parleg->Aporte2
         _p:= val(strtran(strtran(parleg->Aporte2,"%","")," ",""))/100
         tAporte:= tMonto*_p 
      else	
         _p:= val(strtran(parleg->Aporte2," ",""))
         tAporte:= _p //42
      endif

      if "%"$parleg->Colegio2
         _p:= val(strtran(strtran(parleg->Colegio2,"%","")," ",""))/100
         tColegio:= tMonto*_p 
      else	
         _p:= val(strtran(parleg->Colegio2," ",""))
         tColegio:= _p //30
      endif

   OtherWise

      if "%"$parleg->Tasa3
         _p:= val(strtran(strtran(parleg->Tasa3,"%","")," ",""))/100
         tTasa:= tMonto*_p //  *0.02
      else	
         _p:= val(strtran(parleg->Tasa3," ",""))
         tTasa:= _p
      endif
      
      if "%"$parleg->Aporte3
         _p:= val(strtran(strtran(parleg->Aporte3,"%","")," ",""))/100
         tAporte:= tMonto*_p //0.02
      else	
         _p:= val(strtran(parleg->Aporte3," ",""))
         tAporte:= _p 
      endif

      if "%"$parleg->Colegio3
         _p:= val(strtran(strtran(parleg->Colegio3,"%","")," ",""))/100
         tColegio:= tMonto*_p 
      else	
         _p:= val(strtran(parleg->Colegio3," ",""))
         tColegio:= _p //30
      endif

   EndCase

   if tTasa>0 .and. tTasa<parleg->TasaMin //15
      tTasa:= parleg->TasaMin //15
   endif
   if tAporte>0 .and. tAporte<parleg->AporteMin //42
      tAporte:= parleg->AporteMin //42
   endif
   
   tTotal:= 0
   @12,02 Say "Total Gasto Ini.Juicio:" get tTotal Picture "9999999.99" Valid tTotal>0
   @13,02 Say "Deuda Inicial: "+str(tMonto,10,2)
   Read
   if lastkey()==27
      Loop
   endif
   if tTotal > (tTasa+tAporte+tColegio+.50)
      Error("Gasto calculado: "+str((tTasa+tAporte+tColegio),12,2))
      if !Autorizado("EXTRASUP")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
   endif
   if confirm("Confirma datos?",{"No","Si"})!=2
      Restore Screen From Scr
      return
   endif
   Start_TTS()
   GastosTr->(ndbAppend())
   Replace GastosTr->userid with n_UserId()
   Replace GastosTr->titular with dDni
   Replace GastosTr->tarjeta with tarj
   Replace GastosTr->monto with tTotal
   Replace GastosTr->fecha with myDate()
   Replace GastosTr->codigo with xcod
   Replace gastostr->montocal with tTasa+tAporte+tColegio
   Replace gastostr->gxij with .t.
   Replace gastostr->nroint with strTran(str(xabog,3)+"-"+str(xComprob,8)," ","0")
   GastosTr->(ndbunlock())
   GastosTr->(dbCommit())
   aj_tarj->(ndbAppend())
   replace aj_tarj->TITULAR  with dDNI
   replace aj_tarj->FECMOV   with myDate()
   replace aj_tarj->DEBE     with tTotal
   replace aj_tarj->HABER    with 0
   replace aj_tarj->CODINT   with 3
   replace aj_tarj->SUCURSAL with val(__LSUC)
   replace aj_tarj->NROINT   with caj_tarj->NroInt
   aj_tarj->(ndbunlock())
   aj_tarj->(dbCommit())
   abogado->nroint:= xComprob
   abogado->(dbCommit())
   End_TTS()
EndDo
abogado->(dbCommit())
abogado->(dbunlock())
Restore Screen From Scr
Return

***********************
function carga_gasbc()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xMora:= mMora:= 0
xAbog:= 0
xComprob:= 0
nRecu(9,01,14,70)
@11,02 Say "Abogado:" get xabog Picture "999" valid AyuAbogado(@xAbog) .or. xAbog==0
read
if lastkey()==27
   restore screen From scr
   return
endif
if xAbog<>0 .and. xAbog<>4
   abogado->(nrlock())
   xComprob:= abogado->nroint
   if Confirm("N§ Int:"+AllTrim(str(xComprob,10))+". Iniciar nueva carga",{"Si","No"})==1
      xComprob++
   endif
endif
While .t.
   dDNI:=0
   xCod:= 0
   Tarj:= space(19)
   tMonto:= 0
   @10,02 Say "DNI:" Color nGetColor(6) Get dDNI  Picture "99999999" valid {|| xx:= ayuTarj(@dDNI,@Tarj), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
   if xAbog<>0
      @11,02 Say "Abogado: "+Str(xabog,3)+" "+abogado->nombre
   endif
   @12,02 Say "Monto:" Get tMonto Picture "999999.99" Valid tMonto!=0
   @13,02 Say "Codigo:" Get xCod Picture "99" Valid ayuMotGast(xCod) .and. xCod<>2
   Read
   if LastKey()==27
      Exit
   endif
   if confirm("Confirma datos?",{"No","Si"})!=2
      Loop
   endif
   enleg:= .f.
   do case
   case mot_Gast->legales=="L"
      if !en_ajt(tarjetas->titular,,tarjetas->ntarj)
         Error("tarjeta no esta en legales")
         Loop
      endif
      if !t_en_abo()
         Error("tarjeta esta en extrajudiciales")
         Loop
      endif
      if !empty(caj_tarj->cancela)
         Error("Tarjeta cancelada","verifique!!!")
         Loop
      endif
      if caj_tarj->abogado<>xAbog
         Error("Tarjeta no esta en abogado "+Str(xAbog,4),"verifique!!!")
         Loop
      endif
      enleg:= .t.
   otherwise
      if en_ajt(tarjetas->titular,,tarjetas->ntarj) .and. t_en_abo()
         if !empty(caj_tarj->cancela)
            Error("Tarjeta cancelada","verifique!!!")
            Loop
         endif
         if caj_tarj->abogado<>xAbog
            Error("Tarjeta no esta en abogado "+Str(xAbog,4),"verifique!!!")
            Loop
         endif
         enLeg:= .t.
      else
         //ver saldo act xxx
         if SaldoCtaTarj(tarjetas->titular) < 0.5
            Error("Tarjeta sin saldo","verifique!!!")
            Loop
         endif
      endif
   endCase
   if tMonto<=0
      if !n_Login()
         Loop
      endif
      if !Autorizado("SUPER")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
   endif
   Start_TTS()
   GastosTr->(ndbAppend())
   Replace GastosTr->userid with n_UserId()
   Replace GastosTr->titular with dDni
   Replace GastosTr->tarjeta with tarj
   Replace GastosTr->monto with tmonto
   Replace GastosTr->fecha with myDate()
   Replace GastosTr->codigo with xcod
   if xAbog<>0 .and. xAbog<>4
      Replace gastostr->nroint with strTran(str(xabog,3)+"-"+str(xComprob,8)," ","0")
      abogado->nroint:= xComprob
      abogado->(dbCommit())
   endif
   GastosTr->(ndbunlock())
   GastosTr->(dbCommit())
   if enLeg
      aj_tarj->(ndbAppend())
      replace aj_tarj->TITULAR  with dDNI
      replace aj_tarj->FECMOV   with myDate()
      replace aj_tarj->DEBE     with tmonto
      replace aj_tarj->HABER    with 0
      replace aj_tarj->CODINT   with 3
      replace aj_tarj->SUCURSAL with val(__LSUC)
      replace aj_tarj->NROINT   with caj_tarj->NroInt
      aj_tarj->(ndbunlock())
      aj_tarj->(dbCommit())
   else
      cta_Tarj->(ndbAppend())
      replace cta_Tarj->USERID  with n_UserId()
      replace cta_Tarj->TITULAR with tarjetas->titular
      replace cta_Tarj->DNI     with tarjetas->titular
      replace cta_Tarj->NTARJ   with tarjetas->nTarj
      replace cta_Tarj->FECALT  with myDate()
      replace cta_Tarj->FECMOV  with myDate()
      replace cta_Tarj->CODINT  with 8
      replace cta_Tarj->DEBE    with tmonto
      replace cta_Tarj->HABER   with 0
      imputarj->(ndbappend())
      imputarj->titular := tarjetas->titular
      imputarj->ntarj := tarjetas->ntarj
      imputarj->codint:= 8
      imputarj->fecha:= myDate()
      imputarj->venc:= myDate()
      imputarj->gastos:= tmonto
      cta_Tarj->(ndbunlock())
      cta_Tarj->(dbCommit())
   endif
   End_TTS()
EndDo
if xAbog<>0 .and. xAbog<>4
   abogado->(dbCommit())
   abogado->(dbunlock())
endif
Restore Screen From Scr
Return
/*
***********************
function carga_gasbc(xdni,xmonto)
local scr:= saveScreen()
if xdni==nil
   if !n_Login()
      Return
   endif
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xMora:= mMora:= 0
While .t.
   if xdni!=nil
      dDni:= xdni
      if xmonto!=nil
         tmonto:= xmonto
      else
         tmonto:= 0
      endif
      xCod:= 0
      Tarj:= tarjetas->ntarj
      nRecu(9,01,14,70)
      @12,02 Say "Monto:" Get tMonto Picture "999999.99" Valid tMonto!=0
      @13,02 Say "Codigo:" Get xCod Picture "99" Valid ayuMotGast(xCod)
      Read
   else
      dDNI:=0
      xCod:= 0
      Tarj:= space(19)
      tMonto:= 0
      nRecu(9,01,14,70)
      @10,02 Say "DNI:" Color nGetColor(6) Get dDNI  Picture "99999999" valid {|| xx:= ayuTarj(@dDNI,@Tarj), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
      @12,02 Say "Monto:" Get tMonto Picture "999999.99" Valid tMonto!=0
      @13,02 Say "Codigo:" Get xCod Picture "99" Valid ayuMotGast(xCod)
      Read
   endif
   if LastKey()==27
      Restore Screen From Scr
      Return
   endif
   if confirm("Confirma datos?",{"No","Si"})!=2
      Restore Screen From Scr
      return
   endif
   enleg:= .f.
   do case
   case mot_Gast->legales=="L"
      if !en_ajt(tarjetas->titular,,tarjetas->ntarj)
         Error("tarjeta no esta en legales")
         Restore Screen From Scr
         Return
      endif
      if !t_en_abo()
         Error("tarjeta esta en extrajudiciales")
         Restore Screen From Scr
         Return
      endif
      if !empty(caj_tarj->cancela)
         Error("Tarjeta cancelada","verifique!!!")
         Restore Screen From Scr
         Return
      endif
      enleg:= .t.
   otherwise
      if en_ajt(tarjetas->titular,,tarjetas->ntarj) .and. t_en_abo()
         if !empty(caj_tarj->cancela)
            Error("Tarjeta cancelada","verifique!!!")
            Restore Screen From Scr
            Return
         endif
         enLeg:= .t.
      else
         //ver saldo act xxx
         if SaldoCtaTarj(tarjetas->titular) < 0.5
            Error("Tarjeta sin saldo","verifique!!!")
            Restore Screen From Scr
            Return
         endif
      endif
   endCase
   if tMonto<=0
      if !n_Login()
         Restore Screen From Scr
         Return
      endif
      if !Autorizado("SUPER")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Restore Screen From Scr
         Return
      endif
   endif
   //control
   if xCod==2 //iniciacion de juicio
      GastosTr->(dbSetOrder(2))
      GastosTr->(dbSeek(Str(dDni,8),.f.))
      While GastosTr->(!Eof() .and. titular==dDni)
         if GastosTr->codigo==xCod
            Error("Existen $"+Str(GastosTr->monto),"Cargados el "+dtoc(GastosTr->fecha))
            if !n_Login()
               Restore Screen From Scr
               Return
            endif
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Restore Screen From Scr
               Return
            endif
            exit
         endif
         GastosTr->(dbSkip())
      EndDo
   endif
   Start_TTS()
   GastosTr->(ndbAppend())
   Replace GastosTr->userid with n_UserId()
   Replace GastosTr->titular with dDni
   Replace GastosTr->tarjeta with tarj
   Replace GastosTr->monto with tmonto
   Replace GastosTr->fecha with myDate()
   Replace GastosTr->codigo with xcod
   GastosTr->(ndbunlock())
   GastosTr->(dbCommit())
   if enLeg
      aj_tarj->(ndbAppend())
      replace aj_tarj->TITULAR  with dDNI
      replace aj_tarj->FECMOV   with myDate()
      replace aj_tarj->DEBE     with tmonto
      replace aj_tarj->HABER    with 0
      replace aj_tarj->CODINT   with 3
      replace aj_tarj->SUCURSAL with val(__LSUC)
      replace aj_tarj->NROINT   with caj_tarj->NroInt
      aj_tarj->(ndbunlock())
      aj_tarj->(dbCommit())
   else
      cta_Tarj->(ndbAppend())
      replace cta_Tarj->USERID  with n_UserId()
      replace cta_Tarj->TITULAR with tarjetas->titular
      replace cta_Tarj->DNI     with tarjetas->titular
      replace cta_Tarj->NTARJ   with tarjetas->nTarj
      replace cta_Tarj->FECALT  with myDate()
      replace cta_Tarj->FECMOV  with myDate()
      replace cta_Tarj->CODINT  with 8
      replace cta_Tarj->DEBE    with tmonto
      replace cta_Tarj->HABER   with 0
      imputarj->(ndbappend())
      imputarj->titular := tarjetas->titular
      imputarj->ntarj := tarjetas->ntarj
      imputarj->codint:= 8
      imputarj->fecha:= myDate()
      imputarj->venc:= myDate()
      imputarj->gastos:= tmonto
      cta_Tarj->(ndbunlock())
      cta_Tarj->(dbCommit())
   endif
   End_TTS()
EndDo
Restore Screen From Scr
Return
*/

***************
Function GetJMoraTarj(titu)
local rta:= 0,rn,or,xSaldo:= 0,xfecucupon:= xfecupago:= ctod(''),xxfec,xfec
rn:= aj_tarj->(recNo())
or:= aj_tarj->(indexOrd())
aj_tarj->(dbSetOrder(1))
aj_tarj->(dbSeek(str(titu,8),.f.))
While aj_tarj->(!Eof() .and. titular==titu)
   xSaldo+= aj_tarj->(debe-haber)
   if aj_tarj->codint==2
      xfecupago:= max(aj_Tarj->FecMov,xfecupago)
   endif
   aj_tarj->(dbSkip())
endDo
if Empty(xfecupago)
   //ver ultpago en cartera Activa
   xfecupago:= GetUltimoPago(titu)
endif
cup_item->(dbSetOrder(3))
cup_item->(dbSeek(str(titu+1,8),.t.))
cup_item->(dbSkip(-1))
if cup_item->(!Bof() .and. titular==titu)
   // tomo como fecha de ultimo cupon el ultimo pasado antes de ir a extrajudi
   xfecucupon:= min(cup_item->(aTod({01,mes,ano})),fstday(caj_tarj->fecha))
endif
xfec:= max(xfecucupon,xfecupago)
if empty(xfec)
   rta:= 99
else
   xxfec:= xfec
   while fstday(xxfec)<fstday(myDate())
      rta++
      xxfec:= incMonth(xxfec,1)
   endDo
endif
Return int(Rta)

***************
Function GetMoraTarj(titu,dCierreNext,dCierreAct,contope,xporcent,xporc_s_pm)
local rta:= 0,upago,xpagos,xcie1,xcie2
local or:= liquida->(indexord())
local rrr
local xxt
local xp
btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@contope,.t.)
if contope
   xxt:= 10
else
   xxt:= 5
endif
liquida->(ordSetFocus(2))
liquida->(cmpReturn(str(titu+1,8),,2,.t.))
liquida->(dbSkip(-1))
While liquida->(!BOF() .and. titular==titu)
   if liquida->(Eval(btarj))
      exit
   endif
   liquida->(dbSkip(-1))
Enddo
rrr:= liquida->(recno())
if liquida->titular==titu .and. liquida->(Eval(btarj))
   if liquida->(sald_act+dsald_act)>xxt .and. liquida->feccierre==dCierreAct //NOTA $5 POR QUE SINO FIGURAN PERSONAS CON CENTAVOS
      xaju:= 0
      xpagos:= PagosTarj(titu,dCierreNext,dCierreAct,@xaju)
      if xporc_s_pm<>nil
         xp:= liquida->((pagomin-xporc_s_pm)/100)
      else
    	 if xporcent==nil
            xp:= liquida->((pagomin-5)/100)
         else
            xp:= xporcent
         endif
      endif
      if round(xpagos+xaju,2)>=round(liquida->((sald_act+dsald_act)*xp),2)
         rta:= 0
      else
         rta:= 0
         if SaldoCtaTarj(titu,.t.)>xxt
            upago:= GetUltimoPago(titu)
            while liquida->(!Eof() .and. titular==titu)
               if liquida->(Eval(bTarj))
                  if liquida->fecVenc<myDate()
                     if liquida->(sald_Act+dsald_act)>xxt
                        xaju:= 0
                        xpagos:= PagosTarj(titu,dCierreNext,liquida->FecCierre,@xaju)
    			if xporc_s_pm<>nil
        		    xp:= liquida->((pagomin-xporc_s_pm)/100)
    			else
                    	    if xporcent==nil
                        	xp:= liquida->((pagomin-5)/100)
                    	    else
                        	xp:= xporcent
                    	    endif
			endif
                        if xpagos+xaju<liquida->(sald_act+dsald_act)*xp
                           rta++
                        else
                           exit
                        endif
                     else
                        exit
                     endif
                  endif
               endif
               xxxmes:= liquida->mes-1
               xxxano:= liquida->ano
               if xxxmes==0
                  xxxmes:= 12
                  xxxano--
               endif
               dCierreNext:= liquida->FecCierre
               liquida->(dbSkip(-1))
               if !(liquida->titular==titu .and. (liquida->mes==xxxmes .and. liquida->ano==xxxano))
                  exit
               endif
               work()
            enddo
            liquida->(dbGoto(rrr))
         endif
      endif
   endif
endif
liquida->(dbgoto(rrr))
liquida->(ordSetFocus(or))
Return int(Rta)



Function SaldoCtaTarj(titu,sin11)
local rta:= 0
local or:= Cta_Tarj->(indexord())
local rn:= Cta_Tarj->(recno())
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@sin11,.f.)
cta_tarj->(ordSetFocus(1))
cta_tarj->(cmpReturn(str(titu,8),,1,.t.,,btarj))
while cta_tarj->(!Eof() .and. cta_Tarj->titular==titu)
   if cta_tarj->(eval(btarj))
      if sin11
         if cta_tarj->codint<>11
            rta+= cta_tarj->(debe-haber)
         endif
      else
         rta+= cta_tarj->(debe-haber)
      endif
   endif
   cta_tarj->(dbSkip())
   work()
EndDo
cta_Tarj->(ordSetFocus(or))
cta_Tarj->(dbGoTo(rn))
Return Round(rta,2)


***************
Function GetUltimoPago(titu)
local Rta:= CtoD('')
local or:= Cta_Tarj->(indexord())
local rn:= Cta_Tarj->(recno())
local btarj:= {|| !PROPIO$NOPROPIO}
cta_tarj->(ordSetFocus(1))
cta_tarj->(cmpReturn(str(titu+1,8),,1,.t.,,btarj))
cta_tarj->(dbSkip(-1))
while cta_tarj->(!Bof() .and. cta_Tarj->titular==titu)
   if cta_tarj->(eval(btarj))
      if cta_tarj->codint==2 .or. cta_tarj->codint==10
         rta:= cta_tarj->fecmov
         exit
      endif
   endif
   cta_tarj->(dbSkip(-1))
EndDo
cta_Tarj->(ordSetFocus(or))
cta_Tarj->(dbGoTo(rn))
Return rta

***************
Function estaenseven(xDni,credi)
return .f.

Function TransfoCred(x)
local rta:= ''
rta:= SacaBarra(x)
rta:= SacaGuion(rta)
rta:= SacaCeros(rta)
Return rta

Function SacaBarra(x)
local p:= at('/',x)
if p>0
   Return Left(x,p-1)
endif
Return x

Function SacaGuion(x)
local p:= at('-',x)
if p>0
   Return Left(x,p-1)
endif
Return x

Function SacaLetras(x)
local buff:=allTrim(x),i,rta:= ''
for i:= 1 to len(buff)
   if isDigit(subStr(buff,i,1))
      rta+= subStr(buff,i,1)
   endif
endFor
Return rta

Function SacaCeros(x)
local buff:=allTrim(x),i,rta:= ''
if left(buff,1)=='0'
   for i:= 1 to len(buff)
      if subStr(buff,i,1)!='0'
         exit
      endif
   endFor
   if i>len(buff)
      rta:= ""
   else
      rta:= subStr(buff,i)
   endif
else
   rta:= buff
endif
Return rta

**********

Function GetSolic(Cod)
Return Mae_Cli->(CmpReturn(Cod,{|| Nombre},1,.f.))

**********

/*
Procedure ABM_CasaCentral()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"            ,"99999"     ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"RAZON SOCIAL"        ,"M","NOMBRE"            ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"         ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"            ,"9999"      ,".T.","AyuBarrios(BARRIO)" ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)"   ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CODPOST"           ,"9999999999",".T.",".T."                ,Nil    })
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"          ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"         ,"@!"        ,".T.",".T."                ,Nil    })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})
aAdd(aIndices,{"DOMIC.:",3,'',.t.,.t.})

nEmp:= Space(20)
nDom:= Space(20)
casacent->(abmTabla(,,,,aDatos,2,,aIndices))
Return
*/

**********

Procedure ABM_Empresas()
Local aDatos:= {}, aIndices:= {}

aEmpre:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"            ,"999999"     ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"RAZON SOCIAL"        ,"M","NOMBRE"            ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"RUBRO"               ,"M","RUBRO"             ,"99999"     ,".T.","AyuRubro(RUBRO)"    ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"V","RUBROS(RUBRO)"     ,"@!"        ,".T.",".T."                ,Nil    })
//aAdd(aDatos,{"T"                   ,"V","AGRUEMP(CODIGO)"   ,"!"         ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"         ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"            ,"9999"      ,".T.","AyuBarrios(BARRIO)" ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)"   ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CODPOST"           ,"9999999999",".T.",".T."                ,Nil    })
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"          ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"         ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"ACTIVA"              ,"M","HABILITADO"        ,"!"         ,".T.","SN"                 ,Nil    })
aAdd(aDatos,{"RECIBE CORREO"       ,"M","CORREO"            ,"!"         ,".T.","CORREO$'SN'"        ,Nil    })
aAdd(aDatos,{"SITUACION"           ,"M","SITUACION"         ,"999"       ,".T.","AyuSitu(SITUACION)" ,Nil    })
aAdd(aDatos,{"DESCRIPCION"         ,"V","DESCSIT(SITUACION)","@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"FECHA"               ,"M","FECHA"             ,""          ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"OBSERVACIONES"       ,"M","OBS"               ,""          ,".T.",".T."                ,Nil    })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})
aAdd(aIndices,{"DOMIC.:",3,'',.t.,.t.})

nEmp:= Space(20)
nDom:= Space(20)
//ok5:= SetKey(K_F5,{|| agrupaempresa()})
ok7:= SetKey(K_F7,{|| buscaempresa()})
ok8:= SetKey(K_F8,{|| buscacompempresa()})
empresas->(abmTabla(,,,,aDatos,2,,aIndices))
empresas->(dbClearFil())
setkey(K_F7,ok7)
setkey(K_F8,ok8)
//setkey(K_F5,ok5)
Return

Function AgruEmp(x)
if aScan(aEmpre,x)>0
   return "*"
endif
Return " "

Procedure agrupaempresa()
local xpos
xpos:= aScan(aEmpre,empresas->codigo)
if xpos==0
   aAdd(aEmpre,empresas->codigo)
else
   aEmpre[xpos]:= 0
endif
Return

Procedure ABM_Rubros()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"    ,"M","CODIGO"            ,"99999"     ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"DESCRIP"   ,"M","DESCRIP"           ,"@!"        ,".T.",".T."                ,Nil    })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

rubros->(abmTabla(,,,,aDatos,2,,aIndices))
Return

*******************************
Procedure ABM_Listas()

Local aDatos:= {}, aIndices:= {}, scr:= savescreen()

aAdd(aDatos,{"DNI"                 ,"M","DNI"            ,"99999999"  ,".T.","valicli(dni)"      ,Nil   })
aAdd(aDatos,{"APELLIDO Y NOMBRE(S)","M","NOMBRE"         ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"      ,".T.","AyuBarrios(BARRIO)",Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CPOSTAL"        ,"9999999999",".T.",".T."               ,"5000"})
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"        ,".T.",".T."               ,"CBA" })
aAdd(aDatos,{"LISTA"               ,"V","LISTA"          ,"99999"     ,".T.",".T."               ,"xlista" })
aAdd(aDatos,{"FECHA"               ,"V","FECHA"          ,""          ,".T.",".T."               ,"myDate()" })
aAdd(aDatos,{"HORA"                ,"V","HORA"           ,"@!"        ,".T.",".T."               ,"time()" })

aIndices:= nil

mf:= "MF"
cba:= "CBA"
mfec:= "myDate()"
mhora:= "TIME()"

if !n_Login()
   Return
endif
xlista:= 1
nRecu(4,4,6,40)
@ 5,5 Say "Lista N§" Get xlista Picture "99999" valid xlista>=1 .and. ayulista(xlista)
read
restore Screen from scr
if lastkey()==27
   return
endif
listas->(nrlock())
xfiltro:= {2,str(xlista,5),"lista=="+str(xlista),".t.","dni"}
liscli->(abmTabla(,,,,aDatos,2,,aIndices,,xfiltro))
listas->(dbunlock())
Return

function ayulista(x)
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(LISTA)+'³'+DESCRIP","STR(LISTA)","LISTAS",{{"Nombre:",2},{"Codigo:",1}})
   return .f.
else
   return LISTAS->(cmpReturn(x,,1,.f.))
endif

Function valicli(x)
local rta
local xr:= liscli->(recno())
mae_cli->(cmpreturn(x,,1,.f.))
ctrldni(x,.f.,,.t.)
keyboard chr(13)
ninkey()
if !empty(x)
   if !liscli->(cmpreturn(x,,1,.f.))
      rta:= .t.
   else
      rta:= liscli->(recno())==xr
   endif
   liscli->(dbGoto(xr))
else
   rta:= .f.
endif
return rta

Procedure ConsultaOP()
local xop:= 0
local aOP:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

while .t.
   nRecu(5,5,23,70)
   xxx1:= 7
   while .t.
      @ 6,6 say "OP:" Get xop Picture "9999999999" valid xop>0 .and. opago->(cmpreturn(xop,,1,.f.))
      Read
      if lastkey()==27
         exit
      endif
      if ascan(aOP,xop)==0
         aAdd(aOP,xop)
	 @ 6,22 Say "ESC para finalizar la seleccion de OP"
	 @ xxx1,6 Say "OP: "+str(xop,10)
	 xxx1++
      endif
   enddo
   if len(aOP)>0
      startprn()
      ? "F2-CONSULTA ORDEN DE PAGO"
      ? "  ORDEN  FECHA   FIRMA                COMPROBANTE     CONFIRM. DETALLE                         IMPORTE   DESCUENTOS     INGRESOS"
//       1234567 12/12/12 BRUNA GABRIELA ANDRE B-1234-12345678 01/01/01 123456789012345678901234567890141046.23 123456789012 123456789012
      for o:= 1 to len(aOP)
          xop:= aOP[o]
          opago->(cmpreturn(xop,,1,.f.))
	  while opago->(!eof() .and. id==xop)
	     ? str(opago->id,7),opago->fecha,opago->firma,opago->compr,opago->fecegr
	     if opago->anulada
                ?? "","ANULADA"
	     else
	        ?? "",opago->detalle,;
		      opago->(efectivo+chprop+chterc+opago->anticipo),;
		      opago->descuento,;
		      opago->(ingefec+ingbono+ingbanco+ingotros+ingchqdev)
	     endif
	     opago->(dbskip())
	  enddo
      endfor
      eject()
      ok2:= setkey(K_F2,{|| _verop(aOP)})
      endprn(,,3,1,30)
      setkey(K_F2,ok2)
      aOP:= {}
   else
      exit
   endif
enddo
return

Function _verop(aOP)
local x
local aaOP:= {}
for x:= 1 to len(aOP)
   aAdd(aaOP,str(aOP[x],10))
endfor
x:= confirm("Seleccione OP:",aaOP,1,1,"M")
if x>0
   impop(aOP[x])
endif
return

Procedure ImpOP(xop)
local xcodint
local xfecha
local xconc
local xcomp
local nchterc
local ngasto
local ximpo
local xpac
local xingchqdev
local xingefec
local xingbono
local xingbanco
local xingotros
local xuserid
local ach
local nChq
local cfact
local xnroint
local xtipo
local xabog
local cCh
local cNroCH
local nsaldo
local xvto
local dcta
local xcta
local xprov
local xletra
local xsuc
local xnro
local salida:= .f.
local scr:= saveScreen()
if xop==nil
   if !n_Login()
      return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return
   endif
endif

while .t.
 salida:= .f.
 xcodint:= nil
 xfecha:= nil
 xconc:= nil
 xcomp:= nil
 nchterc:= nil
 ngasto:= nil
 ximpo:= nil
 xpac:= nil
 xingchqdev:= nil
 xingefec:= nil
 xingbono:= nil
 xingbanco:= nil
 xingotros:= nil
 xuserid:= nil
 ach:= nil
 nChq:= nil
 cfact:= nil
 xnroint:= nil
 xtipo:= nil
 xabog:= nil
 cCh:= nil
 cNroCH:= nil
 nsaldo:= nil
 xvto:= nil
 dcta:= nil
 xcta:= nil
 xprov:= nil
 xletra:= nil
 xsuc:= nil
 xnro:= nil

  if xop==nil
   xop:= 0
   nRecu(5,5,10,70)
   @ 6,6 Say "N§ Orden de Pago" Get xop Picture "9999999999" valid opago->(cmpreturn(xop,,1,.f.))
   read
   if lastkey()==27
      exit
   endif
  else
   salida:= .t. 
  endif
  if !opago->(cmpreturn(xop,,1,.f.))
   Error("Orden no existe")
   Loop
  endif
  if opago->reten>0 .or. opago->retiibb>0
    if confirm("Reimprime retencion",{"No","Si"})==2
      startprn(,1)
      proveed->(cmpreturn(opago->prov_id,,1,.f.))
      PrintReten(opago->tret,.t.)
      endprn()
    endif
  endif

  xanulada:= .f.
  xparcial:= .f.
  while opago->(!eof() .and. id==xop)
     if opago->anulada
        xanulada:= .t.
     else
        xparcial:= .t.
     endif 
     opago->(dbskip())
  enddo
  if xanulada
     if xparcial
        Error("Orden de pago anulada en forma parcial")
     else
        Error("Orden de pago anulada")
     endif
  endif
  opago->(cmpreturn(xop,,1,.f.))
  if !empty(opago->fecegr)
   Error("Orden de pago ya confirmada",dtoc(opago->fecegr))
  endif
  esrendi:= .f.
  esbanco:= .f.
  esnormal:= .t.
  if rendi->(cmpreturn(xop,,2,.f.))
   if rendi->tipo=="E"
      esrendi:= .t.
   else
      esbanco:= .t.
   endi
   esnormal:= .f.
   //es una rendicion
   if rendi->status=="A"
      //rendicion abierta
      if confirm("Rendicion Abierta. Cierra Rendicion?",{"No","Si"})==2
         rendi->(nrlock())
         rendi->status:= "C"
      else
         Loop
      endif
   endif
  endif
  if esrendi .or. esbanco
   xuserid:= opago->supervisor
   StartPrn(,1)
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(opago->fecha))
   ?
   ? "Rendicion de comprobantes"
   ?
   xtotefe:= 0
   xtotpesos:= 0
   xtotdolar:= 0
   xtotbonos:= 0
   xtotlecop:= 0
   xtotbanco:= 0
   opago->(dbSetOrder(1))
   opago->(dbSeek(xop,.f.))
   while opago->(!Eof() .and. id==xop)
      if opago->anulada
         ? opago->compr,"ANULADO"
      else
         setcomp(.t.)
         if esrendi
    	    ? opago->compr,opago->firma,opago->tipogas,opago->detalle,opago->efectivo
    	    if !empty(opago->dolar)
        	? "                         -> En Dolar:",str(opago->dolar,10,2)
    	    endif
    	    if !empty(opago->bonos)
        	? "                         -> En LECOR:",str(opago->bonos,10,2)
    	    endif
    	    if !empty(opago->lecop)
        	? "                         -> En LECOP:",str(opago->lecop,10,2)
    	    endif
         endif
         if esbanco
            ? opago->compr,opago->firma,opago->tipogas,opago->detalle,opago->chprop
         endif
         xtotpesos+= opago->pesos
         xtotdolar+= opago->dolar
         xtotbonos+= opago->bonos
         xtotlecop+= opago->lecop
         xtotefe+= opago->efectivo
         xtotbanco+= opago->chprop
         setcomp(.f.)
      endif
      opago->(dbSkip())
   enddo
   opago->(cmpreturn(xop,,1,.f.))
   ?
   if !empty(xtotpesos)
      ? "                         Total en Pesos:",str(xtotpesos,10,2)
   endif
   if !empty(xtotdolar)
      ? "                         Total en Dolar:",str(xtotdolar,10,2)
   endif
   if !empty(xtotbonos)
      ? "                         Total en Bonos:",str(xtotbonos,10,2)
   endif
   if !empty(xtotlecop)
      ? "                         Total en Lecop:",str(xtotlecop,10,2)
   endif
   if !empty(xtotbanco)
     mae_bank->(dbsetorder(4))
     mae_bank->(dbseek(str(xop,5),.f.))
     while mae_bank->(!eof() .and. nroop==xop)
    	? "           ",mae_bank->nroctaban,mae_bank->nrocheque,mae_bank->importeche,mae_bank->vtocheque
        mae_bank->(dbskip())
     enddo
     mae_bank->(dbsetorder(1))

      ? "                         Total en Banco:",str(xtotbanco,10,2)
   endif
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   eject
   EndPrn()
   exit
  endif
  xcodint:= opago->codint
  xuserid:= opago->supervisor
  xfecha := opago->fecha
  xconc := opago->detalle
  xcomp := opago->compr
  nchterc := opago->chterc
  nEfec := opago->efectivo
  nchprop := opago->chprop
  ngasto := opago->recgas
  ndescuento:= opago->descuento
  xfirma := opago->firma
  xtipo := opago->tipogas
  xingchqdev := opago->ingchqdev
  xingefec := opago->ingefec
  xingbono := opago->ingbono
  xingbanco := opago->ingbanco
  xingotros := opago->ingotros
  cFact:= opago->compr
  xabog:= val(left(opago->nroint,3))
  xnroint:= val(substr(opago->nroint,5))
  cCh:= substr(opago->compr,4)
  cNroCH:= opago->compr
  nsaldo:= opago->saldocta
  if opago->numtira>0
   if confirm("Imprime Tira",{"No","Si"})==2
      aFP:= {opago->efectivo,0,opago->pesos,opago->dolar,opago->bonos,,,,,,,,,opago->lecop}
      prntira(aFP,alltrim(str(opago->id)),opago->fecha,"OP:",opago->numtira)
   endif
  endif
  StartPrn(,1)
  do case
  case xcodint==1 .or. xcodint==9
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   if xcodint==1
	   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   else
       cambioch->(cmpreturn(opago->compr,,1,.f.))
	   ? nNegrita("                                      Fecha "+dtoc(cambioch->fecha))
   endif
   ?
   ? "Paguese a:",xfirma
   ?
   if xcodint==1
	   ? "En concepto de pago de Factura:",cFact
   else
	   ? "En concepto de pago de Mutuo:",cFact
   endif
   ?
   ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
   if !empty(opago->pesos)
      ? "                         -> En Pesos:",str(opago->pesos,10,2)
   endif
   if !empty(opago->dolar)
      ? "                         -> En Dolar:",str(opago->dolar,10,2)
   endif
   if !empty(opago->bonos)
      ? "                         -> En LECOR:",str(opago->bonos,10,2)
   endif
   if !empty(opago->lecop)
      ? "                         -> En LECOP:",str(opago->lecop,10,2)
   endif
   ? "                   Gastos:",Str(nGasto,12,2)
   ? "          Cheques Propios:",str(nchprop,12,2)
   ? "      Cheques de Terceros:",str(nchterc,12,2)
   ? "                    Total:",str(nEfec+nchprop+nchterc+nGasto,12,2)
   ?
   if nchterc<>0
      ? "Detalle de Cheques de Terceros:"
      //agregar el detalle de cheques de terceros.
      aCh:= aDetaCh(xop)
      for nChq:= 1 to len(aCh)
         do case
         case aCh[nChq,3]==1
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==2
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==3
            ximpo:= aCh[nChq,2]
            chtpac->(dbGoto(aCh[nChq,1]))
            cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         endcase
	 if aCH[nChq,5]
	    ximpopa:= aCH[nChq,4]
            ? "                     Pago a cuenta"
            ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
            ? "  Pagos anteriores:",Str(ximpopa,16,2)
            ? "     Pago a Cuenta:",Str(ximpo,16,2)
            ? "             Saldo:",Str(cheq_Ter->(importe_ch-ximpopa-ximpo),16,2)
         endif

      endfor
   endif
   if nchprop<>0
      ? "Detalle de Cheques Propios:"
      mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
      mae_bank->(dbSeek(str(xop,5),.f.))
      while mae_bank->(!Eof() .and. nroop==xop)
         ? "Ch:",mae_bank->nrocheque,mae_bank->NROCTABAN,mae_bank->importeche,mae_bank->vtocheque
         mae_bank->(dbSkip())
         work()
      enddo
   endif
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   if xcodint==9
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
	? '---------------------------------------------------------'
	? '*                                                       *' 
	? '*Pase a Caja 2             Nro',str(xop,5),'   Fecha:',xfecha,'*'
	? '*Total:',str(opago->(efectivo+chterc+chprop+recgas),16,2),'  V.',cambioch->fecha,'                 *'
	if opago->dolar<>0
	? '*Dolar: '+str(opago->dolar,16,2)+'                                *' 
	endif
	if opago->bonos<>0
		? '*Bonos: '+str(opago->bonos,16,2)+'                                *' 
	endif
	if opago->lecop<>0
		? '*Lecop: '+str(opago->lecop,16,2)+'                                *' 
	endif
	? '*                                                       *' 
	? '---------------------------------------------------------'
   endif
   eject
  case xcodint==2
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Paguese a:",xfirma
   ?
   ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
   ?
   tipogas->(cmpreturn(xtipo,,1,.f.))
   ? "(Codigo Interno de Gasto:",str(xtipo,5),alltrim(tipogas->descrip)+")"
   ?
   ? "Forma de Pago:   Efectivo:",str(nEfec,16,2)
   if !empty(opago->pesos)
      ? "                         -> En Pesos:",str(opago->pesos,16,2)
   endif
   if !empty(opago->dolar)
      ? "                         -> En Dolar:",str(opago->dolar,16,2)
   endif
   if !empty(opago->bonos)
      ? "                         -> En LECOR:",str(opago->bonos,16,2)
   endif
   if !empty(opago->lecop)
      ? "                         -> En LECOP:",str(opago->lecop,16,2)
   endif
   ? "          Cheques Propios:",str(nchprop,16,2)
   ? "      Cheques de Terceros:",str(nchterc,16,2)
   ? "                 Subtotal:",str(nEfec+nchprop+nchterc+nDescuento,16,2)
   ? "               Descuentos:",str(nDescuento,16,2)
   ? "                    Total:",str(nEfec+nchprop+nchterc,16,2)
   ?
   if nchterc<>0
      ? "Detalle de Cheques de Terceros:"
      //agregar el detalle de cheques de terceros.
      aCh:= aDetaCh(xop)
      for nChq:= 1 to len(aCh)
         do case
         case aCh[nChq,3]==1
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==2
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==3
            ximpo:= aCh[nChq,2]
            chtpac->(dbGoto(aCh[nChq,1]))
            cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         endcase
	 if aCH[nChq,5]
	    ximpopa:= aCH[nChq,4]
            ? "                     Pago a cuenta"
            ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
            ? "  Pagos anteriores:",Str(ximpopa,16,2)
            ? "     Pago a Cuenta:",Str(ximpo,16,2)
            ? "             Saldo:",Str(cheq_Ter->(importe_ch-ximpopa-ximpo),16,2)
         endif
      endfor
   endif
   if nchprop<>0
      ? "Detalle de Cheques Propios:"
      mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
      mae_bank->(dbSeek(str(xop,5),.f.))
      while mae_bank->(!Eof() .and. nroop==xop)
         ? "Ch:",mae_bank->nrocheque,mae_bank->NROCTABAN,mae_bank->importeche,mae_bank->vtocheque
         mae_bank->(dbSkip())
         work()
      enddo
   endif
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   eject
  case xcodint==3
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Paguese a:",xfirma
   ?
   ? "En concepto de pago de Ch.Devuelto:",alltrim(cCh),"y gastos varios."
   ?
   ? "Forma de Pago:   Efectivo:",str(nEfec,16,2)
   if !empty(opago->pesos)
      ? "                         -> En Pesos:",str(opago->pesos,16,2)
   endif
   if !empty(opago->dolar)
      ? "                         -> En Dolar:",str(opago->dolar,16,2)
   endif
   if !empty(opago->bonos)
      ? "                         -> En LECOR:",str(opago->bonos,16,2)
   endif
   if !empty(opago->lecop)
      ? "                         -> En LECOP:",str(opago->lecop,16,2)
   endif
   ?
   cheq_ter->(cmpreturn(cCh,,2,.f.))
   nGasto:= nEfec-cheq_ter->importe_ch
   ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,cheq_Ter->importe_ch,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
   ? "Gastos:",Str(nGasto,16,2)
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   eject
  case xcodint==4
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Paguese a:",xfirma
   ?
   ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
   ///
   //anular gastos de abogado
   anroint:= {}
   aRecCr:= {}
   aRecTr:= {}
   gastoscr->(dbSetOrder(3))
   gastoscr->(dbSeek(opago->id,.f.))
   while gastoscr->(!eof() .and. nroop==opago->id)
      xnroint:= val(substr(gastoscr->nroint,5))
      if aScan(aNroInt,xnroint)==0
         aAdd(aNroInt,xnroint)
      endif
      if gastoscr->forma=="B"
         aAdd(aRecCr,gastoscr->(recno()))
      endif
      gastoscr->(dbSkip())
      work()
   endDo
   gastoscr->(dbSetOrder(1))
   gastostr->(dbSetOrder(3))
   gastostr->(dbSeek(opago->id,.f.))
   while gastostr->(!eof() .and. nroop==opago->id)
      xnroint:= val(substr(gastostr->nroint,5))
      if aScan(aNroInt,xnroint)==0
         aAdd(aNroInt,xnroint)
      endif
      if gastostr->forma=="B"
         aAdd(aRecTr,gastostr->(recno()))
      endif
      gastostr->(dbSkip())
      work()
   endDo
   gastostr->(dbSetOrder(1))
   for xi:= 1 to len(aNroInt)
      ? "     N§ Int:",alltrim(str(anroint[xi],10))
   endfor
   if len(aRecTR)+len(aRecCR) > 0
      ? "Detalle de Creditos/Tarjeta: "
      //listar creditos y tarjetas que estoy pagando
      For i:= 1 to len(aRecCR)
         gastoscr->(dbGoto(aRecCr[i]))
         mae_cred->(cmpreturn(gastoscr->(CODOP+STR(NROCRED)),,3,.f.))
         mae_cli->(cmpReturn(mae_Cred->codsolic,,1,.f.))
         ? gastoscr->codop+"/"+str(gastoscr->nrocred)+" "+mae_cli->nombre+str(gastoscr->monto,10,2),;
           "Juz.",vernjuzgado(space(19)+gastoscr->(codop+Str(nrocred)))
         if prow() > 60
            ? "*** continua ***"
         endif
      endfor
      For i:= 1 to len(aRecTR)
         gastostr->(dbGoto(aRecTr[i]))
         caj_tarj->(cmpReturn(gastostr->(titular),,1,.f.))
         mae_cli->(cmpReturn(gastostr->titular,,1,.f.))
         ? str(gastostr->titular)+" "+mae_cli->nombre+str(gastostr->monto,10,2),;
           "Juz.",vernjuzgado(caj_tarj->ntarj+space(3)+str(0,10))
         if prow() > 60
            ? "*** continua ***"
         endif
      endfor
      ?
   endif
   ///
   ?
   ? "Forma de Pago:   Efectivo:",str(nEfec,16,2)
   if !empty(opago->pesos)
      ? "                         -> En Pesos:",str(opago->pesos,16,2)
   endif
   if !empty(opago->dolar)
      ? "                         -> En Dolar:",str(opago->dolar,16,2)
   endif
   if !empty(opago->bonos)
      ? "                         -> En LECOR:",str(opago->bonos,16,2)
   endif
   if !empty(opago->lecop)
      ? "                         -> En LECOP:",str(opago->lecop,16,2)
   endif
   ? "          Cheques Propios:",str(nchprop,16,2)
   ? "      Cheques de Terceros:",str(nchterc,16,2)
   ? "                    Total:",str(nEfec+nchprop+nchterc,16,2)
   ?
   if nchterc<>0
      ? "Detalle de Cheques de Terceros:"
      //agregar el detalle de cheques de terceros.
      aCh:= aDetaCh(xop)
      for nChq:= 1 to len(aCh)
         do case
         case aCh[nChq,3]==1
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==2
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==3
            ximpo:= aCh[nChq,2]
            chtpac->(dbGoto(aCh[nChq,1]))
            cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         endcase
	 if aCH[nChq,5]
	    ximpopa:= aCH[nChq,4]
            ? "                     Pago a cuenta"
            ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
            ? "  Pagos anteriores:",Str(ximpopa,16,2)
            ? "     Pago a Cuenta:",Str(ximpo,16,2)
            ? "             Saldo:",Str(cheq_Ter->(importe_ch-ximpopa-ximpo),16,2)
         endif
      endfor
   endif
   if nchprop<>0
      ? "Detalle de Cheques Propios:"
      mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
      mae_bank->(dbSeek(str(xop,5),.f.))
      while mae_bank->(!Eof() .and. nroop==xop)
         ? "Ch:",mae_bank->nrocheque,mae_bank->NROCTABAN,mae_bank->importeche,mae_bank->vtocheque
         mae_bank->(dbSkip())
         work()
      enddo
   endif
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   eject
  case xcodint==5
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Firma:",nNegrita(xfirma)
   ?
   ? "En concepto:",alltrim(xconc)
   ? "Comprobante:",xcomp
   ?
   ? "Total Cheques de Terceros:",str(nchterc,16,2)
   ? "Recupero de Gastos.......:",str(nGasto,16,2)
   ?
   xegresoch:= 0
   if nchterc<>0
      ? "Detalle de Cheques de Terceros:"
      //agregar el detalle de cheques de terceros.
      aCh:= aDetaCh(xop)
      for nChq:= 1 to len(aCh)
         do case
         case aCh[nChq,3]==1
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==2
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==3
            ximpo:= aCh[nChq,2]
            chtpac->(dbGoto(aCh[nChq,1]))
            cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
	 endcase
	 if aCH[nChq,5]
	    ximpopa:= aCH[nChq,4]
            ? "                     Pago a cuenta"
            ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
            ? "  Pagos anteriores:",Str(ximpopa,16,2)
            ? "     Pago a Cuenta:",Str(ximpo,16,2)
            ? "             Saldo:",Str(cheq_Ter->(importe_ch-ximpopa-ximpo),16,2)
            if round(cheq_Ter->(importe_ch-ximpopa-ximpo),2)<=0.01
	            xegresoch+= cheq_Ter->importe_ch
	         endif
         else
	         xegresoch+= cheq_Ter->importe_ch
         endif
      endfor
   endif
   ///
   ?
   ? "Composicion del Egreso:"
   ? "      Cheques Egresados por valor de:",str(xegresoch,16,2)
   ?
   ? "Composicion del Ingreso:"
   if xingchqdev<>0
      ? "        Cobro en Efectivo:",str(xingchqdev,16,2)," (por cheque devuelto)"
   endif
   if nGasto<>0
      ? "      Rec.Gastos Cheq.Dev:",str(nGasto,16,2)
   endif
   if xingefec<>0
      ? "        Cobro en Efectivo:",str(xingefec  ,16,2)
   endif
   if xingbono<>0
      ? "           Cobro en Bonos:",str(xingbono  ,16,2)
   endif
   if xingbanco<>0
      ? "        Deposito en Banco:",str(xingbanco ,16,2)
   endif
   if xingotros<>0
      ? "                    Otros:",str(xingotros ,16,2)
   endif
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   ? "- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -"
   ?
   ? nNegrita("TALON PARA CAJA                   O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Composicion de Ingreso de Caja:"
   if xingchqdev<>0
      ? "        Cobro en Efectivo:",str(xingchqdev,16,2)," (por cheque devuelto)"
   endif
   if nGasto<>0
      ? "      Rec.Gastos Cheq.Dev:",str(nGasto,16,2)
   endif
   if xingefec<>0
      ? "        Cobro en Efectivo:",str(xingefec  ,16,2)
   endif
   if xingbono<>0
      ? "           Cobro en Bonos:",str(xingbono  ,16,2)
   endif
   ?
   ? "                    Total:",str(xingefec+xingbono+nGasto+xingchqdev  ,16,2)
   ?
   ? "Composicion de Egreso de Caja.:"
   ? "      Cheques Egresados por valor de:",str(xegresoch,16,2)
   eject
  case xcodint==6
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Paguese a:",xfirma
   ?
   ? "En concepto de Cambio de Cheque(s):"
   ctaban->(dbSetOrder(1)) //por numero de op
   if ctaban->(dbSeek(xop,.f.))
      While ctaban->(!Eof() .and. nroop==xop)
         ctaban->(nrlock())
         //aca listo
         if !empty(ctaban->nroint) .and. ctaban->codmov == "CAM"
            cNroCh:= ctaban->compid
            if pcol()+len(alltrim(cNroCH)+" - ")>75
               ?
            endif
            ?? alltrim(cNroCH)+" - "
         endif
         ctaban->(dbSkip())
         work()
      EndDo
   endif
   ? "Obs:",alltrim(xconc)
   ?
   ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
   if !empty(opago->pesos)
      ? "                         -> En Pesos:",str(opago->pesos,16,2)
   endif
   if !empty(opago->dolar)
      ? "                         -> En Dolar:",str(opago->dolar,16,2)
   endif
   if !empty(opago->bonos)
      ? "                         -> En LECOR:",str(opago->bonos,16,2)
   endif
   if !empty(opago->lecop)
      ? "                         -> En LECOP:",str(opago->lecop,16,2)
   endif
   ? "          Cheques Propios:",str(nchprop,16,2)
   ? "      Cheques de Terceros:",str(nchterc,16,2)
   ? "                    Total:",str(nEfec+nchprop+nchterc,16,2)
   ?
   if nchterc<>0
      ? "Detalle de Cheques de Terceros:"
      //agregar el detalle de cheques de terceros.
      aCh:= aDetaCh(xop)
      for nChq:= 1 to len(aCh)
         do case
         case aCh[nChq,3]==1
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==2
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==3
            ximpo:= aCh[nChq,2]
            chtpac->(dbGoto(aCh[nChq,1]))
            cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         endcase
	 if aCH[nChq,5]
	    ximpopa:= aCH[nChq,4]
            ? "                     Pago a cuenta"
            ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
            ? "  Pagos anteriores:",Str(ximpopa,16,2)
            ? "     Pago a Cuenta:",Str(ximpo,16,2)
            ? "             Saldo:",Str(cheq_Ter->(importe_ch-ximpopa-ximpo),16,2)
         endif
      endfor
   endif
   if nchprop<>0
      ? "Detalle de Cheques Propios:"
      mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
      mae_bank->(dbSeek(str(xop,5),.f.))
      while mae_bank->(!Eof() .and. nroop==xop)
         ? "Ch:",mae_bank->nrocheque,mae_bank->NROCTABAN,mae_bank->importeche,mae_bank->vtocheque
         mae_bank->(dbSkip())
         work()
      enddo
   endif
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   eject
  case xcodint==7
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Paguese a:",xfirma
   ?
   ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
   ?
   ? "Forma de Pago:   Efectivo:",str(nEfec,16,2)
   if !empty(opago->pesos)
      ? "                         -> En Pesos:",str(opago->pesos,16,2)
   endif
   if !empty(opago->dolar)
      ? "                         -> En Dolar:",str(opago->dolar,16,2)
   endif
   if !empty(opago->bonos)
      ? "                         -> En LECOR:",str(opago->bonos,16,2)
   endif
   if !empty(opago->lecop)
      ? "                         -> En LECOP:",str(opago->lecop,16,2)
   endif
   nAnticipo:= opago->Anticipo
   nRete:= opago->reten
   tiporete:= opago->tret
   ? "          Cheques Propios:",str(nchprop,16,2)
   ? "      Cheques de Terceros:",str(nchterc,16,2)
   ? "         Saldo en Cta.Cte:",str(nSaldo,16,2) //falta vto
   ? "                Anticipos:",str(nAnticipo,16,2)
   if nRete<>0
      ? "                Retencion:",str(nRete,16,2)
      if tiporete=="S"
         ?? " (Servicios)"
      else
         ?? " (Bienes)"
      endif
   endif

   ? "                    Total:",str(nEfec+nchprop+nchterc+nSaldo+nAnticipo+nRete,16,2)
   ?
   if nchterc<>0
      ? "Detalle de Cheques de Terceros:"
      //agregar el detalle de cheques de terceros.
      aCh:= aDetaCh(xop)
      for nChq:= 1 to len(aCh)
         do case
         case aCh[nChq,3]==1
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==2
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==3
            ximpo:= aCh[nChq,2]
            chtpac->(dbGoto(aCh[nChq,1]))
            cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         endcase
	 if aCH[nChq,5]
	    ximpopa:= aCH[nChq,4]
            ? "                     Pago a cuenta"
            ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
            ? "  Pagos anteriores:",Str(ximpopa,16,2)
            ? "     Pago a Cuenta:",Str(ximpo,16,2)
            ? "             Saldo:",Str(cheq_Ter->(importe_ch-ximpopa-ximpo),16,2)
         endif
      endfor
   endif
   if nchprop<>0
      ? "Detalle de Cheques Propios:"
      mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
      mae_bank->(dbSeek(str(xop,5),.f.))
      while mae_bank->(!Eof() .and. nroop==xop)
         ? "Ch:",mae_bank->nrocheque,mae_bank->NROCTABAN,mae_bank->importeche,mae_bank->vtocheque
         mae_bank->(dbSkip())
         work()
      enddo
   endif
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   eject
  case xcodint==8
   ? nExpande(empresa)
   ? nNegrita("                                  O.Pago N§ "+alltrim(str(xop,10)))
   ? nNegrita("                                      Fecha "+dtoc(xfecha))
   ?
   ? "Paguese a:",xfirma
   ?
   ? "En concepto de pago de Factura/s:"
   Setcomp(.t.)
   ? "------------------------------------------------------------------------------------------------"
   ? "COMPROBANTE     CONCEPTO             C.PR. DETALLE              IMP.ABONA.      SALDO         ID"
   ? "------------------------------------------------------------------------------------------------"
   nRete:= opago->reten
   tiporete:= opago->tret
   __descu:= opago->descuento
   __anti:= opago->anticipo
   ctaprov->(dbSetOrder(2))
   ctaprov->(dbSeek(str(xop,10),.f.))
   while ctaprov->(!Eof() .and. nroop==xop)
      if ctaprov->codint<>4
         xprov:= ctaprov->prov_id
         xcomp:= ctaprov->nrocomp
         xletra:= left(xcomp,1)
         xsuc:= val(substr(xcomp,3,5)) //3,4
         xnro:= val(substr(xcomp,9,8)) //8,8
         if existefac(xprov,xletra,xsuc,xnro)
            xCta:= compras->tipogas
         else
            xCta:= 0
         endif
         dcta:= tipogas->(cmpreturn(xCta,{|| descrip},1,.f.))
         ? ctaprov->nrocomp,dcta,ctaprov->ctadev,ctaprov->haber
      endif
      ctaprov->(dbSkip())
      work()
   enddo
   Setcomp(.f.)
   ?
   ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
   if !empty(opago->pesos)
      ? "                         -> En Pesos:",str(opago->pesos,16,2)
   endif
   if !empty(opago->dolar)
      ? "                         -> En Dolar:",str(opago->dolar,16,2)
   endif
   if !empty(opago->bonos)
      ? "                         -> En LECOR:",str(opago->bonos,16,2)
   endif
   if !empty(opago->lecop)
      ? "                         -> En LECOP:",str(opago->lecop,16,2)
   endif
   ? "                 Anticipo:",str(__anti,16,2)
   if nRete<>0
      ? "                Retencion:",str(nRete,16,2)
      if tiporete=="S"
         ?? " (Servicios)"
      else
         ?? " (Bienes)"
      endif
   endif
   ? "                Descuento:",str(__descu,16,2)
   ? "          Cheques Propios:",str(nchprop,16,2)
   ? "      Cheques de Terceros:",str(nchterc,16,2)
   ? "                    Total:",str(nEfec+nchprop+nchterc+nSaldo+__descu+__anti+nRete,16,2)
   ?
   if nchterc<>0
      ? "Detalle de Cheques de Terceros:"
      //agregar el detalle de cheques de terceros.
      aCh:= aDetaCh(xop)
      for nChq:= 1 to len(aCh)
         do case
         case aCh[nChq,3]==1
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==2
            ximpo:= aCh[nChq,2]
            cheq_ter->(dbGoto(aCh[nChq,1]))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         case aCh[nChq,3]==3
            ximpo:= aCh[nChq,2]
            chtpac->(dbGoto(aCh[nChq,1]))
            cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_ter->importe_ch),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(comp_int(cheq_ter->nrofactura,.t.))
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
         endcase
	 if aCH[nChq,5]
	    ximpopa:= aCH[nChq,4]
            ? "                     Pago a cuenta"
            ? "    Importe Cheque:",str(cheq_ter->importe_ch,16,2)
            ? "  Pagos anteriores:",Str(ximpopa,16,2)
            ? "     Pago a Cuenta:",Str(ximpo,16,2)
            ? "             Saldo:",Str(cheq_Ter->(importe_ch-ximpopa-ximpo),16,2)
         endif
      endfor
   endif
   if nchprop<>0
      ? "Detalle de Cheques Propios:"
      mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
      mae_bank->(dbSeek(str(xop,5),.f.))
      while mae_bank->(!Eof() .and. nroop==xop)
         ? "Ch:",mae_bank->nrocheque,mae_bank->NROCTABAN,mae_bank->importeche,mae_bank->vtocheque
         mae_bank->(dbSkip())
         work()
      enddo
   endif
   ?
   ? "     Tira N§",Str(opago->numtira,10)
   ?
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "         Autorizado Por                   Recibi Conforme"
   ? "       ",n_whoami(xuserid)
   ?
   ?
   ? "      ---------------------        ------------------------------"
   ? "           Rendido Por                 Firma y Sello del Cajero"
   eject
  endcase
  EndPrn()
  restore Screen From Scr
  if salida
     exit
  else
     xop:= nil     
  endif

EndDo
restore Screen From Scr
Return


Function aDetaCh(xop)
   local ca:= select()
   local xtot:= 0
   local ximpo:= 0
   local aRec:= {}
   local aCheques:= {}
   chtpac->(dbSetOrder(1))
   select cheq_ter
   dbSetOrder("OPOP")
   if dbSeek(str(xop,5),.f.)
      While !Eof() .and. nro_op==xop
         //if cheq_ter->pagoacta<>0
         if chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
            ximpo:= chtpac->importe
	    ximpopa:= chtpac->pagosant
            aAdd(aRec,chtpac->(recno()))
	    xpa:= .t.
         else
            ximpo:= cheq_Ter->importe_ch
	    ximpopa:= 0
	    xpa:= .f.
         endif
         cheq_ter->(aAdd(aCheques,{recno(),ximpo,1,ximpopa,xpa}))
         dbSkip()
      enddo
   endif
   xtot:= 0
   dbSetOrder("CHEQ_TE3")
   if dbSeek(xop,.f.)
      While !Eof() .and. dev_nroop==xop
         //if cheq_ter->pagoacta<>0
         if chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
            ximpo:= chtpac->importe
	    ximpopa:= chtpac->pagosant
            aAdd(aRec,chtpac->(recno()))
	    xpa:= .t.
         else
            ximpo:= cheq_Ter->importe_ch
	    ximpopa:= 0
	    xpa:= .f.
         endif
         cheq_ter->(aAdd(aCheques,{recno(),ximpo,2,ximpopa,xpa}))
         xtot+= ximpo
         dbSkip()
      enddo
   endif
   if chtpac->(dbSeek(str(xop,10),.f.))
      While chtpac->(!Eof() .and. nroop==xop)
         if aScan(aRec,chtpac->(recno()))==0
            chtpac->(aAdd(aCheques,{recno(),chtpac->importe,3,chtpac->pagosant,.t.}))
         endif
         chtpac->(dbSkip())
      enddo
   endif
   select (ca)
return aCheques

Function rdni(x,xsexo,xnombre)
local rdni
if x==0
	//agregado el 14/01/2020
	xsexo:= nil
	xnombre:= ""
	return strzero(0,8)
endif
rdni := val(mae_cli->(cmpreturn(x,{|| xsexo:= SEXO, xnombre:= nombre,DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
If !xsexo$"MF"
   xsexo:= nil
endif
return strzero(rdni,8)

Procedure AnuRecActa()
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
   cobdolar->(dbSetOrder(2))
   if cobdolar->(dbSeek(dtos(myDate())+str(xrec,10),.f.))
      @ 08,06 Say "Cred:"+cobdolar->codop+str(cobdolar->nrocred)+" $"+str(cobdolar->total,10,2)
      if confirm("Confirma Anulacion",{"No","Si"})==2
         cobdolar->(nrlock())
         if en_ajc(cobdolar->codop,cobdolar->nrocred)
            caj_cred->(nRLock())
            replace caj_cred->cancela with ctod('')
         endif
         cobdolar->(dbDelete())
         dbunlockall()
         dbCommitall()
         Error("Recibo Anulado")
      endif
   else
      Error("Recibo no es del dia","o recibo no registrado")
   endif
enddo
Return
