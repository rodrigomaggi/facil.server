#include "print.ch"
#include "inkey.ch"

function plazofijoonline()
Local aDatos:= {}
local aStru:= {}
local tmp
local i
local xtotal:= 0
local xcant:= 0
local _txt

if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP") .or. alltrim(n_WhoAmi())=="CESAR")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif



aadd(astru, {"id" ,"N",10,0})
aadd(astru, {"importe","N",12,2})
aadd(astru, {"intgan","N",8,2})
aadd(astru, {"vto","D",8,0})
aadd(astru, {"retgan","N",8,2})
tmp:= getnomdbfaux("pf")
dbcreate(tmp,astru)
nuse(tmp,{},.f.,.t.,,"PF")

//buscar en pf.txt 
_txt:= GetUltimoPF()
aplazos:= LeerPF(_txt)

for i:= 1 to len(aPlazos)
	xid:= val(aPlazos[i,9])
	if !plazofij->(cmpreturn("314"+str(xid,10),,1,.f.))
		pf->(ndbappend())
		pf->id:= val(aPlazos[i,9])
		pf->importe:= aPlazos[i,6]
		pf->intgan:= aPlazos[i,7]
		pf->retgan:= 0
		pf->vto:= ctod(aPlazos[i,5])
	else
		Error(str(xid),"Plazo fijo ya cargado")
	endif
end for
for i:= 1 to 15
	pf->(ndbappend())
end for
pf->(dbgotop())

aAdd(aDatos,{"NUMERO","M","ID" ,"9999999999",".T.","validpf()",Nil   })
aAdd(aDatos,{"CAPITAL","M","IMPORTE" ,"999999999.99","!empty(id)","importe>0",Nil   })
aAdd(aDatos,{"INTERESES","M","INTGAN" ,"99999.99","!empty(id)","intgan>0 .and. retgan<=intgan",Nil   })
aAdd(aDatos,{"IMPUESTOS","M","RETGAN" ,"99999.99","!empty(id)","retgan>=0 .and. retgan<=intgan",Nil   })
aAdd(aDatos,{"TOTAL","V","TOTAL_PF()","999999999.99"  ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"VENCIM","M","VTO" ,"","!empty(id)","vto>date() .and. vto<=date()+90",Nil   })
aAdd(aDatos,{"DIAS","V","vto-date()","999"  ,".T.",".T."               ,Nil   })

while .t.
	pf->(dbgotop())
	pf->(abmTabla(,,,,aDatos,,,NIL))

	xdias:= 0
	xint:= 0
	xret:= 0
	xtotal:= 0
	xcant:= 0
	pf->(dbgotop())
	while pf->(!eof())
		if !empty(pf->id) .and. pf->importe>0 .and. pf->intgan>0 .and. !empty(pf->vto)
			xtotal+= pf->importe
			xint+= pf->intgan
			xret+= pf->retgan
			xdias+= pf->vto-date()
			xcant++
		endif
		pf->(dbskip())
	enddo
	if xtotal==0
		exit
	endif
	nRecu(5,5,12,34)
	@ 6,6 Say "Cantidad...: "+str(xcant,2)
	@ 7,6 Say "Capital....: "+str(xtotal,15,2)
	@ 8,6 Say "Intereses..: "+str(xint,15,2)
	@ 9,6 Say "Retenciones: "+str(xret,15,2)
	@10,6 Say "A Cobrar...: "+str(xtotal+xint-xret,15,2)
	@11,6 Say "Dias.......: "+str(xdias/xcant,4)
	if confirm("Graba "+str(xcant,2)+" plazos fijos? Capital: $"+alltrim(str(xtotal,14,2)),{"Si","No"})==1
		pf->(dbgotop())
		while pf->(!eof())
			if !empty(pf->id) .and. pf->importe>0 .and. pf->intgan>0 .and. !empty(vto)
				if !plazofij->(cmpreturn("314"+Str(pf->id,10),,1,.f.))
					plazofij->(ndbAppend())
					plazofij->fecha:= myDate()
					plazofij->id := pf->id
					plazofij->bco:= "314"
					plazofij->vto:= pf->vto
					plazofij->Importe:= pf->importe
					plazofij->IntGan:= pf->intgan
					plazofij->RetGan:= pf->retgan
					plazofij->userid:= n_userid()
					plazofij->moneda:= "P"
					plazofij->feccob := pf->vto
					plazofij->cobuserid:= n_userid()
					plazofij->interno:= asipf_online(plazofij->id,plazofij->vto,plazofij->importe,plazofij->intgan,plazofij->retgan)
					plazofij->(dbunlock())
					plazofij->(dbcommit())
				endif
			endif
			pf->(dbskip())
		enddo
		Error("Plazos fijos grabados")
		ferase(_txt)
		exit
	endif
enddo

Return


FUNCTION LeerPF(_txt)
   
   LOCAL cTexto := MEMOREAD( _txt )
   LOCAL aLineas := HB_ATOKENS( cTexto, HB_OSNewLine() )
   LOCAL aPlazos := {}
   LOCAL cLinea, aCampos
   LOCAL nCapital, nInteres, nTasa

   FOR EACH cLinea IN aLineas
      cLinea := ALLTRIM( cLinea )

      IF LEFT( cLinea, 5 ) == "Banca"
         // Normaliza espacios m£ltiples
         DO WHILE "  " $ cLinea
            cLinea = STRTRAN( cLinea, "  ", "|" )
         ENDDO

         // Si quedaron pipes dobles porque hab¡a m s de 2 espacios, los limpiamos
         DO WHILE "||" $ cLinea
            cLinea = STRTRAN( cLinea, "||", "|" )
         ENDDO

         aCampos = HB_ATOKENS( cLinea, "|" )

         // Limpieza de importes manteniendo signo
         nCapital := Val( StrTran(Strtran( Strtran( aCampos[6], "$", "" ), ".", "" ),",",".") )
         nInteres := Val( StrTran(Strtran( Strtran( aCampos[7], "$", "" ), ".", "" ),",",".") )
         nTasa    := Val( Strtran( aCampos[8], "%", "" ) )

         AADD( aPlazos, { ;
            aCampos[1], ;  // Producto
            aCampos[2], ;  // Estado
            aCampos[3], ;  // Fecha constituci¢n
            Val( aCampos[4] ), ; // Plazo
            aCampos[5], ;  // Fecha vencimiento
            nCapital, ;    // Capital
            nInteres, ;    // Intereses
            nTasa, ;       // Tasa
            aCampos[9];     // Comprobante
         } )

      ENDIF
   NEXT

   RETURN aPlazos


   FUNCTION GetUltimoPF()
   LOCAL cPath := GetEnv( "HOME" )+"/Descargas/"
   LOCAL aFiles := DIRECTORY( cPath+"Consulta_Historica_Plazos_Fijos*.txt" )
   LOCAL cBestFile := ""
   LOCAL dBestFecha := Ctod("")     // La mejor fecha
   LOCAL nBestSeg := 0              // Mejor hora en segundos

   LOCAL i, cFile, dFecha, nSeg

   FOR i := 1 TO LEN( aFiles )
      cFile := aFiles[i][1]  // Nombre del archivo

      IF EsArchivoReciente( cPath,cFile, @dFecha, @nSeg )
         // Si es el primero que cumple o es m s reciente que el anterior
         IF dBestFecha == Ctod("") .OR. dFecha > dBestFecha .OR. ;
            (dFecha == dBestFecha .AND. nSeg > nBestSeg)

            dBestFecha := dFecha
            nBestSeg   := nSeg
            cBestFile  := cFile
         ENDIF
      ENDIF
   NEXT

   RETURN cPath+cBestFile   // Puede devolver "" si no hay ninguno v lido

FUNCTION EsArchivoReciente( cPath, cArchivo, dFechaOut, nSegOut )
   LOCAL cTexto := MEMOREAD( cPath+cArchivo )
   LOCAL aLineas := HB_ATOKENS( cTexto, HB_OSNewLine() )
   LOCAL cLinea, dFechaDescarga, nSegDescarga, nSegActual
	LOCAL cFechaHora

	LOCAL cFecha
	LOCAL cHora

   FOR EACH cLinea IN aLineas
      IF "Fecha de descarga:" $ cLinea
		cFechaHora := ALLTRIM( SUBSTR( cLinea, AT( ":", cLinea ) + 1 ) )

        cFecha := SUBSTR( cFechaHora, 1, 10 )
        cHora  := SUBSTR( cFechaHora, 12 )


         dFechaDescarga := CTOD( cFecha )
         nSegDescarga := Val( SUBSTR(cHora,1,2) ) * 3600 + ;
                         Val( SUBSTR(cHora,4,2) ) * 60 + ;
                         Val( SUBSTR(cHora,7,2) )

         // Guardamos para comparaci¢n externa
         dFechaOut := dFechaDescarga
         nSegOut   := nSegDescarga

         // Validar que no tenga m s de 15 minutos
         IF dFechaDescarga == DATE() .AND. ;
            Abs( SECONDS() - nSegDescarga ) <= 900
            RETURN .T.
         ENDIF
         RETURN .F.
      ENDIF
   NEXT
   RETURN .F.


Function asiPF_Online(xid,xvto,xcap,xint,xret)
Local nInterno:= 0
aParam:= {}
nInterno:= ActRecurso(46)
xInterno:= ActRecurso(47)
aAdd(aParam,{"NINTERNO",nInterno})
aAdd(aParam,{"XINTERNO",xInterno})
aAdd(aParam,{"PARAMETROS",xid,date(),xvto,xcap,xint,xret})
qpr("ASIPF",aParam)
Return nInterno


function validpf()
local rta:= .t.
local rn:= recno()
local xid:= id
if empty(id)
	error("DEBE INGRESAR EL NUMERO DEL PLAZO FIJO")
	rta:= .f.
else
	//ver que no este repetido dentro del temporal
	if plazofij->(cmpreturn("314"+str(xid,10),,1,.f.))
		error("PLAZO FIJO YA INGRESADO")
		rta:= .f.
	else
		dbgotop()
		while !eof()
			if rn<>recno()
				if !empty(id)
					if xid==id
						Error("NUMERO DE PLAZO FIJO YA INGRESADO")
						rta:= .f.
						exit
					endif
				endif
			endif
			dbskip()
		enddo
		dbgoto(rn)
	endif
endif
return rta

function total_pf()
return importe+intgan-retgan


Function valicf(xcf,nReten)
local rta:= .f.
do case
case xcf=="C"
   rta:= nReten==0
   if !rta
      Error("Depositos de Plazo Fijo del Contador","No tienen que tener retencion")
   endif
case xcf=="F"
   rta:= nReten>0
   if !rta
      Error("Depositos de Plazo Fijo de Facil","Tienen que tener retencion")
   endif
end case
return rta

Procedure CargaPlazoFijo(xmodi)
Local scr:= SaveScreen()
Local nPF:= 0
Local cCodBan:= space(3)
Local dVencim:= myDate()
Local nImpo:= 0
Local nIntGan:= 0
Local nEfec:= 0

ifnil(@xmodi,.f.)

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
	cCH:= space(10)
	aChProp:= {}
	nChProp:= 0
	cCta:= "810       "
	nReten:= 0
	xmoneda:= "P"
	xCF:= " "
	nRecu(5,5,20,70)
	if xmodi
		@ 6,06 Say "        Banco:" Get cCodBan  Picture "@!" valid ayuBco2(@cCodBan)
		@ 7,06 Say "N§ Plazo Fijo:" Get nPF      Picture "9999999999" Valid !Empty(nPF) .and. plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.)) // .and. plazofij->interno==0
		Read
		if lastkey()==27
			exit
		endif
		if plazofij->interno==0
			if !empty(plazofij->feccob)
				Error("Plazo fijo ya cobrado")
				Loop
			endif
		endif
		dVencim:= plazofij->vto
		nImpo:= plazofij->Importe
		nIntGan:= plazofij->IntGan
		nReten:= plazofij->RetGan
		xmoneda:= plazofij->moneda
		xv:= plazofij->fecha
		xvieagrego:= plazofij->vieagrego
		xviepf:= plazofij->viepf
	else
		@ 6,06 Say "        Banco:" Get cCodBan  Picture "@!" valid ayuBco2(@cCodBan)
		@ 7,06 Say "N§ Plazo Fijo:" Get nPF      Picture "9999999999" Valid !Empty(nPF) .and. !plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.))
		xv:= mydate()
	endif
	@ 8,06 Say "  Vencimiento:" Get dVencim  Valid dVencim>xv
	@ 9,06 Say "Importe Depo.:" Get nImpo    Picture "9999999999.99" Valid if(xmodi,nImpo>=0,nImpo>0)
	@10,06 Say "  Int.Ganados:" Get nIntGan  Picture "9999999999.99" Valid nIntGan>=0
	@11,06 Say "  Retenciones:" Get nReten   Picture "9999999999.99" Valid nReten>=0
	if !xmodi
		@12,06 Say "[P]esos/[D]olares:" Get xMoneda Picture "!" valid xMoneda$"PD" //when {|| xmoneda:= if(cCodBan=="200","P",xmoneda), cCodBan<>"200" }
		@13,06 Say "[C]ontador/[F]acil:" Get xCF Picture "!" valid lastkey()==K_UP .or. (xCF$"CF" .and. valicf(xcf,nReten)) when {|| nsay(14,06,"        Total: "+str(nImpo+nIntGan-nReten,10,2)),cCodBan<>"200"}
	endif
	Read
	nsay(14,06,"        Total: "+str(nImpo+nIntGan-nReten,13,2))
	if xmodi
		if lastkey()==27
			loop
		endif
	else
		if lastkey()==27
			exit
		endif
	endif
	@14,06 Say "        Total: "+str(nImpo+nIntGan-nReten,13,2)
	if Confirm("Confirma Datos",{"Si","No"})==1
      //volver a confirmar numero de plazo fijo
		if xmodi
			if plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.))
				if plazofij->interno==0
					if !empty(plazofij->feccob)
						Error("Plazo fijo ya cobrado")
						Loop
					endif
					xdif:= 0
					if plazofij->importe<>nImpo .and. !empty(xviepf)
						//si se modifica el importe... y es una renovacion
						//debo modificar el vieagrego
						//y el agrego en el plazofij anterior
						//la diferencia
						xdif:= plazofij->importe-nImpo
					endif
				else
					anuVencim:= plazofij->vto
					anuImpo:= plazofij->Importe
					anuIntGan:= plazofij->IntGan
					anuReten:= plazofij->RetGan
				endif
				plazofij->(nrlock())
				plazofij->vto:= dVencim
				plazofij->Importe:= nImpo
				plazofij->IntGan:= nIntGan
				plazofij->RetGan:= nReten
				plazofij->userid:= n_userid()
				plazofij->moneda:= xmoneda
				if plazofij->interno==0
					if !empty(xviepf) .and. xdif<>0
						plazofij->vieagrego:= plazofij->vieagrego-xdif
						plazofij->(dbunlock())
						plazofij->(dbcommit())
						//busco el anterior
						if plazofij->(cmpreturn(cCodBan+Str(xviepf,10),,1,.f.))
							plazofij->(nrlock())
							plazofij->agrego:= plazofij->agrego-xdif
						endif
					endif
				else
					plazofij->feccob := dVencim
					plazofij->cobuserid:= n_userid()
					//anular plazofij->interno
					//volver a hacer el nuevo asiento
					asipf_online(plazofij->id,anuVencim,-anuImpo,-anuIntGan,-anuReten)
					
					plazofij->interno:= asipf_online(plazofij->id,plazofij->vto,plazofij->importe,plazofij->intgan,plazofij->retgan)
				endif
				plazofij->(dbunlock())
				plazofij->(dbcommit())
				if plazofij->interno==0
					if xv<>mydate()
						Error("Reprocesar caja del dia",dtoc(xv))
					endif
				endif
			else
				Error("Plazo Fijo no existe")
			endif
		else
			if !plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.))
				plazofij->(ndbAppend())
				plazofij->fecha:= myDate()
				plazofij->id := npf
				plazofij->bco:= cCodBan
				plazofij->vto:= dVencim
				plazofij->Importe:= nImpo
				plazofij->IntGan:= nIntGan
				plazofij->RetGan:= nReten
				plazofij->userid:= n_userid()
				plazofij->moneda:= xmoneda
				plazofij->(dbunlock())
				plazofij->(dbcommit())
			else
				Error("Plazo Fijo ya Registrado")
			endif
		endif
   endif
enddo
Restore Screen From Scr
Return

Procedure CobrPlazoFijo()
Local scr:= SaveScreen()
Local nPF:= 0
Local nnPF:= 0
Local cCodBan:= space(3)
Local dVencim:= myDate()
Local ndVencim:= myDate()
Local nImpo:= 0
Local nnImpo:= 0
Local nIntGan:= 0
Local nnIntGan:= 0
Local nnReten:= 0
Local nRetGan:= 0
Local nCobrado:= 0
Local xMoneda:= " "
Local xCF:= " "
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,21,70)
   @ 6,06 Say "        Banco:" Get cCodBan  Picture "@!" valid ayuBco2(@cCodBan)
   @ 7,06 Say "N§ Plazo Fijo:" Get nPF      Picture "9999999999" Valid !Empty(nPF) .and. plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.)) .and. empty(plazofij->feccob) .and. plazofij->interno==0
   @ 8,06 Say "  Vencimiento:" Get dVencim  when {|| dVencim:= plazofij->vto,.f.}
   @ 9,06 Say "      Importe:" Get nImpo    Picture "9999999999.99" when {|| nImpo:= plazofij->importe,.f.}
   @10,06 Say "  Int.Ganados:" Get nIntGan  Picture "9999999999.99" when {|| nIntGan:= plazofij->intgan,.f.}
   @11,06 Say " Ret.G.P.Fijo:" Get nRetGan  Picture "9999999999.99" when {|| nRetGan:= plazofij->retgan,plazofij->retgan==0} //Valid nRetGan>=0 .and. nRetGan<=nImpo+nIntGan
   @12,06 Say "      Cobrado:" Get nCobrado Picture "9999999999.99" when {|| nCobrado:= nImpo+nIntGan-nRetGan,.f.}
   @13,06 Say "       Moneda:" Get xMoneda  Picture "!" when {|| xMoneda:= plazofij->moneda,.f.} 
   @14,06 Say "Nuevo Pl.Fijo:" Get nnPF     Picture "9999999999" Valid Empty(nnPF) .or. !plazofij->(cmpreturn(cCodBan+Str(nnPF,10),,1,.f.))
   @15,06 Say "      Importe:" Get nnImpo   Picture "9999999999.99" When {|| nnImpo:= if(empty(nnPF),0,nCobrado), !empty(nnPF)} valid nnImpo>0
   @16,06 Say "  Vencimiento:" Get ndVencim Valid ndVencim>myDate() when !empty(nnPF)
   @17,06 Say "  Int.Ganados:" Get nnIntGan Picture "9999999999.99" Valid nnIntGan>=0 when !empty(nnPF)
   @18,06 Say "  Retenciones:" Get nnReten  Picture "9999999999.99" Valid nnReten>=0 when !empty(nnPF)
   @19,06 Say "[C]ontador/[F]acil:" Get xCF Picture "!" valid lastkey()==K_UP .or. (xCF$"CF" .and. valicf(xcf,nnReten)) when {|| if(!empty(nnPF),nsay(20,06,"        Total: "+str(nnImpo+nnIntGan-nnReten,13,2)),""),!empty(nnPF) .and. cCodBan<>"200" }
   Read
   if lastkey()==27
      exit
   endif
   if dVencim<myDate()
      Error("Plazo Fijo no vencido")
   endif
   if nRetGan>nIntGan
      Error("Retencion de Ganancias P.F.","Mayor que interes ganado")
   endif
   xxx:= ""
   if !empty(nnPF)
      xxx:= "Nuevo PF:"+str(nnImpo+nnIntGan-nnReten,14,2)
   endif
   if Confirm("Confirma Datos "+xxx,{"Si","No"})==1
      //volver a confirmar numero de plazo fijo
      if plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.))
         if empty(plazofij->feccob)
            plazofij->(nRLock())
            plazofij->feccob := myDate()
            plazofij->retgan := nRetGan
            plazofij->cobuserid:= n_userid()
			if nnpf<>0
				plazofij->nuevopf:= nnpf
				plazofij->agrego:= round(nnImpo-nCobrado,2)
			endif
            plazofij->(dbunlock())
            plazofij->(dbcommit())
			xMoneda:= plazofij->moneda
			//armar el nuevo plazo fijo
			if nnpf<>0 .and. nnImpo>0
               	if !plazofij->(cmpreturn(cCodBan+Str(nnPF,10),,1,.f.))
                  	plazofij->(ndbAppend())
                  	plazofij->fecha:= myDate()
                  	plazofij->id := nnpf
                  	plazofij->bco:= cCodBan
                  	plazofij->vto:= ndVencim
                  	plazofij->Importe:= nnImpo
                  	plazofij->IntGan:= nnIntGan
                  	plazofij->RetGan:= nnReten
                  	plazofij->userid:= n_userid()
					plazofij->moneda:= xmoneda
	          		plazofij->viepf:= npf
	          		plazofij->vieagrego:= round(nnImpo-nCobrado,2)
                  	plazofij->(dbunlock())
                  	plazofij->(dbcommit())
       	       	else
                  	Error("Plazo Fijo ya Registrado")
	       		endif 
	    	endif 
         else
            Error("Plazo Fijo ya Cobrado")
         endif
      else
         Error("Plazo Fijo no encontrado")
      endif
   endif
enddo
Restore Screen From Scr
Return

Procedure ProyPF()
local xFC:= ctod("")
local xFR:= ctod("")
local xPF:= 0
local xBCO:= Space(3)
local int:= {0,0,""}
local xopc
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
    nRecu(5,5,11,70,"Seguimientos de Plazos Fijos")
    @ 8,6 Say "PF Emit. antes de ... (inclusive) y vto post.a...:" Get xFC 
    @ 9,6 Say "Banco:" Get xBco when empty(xFC) valid !empty(xBCO)
    @ 9,18 Say "Plazo Fijo N§:" Get xPF Picture "9999999999" when empty(xFC) valid !empty(xPF) .and. plazofij->(cmpreturn(xBCO+str(xPF,10),,1,.f.))
    @10,6 Say "Rastrear cada PF hasta:" Get xFR
    Read
    if lastkey()==27
		exit
    endif
	if empty(xPF)
		xopc:= Confirm("Filtrar",{"Sin Filtro","Facil","Contador","Online","Contador >>> Facil","Facil >>> Contador"},12,30,"M")
	else
		xopc:= 1
	endif
    aPF:= {}
    if xPF<>0
		plazofij->(dbsetorder(1))
		if plazofij->(cmpreturn(xBCO+str(xPF,10),,1,.f.))
	    	while .t.
				if plazofij->nuevopf==0
		    		aAdd(aPF,plazofij->(bco+str(id)))
		    		exit
				else
		    		auxpf:= plazofij->(bco+str(id))
		    		if !plazofij->(cmpreturn(xBCO+str(nuevopf,10),,1,.f.))
						aAdd(aPF,auxpf)
						exit
		    		endif
				endif
	    	enddo
		endif
    else
		plazofij->(dbsetorder(4))
		plazofij->(dbseek(dtos(xFC+1),.t.))
		while plazofij->(!eof())
			if plazofij->fecha<=xFC
				_dequien:= if(plazofij->interno<>0,"O",if(plazofij->retgan==0,"C","F"))
				do case
				case xopc==2
					//Facil
					xok:= _dequien=="F"
				case xopc==3
					//Contador
					xok:= _dequien=="C"
				case xopc==4
					//Online
					xok:= _dequien=="O"
				case xopc==5
					//contador Facil
					xok:= _dequien=="F"
				case xopc==6
					//Facil Contador
					xok:= _dequien=="C"
				otherwise
					xok:= .t.
				end case
				if xok
					aAdd(aPF,plazofij->(bco+str(id)))
				endif
			endif
			plazofij->(dbskip())
		enddo
    endif
    StartPrn(,1)
    setcomp(.t.)
    ? "Bco Numero P.F  Emision  Vencim.        Capital        Interes      Retencion        Total Quien         Agrego"
    setcomp(.f.)
    // 123 1234567890 12/12/12 12/12/12 12345678908.93 12345678908.93 12345678908.93 123456789.93 123456 1234567890
    for p:= 1 to len(aPF)
		if xopc>4
			int:= pf_hist_cambios(aPF[p],0,"",xFR,xPF)
			if xopc==5
				xok:= left(int[3],1)=="F" .and. "C"$substr(int[3],2)
			else
				//xopc==6
				xok:= left(int[3],1)=="C" .and. "F"$substr(int[3],2)
			endif
		else
			xok:= .t.
		endif
		if xok
			int:= pf_hist(aPF[p],0,"",xFR,xPF)
			setcomp(.t.)
			? "               Total de Interes Ganado:",str(int[1],14,2),"Dias:",str(int[2],6)
			setcomp(.f.)
			? replicate("-",80)
		endif
    end for
    eject
    endprn()
enddo
Return

function pf_hist_cambios(_pf,agreg,tab,xFR,xPF)
	local rta:= {0,0,""}
	local auxrta:= {0,0,""}
	plazofij->(dbsetorder(1))
	if plazofij->(dbseek(_pf,.f.))
		if tab==""
			__aux:= .t.
		else
			if plazofij->vto>=xFR
				__aux:= .t.
			else
				__aux:= .f.
			endif
		endif
		if __aux
			_dequien:= if(plazofij->interno<>0,"O",if(plazofij->retgan==0,"C","F"))
			rta:= {plazofij->intgan,plazofij->(vto-fecha),_dequien}		                                                                      
			if plazofij->viepf<>0
				auxrta:= pf_hist_cambios(plazofij->(bco+str(viepf)),plazofij->vieagrego," > ",xFR,xPF)
				rta[1]+= auxrta[1]
				rta[2]+= auxrta[2]
				rta[3]+= auxrta[3]
			endif
		endif
	endif
	return rta
	

function pf_hist(_pf,agreg,tab,xFR,xPF)
local rta:= {0,0}
local auxrta:= {0,0}
plazofij->(dbsetorder(1))
if plazofij->(dbseek(_pf,.f.))
    if tab==""
		__aux:= .t.
    else
		if plazofij->vto>=xFR
	    	__aux:= .t.
		else
	    	__aux:= .f.
		endif
    endif
    if __aux
		rta:= {plazofij->intgan,plazofij->(vto-fecha)}
		setcomp(.t.)
		if xPF==plazofij->id
	    	? ""
		endif
		? tab+if(tab=="",plazofij->bco,""),plazofij->id,plazofij->fecha,plazofij->vto,;                                                                                    
	    plazofij->importe,plazofij->intgan,plazofij->retgan,str(plazofij->(importe+intgan-retgan),12,2),if(plazofij->interno<>0,"Online",if(plazofij->retgan==0,"Conta.","Facil."))
		if agreg<>0
	    	?? "",str(agreg,14,2)
		endif
		if xPF==plazofij->id
	    	? ""
		endif
		setcomp(.f.)
		if plazofij->viepf<>0
	    	auxrta:= pf_hist(plazofij->(bco+str(viepf)),plazofij->vieagrego," > ",xFR,xPF)
	    	rta[1]+= auxrta[1]
	    	rta[2]+= auxrta[2]
		endif
    endif
endif
return rta

Procedure lstPlazoFijo(pfec1,pfec2,h)
Local scr:= saveScreen()
xfec1:= xfec2:= myDate()
xDeta:= "S"
While .t.
   if pfec1==nil
      nrecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" get xfec1 Valid !empty(xfec1)
      @ 7,6 Say "      hasta:" get xfec2 Valid xfec2>=xfec1
      @ 8,6 Say "Detallado:" Get xDeta Picture "!" valid xDeta$"SN"
      read
      if lastkey()==27
         exit
      endif
      h:= 1
      StartPrn(,1)
   else
      xFec1:= pfec1
      xFec2:= pfec2
      xDeta:= "S"    
   endif
   titPF(@h)
   ?
   ? nNegrita("DEPOSITOS PLAZO FIJO")
   ?
   xtot1:= xtot2:= xtot3:= 0
   dtot1:= dtot2:= dtot3:= 0
   plazofij->(dbSetOrder(2))
   plazofij->(dbSeek(dtos(xfec1),.t.))
   while plazofij->(!eof() .and. fecha<=xfec2)
      if xDeta=="S"
	      titPF(@h)
	      setcomp(.t.)
    	  ? plazofij->fecha,;
	        BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
    	    plazofij->bco,;
	        plazofij->id,;
    	    plazofij->vto,;
	        str(plazofij->importe,14,2),;
    	    plazofij->intgan,;
	        space(8),;
    	    plazofij->retgan,;
	        str(plazofij->(importe+intgan-retgan),14,2),;
			plazofij->moneda
		  if plazofij->viepf<>0
         	do case
			case plazofij->vieagrego>0
            	?? " SE AGREGO "+str(plazofij->vieagrego,12,2)
			case plazofij->vieagrego==0
            	?? " SE RENOVO"
			case plazofij->vieagrego<0
            	?? " SE RETIRO "+str(-plazofij->vieagrego,12,2)
         	endcase
      	  else
         	?? " NUEVO"
      	  endif	     
          setcomp(.f.)
      endif
      if plazofij->moneda=="D"
         dtot1+= plazofij->importe
         dtot2+= plazofij->intgan
	 	 dtot3+= plazofij->retgan
      else
         xtot1+= plazofij->importe
         xtot2+= plazofij->intgan
	     xtot3+= plazofij->retgan
      endif
      plazofij->(dbSkip())
   enddo
   setComp(.t.)
   ? "                          Total de depositos   $",str(xtot1,14,2),str(xtot2,10,2),space(8),str(xtot3,10,2),str(xtot1+xtot2-xtot3,14,2)
   ? "                          Total de depositos U$S",str(dtot1,14,2),str(dtot2,10,2),space(8),str(dtot3,10,2),str(dtot1+dtot2-dtot3,14,2)
   setComp(.f.)
   ?
   ? nNegrita("COBRANZA DE PLAZO FIJO")
   ?
   xtot1:= xtot2:= xtot3:= 0
   dtot1:= dtot2:= dtot3:= 0
   plazofij->(dbSetOrder(3))
   plazofij->(dbSeek(dtos(xfec1),.t.))
   while plazofij->(!eof() .and. feccob<=xfec2)
      if xDeta=="S"
      titPF(@h)
      setcomp(.t.)
      ? plazofij->fecha,;
        BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
        plazofij->bco,;
        plazofij->id,;
        plazofij->vto,;
        str(plazofij->importe,14,2),;
        plazofij->intgan,;
        plazofij->feccob,;
        plazofij->retgan,;
        str(plazofij->(importe+intgan-retgan),14,2),;
	plazofij->moneda
      if plazofij->nuevopf<>0
         do case
	 case plazofij->agrego>0
            ?? " SE AGREGO "+str(plazofij->agrego,12,2)
	 case plazofij->agrego==0
            ?? " RENOVACION"
	 case plazofij->agrego<0
            ?? " SE RETIRO "+str(-plazofij->agrego,12,2)
         endcase
      else
         ?? " COBRO"
      endif	     
      setcomp(.f.)
      endif
      if plazofij->moneda=="D"
         dtot1+= plazofij->importe
         dtot2+= plazofij->intgan
	 dtot3+= plazofij->retgan
      else
         xtot1+= plazofij->importe
         xtot2+= plazofij->intgan
         xtot3+= plazofij->retgan
      endif
      plazofij->(dbSkip())
   enddo
   setComp(.t.)
   ? "                          Total de cobranzas   $",str(xtot1,14,2),str(xtot2,10,2),space(8),str(xtot3,10,2),str(xtot1+xtot2-xtot3,14,2)
   ? "                          Total de cobranzas U$S",str(dtot1,14,2),str(dtot2,10,2),space(8),str(dtot3,10,2),str(dtot1+dtot2-dtot3,14,2)
   setComp(.f.)
   ?
   ? nNegrita("VENCIMIENTOS DE PLAZO FIJO DIA:"+dtoc(myDate()))
   ?
   xtot1:= xtot2:= xtot3:= 0
   dtot1:= dtot2:= dtot3:= 0
   plazofij->(dbSetOrder(4))
   
   //plazofij->(dbSeek(dtos(myDate()),.t.))
   plazofij->(dbgotop())
   while plazofij->(!eof() .and. vto<=myDate())
      if empty(plazofij->feccob) .or. plazofij->vto==mydate()
        if xDeta=="S"
    	    titPF(@h)
    	    setcomp(.t.)
    	    ? plazofij->fecha,;
    	    BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
    	    plazofij->bco,;
    	    plazofij->id,;
    	    plazofij->vto,;
    	    str(plazofij->importe,14,2),;
    	    plazofij->intgan,;
    	    space(8),;
    	    plazofij->retgan,;
    	    str(plazofij->(importe+intgan-retgan),14,2),;
	    	plazofij->moneda
	    	if plazofij->vto<mydate()
	       		?? " *PENDIENTE*"
	    	endif
    	    setcomp(.f.)
        endif
        if plazofij->moneda=="D"
            dtot1+= plazofij->importe
            dtot2+= plazofij->intgan
            dtot3+= plazofij->retgan
        else
    	    xtot1+= plazofij->importe
            xtot2+= plazofij->intgan
            xtot3+= plazofij->retgan
        endif
      endif
      plazofij->(dbSkip())
   enddo
   setComp(.t.)
   ? "                       Total de vencimientos   $",str(xtot1,14,2),str(xtot2,10,2),space(8),str(xtot3,10,2),str(xtot1+xtot2-xtot3,14,2)
   ? "                       Total de vencimientos U$S",str(dtot1,14,2),str(dtot2,10,2),space(8),str(dtot3,10,2),str(dtot1+dtot2-dtot3,14,2)
   setComp(.f.)
   if pfec1==nil
      eject
      EndPrn()
   else
      ?
      exit
   endif   
enddo
restore screen from scr
Return

Procedure titPF(h,st)
ifnil(@st,"PLAZOS FIJOS")
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(EMPRESA)
   ?
   ? "INFORME DE "+st+"  PERIODO:",xfec1,xfec2,"FECHA DE EMISION:",myDate(),"Hoja:",str(h++,3)
   ?
   if st=="PLAZOS FIJOS"
      setComp(.t.)
      ? "  FECHA  BANCO           COD  N§ P.FIJO   VTO           IMPORTE   INT.GAN. FEC.COB.    RETENC.          TOTAL"
      ? "-------------------------------------------------------------------------------------------------------------"
       //12345678 123456789012345 123 1234567890 12345678 12345678901234 1234567890 12345678 1234567890 12345678901234
      setComp(.f.)
   endif      
endif
