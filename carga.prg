#include "print.ch"
#include "inkey.ch"
#include "getmemo.ch"

Function VerSiEsPPCVip(xdni)
local rta:= .f.
local rn:= mae_cred->(recno())
local or:= mae_cred->(indexord())
local malpago:= .f.
//los creditos no pueden ser RF. si es RF alguno de los dos ultimos creditos no tiene 
//el beneficio
//los creditos no pueden estar en legales ni extrajud (esos dos ultimos)
//la tarjeta no puede estar en legales ni extrajud
//tengo que buscar los dos ultimos creditos y ver que esten pagados
//y con todas las cuotas antes del vencimiento
//primero veo la tarjeta
if en_ajt(xdni)
    rta:= .f.
    return rta
endif
cta_cte->(dbsetorder(1))
mae_cred->(dbsetorder(1))
if mae_cred->(dbseek(xdni,.f.,.t.)) //encuentro el ultimo
    //este es el ultimo
    if mae_cred->cuotadeu==0 .and. mae_cred->codop<>"RF " .and. !en_ajc(mae_cred->codop,mae_cred->nrocred)
	//ver si esta pagado ok
	malpago:= .f.
	cta_cte->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
	while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
	    if cta_cte->codint==3 //es con punitorios
		malpago:= .t.
		exit
	    endif
	    cta_cte->(dbskip())
	enddo
	if !malpago
	    mae_cred->(dbskip(-1))
	    if mae_cred->codsolic==xdni
		//tiene 2 creditos o mas
		//este es el penultimo
		if mae_cred->cuotadeu==0 .and. mae_cred->codop<>"RF " .and. !en_ajc(mae_cred->codop,mae_cred->nrocred)
		    //ver si esta pagado ok
		    malpago:= .f.
		    cta_cte->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
		    while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
			if cta_cte->codint==3 //es con punitorios
			    malpago:= .t.
			    exit
			endif
			cta_cte->(dbskip())
		    enddo
		    if !malpago
			//dos creditos ultimos pagados sin punitorios
			rta:= .t.
		    endif
		endif
	    endif
	endif
    endif
endif
mae_cred->(dbsetorder(or))
mae_cred->(dbgoto(rn))
Return rta

Procedure Carga(esAdelanto)
Local SCR:= SaveScreen()
Local SDNI:= GDNI:= EMPREG:= EMPREG2:= EMPRE:= _EMPRE2:= CAJA:= CAPI:= CUOT:= MCUOT:= SALARIO:= DNAUTOR:= 0
Local CAJAJ:= SPACE(10),BRESER:= ' ',xmes,xano,xmotivoRes:= 0
Local COD:= Space(3),FPV:= CtoD(''),lpt,dComercio:= 0
Local dAmigo:= 0
Local xPEP:= .f.
Local xLegajo:= 0
Local xSeccion:= space(15)
Local xCargo:= space(15)
Local xTurno:= space(15)
Local xFecIng:= ctod('')
Local xNJub:= space(11)
Local gsalario:= 0
Local g2Salario:= 0
Local xgLegajo:= 0
Local xgSeccion:= space(15)
Local xgCargo:= space(15)
Local xgTurno:= space(15)
Local xgFecIng:= ctod('')
Local xgNJub:= space(11)
Local xg2Legajo:= 0
Local xg2Seccion:= space(15)
Local xg2Cargo:= space(15)
Local xg2Turno:= space(15)
Local xg2FecIng:= ctod('')
Local sconf:= .t.
Local gconf:= .t.
Local xCom:= 0
Local XCOD:= "   "
Local XCAP:= 0
Local XCTAS:= 0
Local Comerc:= 0
Local xVend:= space(20)
Local xVenContr:= ctod("")
Local x2VenContr:= ctod("")
local userant
local usernew
local usernewsals
local usernewsalg
local usernewsev
local usernewmut
local __autoriza

Local Ssalario:= 0
Local x2Legajo:= 0
Local x2Seccion:= space(15)
Local x2Cargo:= space(15)
Local x2Turno:= space(15)
Local x2FecIng:= ctod('')
local xRetEfe:= 0
local montodeb:= 0
//Local x2NJub:= space(15)

capiaux:= 0

if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

ifnil(@esadelanto,.f.)

aDetaDeb:= nil

userant:= n_userid()
clubpref:= .f.
mercsud:= .f.
xgar:= " "
xjub:= " "
xSellado:= 0
xCargos:= 0
xcomision:= 0
xPremio:= Space(18)
xdias:= 0
xcom:= 0
XCOD:= "   "
XCAP:= 0
XCTAS:= 0
xcapauto:= 0
xuserauto:= "NA"
comerc:= 0
codcom:= "^00 ^01 ^02 ^"
datosaux:= {}
xSV:= " "
xTransf:= " "
xccs:= 0
nRecu(3,5,27,100)
Say(n_WhoAmi(),3,7)
if !esadelanto
    @ 4, 6 Say "AUTORIZACION...:" Color nGetColor(6) Get DNAUTOR Picture "9999999999" valid valiAutor(DNAUTOR,@COD,@SDNI,@GDNI,@CAPI,@CUOT,@MCUOT)
    @ 4,40 Say "BAJO RESERVA:" Color nGetColor(6) Get BRESER Picture "!" valid BRESER$"SN" when !empty(DNAUTOR)
    @ 4,56 Say "MOTIVO:" Color nGetColor(6) Get XMOTIVORES Picture "99" when BRESER=="S" valid {|| xx:= ayuMotivoRes(@xmotivores),Say(mae_res->descrip,6,50),xx}
    @ 5, 6 Say "CODIGO.........:" Color nGetColor(6) Get COD     Picture "@!"         valid comvalicod(cod,clubpref,mercsud,dnautor,codcom) .and. !cod$"^CE ^CEI^AE ^"
else
    xopc:= confirm("Seleccione",{"Adelanto","Impuestos","AE"})
    if xopc==0
	   return
    endif
    if xopc==1
		COD:= "CE "
    else
      if xopc==2
         COD:= "CEI"
      else
         COD:= "AE "
      endif
    endif
    mae_oper->(cmpreturn(cod,,1,.f.))
    @ 5, 6 Say "CODIGO.........:" Color nGetColor(6) Get COD     Picture "@!" when .f.

    if cod=="CEI"
	//Cargar detalle
    	aDetaDeb:= nil
    	dPorAnt:= 0
    	dImpAnt:= 0
    	aDetaDeb:= DetalleDebito("",0,0,0)
    	if aDetaDeb==nil
    	    Return
	endif
	capi:= 0
        For i:= 1 to len(aDetaDeb)
            capi+= aDetaDeb[i,2]
	endfor
	montodeb:= capi
    endif
endif
if !esadelanto
    @ 5,52 Say "[J]ub./[P]en./[O]tr.:" Color nGetColor(6) Get XJUB     Picture "!" valid xjub$"JPO" when left(cod,2)=="MT"
    @ 6, 6 Say "COMERCIO:" Color nGetColor(6)
    @ 6,48 Say "VEND.:" Color nGetColor(6) get xvend Picture "@!" when cod$codcom
endif
if !esadelanto
    @ 7, 6 Say "DNI SOLICITANTE:" Color nGetColor(6) Get SDNI    Picture "99999999"   valid {|| xxx:= ayuCliCarga(@SDNI,"SOLICITANTE",7,32,.t.,.t.),_empre2:= if(mae_cli->emprecod2==0,-1,mae_cli->emprecod2), EMPRE:= mae_cli->EmpreCod,sconf:= VERSICONFIRMA(sDNI,@XCOM,@XCOD,@XCAP,@XCTAS,.t.,@datosaux,@xcapauto,@xuserauto),crecom(xcom,@comerc,xcod,@cod,xcap,@capi,xctas,@cuot),pclub(sdni,@clubpref,@cod,.f.),mercsud(sdni,@mercsud,@cod,.f.),xxx:= if(xxx,verdeudas(sdni,cod),xxx),xxx}
    @ 8, 6 Say "DNI GARANTE....:" Color nGetColor(6) Get GDNI    Picture "99999999"   when Empty(dNAutor) .and. (mae_oper->Firmas>1 .or. mae_oper->Firmas==0) valid {|| xx:= ayuCliCarga(@GDNI,"GARANTE",8,32,.t.), empreg2:= if(mae_cli->emprecod2==0,-1,mae_cli->emprecod2), EMPREG:= if(empty(gdni),0,mae_cli->EmpreCod),gconf:= VERSICONFIRMA(gDNI), (xx .or. (empty(GDNI) .and. mae_oper->Firmas==0)) .and. verfirma(gdni)}
else
    @ 7, 6 Say "DNI SOLICITANTE:" Color nGetColor(6) Get SDNI    Picture "99999999"   valid {|| xxx:= ayuCliCarga(@SDNI,"SOLICITANTE",7,32,.t.,.t.),_empre2:= if(mae_cli->emprecod2==0,-1,mae_cli->emprecod2), EMPRE:= mae_cli->EmpreCod,sconf:= .t.,xxx:= if(xxx,verdeudas(sdni,cod,.t.),xxx),xxx}
endif
if cod=="CEI"
    @ 8,40 Say "MONTO DEBITOS: "+str(montodeb,12,2)
    @ 8, 6 Say "RETIRA EFECTIVO:" Color nGetColor(6) Get xRetEfe    Picture "9999999.99" valid xRetEfe>=0
    @ 9, 6 Say "CUOTAS.........:" Color nGetColor(6) Get CUOT    Picture "99" valid {|| xx:= if(lastkey()<>K_UP,ValiCuot(COD,CUOT,montodeb+xRetEfe,sdni,GetFecVenc()),.t.),if(!xx,Error("Error en cuotas o limites exedidos"),nil),xx}
    @10, 6 Say "CAPITAL........:" Color nGetColor(6) Get CAPI    Picture "9999999.99" when {|| WhenCuota(@mcuot,montodeb+xRetEfe,cod), capi:= round(montodeb+xRetEfe,2),capiaux:= capi ,.t.} ;
		    valid valiCapi(CAPI,COD,@XCAPAUTO,@XUSERAUTO,sdni) .and. abs(capi-capiaux)<0.01
    @11, 6 Say "MONTO DE CUOTA.:" Color nGetColor(6) Get MCUOT   Picture "9999999.99" when .t. //WhenCuota(@mcuot,capi,cod)
else
    @ 9, 6 Say "CAPITAL........:" Color nGetColor(6) Get CAPI    Picture "9999999.99" valid valiCapi(CAPI,COD,@XCAPAUTO,@XUSERAUTO,sdni)
    @10, 6 Say "CUOTAS.........:" Color nGetColor(6) Get CUOT    Picture "99"         valid {|| xx:= if(lastkey()<>K_UP,ValiCuot(COD,CUOT,capi,sdni,GetFecVenc()),.t.),if(!xx,Error("Error en cuotas o limites exedidos"),nil),xx}
    @11, 6 Say "MONTO DE CUOTA.:" Color nGetColor(6) Get MCUOT   Picture "9999999.99" when WhenCuota(@mcuot,capi,cod)
endif
@12, 6 Say "FECHA PRIM.VENC:" Color nGetColor(6) Get FPV                          when {|| FPV:= GetFecVenc(),.f.}
@13, 6 Say "EMPRESA........:" Color nGetColor(6) Get EMPRE   Picture "999999"     when {|| Empresas->(CmpReturn(Empre,,1,.f.)),Say(EMPRESAS->NOMBRE,13,30), empre==0} valid {|| xx:= ayuEmpre(@empre),xx:= if(!xx,xx:=Carga_Empre(@empre),xx), if(xx,Say(EMPRESAS->NOMBRE,13,30),Say(Space(30),13,30)), xx .and. !empty(empre)}
@14, 6 Say "EMPRESA 2......:" Color nGetColor(6) Get _EMPRE2  Picture "999999"     when {|| Empresas->(CmpReturn(_Empre2,,1,.f.)),Say(EMPRESAS->NOMBRE,14,30), _empre2<=0} valid {|| xx:= _empre2==-1 .or. ayuEmpre(@_empre2),xx:= if(!xx,xx:=Carga_Empre(@_empre2),xx), if(xx .and. _empre2>0 ,Say(EMPRESAS->NOMBRE,14,30),Say(Space(30),14,30)), xx .and. !empty(_empre2)}
if !esadelanto
    @15, 6 Say "EMPRESA GARANTE:" Color nGetColor(6) Get EMPREG  Picture "999999"     when {|| Empresas->(CmpReturn(EmpreG,,1,.f.)),Say(EMPRESAS->NOMBRE,15,30), empreg==0 .and. gdni>0} valid {|| xx:= ayuEmpre(@empreg),xx:= if(!xx,xx:=Carga_Empre(@empreg),xx), if(xx,Say(EMPRESAS->NOMBRE,15,30),Say(Space(30),15,30)), xx .and. !empty(empreg)}
    @16, 6 Say "EMPRESA 2 GARA.:" Color nGetColor(6) Get EMPREG2 Picture "999999"     when {|| Empresas->(CmpReturn(EmpreG2,,1,.f.)),Say(EMPRESAS->NOMBRE,16,30), empreg2<=0 .and. gdni>0} valid {|| xx:= empreg2==-1 .or. ayuEmpre(@empreg2),xx:= if(!xx,xx:=Carga_Empre(@empreg2),xx), if(xx .and. empreg2>0 ,Say(EMPRESAS->NOMBRE,16,30),Say(Space(30),16,30)), xx .and. !empty(empreg2)}
    @17, 6 Say "SALARIO........:" Color nGetColor(6) Get SALARIO Picture "9999999.99" valid salario>0 when {|| salario:= datosaux[1],.t.}
    @12,52 Say "LEGAJO.:" Color nGetColor(6) Get xLegajo  Picture "9999999999" when {|| xLegajo:= datosaux[2],.t.}
    @17,52 Say "SECCION:" Color nGetColor(6) Get xSeccion Picture "@!" when {|| xSeccion:= datosaux[3],.t.}
    @18,52 Say "CARGO..:" Color nGetColor(6) Get xCargo   Picture "@!" when {|| xCargo:= datosaux[4],.t.}
    @19,52 Say "TURNO..:" Color nGetColor(6) Get xTurno   Picture "@!" when {|| xTurno:= datosaux[5],.t.}
    @20,52 Say "F.INGR.:" Color nGetColor(6) Get xFecIng               when {|| xFecIng:= datosaux[6],.t.}
    //{|| xNJub:= getcuil(sdni),empty(xNJUB)} when del cuil... quitado por pedido de matilde 8/11/2022
    @21,52 Say "N§CUIL.:" Color nGetColor(6) Get xNJub    Picture "@!" when .t. valid valicuil(sdni,xnjub)
    @22,52 Say "VTO.CON:" Color nGetColor(6) Get xVenContr valid empty(xvencontr) .or. xvencontr>=incmonth(FPV,cuot-1) when {|| xVenContr := getVencCont(sdni,empre),.t.}
    @20, 6 Say "SELLADO........:" Color nGetColor(6) Get xSellado Picture "999999.99" ;
    				    When GetSellado(@xSellado,cod,capi,mcuot,cuot)
    @21, 6 Say "CARGO..........:" Color nGetColor(6) Get xCargos   Picture "999999.99" ;
    				    When {|| xCargos:= GetCargo(cod,capi,cuot),.f.}
else
    if cod<>"CEI"
		@11,70 Say "SELLADO........:" Color nGetColor(6) Get xSellado Picture "999999.99" ;
    				    When GetSellado(@xSellado,cod,capi,mcuot,cuot)
      @12,70 Say "CARGO..........:" Color nGetColor(6) Get xCargos   Picture "999999.99" ;
         When {|| xCargos:= GetCargo(cod,capi,cuot),.f.}
   endif
    @17, 6 Say "SALARIO........:" Color nGetColor(6) Get SALARIO Picture "9999999.99" valid salario>0
    @21,52 Say "N§CUIL.:" Color nGetColor(6) Get xNJub    Picture "@!" when .t. valid valicuil(sdni,xnjub)
endif
if !esadelanto
    @22, 6 Say "PREMIO PUNTUAL.:" Color nGetColor(6) Get xPremio Picture "@!" When {|| descpunt->(cmpreturn(cod+str(cuot,2),,1,.f.)),xPremio:=if(mae_oper->puntual .and. descpunt->porcent<>0,"%"+Str(descpunt->porcent,5,2)+" $"+Str(capi*descpunt->porcent/100,10,0),Space(18)),.f.} //cambiado por redondeo 19/09/2023
    xSV:= "N"
    @23, 6 Say "CUOTA CON SEGURO:" Color nGetColor(6) Get xccs Picture "9999999" when {|| xccs:= round(((mcuot*cuot)*if(mae_oper->jubilado .or. esjubilado(sdni),mae_oper->tasasegj,mae_oper->tasaseg))/(cuot-1),0),.f.}
    @24,40 Say "SEGURO DE VIDA:" Color nGetColor(6) Get xSV Picture "!" valid xSV$"SN" when {|| xSV:= if(mae_oper->jubilado .or. esjubilado(sdni),"S"," "),!(mae_oper->jubilado .or. esjubilado(sdni))}
endif
@25,6 Say "TRANSF: (R)oela (M)acro)" Color nGetColor(6) Get xTransf Picture "!" valid xTransf$" RM" when !(COD=="CEI" .and. xRetEfe==0) //los creditos de impuestos no llevan transf
Read
if lastkey()!=27
   if _empre2>0
      @11,76 Say "2EMP.SALAR.:" Color nGetColor(6) Get ssalario Picture "9999999.99" valid ssalario>0
      @12,76 Say "LEGAJO.:" Color nGetColor(6) Get x2Legajo  Picture "9999999999"
      @17,76 Say "SECCION:" Color nGetColor(6) Get x2Seccion Picture "@!"
      @18,76 Say "CARGO..:" Color nGetColor(6) Get x2Cargo   Picture "@!"
      @19,76 Say "TURNO..:" Color nGetColor(6) Get x2Turno   Picture "@!"
      @20,76 Say "F.INGR.:" Color nGetColor(6) Get x2FecIng
      @22,76 Say "VTO.CON:" Color nGetColor(6) Get x2VenContr valid empty(x2vencontr) .or. x2vencontr>=incmonth(FPV,cuot-1) when {|| x2VenContr := getVencCont(sdni,_empre2),.t.}
      Read
   endif
   If gdni<>0 .and. gdni<>sdni
      @17, 6 Say "SALARIO GARANTE:" Color nGetColor(6) Get GSALARIO Picture "9999999.99" valid gsalario>0
      @12,52 Say "LEGAJO.:" Color nGetColor(6) Get xgLegajo  Picture "9999999999"
      @17,52 Say "SECCION:" Color nGetColor(6) Get xgSeccion Picture "@!"
      @18,52 Say "CARGO..:" Color nGetColor(6) Get xgCargo   Picture "@!"
      @19,52 Say "TURNO..:" Color nGetColor(6) Get xgTurno   Picture "@!"
      @20,52 Say "F.INGR.:" Color nGetColor(6) Get xgFecIng
      @21,52 Say "N§CUIL.:" Color nGetColor(6) Get xgNJub    Picture "@!" when .t. valid valicuil(gdni,xgnjub)
      Read
   endif
   If gdni<>0 .and. gdni<>sdni .and. empreg2>0
      @11,76 Say "2EMP.G.SAL.:" Color nGetColor(6) Get G2SALARIO Picture "9999999.99" valid g2Salario>0
      @12,76 Say "LEGAJO.:" Color nGetColor(6) Get xg2Legajo  Picture "9999999999"
      @17,76 Say "SECCION:" Color nGetColor(6) Get xg2Seccion Picture "@!"
      @18,76 Say "CARGO..:" Color nGetColor(6) Get xg2Cargo   Picture "@!"
      @19,76 Say "TURNO..:" Color nGetColor(6) Get xg2Turno   Picture "@!"
      @20,76 Say "F.INGR.:" Color nGetColor(6) Get xg2FecIng
      Read
   endif
   if cod=="AC "
      xtbcra:= cpparam->bcra
      xtanual:= 0
      nRecu(5,5,10,70)
      @ 6,6 Say "Tasa BCRA:" Get xtbcra Picture "99.99999" valid xtbcra>0
      @ 7,6 Say "Tasa Anual:" Get xtanual Picture "99.99999" valid xtanual>0
      Read
   endif
endif
__autoriza:= "      "
salokk:= .f.
if lastkey()==13
	//controlo los descuentos
	salok:= ValiSalario(Salario+ssalario,MCuot,1,userant,@__autoriza,fpv,sdni)
	if salok .and. gsalario+g2salario>0 .and. gdni>0 .and. gdni<>sdni
		salok:= ValiSalario(gsalario+g2salario,MCuot,2,userant,@__autoriza,fpv,gdni)
	endif	
endif
if Lastkey()==13 .and. salok
   //control de descuentos
   aRtaDescu:= {}
   aDescu:= {}
   aRDesc:= {}
   totadesc:= 0
   reccob:= "^"
   impupago->(dbSetOrder(1))
   Mae_Cred->(dbSetOrder(1))
   Mae_cred->(dbSeek(sdni,.f.))
   While Mae_cred->(!Eof() .and. codsolic==sdni)
      impupago->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
      while impupago->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
         if impupago->fecha==myDate() .and. !empty(impupago->Recibo)
            if !"^"+AllTrim(impupago->Recibo)+"^"$reccob
               reccob+= AllTrim(impupago->Recibo)+"^"
            endif
            totadesc+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
            xpos:= aScan(aDescu,{|x| x[1]==alltrim(impupago->Recibo)})
            if xpos==0
               aAdd(aDescu,{alltrim(impupago->Recibo),0})
               aAdd(aRDesc,alltrim(impupago->Recibo))
               xpos:= len(aDescu)
            endif
            aDescu[xpos,2]+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
         endif
         impupago->(dbSkip())
      enddo
      mae_cred->(dbSkip())
   enddo
   cta_tarj->(dbSetOrder(1))
   cta_Tarj->(dbSeek(str(sdni,8)+dtos(myDate()),.f.))
   while cta_Tarj->(!Eof() .and. titular==sdni .and. fecmov==myDate())
      if !Empty(cta_tarj->nroRec)
         if !"^"+AllTrim(cta_tarj->nroRec)+"^"$reccob
            reccob+= AllTrim(cta_tarj->nroRec)+"^"
         endif
         xpos:= aScan(aDescu,{|x| x[1]==alltrim(cta_tarj->nroRec)})
         if xpos==0
            aAdd(aDescu,{alltrim(cta_tarj->nroRec),0})
            aAdd(aRDesc,alltrim(cta_tarj->nroRec))
            xpos:= len(aDescu)
         endif
         do case
         case cta_tarj->codint==2
              aDescu[xpos,2]+= cta_tarj->haber
              totadesc+= cta_tarj->haber
         case cta_tarj->codint==10
              aDescu[xpos,2]+= cta_tarj->haber
              totadesc+= cta_tarj->haber
         endcase
      endif
      cta_tarj->(dbSkip())
   enddo
   aj_tarj->(dbSetOrder(1))
   aj_Tarj->(dbSeek(str(sdni,8)+dtos(myDate()),.f.))
   while aj_Tarj->(!Eof() .and. titular==sdni .and. fecmov==myDate())
      if !Empty(aj_tarj->Recibo)
         if !"^"+AllTrim('B3-'+AllTrim(Str(aj_tarj->Recibo)))+"^"$reccob
            reccob+= AllTrim('B3-'+AllTrim(Str(aj_tarj->Recibo)))+"^"
         endif
         xpos:= aScan(aDescu,{|x| x[1]==alltrim('B3-'+AllTrim(Str(aj_tarj->Recibo)))})
         if xpos==0
            aAdd(aDescu,{alltrim('B3-'+AllTrim(Str(aj_tarj->Recibo))),0})
            aAdd(aRDesc,alltrim('B3-'+AllTrim(Str(aj_tarj->Recibo))))
            xpos:= len(aDescu)
         endif
         if aj_Tarj->codint==2
            aDescu[xpos,2]+= aj_tarj->haber
            totadesc+= aj_tarj->haber
         endif
      endif
      aj_tarj->(dbSkip())
   enddo
   reccob:= strTran(substr(reccob,2,len(reccob)-2),"^",", ")
   if len(aDescu)>0
      //ver si tomo los recibos como descuentos
      for xpos:= 1 to len(aRDesc)
         aRDesc[xpos]:= padr(aRDesc[xpos],15)
      endfor
      plscr:= SaveScreen()
      @ 1,48 Say "+--------------------+"
      @ 2,48 Say "|Recibos a Descontar |"
      @ 3,48 Say "| Tildar con enter   |"
      @ 4,48 Say "|los que correspondan|"
      @ 5,48 Say "+--------------------+"
      aRtaDescu:= nPickLst(aRDesc,7,50)
      Restore Screen From plscr
   endif
   if len(aRtaDescu)==0
      reccob:= ""
      totadesc:= 0
      ptotadesc:= 0
      dtotadesc:= 0
      btotadesc:= 0
   else
      totadesc:= 0
      ptotadesc:= 0
      dtotadesc:= 0
      btotadesc:= 0
      reccob:= ""
      For xpos:= 1 to len(aRtaDescu)
         reccob+= aDescu[aRtaDescu[xpos],1]+", "
         aMon:= GetMoneda(padr(aDescu[aRtaDescu[xpos],1],14),myDate()) //{benpun,tp,td,fpp,fpd,fpb}
         totadesc+= aMon[4]+aMon[5]+aMon[6]+aMon[9] //aDescu[aRtaDescu[xpos],2]
         ptotadesc+= aMon[4]
         dtotadesc+= aMon[5]
         btotadesc+= aMon[6]+aMon[9]
      endfor
      reccob:= left(reccob,len(reccob)-2)
   endif
   totpesos:= 0
   totbonos:= 0
   totdolar:= 0
   numcheq:= space(10)
   xbanco:= space(10)
   //if round(capi-xsellado-totadesc,2)>0 //1000
      //cargar cheque
      plscr:= SaveScreen()
      While .t.
         if empty(numcheq) .or. alltrim(numcheq)=="EFE"
            //esto es en pesos
            do case
            case mae_oper->moneda==1
               totpesos:= capi-xsellado-xcargos-ptotadesc
               totbonos:= -btotadesc
               totdolar:= -dtotadesc
  	            if xSV=="S"
  	              totpesos-= xccs 
               endif
            case mae_oper->moneda==2
               totpesos:= -ptotadesc
               totbonos:= -btotadesc
               totdolar:= capi-dtotadesc-xsellado
            case mae_oper->moneda==3
               totpesos:= -ptotadesc
               totbonos:= capi-btotadesc-xsellado
               totdolar:= -dtotadesc
            endcase
         else
            totpesos:= capi-xsellado-xcargos-ptotadesc
            totbonos:= -btotadesc
            totdolar:= -dtotadesc
            if xSV=="S"
               totpesos-= xccs 
            endif
         endif
         if totbonos>0
            auxbono:= totbonos
            xterm:= val(right(str(totbonos,10,2),4))
            do case
            case xterm<1
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")
            case xterm>=1 .and. xterm<2
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+1
            case xterm>=2 .and. xterm<3
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+2
            case xterm>=3 .and. xterm<4
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+3
            case xterm>=4 .and. xterm<5
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+4
            case xterm>=5 .and. xterm<6
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+5
            case xterm>=6 .and. xterm<7
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+6
            case xterm>=7 .and. xterm<8
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+7
            case xterm>=8 .and. xterm<9
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+8
            case xterm>=9
               auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+9
            endcase
            totpesos+= totbonos-auxbono
            totbonos:= auxbono
         endif
         exit
      enddo
      Restore Screen From plscr
   //endif
   //fin de control

   Mae_Oper->(cmpReturn(cod,,1,.f.))
   if mae_oper->descpuntvp<>0
   esppcvip:= VerSiEsPPCVip(sdni)
   else
   esppcvip:= .f.
   endif
   if esppcvip
      Error("Premio Puntualidad Tasa Mejorada",;
            "Cuota Puntual: "+alltrim(str(mcuot-(mcuot*(mae_oper->descpunt/100)),10,0)),;  //cambio por redondeo 19/09/2023
            "Cuota Puntual VIP: "+alltrim(str(mcuot-(mcuot*(mae_oper->descpuntvp/100)),10,0))) //cambio por redondeo 19/09/2023
   endif

   xCBU:= space(22)
   xCtaBanc:= space(20)
   xAlias:= space(50)                                                            
   if xtransf<>" "
      if cod=="CEI"
         xMontoTransf:= xRetEfe
      else
         xMontoTransf:= round(totPesos,2)
      endif
      xTope:= xMontoTransf
      @ 25,31 Say "CTA.BANC:" Color nGetColor(6) Get xCtaBanc valid !empty(xCtaBanc)
      @ 25,62 Say "ALIAS:" Color nGetColor(6) Get xAlias valid !empty(xAlias) Picture "@S20"
      @ 26,06 Say "CBU:" Color nGetColor(6) Get xCBU Picture "9999999999999999999999" valid len(alltrim(xCBU))==22
      @ 26,40 Say "Monto Transf:" Color nGetColor(6) Get xMontoTransf Picture "999999999.99" valid xMontoTransf>0 .and. xMontoTransf<=round(xtope,2)
      Read
      _ok:= lastkey()==13
   else
      _ok:= .t.
   endif

   if _ok .and. Confirm("CONFIRMA EL ALTA?",{"SI","NO"})==1
      n_relogin(userant)
      usernew:= userant
      usernewmut:= usernew
      usernewsev:= usernew
      usernewsals:= usernew
      usernewsalg:= usernew
      xcomision:= val(Mae_Tas->(cmpReturn(cod+Str(cuot,2),{|| comision},1,.f.)))
      if !esadelanto .and. (!sconf .or. !gconf)
		   if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
            Error("cliente y/o garante sin confirmar datos","llame a un supervisor")
            if !n_Login()
               Restore Screen From Scr
               Return
            endif
            usernew:= n_userid()
            if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Restore Screen From Scr
               Return
            endif
            If !sconf
			      __autoriza:= stuff(__autoriza,1,1,"X")
               versiconfirma(sdni)
            endif
            If !gconf
				   __autoriza:= stuff(__autoriza,2,1,"X")
				   versiconfirma(gdni)
            endif
			   n_relogin(userant)
			   if Confirm("Autoriza?",{"No","Si"})<>2
				   Restore Screen From Scr
				Return
			endif
		endif
   endif
   errorseven:= .f.
   xsexo:= ""
   sevdni:= val(rdni(sdni,@xsexo))
   for vueltas:= 1 to 5
      scantseven:= iSeven(sevdni,xsexo,myDate(),.t.,20,,,,.t.)
      if scantseven[1]>=0
         exit
      endif
   end for
   if scantseven[1]<0
      Error("Seven sin controlar",str(sdni))
      errorseven:= .t.
   endif
   if gdni>0
      xsexo:= ""
      sevdni:= val(rdni(gdni,@xsexo))
      for vueltas:= 1 to 5
         gcantseven:= iSeven(sevdni,xsexo,myDate(),.t.,20,,,,.t.)
         if gcantseven[1]>=0
            exit
         endif
      endfor
      if gcantseven[1]<0
         Error("Seven sin controlar",str(gdni))
         errorseven:= .t.
      endif
   endif
   if (scantseven[1]+scantseven[2]>0 .or. (gdni > 0 .and. gcantseven[1]+scantseven[2]>0))
      if !mae_oper->mutual
         mError:= ""
         if scantseven[1]+scantseven[2]>0
            mError:= "Cliente"
            __autoriza:= stuff(__autoriza,3,1,"X")
         endif
         if gdni > 0 .and. gcantseven[1]+scantseven[2]>0
            __autoriza:= stuff(__autoriza,4,1,"X")
            if scantseven[1]+scantseven[2]>0
               mError+= " y Garante"
            else	
               mError+= "Garante"
            endif	
         endif
         Error(mError+" en seven","Verifique!")
         if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
            if !n_Login(5,5,mError+" en seven")
               Restore Screen From Scr
               Return
            endif
            usernewsev:= n_userid()
            if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Restore Screen From Scr
               Return
            endif
            n_ReLogin(userant)
	         if Confirm("Autoriza?",{"No","Si"})<>2
               Restore Screen From Scr
               Return
            endif
         endif
      else
         //es de mutual, control seven por la empresa
         if left(mae_oper->codop,2)=="MT"
            xgar:= "N"
            //mutual 3 edad
            if scantseven[1]+scantseven[2]>0 .or. xjub$"JP"
               //esta en el seven o es jubilado o pensionado
               xgar:= "S"
            endif
         else
            if estaenseven(sdni) .or. (gdni>0 .and. estaenseven(gdni))
               Error("cliente y/o garante en seven por "+empresa,"Verifique!")
               if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
                  if !n_Login()
                     Restore Screen From Scr
                     Return
                  endif
                  usernewmut:= n_userid()
                  if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
                     Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                     Restore Screen From Scr
                     Return
                  endif
                  n_ReLogin(userant)
               endif
            endif
         endif
      endif
   endif
   Start_TTS()
   if esadelanto
	   numfac:= ActRecurso(81)  //numerador de creditos express
   else
      if val(getenv("SUC"))==1
         numfac:= ActRecurso(1)      // tomo numerador factura y puerto de impresion  SUC 1
      else
    	   numfac:= ActRecurso(26)      // tomo numerador factura y puerto de impresion SUC 2
      endif
   endif
   dnropago:= 0
   // tomo el numerador de creditos
   Mae_Oper->(cmpReturn(cod,,1,.f.))
   Mae_Oper->(nRLock())
   numcre:= Mae_Oper->Numero+1
   Replace Mae_Oper->Numero With Mae_Oper->Numero+1
   Mae_Oper->(ndbunlock())
   Mae_Oper->(dbCommit())
   dComercio:= 0
   if comerc<>0
      dComercio:= comerc
   else
      if !empty(dNAutor)
         if autoriza->(cmpreturn(dNAutor,,1,.f.))
            autoriza->(nRLock())
            Replace autoriza->nrocred  with numcre
            Replace autoriza->codopcre with cod
            Replace autoriza->reserva  with BRESER
            dComercio:= autoriza->COMERCIO
            autoriza->(ndbunlock())
            autoriza->(dbCommit())
         endif
      endif
   endif
   if gdni>0
      mae_cli->(cmpReturn(gdni,,1,.f.))
      empresas->(cmpReturn(empreg,,1,.f.))
      mae_Cli->(nRLock())
      replace mae_cli->TRAB with empresas->nombre
      replace mae_cli->DIRT with alltrim(empresas->domicilio)+" "+BARRIOS(Empresas->Barrio)
      replace mae_cli->CODT with empresas->CodPost
      replace mae_cli->TELT with empresas->telefono
      replace mae_cli->EMPRECOD With Empreg
      replace mae_cli->cuit with xgnjub
      mae_Cli->(ndbunlock())
      mae_Cli->(dbCommit())
   endif
   mae_cli->(cmpReturn(sdni,,1,.f.))
   if mae_cli->amigo<>0
      //controlar que el solicitante no tenga ni creditos ni tarjeta
      //ni como solicitante ni garante ni blue card
      //verificar si es un premio amigo o si es un emp. pub.
      xpep:= sobres->(dbSeek(STR(mae_cli->amigo)+STR(50,3),.f.))
      damigo:= 0
      while .t.
         if tarjetas->(cmpreturn(sdni,,1,.f.))
            exit
         endif
         if tarjetas->(cmpreturn(sdni,,4,.f.))
            exit
         endif
         if !xpep
            if btarjeta->(cmpreturn(sdni,,1,.f.))
               exit
            endif
            if btarjeta->(cmpreturn(sdni,,4,.f.))
               exit
            endif
         endif
         if mae_Cred->(cmpreturn(sdni,,1,.f.))
            if xpep
               //verificar que no sea cliente de facil card directo
               xcredfac:= .f.
               mae_cred->(dbSetOrder(1))
               while mae_cred->(!Eof() .and. codsolic==sdni)
                  if mae_cred->propio==" "
                     xcredfac:= .t.
                     exit
                  endif
                  mae_cred->(dbSkip())
               enddo
               if xcredfac
                  exit
               endif
            else
               exit
            endif
         endif
         if mae_Cred->(cmpreturn(sdni,,2,.f.))
            if xpep
               //verificar que no sea cliente de facil card directo
               xcredfac:= .f.
               mae_cred->(dbSetOrder(2))
               while mae_cred->(!Eof() .and. codgara==sdni)
                  if mae_cred->propio==" "
                     xcredfac:= .t.
                     exit
                  endif
                  mae_cred->(dbSkip())
               enddo
               mae_cred->(dbSetOrder(1))
               if xcredfac
                  exit
               endif
            else
               exit
            endif
         endif
         damigo:= mae_cli->amigo
         exit
      enddo
   endif
   //controlar
   empresas->(cmpReturn(empre,,1,.f.))
   mae_Cli->(nRLock())
   replace mae_cli->TRAB with empresas->nombre
   replace mae_cli->DIRT with alltrim(empresas->domicilio)+" "+BARRIOS(Empresas->Barrio)
   replace mae_cli->CODT with empresas->CodPost
   replace mae_cli->TELT with empresas->telefono
   replace mae_cli->EMPRECOD With Empre
   replace mae_cli->cuit with xnjub
   mae_Cli->(ndbunlock())
   mae_Cli->(dbCommit())
   cta_Cte->(ndbAppend())
   replace cta_cte->USERID    with userant
   replace cta_cte->CODIGO  with SDNI
   replace cta_cte->DEBE    with mcuot*cuot
   replace cta_cte->HABER   with 0
   replace cta_cte->CODOP   with cod
   replace cta_cte->NROCRED with numcre
   replace cta_cte->CUOTA   with 0
   replace cta_cte->FECALT  with myDate()
   replace cta_cte->FECMOV  with myDate()
   replace cta_cte->CODINT  with 1
   if esadelanto
      replace cta_cte->FACTURA with "B9-"+AllTrim(Str(numfac))
   else
      replace cta_cte->FACTURA with "B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(numfac))
   endif
   cta_Cte->(ndbunlock())
   cta_Cte->(dbCommit())
   mae_cred->(ndbAppend())
   replace mae_cred->USERID    with userant
   replace mae_cred->CODSOLIC  with SDNI
   replace mae_cred->CODGARA   with GDNI
   replace mae_cred->FECALTA   with myDate()
   replace mae_cred->HORAALTA  with TToN(Time())
   replace mae_cred->NROCRED   with numcre
   replace mae_cred->CODOP     with COD
   replace mae_cred->TIPOEMP   with IF(MAE_OPER->JUBILADO,"J","E")
   replace mae_cred->CAJAJUB   with cajaJ
   replace mae_cred->CAJACOD   with caja
   replace mae_cred->EMPRECOD  with empre
   replace mae_cred->TP        with mae_oper->tasaint*100
   if _empre2>0
      replace mae_cred->EMPRE2 with _empre2
   endif
   replace mae_cred->EMPREGAR  with empreg
   if empreg2>0
      replace mae_cred->EMPREGAR2 with empreg2
   endif
   if esadelanto
      replace mae_cred->FACTURA   with "B9-"+AllTrim(Str(numfac))
   else
      replace mae_cred->FACTURA   with "B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(numfac))
   endif
   replace mae_cred->CUOTAS    with cuot
   replace mae_cred->vendedor  with xvend
   do case
   case cuot>=3 .and. cuot<6
      replace mae_cred->coddev with 1
   case cuot>=6 .and. cuot<10
      replace mae_cred->coddev with 2
   case cuot>=10 .and. cuot<20
      replace mae_cred->coddev with 3
   case cuot>=20
      replace mae_cred->coddev with 4
   endcase
   replace mae_cred->IMPCUOTA  with mcuot
   replace mae_cred->CUOTADEU  with cuot
   replace mae_cred->FECVTO    with fpv
   replace mae_cred->diavenc2  with mae_oper->diavenc2
   replace mae_cred->CAPITAL   with capi
   replace mae_cred->NAUTOR    with dNAutor
   replace mae_cred->SUELDO    with salario
   replace mae_cred->RESERVA   with BRESER
   replace mae_cred->COMERCIO  with dComercio
   replace mae_Cred->nropago   with dnropago
   replace mae_cred->sellado   with xSellado
   replace mae_cred->cargos     with xCargos
   if xSV=="S"
      replace mae_cred->pagado    with capi-xsellado-xcargos-ptotadesc-xccs
   else
      replace mae_cred->pagado    with capi-xsellado-xcargos-ptotadesc
   endif
   replace mae_cred->ppagado    with totpesos
   replace mae_cred->dpagado    with totdolar
   replace mae_cred->bpagado    with totbonos
   replace mae_cred->cheque    with numcheq
   replace mae_cred->bco       with xbanco
   replace mae_cred->descontar with totadesc
   replace mae_cred->pdescontar with ptotadesc
   replace mae_cred->ddescontar with dtotadesc
   replace mae_cred->bdescontar with btotadesc
   replace mae_cred->recibos   with reccob
   replace mae_cred->comision  with xcomision
   if mae_oper->puntual
      descpunt->(cmpreturn(cod+str(cuot,2),,1,.f.))
      replace mae_cred->porcpunt  with descpunt->porcent
      replace mae_cred->montopunt  with int(((mcuot*cuot)-capi)*(descpunt->porcent/100))
   endif
   if left(cod,2)=="MT"
      replace mae_cred->JUBILADO  with xjub
      replace mae_cred->MUTUGARAN with xgar
   endif
   replace mae_cred->Legajo  with xLegajo
   replace mae_cred->Seccion with xSeccion
   replace mae_cred->Cargo   with xCargo
   replace mae_cred->Turno   with xTurno
   replace mae_cred->FecIng  with xFecIng
   replace mae_cred->NJub    with xNJub
   if _empre2>0
      replace mae_cred->sSUELDO    with ssalario
      replace mae_cred->sLegajo  with x2Legajo
      replace mae_cred->sSeccion with x2Seccion
      replace mae_cred->sCargo   with x2Cargo
      replace mae_cred->sTurno   with x2Turno
      replace mae_cred->sFecIng  with x2FecIng
      //replace mae_cred->sNJub    with x2NJub
   endif
   if gdni<>0 .and. gdni<>sdni
      replace mae_cred->gSUELDO    with gsalario
      replace mae_cred->gLegajo  with xgLegajo
      replace mae_cred->gSeccion with xgSeccion
      replace mae_cred->gCargo   with xgCargo
      replace mae_cred->gTurno   with xgTurno
      replace mae_cred->gFecIng  with xgFecIng
      replace mae_cred->gNJub    with xgNJub
   endif
   if gdni<>0 .and. gdni<>sdni .and. empreg2>0
      replace mae_cred->g2SUELDO    with g2salario
      replace mae_cred->g2Legajo  with xg2Legajo
      replace mae_cred->g2Seccion with xg2Seccion
      replace mae_cred->g2Cargo   with xg2Cargo
      replace mae_cred->g2Turno   with xg2Turno
      replace mae_cred->g2FecIng  with xg2FecIng
   endif
   replace mae_cred->superid1 with usernew
   replace mae_cred->superid2 with usernewsev
   replace mae_cred->superid3 with usernewsals
   replace mae_cred->superid4 with usernewsalg
   replace mae_cred->queautor with __autoriza
   if xTransf<>" " .and. xMontoTransf>0
      replace mae_cred->transf with xtransf
      replace mae_cred->montotr with xMontoTransf
      replace mae_cred->cbu with xCBU
      replace mae_cred->cta_banc With xCtaBanc
      replace mae_cred->alias With xAlias
   endif
   if cod=="AC "
      replace mae_cred->tasabcra with xtbcra
      replace mae_cred->tasaanual with xtanual
   endif
   if "^"+cod+"^"$"^NM ^LP ^LR ^RP ^RO ^"
      mae_cred->exento:= "S"
   endif
   if mae_oper->moneda==2
      replace mae_cred->cotiza with coti->vd
   endif
   if xSV=="S"
      replace mae_cred->seguro with xccs 
   endif
   mae_cred->descpunt:= mae_oper->descpunt
   if esppcvip
      mae_cred->descpunt:= mae_oper->descpuntvp
   endif
   if cod=="RM "
      addmoviRM(cod,numcre,0,capi,"CR:"+alltrim(cod)+"/"+alltrim(str(numcre,10,0)))
   endif
   if aDetaDeb<>nil
      mae_cred->retefe:= xretefe
      mae_cred->debitos:= montodeb
      //al monto que retira en efectivo le sumo el sellado
      //que luego va a ser retenido
      xRetEfe+= mae_cred->sellado
      For i:= 1 to len(aDetaDeb)
         DetaDeb->(ndbAppend())
         DetaDeb->codop := cod
         DetaDeb->nrocred:= numcre
         DetaDeb->Detalle  := aDetaDeb[i,1]
         DetaDeb->Importe  := aDetaDeb[i,2]
         DetaDeb->(ndbunlock())
         DetaDeb->(dbCommit())
      End For
   endif

   if xTransf<>" " .and. xMontoTransf>0
      atr:= cargarTransf(xTransf,xMontoTransf,alltrim(mae_cli->nombre)+"-"+alltrim(cod)+"/"+alltrim(str(numcre,10,0)))
      mae_cred->pase_id := aTr[1]
      mae_cred->exrt_id := aTr[2]
      mae_cred->interno := aTr[3]
   endif

   if cod$codcom
      dnroPago:= ActRecurso(9) // tomo numerador pagos provisorios
      xcp:= 1
      do case
      case mae_cred->codop=="00 "
         fpago:= myDate()+2
      case mae_cred->codop=="01 "
         if dcomercio==110 //ama
            fpago:= myDate()+15
         else
            fpago:= myDate()+30
         endif
      case mae_cred->codop=="02 "
         fpago:= myDate()+30
      endcase
      if mae_cred->codop=="02 "
         xcp:= 2
      endif
      for cp:= 1 to xcp
         //Graba pago provisorio al proveedor
         Pagos->(ndbAppend())
         replace Pagos->UserID     with userant
         replace Pagos->codop      with cod
         replace Pagos->nrocred    with numcre
         replace Pagos->TipoOp     with "C"
         Replace Pagos->Comercio   with dComercio
         Replace Pagos->NroPago    with dnroPago
         Replace Pagos->FecPres    with myDate()
         Replace Pagos->FecPago    with fpago
         Replace Pagos->Total      with mae_cred->capital/xcp
         Replace Pagos->CantCup    with 1
         Replace Pagos->CondIva    with Comercio->CondIva
         Replace Pagos->formapago  with "EF"
         Replace Pagos->FecEmision with myDate()
         Pagos->(ndbunlock())
         Pagos->(dbCommit())
         Replace mae_Cred->NroPago with dnroPago
         fpago+= 30
      endfor
   endif
   if !empty(numcheq)
      if !("^"+alltrim(numcheq)+"^"$"^BONOS^EFE^")
         mae_bank->(ndbAppend())
         mae_bank->NROCTABAN       := xbanco
         mae_bank->NROCHEQUE       := numcheq
         mae_bank->VTOCHEQUE       := myDate()
         mae_bank->FECEMISION      := myDate()
         mae_bank->IMPORTECHE      := mae_cred->pagado
         mae_bank->FIRMA           := "CRED."+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))
         ctaban->(ndbAppend())
         ctaban->detalle := "CRED."+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))
         ctaban->ctabanc := xbanco
         ctaban->fecemis := myDate()
         ctaban->fecacre := myDate()
         ctaban->codmov  := "CHQ"
         ctaban->compid  := numcheq
         ctaban->haber   := mae_cred->pagado
         xnota:= "CH:"+mae_bank->nrocheque+" CRED."+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))
         nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.)
         CtaBan->NroInt := nInterno
      else
         mae_cred->bonos:= totbonos
      endif
   endif
   xmes:= month(fpv)
   xano:= year(fpv)
   cNota:= "CR:"+AllTrim(Cod)+'-'+AllTrim(Str(numcre))+"-"+mae_cli->nombre
   nInt:= round((round(mcuot*cuot,2)-capi)/(1+nII()),2)
   nIvaInt:= round((round(mcuot*cuot,2)-capi),2)-nInt
   nEfec:= capi
   if damigo<>0
      //grabo amigo
      recamigo:= ActRecurso(39)
      amigo->(ndbAppend())
      amigo->amigo:= damigo
      amigo->solic:= sdni
      amigo->codop:= cod
      amigo->nrocred:= numcre
      amigo->fecha:= myDate()
      amigo->recibo:= recamigo
      if xpep
         amigo->importe:= 0
         amigo->codint:= 2
      else
         amigo->importe:= 5
         amigo->codint:= 1
      endif
      amigo->(ndbunlock())
      amigo->(dbCommit())
   endif
   addSalario(sdni,salario+ssalario)
   addSalario(gdni,gsalario+g2Salario)
   xvco:= getVencCont(sdni,empre)
   if !empty(xVenContr)
      GrabaVtoCont(sdni,empre,xvenContr)
   else
      if !empty(xvco)
         BorraVtoCont(sdni,empre)
      endif
   endif
   if _empre2>0
      x2vco:= getVencCont(sdni,_empre2)
      if !empty(x2VenContr)
         GrabaVtoCont(sdni,_empre2,x2venContr)
      else
         if !empty(x2vco)
            BorraVtoCont(sdni,_empre2)
         endif
      endif
   endif
   relacred(SDNI,COD,NUMCRE)
   relacred(GDNI,COD,NUMCRE)

   mae_cred->(ndbunlock())
   mae_cred->(dbCommit())

   End_TTS()
   if esadelanto
      printmutuo(cod,numcre,aDetaDeb,xRetEfe,.f.)
      print_liqce(cod,numcre,aDetaDeb,xRetEfe)
      AnexoDatosPers(cod,numcre,.t.) //agregado el 14 de mayo 11:55
      if mae_cred->codgara > 0
         AnexoDatosPers(cod,numcre,.f.)
      endif
   else
      Print_Fact(cod,numcre,xuserauto)
      Print_Sol(cod,numcre)
      AnexoDatosPers(cod,numcre,.t.)
      if mae_cred->codgara > 0
         AnexoDatosPers(cod,numcre,.f.)
      endif
      printmutuo(cod,numcre,nil,nil,.t.)
      if mae_oper->comercio
         if cod$codcom
            //imprimo orden de compra y pago
            ordCompra()
         else
            CartaCreCom()
         endif
      endif
   endif
   Error("FACTURA:"+AllTrim(Str(numfac)),;
         "CREDITO:"+AllTrim(Cod)+'-'+AllTrim(Str(numcre)))
	
   endif
endif
Restore Screen From Scr
Return

procedure cargarTransf(xTransf,xMontoTransf,xObs)
   //pase de caja matilde a sucursal para compensar el monto transferido
   local xid
   local xbanco := ""
   if xTransf=="M"
      xbanco:= "810"
   else 
      if xTransf=="R"
         xbanco:= "840"
      endif
   endif
   if !empty(xbanco) //<>""
      xid:= ActRecurso(56)
      transval->(ndbAppend())
      transval->ID         := xid
      transval->FECHA      := myDate()
      transval->HORA       := time()
      transval->INGEGR     := "I"
      transval->PESOS      := xMontoTransf
      transval->OBS        := xObs+" Transf"
      transval->USERID     := n_userid()
      transval->SUCURSAL   := 2
      transval->DESTINO    := 0
      prnTransVal(xid,transval->FECHA,"I",xMontoTransf,0,0,0,0,0,0,0,0,xObs+" Transf",transval->USERID,2,0)

      xid_d:= ActRecurso(43)
      depobco->(ndbAppend())
      depobco->ID         := xid_d
      depobco->FECHA      := transval->fecha
      depobco->HORA       := transval->hora
      depobco->NROCOMP    := "EXTR.EF. "+xobs+" TRAN"
      depobco->MONTO      := xmontoTransf
      depobco->BCO        := xbanco
      depobco->DEPEXT     := "E"
      depobco->MONEDA     := "P"
      ctaban->(ndbAppend())
      ctaban->nromov  := xid_d
      ctaban->ctabanc := xbanco
      ctaban->fecemis := transval->fecha
      ctaban->fecacre := transval->fecha
      ctaban->fecconf := transval->fecha
      ctaban->compid  := "EXTR.EF. "+xobs+" TRAN"
      ctaban->codmov  := "EXT"
      ctaban->haber   := xMontoTransf
      ctaban->detalle := "TRANSF X CREDITO"
      nInterno:= asiMovBco("EXTR.EF. "+xobs+" TRAN",ctaban->ctabanc,transval->fecha,ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,,,,,ctaban->nromov)
      CtaBan->NroInt := nInterno
      return { xid, xid_d, nInterno }
   else
      return { 0, 0, 0}
   endif


Procedure ReimprimeCredito(cod,numcre,xuserauto)
local esadelanto
local xretefe
local aDetaDeb:= nil
esadelanto:= cod=="CE " .or. cod=="CEI" .or. cod=="AE "
if esadelanto
    if cod=="CEI"
		aDetaDeb:= {}
		detadeb->(dbsetorder(2)) //codop nrocred
		detadeb->(dbseek(cod+str(numcre,10),,.f.))
		while DetaDeb->(!eof() .and. DetaDeb->codop==cod .and. DetaDeb->nrocred==numcre)
		    aAdd(aDetaDeb,{DetaDeb->Detalle,DetaDeb->Importe})
		    DetaDeb->(dbskip())
		enddo
		detadeb->(dbsetorder(1))
    endif
    xretefe:= mae_cred->retefe
    xRetEfe+= mae_cred->sellado
	if confirm("Reimprimir mutuo y pagare",{"Si","No"})==1
	    printmutuo(cod,numcre,aDetaDeb,xRetEfe,.f.)
	endif
	if confirm("Reimprimir liquidacion",{"Si","No"})==1
	    print_liqce(cod,numcre,aDetaDeb,xRetEfe)
	endif
	if confirm("Reimprimir Anexo",{"Si","No"})==1
	    AnexoDatosPers(cod,numcre,.t.)
    	if mae_cred->codgara > 0
			AnexoDatosPers(cod,numcre,.f.)
	    endif
	endif
else
	if confirm("Reimprimir factura credito",{"Si","No"})==1
	    Print_Fact(cod,numcre)
	endif
	if confirm("Reimprimir solicitud",{"Si","No"})==1
	    Print_Sol(cod,numcre)
	endif
	if confirm("Reimprimir Anexo",{"Si","No"})==1
	    AnexoDatosPers(cod,numcre,.t.)
    	if mae_cred->codgara > 0
			AnexoDatosPers(cod,numcre,.f.)
	    endif
	endif
	if confirm("Reimprimir pagare",{"Si","No"})==1
	    printmutuo(cod,numcre,nil,nil,.t.)
	endif
    if mae_oper->comercio
		if confirm("Reimprimir comercio",{"Si","No"})==1
			if cod$codcom
				//imprimo orden de compra y pago
				ordCompra()
			else
				CartaCreCom()
			endif
		endif
    endif
endif
return


Function esJubilado(xdni)
local xjub:= .f.
local rn:= mae_cli->(recno())
if mae_cli->(cmpreturn(xdni,,1,.f.))
   if !empty(mae_cli->fecnac) .and. GetEdad(mae_cli->fecnac,mydate())>=60
      xjub:= .t.
   else
      if empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
         if empresas->rubro == 3
            //es un jubilado
            xjub:= .t.
         endif
      endif
   endif
endif
mae_cli->(dbgoto(rn))
Return xjub

Function getti(dfecha)
tasarm->(dbseek(dfecha,.t.))
if tasarm->fecha<>dfecha
   tasarm->(dbskip(-1))
endif
return tasarm->tasa

Procedure CierraRM()
local aSaldo:= {}
local ultfec:= ctod("")
local xsaldo:= 0
//antes de agregar ver si cambiamos de mes.... si es asi calcular los intereses
ctarm->(dbsetorder(1))
ctarm->(dbgobottom())
if !empty(ctarm->fecha) // .and. fstday(ctarm->fecha)<fstday(mydate())
   //cambiamos de mes
   //calcular los intereses
   //nos fijamos cuando fue la ultima ves que lo hicimos
   ultfec:= ctod("26/02/2006")
   while ctarm->(!bof())
      if ctarm->nota="INTERESES POR SALDO DEUDOR"
         ultfec:= ctarm->fecha
	 exit
      endif
      ctarm->(dbskip(-1))
   enddo
   xsaldo:= 0
   ctarm->(dbgotop())
   if !empty(ultfec)
      //calculo el saldo hasta la ultima ves que se calculo el interes
      while ctarm->(!eof() .and. fecha<=ultfec)
         xsaldo+= ctarm->(debe-haber)
         ctarm->(dbskip())
      enddo
      xtotint:= 0
      auxifec:= ultfec+1
      while auxifec<fstday(mydate())
         ctarm->(dbseek(dtos(auxifec),.f.))
         while ctarm->(!eof() .and. fecha==auxifec)
            xsaldo+= ctarm->(debe-haber)
            ctarm->(dbskip())
         enddo
	 if xsaldo<0
            xinteres:= xsaldo*(getti(auxifec)/365)/100
	    xtotint+= xinteres
         endif	
	 if auxifec==lstday(auxifec)
	    //cambio de mes
	    //grabar interes
            ctarm->(ndbappend())
            ctarm->fecha:= auxifec
            ctarm->hora:= "23:59"
            ctarm->haber:= -xtotint
            ctarm->nota:= "INTERESES POR SALDO DEUDOR"
            ctarm->(dbskip())
            xsaldo+= ctarm->(debe-haber)
	    xtotint:= 0
	 endif
	 auxifec++
      enddo
   endif
endif

Return

Procedure addmoviRM(cod,numcre,ndebe,nhaber,cnota,crecibo)
local aSaldo:= {}
local ultfec:= ctod("")
local xsaldo:= 0
CierraRM()
ifnil(@crecibo,"")
ctarm->(ndbappend())
ctarm->fecha:= mydate()
ctarm->hora:= time()
ctarm->codop:= cod
ctarm->nrocred:= numcre
ctarm->recibo:= crecibo
ctarm->debe:= ndebe
ctarm->haber:= nhaber
ctarm->nota:= cnota
ctarm->userid:= n_userid()
return .t.

Function getsaldoRM()
local rta:= 0
ctarm->(dbsetorder(1))
ctarm->(dbgotop())
while ctarm->(!eof())
   rta+= ctarm->(debe-haber)
   ctarm->(dbskip())
enddo
Return round(rta,2)


Function ValiSalario(Salario,MCuot,sg,userant,__autoriza,fpv,_dni) 
//06/03/2019 se comienza a controlar el monto de cuota por todos los creditos dados para el _dni (titular o garante)
//           que vencen al fpv no superen el 30%
//cambio el 11/06/2019... con Matilde
//para lo que es vencimiento en el mes actual o antes... tomo todas las cuotas de todos los creditos
//para los meses futuros...hasta fpv tomo solo una cuota de cada credito
Local rta:= .t.
local comprometido:= 0
local rn:= mae_cred->(recno())
local or:= mae_cred->(indexord())
local i
local saldocuot
if Salario>0
	//calcular el monto comprometido con venciento fpv como solicitante y/o garante
	mae_cred->(dbsetorder(1)) //orden por dni
	mae_cred->(dbseek(_dni,.f.))
	while mae_cred->(!eof() .and. codsolic==_dni)
		if !mae_cred->propio$NOPROPIO
            if !en_ajc(mae_cred->codop,mae_cred->nrocred)
				if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
					for I:= 1 to mae_cred->cuotas
						saldoCuot:= SaldoCuota(I)
						if round(saldocuot,2)>0
							vc:= vencimcuot(I)
							if fstday(vc)<=fstday(mydate())
								comprometido+= saldocuot
							else 
								if fstday(vc)<=fstday(fpv)
									comprometido+= saldocuot
									exit
								else
									exit
								endif
							endif
						endif
					endfor
				endif
			endif
		endif
		mae_cred->(dbskip())
	enddo
	mae_cred->(dbsetorder(2)) //orden por dni
	mae_cred->(dbseek(_dni,.f.))
	while mae_cred->(!eof() .and. codgara==_dni)
		if !mae_cred->propio$NOPROPIO .and. mae_cred->codsolic<>mae_cred->codgara
            if !en_ajc(mae_cred->codop,mae_cred->nrocred)
				if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
					for I:= 1 to mae_cred->cuotas
						saldoCuot:= SaldoCuota(I)
						if round(saldocuot,2)>0
							vc:= vencimcuot(I)
							if fstday(vc)<=fstday(mydate())
								comprometido+= saldocuot
							else 
								if fstday(vc)<=fstday(fpv)
									comprometido+= saldocuot
									exit
								else
									exit
								endif
							endif
						endif
					endfor
				endif
			endif
		endif
		mae_cred->(dbskip())
	enddo
	mae_cred->(dbsetorder(or))
	mae_cred->(dbgoto(rn))
	
	comprometido+= mcuot
	
	if comprometido>Round(SALARIO*.30,2)
		while .t.
			if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
				Error("El 30% del Sueldo tiene que ser","mayor que el valor de la cuota","mas el monto ya comprometido al "+dtoc(fpv)+" %"+str(comprometido/salario*100))
				if !n_Login()
					rta:= .f.
					exit
				endif
				if sg==1
					usernewsals:= n_userid()
				else
					usernewsalg:= n_userid()
				endif
				if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
					Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
					rta:= .f.
					exit
				endif
				n_relogin(userant)
				if Confirm("Autoriza?",{"No","Si"})<>2
					rta:= .f.
					exit
				endif
				if sg==1
					__autoriza:= stuff(__autoriza,5,1,"X")
				else
					__autoriza:= stuff(__autoriza,6,1,"X")
				endif
				rta:= .t.
			else
				Error("El 30% del Sueldo tiene que ser","mayor que el valor de la cuota","mas el monto ya comprometido al "+dtoc(fpv)+" %"+str(comprometido/salario*100))
				if Confirm("Autoriza?",{"No","Si"})<>2
					rta:= .f.
				else
					rta:= .t.
				endif
			endif
			exit
		enddo
	endif
else
	rta:= .f.
endif
Return rta

Function comvalicod(cod,clubpref,mercsud,dnautor,codcom)
local xx
xx:= ayuCodOper(COD) .and. mae_oper->activo .and. mae_oper->sucursal==val(__GESUC) .and. if(clubpref,.t.,!cod$"^VP ^VD ^PP3^PP4^E1 ^") .and. if(mercsud,.t.,cod!="MS ")
if xx
   xx:= if(empty(dnautor),!mae_oper->comercio .or. cod$codcom,mae_oper->comercio .or. autoriza->comercio==213)
   if !xx
      if !n_Login()
         Return .f.
      endif
      if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Return .f.
      endif
      xx:= .t.
   endif
endif
Say(MAE_OPER->DESCRIP,5,27)
return xx

Function getcuil(xdni)
local rn:= mae_cli->(recno())
local rta:= space(11)
local xopc
local strparecidos
if mae_cli->(cmpReturn(xdni,,1,.f.))
   strparecidos:= vercuitbcra(xdni,0,mae_cli->nombre)
   if len(strparecidos)==1
      rta:= left(strparecidos[1],11)
   else
      if len(strparecidos)>1
         xopc:= confirm("Cuit en BCRA:",strparecidos,5,5,"M")
         if xopc>0
            rta:= left(strparecidos[xopc],11)
         endif
      endif
   endif
   if empty(rta)
      if cuil->(cmpreturn(str(xdni,8)+mae_cli->sexo,,1,.f.))
         rta:= cuil->cuil
      endif
   endif
endif
return rta

Function valicuil(xdni,xcuil)
local rn:= mae_cli->(recno())
local rta:= .f.
xcuil:= alltrim(xcuil)
if len(xcuil)<>11 .or. val(substr(xcuil,3,8))<>xdni
   Error("Error en numero de cuil")
   rta:= .f.
else
   if mae_cli->(cmpReturn(xdni,,1,.f.))
      if cuil->(cmpreturn(str(xdni,8)+mae_cli->sexo,,1,.f.))
         rta:= val(xcuil)==val(cuil->cuil)
         if !rta
            Error("el numero de cuil difiere de la informacion del seven")
         endif
      else
         Error("Atencion cuit no registrado en base de datos")
         rta:= .t.
      endif
   else
      Error("cliente no esta en base de datos")
      rta:= .t.
   endif
endif
return rta

Procedure ModifContr()
local empre:= 0
local xvco:= ctod("")
local xVenContr:= ctod("")
local x2VenContr:= ctod("")
local sdni:= 0
local xnombre:= space(40)
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get  sDNI Picture "99999999" valid AyuCli(@sdni)
   @ 7,6 Say "Nombre:" Get xnombre when {|| xnombre:= mae_cli->nombre,.f.}
   @ 8,6 Say "Venc.Contr.:" Get xVenContr when {|| xVenContr:= getVencCont(sdni,mae_cli->emprecod),.t.}
   @ 9,6 Say "Venc.Cont.2:" Get x2VenContr when {|| x2VencContr:= if(mae_cli->emprecod2>0,getVencCont(sdni,mae_cli->emprecod2),ctod("")),mae_cli->emprecod2>0}
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      xvco:= getVencCont(sdni,mae_cli->emprecod)
      if !empty(xVenContr)
         GrabaVtoCont(sdni,mae_cli->emprecod,xvenContr)
      else
         if !empty(xvco)
            BorraVtoCont(sdni,mae_cli->emprecod)
         endif
      endif
      if mae_cli->emprecod2>0
         xvco:= getVencCont(sdni,mae_cli->emprecod2)
         if !empty(x2VenContr)
            GrabaVtoCont(sdni,mae_cli->emprecod2,x2venContr)
         else
            if !empty(xvco)
               BorraVtoCont(sdni,mae_cli->emprecod2)
            endif
         endif
      endif
   endif
enddo
Return

Function GrabaVtoCont(sdni,empre,xvenContr)
perscont->(ndbappend())
perscont->dni:= sdni
perscont->empresa:= empre
perscont->fecha:= myDate()
perscont->venc:= xvenContr
return

Function BorraVtoCont(sdni,empre)
ifnil(@empre,0)
perscont->(ndbappend())
perscont->dni:= sdni
perscont->empresa:= empre
perscont->fecha:= myDate()
perscont->venc:= ctod('')
Return


Function getVencCont(sdni,empre)
local rta:= ctod('')
local anu:= 0
perscont->(dbSetOrder(1))
if perscont->(dbSeek(str(sdni,8),.f.))
   while perscont->(!eof() .and. dni==sdni .and. empty(venc))
      if perscont->empresa==empre .and. perscont->(recno())>anu
         anu:= perscont->(recno())
      endif
      perscont->(dbskip())
   enddo
   while perscont->(!eof() .and. dni==sdni)
      if perscont->empresa==empre .and. perscont->(recno())>anu
         rta:= perscont->venc
      endif
      perscont->(dbskip())
   enddo
endif
Return rta

Function crecom(xcom,comerc,xcod,cod,xcap,capi,xctas,cuot)
if xcom>0
   cod:= xcod
   comerc:= xcom
   capi:= xcap
   cuot:= xctas
   mae_oper->(cmpreturn(xcod,,1,.f.))
   Say(xcod,5,23)
   Say(MAE_OPER->DESCRIP,5,27)
   comercio->(cmpreturn(xcom,,1,.f.))
   Say(str(xcom,5),6,16)
   Say(COMERCIO->NOMBRE,6,30)
endif
return

Function GetSellado(xSellado,cod,capi,mcuot,cuot)
local smin:= 0
if Mae_oper->sella .and. capi>Mae_Oper->sellaini
   xSellado:= round(mcuot*cuot*0.015,0)+2
   smin:= xSellado
else
   xSellado:= 0
endif
if Mae_oper->moneda==3 .and. capi>Mae_Oper->sellaini
   xSellado:= 10
endif
if cod=="PP "
   xSellado:= 20
endif
if cod=="PPS" .or. cod$"PPC*PPR*PP1*PP2*PP3*PP4*"
   do case
   case cuot<=6
      xSellado:= 20
   case cuot>=12
      xSellado:= 10
   otherwise
      xSellado:= 15
   endcase
endif
if xSellado<sMin
   xSellado:= sMin
endif
Return .f.

Function GetCargo(x,cap,cuo)
local rta:= 0
gasotor->(dbseek(x+str(cap,10,2),.t.))
if gasotor->(!eof() .and. codop==x .and. caphasta>=cap)
   rta:= gasotor->cargo
endif
if Mae_Tas->(cmpReturn(x+Str(cuot,2),,1,.f.))
   if mae_tas->cargos>0
      rta+= round(cap*mae_tas->cargos/100,0) //8/8/23 redondeo
   endif
endif
return rta

Procedure RegistraCh()
local scr:= saveScreen()
local cFact:= space(15)
local nChProp:= 0
local aChProp:= {}
if !n_Login()
   Return
endif
Cre:= 0
Cod:= Space(3)
While .t.
   nRecu(09,01,20,70)
   @ 10,02 Say "Codigo:      Cr‚dito: "
   @ 10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   if mae_cred->fecalta<>myDate()
      Error("Credito no es del dia")
      Loop
   endif
   /*
   if mae_cred->pagado<=1000
      Error("Credito no supera los mil pesos")
      Loop
   endif
   */
   if !empty(mae_cred->cheque)
      Error("Cheque ya registrado","N§"+mae_cred->cheque)
      Loop
   endif
   cCH:= space(10)
   opTotal:= mae_cred->pagado
   nChProp:= mae_cred->pagado
   @11,6 Say "Total:" get opTotal Picture "9999999.99" when .f.
   @12,6 Say "N§ Ch:" get cCh Picture "@!" valid !empty(cCh) .and. !mae_bank->(dbSeek(cch,.f.))
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      if !empty(mae_cred->cheque)
         Error("Cheque ya registrado","N§"+mae_cred->cheque)
         Loop
      endif
      //grabo e imprimo la op de un gasto varios
      if nchprop>0
         Mae_Cred->(nrlock())
         mae_bank->(ndbAppend())
         mae_bank->NROCTABAN       := "808       "
         mae_bank->NROCHEQUE       := cCh
         mae_bank->VTOCHEQUE       := myDate()
         mae_bank->FECEMISION      := myDate()
         mae_bank->IMPORTECHE      := nchProp
         mae_bank->FIRMA           := "CRED."+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))
         ctaban->(ndbAppend())
         ctaban->detalle := "CRED."+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))
         ctaban->ctabanc := "808       "
         ctaban->fecemis := myDate()
         ctaban->fecacre := myDate()
         ctaban->codmov  := "CHQ"
         ctaban->compid  := cCh
         ctaban->haber   := nchProp
         xnota:= "CH:"+mae_bank->nrocheque+" CRED."+alltrim(mae_cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))
         nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.)
         CtaBan->NroInt := nInterno
         Mae_cred->cheque:= cCh
      endif
      dbunlockall()
      dbcommitall()
   endif
   exit
enddo
restore Screen From Scr
Return

Function verdeudas(sdni,cod,esadelanto)
//primero controlo si tiene creditos adeudados
local rta:= .t.
local errorcred:= .f.
local erroradel:= .f.
local errortarj:= .f.
local rmok:= .f.
local cantcred:= 0
local adelantos:= 0
local CredNoRF:= 0 //Creditos No RF y no CE
local PrimCred3CP:= .f. //Si es primer Credito con 3 Cuotas pagas
local UltCreditoNoRF:= ctod("")
local __tope:= 0
ifnil(@esadelanto,.f.)
xmsg:= ""
mae_cred->(dbSetOrder(1))
mae_Cred->(dbSeek(sdni,.f.))
while mae_cred->(!Eof() .and. mae_cred->codsolic==sdni)
   if mae_cred->codop=="CE " .or. mae_cred->codop=="AE "
		//es un credito express
		adelantos++
      if en_ajc(mae_cred->codop,mae_cred->nrocred)
         rmok:= .t.
			if empty(caj_cred->cancela)
				rta:= .f.
            erroradel:= .t.
				xmsg+= "["+strtran(mae_cred->(codop+str(nrocred))," ","")+" LEG.S/CANC]"
    	   endif
		else
			if getmora()>0
				rta:= .f.
            erroradel:= .t.
				xmsg+= "["+strtran(mae_cred->(codop+str(nrocred))," ","")+" MORA]"
			endif
      endif
   else
		if !mae_cred->propio$nopropio
		   cantcred++
		   if esadelanto
				if en_ajc(mae_cred->codop,mae_cred->nrocred)
	        	   rmok:= .t.
					if empty(caj_cred->cancela)
						rta:= .f.
	            	errorcred:= .t.
						xmsg+= "["+strtran(mae_cred->(codop+str(nrocred))," ","")+" LEG.S/CANC]"
	    		   endif
				else
					if getmora()>0
						rta:= .f.
	            	errorcred:= .t.
						xmsg+= "["+strtran(mae_cred->(codop+str(nrocred))," ","")+" MORA]"
					endif
	    		endif
				if mae_cred->codop<>"RF "
					CredNoRF++
					if mae_cred->fecalta>UltCreditoNoRF
						UltCreditoNoRF:= mae_cred->fecalta
					endif
					if mae_cred->(cuotas-cuotadeu)>=3
						PrimCred3CP:= .t.
					endif
				endif
		   else
	    		if mae_cred->cuotadeu>0
					xmsg+= "["+strtran(mae_cred->(codop+str(nrocred))," ","")+" S/CANC]"
               rta:= .f.
               errorcred:= .t.
	    		else
	        	   if en_ajc(mae_cred->codop,mae_cred->nrocred)
						rmok:= .t.
						if empty(caj_cred->cancela)
                     rta:= .f.
                     errorcred:= .t.
                     xmsg+= "["+strtran(mae_cred->(codop+str(nrocred))," ","")+" LEG.S/CANC]"
						endif
	        	   endif
				endif
			endif
		else
			//en fama
			if en_ajc(mae_cred->codop,mae_cred->nrocred)
				rmok:= .t.
			endif
		endif
	endif
	mae_cred->(dbSkip())
Enddo
if rta
	/*ver saldo en tarjetas.
   B      A          B          A         B
 ------|------|--------------|------|------------
       1     21              1     21
	si estoy en condicion A me fijo que el ultimo resumen este pagado.
	si estoy en condicion B me fijo que el ultimo resumen este pagado
	si no esta pagado me fijo en el anterior calculo los pagos hasta hoy
	y tendria que estar cancelado. */
	
	//si esadelanto controlar que este pagado el minimo
	
	cierres->(dbSetOrder(2))
	cierres->(dbSeek(myDate(),.t.))
	if myDate()>=fstday(cierres->feccierre)
		//estoy en A
		//busco la ultima liquidacion
		liquida->(dbSetOrder(2))
		if liquida->(dbSeek(str(sdni,8)+str(cierres->ano,4)+str(cierres->mes,2),.f.))
			//veo si tiene saldo y si este esta pagado el 100%
			if liquida->(sald_act+dsald_Act)>0
				//veo si tiene pagos
				xajustes:=  0
				xdescu:= 0
				xtotpagos:= PagosTarj(sdni,cierres->feccierre,liquida->feccierre,@xajustes,@xdescu)
				if esadelanto
					__tope:= liquida->((sald_act+dsald_Act)*pagomin/100)
				else
					__tope:= liquida->(sald_act+dsald_Act)
				endif
				if xtotpagos+xajustes+xdescu+0.001 < __tope
					rta:= .f.
					errortarj:= .t.
				endif
			endif
		endif
	else
		//estoy en B
		//busco la ultima liquidacion
		liquida->(dbSetOrder(2))
		if liquida->(dbSeek(str(sdni,8)+str(cierres->ano,4)+str(cierres->mes,2),.f.))
			//veo si tiene saldo y si este esta pagado el 100%
			if liquida->(sald_act+dsald_Act)>0
				//veo si tiene pagos
				xajustes:= 0
				xdescu:= 0
				xtotpagos:= PagosTarj(sdni,cierres->feccierre,liquida->feccierre,@xajustes,@xdescu)
				if esadelanto
					__tope:= liquida->((sald_act+dsald_Act)*pagomin/100)
				else
					__tope:= liquida->(sald_act+dsald_Act)
				endif
				if xtotpagos+xajustes+xdescu+0.001 < __tope
					//veo si el anterior esta pago
					cierres->(dbSkip(-1))
					if liquida->(dbSeek(str(sdni,8)+str(cierres->ano,4)+str(cierres->mes,2),.f.))
						//veo si tiene saldo y si este esta pagado el 100%
						if liquida->(sald_act+dsald_Act)>0
							//veo si tiene pagos
							xajustes:= 0
							xdescu:= 0
							xtotpagos:= PagosTarj(sdni,myDate(),liquida->feccierre,@xajustes,@xdescu)
							if esadelanto
								__tope:= liquida->((sald_act+dsald_Act)*pagomin/100)
							else
								__tope:= liquida->(sald_act+dsald_Act)
							endif
							if xtotpagos+xajustes+xdescu+0.001 < __tope
								rta:= .f.
								errortarj:= .t.
							endif
						endif
					endif
				endif
			endif
		endif
	endif
endif
if cod=="RM "
   if en_ajt(sdni)
      rmok:= .t.	
   endif
   if en_ajt_blue(sdni)
      rmok:= .t.
   endif
   if !rmok
      rta:= .f.
   endif
endif
if cod$"PP1*PP2*PP3*PP4"
   if !rmok
      if en_ajt(sdni)
         rmok:= .t.	
      endif
      if en_ajt_blue(sdni)
         rmok:= .t.
      endif
   endif
   if rmok
      rta:= .f.
   endif
   if cantcred==0
      rta:= .f.
   endif
endif

if esadelanto
    if tarjetas->(cmpreturn(sdni,,2,.f.))
		//tiene tarjeta... puedo dar adelanto...
		//si tiene movimientos de tarjeta en el ultimo a¤o
		xtarjok:= .t. //ver
		if lstday(tarjetas->venc)<date()
			//tarjeta vencida
			xmsg+= "[TARJETA VENCIDA]"
			xtarjok:= .f.
		else
			//ver si saco algun cupon cualquiera en el ultimo a¤o
			cupones->(dbsetorder(1)) //str(titular)
			if cupones->(dbseek(str(sdni,8),.f.,.t.)) //busco el ultimo cupon
				if cupones->fecmov<date()-365
					//mas de 365 dias
					xtarjok:= .f.
					xmsg+= "[TARJETA TIENE OPERACIONES DE MAS DE UN A¥O]"
				endif
			else
				xtarjok:= .f.
				xmsg+= "[TARJETA SIN OPERACIONES]"
			endif
		endif
    else
		xtarjok:= .f.
    endif
    if !xtarjok
		if CredNoRF==0
			//no tiene creditos no rf... no se puede
			xmsg+= "[NO TIENE CREDITOS NI TARJETA OK]"
			rta:= .f.
		else
			if UltCreditoNoRF<date()-365
				//no se puede... creditos muy viejos ... exepto que se verifique
				rta := VERSICONFIRMA(sDNI)
				if !rta
					xmsg+= "[SU ULTIMO CREDITO TIENE MAS DE UN A¥O Y NO SE VERIFICO DOMICILIO NI TRABAJO]"
				endif
			else
				if CredNoRF==1
					if !PrimCred3CP
						xmsg+= "[SU PRIMER CREDITO NO TIENE 3 CUOTAS PAGAS]"
						rta:= .f.
					endif
				endif
			endif
		endif
    endif
endif

if !rta
   if errortarj
		Error(xmsg,"TARJETA SIN CANCELAR")
   else
		Error(xmsg)
   endif
	if cod=="RM " .and. !rmok
		Error("Sin Creditos en legales")
	endif
	if cod$"PP1*PP2*PP3*PP4"
		if rmok
			Error("Con Creditos en legales")
		else	 
			Error("no tiene creditos")
		endif
	endif
   if esadelanto
		//ver si tiene una verificacion
		if !Autorizado("EXTRASUP")
			Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
		endif
		if n_login(,,"CLAVE DE SUPERVISOR PARA AUTORIZAR CREDITO")
			if !Autorizado("EXTRASUP")
				Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
    	    else
				rta:= .t.
    	    endif
		endif
   else
		if !Autorizado("EXTRASUP")
			Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
		endif
		if n_login(,,"CLAVE DE SUPERVISOR PARA AUTORIZAR CREDITO")
			if !Autorizado("EXTRASUP")
				Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
			else
				rta:= .t.
			endif
		endif
	endif
endif
return rta

Function CalcTasasCred()
local _tasa:= 0
local _tnm := 0
local _tna := 0
local _cft := 0
local _tea := 0

if mae_cred->capital > 0 .and. mae_cred->cuotas > 0
   //0.345 es la suma de 21,0% iva + 8,0% iibb + 5,5% mun
   //0.2565 = 1 - (1 / 1.345)
   _tasa:= mae_cred->(((impcuota*cuotas/capital)-1)/cuotas)
   _tnm := (_tasa-(_tasa*0.2565))*100
   _tna := _tnm*12
   _cft := _tasa*100*12
   _tea := (((1+(_tnm/100))^12)-1)*100
endif

Return { _tasa, _tnm, _tna, _cft, _tea }

Procedure AnexoDatosPers(cod,numcre,sg,lpdf)
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}

local xdni:= 0
local xgar:= 0
local aTasas:= {}
local _tna:= 0
local _cft:= 0
local _tea:= 0

ifnil(@lpdf,.f.)

aTasas:= CalcTasasCred()
_tna:= aTasas[3]
_cft:= aTasas[4]
_tea:= aTasas[5]

xdni:= mae_cred->codsolic
xgar:= mae_cred->codgara
if __rpv
   Startprn(.f.,2)
else
   startprint(pCreditos,1,,"S")
endif
//setlpi(4)
if __rpv
   setcourier(.t.,12)
else
   setcourier(.t.,10)
endif
if sg
   mae_cli->(cmpreturn(xdni,,1,.f.))
else
   mae_cli->(cmpreturn(xgar,,1,.f.))
endif
?? nNegrita("   CONTRATO MUTUO DE CREDITO            C¢rdoba, "+StrFec)
? '   CREDITO '+nNegrita(alltrim(cod)+"/"+alltrim(str(numcre)))+' Y ANEXO COMPLEMENTARIO DE DATOS PERSONALES'
?
? nNegrita("   ACREEDOR: FACIL S.A.")+" CUIT: "+nNegrita("30694291674")+". "+nNegrita("AV.OLMOS 20 SS L.A y B. CORDOBA.")
?
if sg
    xdeu:= nNegrita("DEUDOR")
    ? '   '+xdeu+': '
else
    xdeu:= nNegrita("CODEUDOR")
    ? '   '+xdeu+': '
endif
xdeu:= nNegrita("DEUDOR")
xacr:= nNegrita("ACREEDOR")
?? nNegrita(alltrim(mae_cli->nombre)),'DNI:',nNegrita(alltrim(str(if(mae_cli->dni<>0,mae_cli->dni,mae_cli->codigo))))
? "   DOMICILIO: "+nNegrita(alltrim(mae_cli->domicilio))
?? ' '+nNegrita(alltrim(barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))))
? '   LOCALIDAD: '+nNegrita(alltrim(mae_cli->localidad)+" ("+alltrim(str(mae_cli->codpost,5))+')')
?
? "       Declaro bajo juramento que los datos consignados en la manifestaci¢n"
? "   de datos personales suscripta el d¡a de la fecha en relaci¢n al  cr‚dito"
? "   n§ "+nNegrita(padr(alltrim(cod)+"/"+alltrim(str(numcre,10)),37,"-"))+" son exactos  y  fieles  con  la"
? "   realidad,haciendome responsable civil y penalmente por el ocultamiento y"
? "   falseamiento de los mismos atento a que la suma de dinero  recibida  por"
? "   mi parte fue condicionada a la manifestaci¢n de bienes, datos personales"
? "   y condiciones morales denunciadas por m¡.- Por el presente, es mi volun-"
? "   tad expresa en declarar concluyente y expresamente a FACIL S.A y exponer"
? "   que los ordenamientos legales provinciales y nacionales  que  garantizan"
? "   la inembargabilidad de mi remuneraci¢n,pensi¢n, jubilaci¢n y/o beneficio"
? "   de la seguridad social que gozo, resultan inconstitucionales,  toda  vez"
? "   que soy conocedor que la Empresa financiera me ha otorgado el cr‚dito de"
? "   referencia teniendo como calificaci¢n previa mi remuneraci¢n,pensi¢n y/o"
? "   jubilaci¢n y/o beneficio de la seguridad social que es garant¡a  directa"
? "   y exclusiva del pago de la suma que adeudo.-  Ratificando  lo  expresado"
? "   anteriormente,renuncio por el presente a oponer cualquier defensa proce-"
? "   sal o de fondo, salvo la de pago si correspondiere,ante el requerimiento"
? "   por parte de FACIL S.A del pago total o parcial,judicial o extrajudicial"
? "   de cuota o monto total de cr‚dito la renuncia incluye adem s la no  opo-"
? "   sici¢n de incidencia de levantamiento de embargo de salario, pensi¢n y/o"
? "   jubilaci¢n provincial o nacional, ya que la suma de dinero que me  fuera"
? "   prestada lo fue bajo las condiciones establecidas y denunciadas  por  m¡"
? "   anteriormente.- Sin perjuicio de lo expresado es mi expresa voluntad que"
? "   ante el incumplimiento de una o m s cuotas autorizar a FACIL S.A a soli-"
? "   citar embargo de mi salario, pensi¢n y/o jubilaci¢n, debiendo ceder ante"
? "   el mandamiento judicial cualquier descuento y/o autorizaci¢n de descuen-"
? "   to y/o c¢digo establecido en mi recibo de sueldo incluyendo el rubro de-"
? '   nominado "recuperaci¢n de salario" otorgandole prioridad en el  cobro  a'
? "   FACIL S.A sobre todo otro descuento que se me efect£e por otra operaci¢n"
? "   de cr‚dito anterior, especialmente las contraidas con  el  Banco  de  la"
? "   Provincia de C¢rdoba y toda otra entidad autorizada por decreto  958  de"
? "   fecha 23/06/2000,como asi tambi‚n para el caso de jubilaciones y pensio-"
? "   nes renuncio expresamente a lo establecido por el art.49 y otros  de  la"
? "   ley 8024 de la Provincia de C¢rdoba.-"
////////
? nNegrita("   FORMA DE PAGO:"),"el",xdeu,"declara bajo juramento que:"
? "   El "+xdeu+" se obliga a devolver la suma recibida como capital e intereses"
? "   financieros detallados al pie del presente; en "+nNegrita(str(mae_cred->cuotas,2))+" cuotas mensuales, con-"
? '   secutivas de $'+nNegrita(alltrim(str(mae_cred->impcuota,10,2)))+' venciendo la primera el  '+nNegrita('1 de '+tmes(Mae_Cred->FecVto)+' de '+str(year(Mae_Cred->FecVto),4))
? '   y las siguientes cada 30 dias, venciendo la ultima el '+nNegrita('1 de '+tmes(incMonth(FstDay(Mae_Cred->FecVto),mae_cred->cuotas-1))+' de')
? nNegrita('   '+str(year(incMonth(FstDay(Mae_Cred->FecVto),mae_cred->cuotas-1)),4))+'. Los pagos deber n ser realizados en  el  domicilio  del  '+xacr+','
? nNegrita("   Av. Olmos 20 SS Local A y B de la ciudad de C¢rdoba")+", o en el  lugar  que"
? "   este designe en comunicaci¢n fehaciente. La falta de pago de una  o  mas"
? "   cuotas dar  lugar a FACIL S.A. a considerar todos los plazos como venci-"
? "   dos, pudiendo reclamar el total adeudado, produciendose la mora de pleno"
? "   derecho por el incumplimiento de los plazos pactados y sin necesidad  de"
if mae_cred->tp == 0
   xtp:= mae_oper->tasaint*100
else
   xtp:= mae_cred->tp
endif
xtp := xtp / 1.5 //para quitar el punitorio
xtp := (xtp-(xtp*0.2565)) //quito los impuestos
? "   interpelaci¢n judicial o extrajudicial, devengando un interes  moratorio"
? "   del "+str(xtp,6,3)+"% mensual (TNM) con m s un interes punitorio del 50% del mora-"
? "   torio establecido, aplicable a las cuotas vencidas e impagas, y hasta la"
? "   efectiva cancelaci¢n de la deuda; los intereses moratorios y  punitorios"
? "   no incluyen los impuesto nacionales, provinciales y municipales  e  iva;"
? "   por lo cual autorizo a ejecutar el monto del pagar‚ que se firma por se-"
? "   parado y que forma parte del presente mutuo, menos los pagos  efectuados"
? "   imputados al capital y al interes financiero del cr‚dito. La tasa de in-"
Eject
? "   ter‚s moratorio puede variar en la misma proporci¢n que varie la tasa de"
? "   inter‚s por pr‚stamos personales, sin garant¡a real, de moneda  nacional"
? "   publicada por el BCRA entre la fecha de otorgamiento de cr‚dito y la fe-"
? "   cha de efectivo pago."
//agregado el 28 de nov 2023
? "   El acreedor en cumplimiento del deber de informaci¢n manifiesta que,  en"
? "   caso de mora por parte del deudor, los intereses compensatorios, morato-"
? "   rios, punitorios tanto de capital como de  gastos  ser n  capitalizables"
? "   conforme al art.770 del c¢digo civil y comercial de la  naci¢n;  por  lo"
? "   que el deudor entiende y presta conformidad."
? "   Asi mismo declaro bajo juramento que autorizo a  FACIL S.A.  a  informar"
? "   ante los organismos de riesgo de solvencia p£blicos o privados mis datos"
? "   personales en relaci¢n al cr‚dito solicitado para efectuar la  califica-"
? "   ci¢n de riesgo, solvencia que crea entender."
? "   Los pagos parciales, no implic n en ning£n caso cancelaci¢n total de  la"
? "   cuota, sino como su nombre lo indica al pago parcial que ser  imputado a"
? "   gastos, intereses que correspondan conforme al presente contrato; por lo"
? "   que no significa bajo ning£n aspecto novaci¢n, quita  ni  espera  de  la"
? "   presente obligaci¢n. La mora en el pago de las  obligaciones  por  parte"
? "   del "+xdeu+" lo podr  hacer incurrir en gastos por notificaci¢n, gestiones"
? "   administrativas y costas que la cobranza judicial o extrajudicial origi-"
? "   ne."
? "   Por medio de la presente, se le da entero conocimiento de  los  derechos"
? "   que goza conforme con el Art. 36 de la Ley 24240 (Ley de Defensa al Con-"
? "   sumidor) y subsiguiente, prestando entera conformidad a todos los t‚rmi-"
? "   nos subscriptos en el presente contrato."
? "   Se informa Tasa Nominal Anual (T.N.A.) sin impuestos del "+alltrim(str(_tna,9,2))+"%,"
? "   Tasa Efectiva Anual (T.E.A.) sin impuestos del "+alltrim(str(_tea,9,2))+"% y Costo"
? "   Financiero Total Anual (C.F.T.A.) con impuestos del "+alltrim(str(_cft,9,2))+"%."
? "   El "+xdeu+" y/o sus CODEUDORES suscriben por este  cr‚dito  un "+nNegrita("PAGARE  SIN")
? "   "+nNegrita("PROTESTO")+" por la suma de pesos "+nNegrita(alltrim(str(mae_cred->(cuotas*impcuota),11,2)))+".- que se conforma por el capital"
? "   recibido m s sus intereses financieros; lo cual se constituye en princi-"
? "   pal documento de ejecuci¢n judicial."
? "   Tanto "+xdeu+" como "+xacr+" se somenten por cualquier  divergencia  a  la"
? "   juridicci¢n de los Tribunales Ordinarios de la Ciudad de C¢rdoba, fijan-"
? "   do domicilio para todos los efectos en lo  indicado  utsupra,  donde  se"
? "   dar  por notifacadas todas las actuaciones relacionadas a este cr‚dito."
? "   Asi mismo autorizo a FACIL S.A. a descontar mis saldos deudores  de  mis"
? "   haberes."
/* anulado el 28 de noviembre 2023 por Matilde e Isaac en conversacion con Adrian
do case
case mae_cred->coddev==1
   ? "   Sistema de Amortizaci¢n:"
   ? "   Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
   ? "   Se imputa a Capital 1 y 2§ Cuota."
   ? "   Se imputa Saldo Capital e Interes Cuota 3 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
case mae_cred->coddev==2
   ? "   Sistema de Amortizaci¢n:"
   ? "   Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
   ? "   Se imputa a Capital 1, 2 y 3§ Cuota."
   ? "   Se imputa Saldo Capital e Interes Cuota 4 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
case mae_cred->coddev==3
   ? "   Sistema de Amortizaci¢n:"
   ? "   Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
   ? "   Se imputa a Capital 1, 2, 3 y 4§ Cuota."
   ? "   Se imputa Saldo Capital e Interes Cuota 5 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
case mae_cred->coddev==4
   ? "   Sistema de Amortizaci¢n:"
   ? "   Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
   ? "   Se imputa a Capital 1, 2, 3, 4, 5, 6 y 7§ Cuota."
   ? "   Se imputa Saldo Capital e Interes Cuota 8 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
endcase
*/
? '   Manifiesta que el mismo sera destinado a:'
? '                                             ______________________________'
?
?
? "   ACLARACION: ___________________________"
?
? 
? "          DNI: ___________________________"
?
?
? "        FIRMA: ___________________________"
setcourier(.f.)
eject
if __rpv
    EndPrn(1,.f.,,,,'/datos/sistema/splaser/anexo')
else
    if lpdf
		if sg
		    EndPrint(,,"anexo.pdf","MPTRAY")
		else
	    	EndPrint(,,"anexogar.pdf","MPTRAY")
		endif
    else
		EndPrint(,,,"MPTRAY")
    endif
endif
Return


Procedure TAnexoDatosPers(sg,xtitu,xadi,xsolic)
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}

local xdni:= 0
local xsv:= 0

xdni:= xtitu
xgar:= xadi
if sg
   segvida->(dbsetorder(2))
   if !segvida->(dbseek(xtitu,.f.))
      xsv:=  1 //Confirm("SEGURO DE VIDA",{"ACEPTA","RECHAZA"},5,5,"B")      
      if xsv==0
         xsv:= 1
      endif
   else            
      xsv:=  1 //Confirm("SEGURO DE VIDA",{"ACEPTA","RECHAZA"},5,5,"B",,if(empty(segvida->fh),1,2))
      if xsv==0
         xsv:= 1
      endif
   endif
endif


startprint(pCreditos,1)
//setlpi(4)
setcourier(.t.,10)
setnegrita(.t.)
if sg
   mae_cli->(cmpreturn(xdni,,1,.f.))
else
   mae_cli->(cmpreturn(xgar,,1,.f.))
endif
? '       ANEXO COMPLEMENTARIO DE MANIFESTACION DE DATOS PERSONALES'
? '       DE:',mae_cli->nombre
?
? "                   C¢rdoba, "+StrFec
if sg
   ? "                   Ref.Tarjeta FACIL CARD Solicitud N§",strzero(xsolic,8)
else
   ? "          Ref.Garantia Tarjeta FACIL CARD Solicitud N§",strzero(xsolic,8)
endif
?
? "       Declaro bajo juramento que los datos consignados en la manifestaci¢n"
? "   de datos personales suscripta el d¡a de la fecha en relaci¢n a la  soli-"
? "   citud de TARJETA FACIL CARD N§ "+strzero(xsolic,10)+" son exactos y  fieles  con  la"
? "   realidad,haciendome responsable civil y penalmente por el ocultamiento y"
? "   falseamiento de los mismos atento a que el limite de credito  autorizado"
? "   y el limite de compra autorizado, ambos en la solicitud de referencia,en"
? '   adelante "CREDITO", fueron condicionados a la manifestaci¢n  de  bienes,'
? "   datos personales y condiciones morales denunciadas por m¡.-  Por el pre-"
? "   sente, es mi voluntad expresa en declarar concluyente y  expresamente  a"
? "   FACIL S.A y exponer que los ordenamientos legales provinciales y  nacio-"
? "   nales que garantizan la inembargabilidad  de  mi  remuneraci¢n, pensi¢n,"
? "   jubilaci¢n y/o beneficio de la seguridad social que gozo,  resultan  in-"
? "   constitucionales, toda vez que soy conocedor que la  Empresa  Financiera"
? "   me ha otorgado un CREDITO teniendo como calificaci¢n previa mi remunera-"
? "   ci¢n, pensi¢n y/o jubilaci¢n y/o beneficio de la seguridad social que es"
? "   garant¡a directa y exclusiva del CREDITO otorgado. Ratificando lo expre-"
? "   sado anteriormente, renuncio por el presente a oponer cualquier  defensa"
? "   procesal o de fondo, salvo la de pago si correspondiere, ante el  reque-"
? "   rimiento por parte de FACIL S.A del pago total o parcial,judicial o  ex-"
? "   trajudicial del monto total o parcial de credito otorgado,  la  renuncia"
? "   incluye adem s la no oposici¢n de incidencia de levantamiento de embargo"
? "   de salario, pensi¢n y/o jubilaci¢n provincial o nacional, ya que el CRE-"
? "   DITO que me fue otorgado, lo fue bajo  las  condiciones  establecidas  y"
? "   denunciadas  por  m¡ anteriormente.- Sin perjuicio de lo expresado es mi"
? "   expresa voluntad que ante el incumplimiento de una o m s cuotas  autori-"
? "   zar a FACIL S.A a solicitar embargo de mi salario, pensi¢n  y/o  jubila-"
? "   ci¢n, debiendo ceder ante el mandamiento  judicial  cualquier  descuento"
? "   y/o autorizaci¢n de descuento y/o c¢digo establecido  en  mi  recibo  de"
? '   sueldo incluyendo el rubro denominado "recuperaci¢n de salario" otorgan-'
? "   dole prioridad en el cobro a FACIL S.A sobre todo otro descuento que  se"
? "   me efect£e por otra operaci¢n de  cr‚dito  anterior,  especialmente  las"
? "   contraidas con el Banco de la Provincia de C¢rdoba y toda  otra  entidad"
? "   autorizada por decreto 958 de fecha 23/06/2000, como asi tambi‚n para el"
? "   caso de jubilaciones y pensiones renuncio expresamente a lo  establecido"
? "   por el art.49 y otros de la ley 8024 de la Provincia de C¢rdoba.-"
? "   VIVIENDA: En relacion a mi declaraci¢n como propietario de vivienda, de-"
? "   claro bajo juramento que el CREDITO solicitado es para uso particular, y"
? "   que renunci¢ a oponer los beneficios de la Ley Provincial de  Inembarga-"
? "   bilidad de la Vivienda Unica atento a que la normativa de la  misma  re-"
? "   sulta inconstitucional, ya que el patrimonio del deudor es prenda  com£n"
? "   de los acreedores.-"
if mae_oper->mutual
? "   En caso que "+padr(alltrim(mae_oper->descrip),25,"_")+" no abone en tiempo y forma, me res-"
? "   ponsabilizo por el pago del mismo."
endif
////////
? "   Por la presente AUTORIZO a FACIL S.A., a utilizar y efectuar  el  trata-"
? "   miento de mis datos personales en relacion al CREDITO que he  solicitado"
? "   para el proceder que entienda y comunicar a las Organizaciones de Riesgo,"
? "   solvencia, dias de mora en el cumplimiento de mis obligaciones  y  efec-"
? "   tuar la calificaci¢n de solvencia que crea entender."
? "   Asimismo he sido informado en que los datos personales declarado, podran"
? "   ser utilizados por la empresa, para mecanismos de  control,  detalle  de"
? "   solvencia y contribuci¢n al sistema de informaci¢n de cr‚ditos. Autorizo"
? "   a que los mismos sean suministrados en caso de mora de una sola  de  mis"
? "   obligaciones dineraia al SEVEN S.R.L., con domicilio en la  calle  9  de"
? "   Julio 151/57 3§ Piso, Ciudad de Cordoba, Rep.Argentina."
? "   Asi mismo autorizo a FACIL S.A. a descontar mis saldos deudores  de  mis"
? "   haberes."
? '   Manifiesta que el mismo sera destinado a:'
? '                                             ______________________________'
?
?
? "   ACLARACION: ___________________________"
? 
?
? "          DNI: ___________________________"
?
?
? "        FIRMA: ___________________________"
setnegrita(.f.)
setlpi()
setcourier(.f.)
eject
if sg
   //imprimir anexo seguro de vida....
   xgestion:= 0
   segvida->(dbsetorder(2))
   if !segvida->(dbseek(xtitu,.f.))
      segvida->(dbsetorder(1))   
      segvida->(dbgobottom())
      xgestion:= segvida->id+1
      segvida->(ndbappend())
      segvida->dni:= xtitu
      segvida->titular:= xtitu
      segvida->id:= xgestion
   else 
      xgestion:= segvida->id
      movsv->(ndbappend())
      movsv->fecha:= mydate()
      movsv->hora:= time()
      movsv->id := segvida->id
      movsv->fh:= segvida->fh
      movsv->uid:= segvida->userid	 
      movsv->userid:= n_userid()
      movsv->fecant:= segvida->fecha
      movsv->solic:= segvida->solic
      movsv->(dbunlock())
      movsv->(dbcommit())
      segvida->(nrlock())
   endif
      segvida->fecha:= mydate()
      segvida->solic:= xsolic
      segvida->notificado:= mydate()
      segvida->useridnoti:= n_userid()
      if xsv==2
	 segvida->fh:= dtos(mydate())+"."+strtran(time(),":","")
	 segvida->userid:= n_userid()      
      endif
      segvida->(dbunlock())
      segvida->(dbcommit())
      /*
      ?
      ?
      ? nExpande(empresa)
      ? nNegrita("Préstamos personales")
      ? "---------------------------------------------------------------------------"
      ? nExpande(direcc+" - "+telef)
      ?
      ?
      ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
 
      ?
      ?
      ? nNegrita('                                              Nro de Gestion:'+str(xgestion,8,0))
      ?
      ? nNegrita('    Se¤or/a: '+mae_Cli->nombre)
      ? nNegrita('                                              SOLICITUD N§ '+str(xsolic,10))
      ?
      ?   
      if xsv==2
         PrnPlantilla('segnotin.txt')          
      else
         PrnPlantilla('segnotis.txt')          
      endif
      */
endif   
EndPrint()
Return

Procedure Ley8024(cod,numcre)
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}
startprint(pCreditos,1)
setlpi(4)
setcourier(.t.,8)
setnegrita(.t.)
?
?
?
?
?
? '     RENUNCIA INEMBARGABILIDAD - ART. 49 inc. "C" LEY 8024'
?
? "                           C¢rdoba, "+StrFec
?
? "                           Ref. Cred. N§:",alltrim(cod)+"/"+alltrim(str(numcre))+".-"
?
?
?
? "     SR. DIRECTOR DE LA CAJA DE JUBILACIONES PENSIONES"
? "     Y RETIROS DE LA PROVINCIA DE CORDOBA."
? "     -------------------------------------------------"
?
?
?
mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
? "   El que suscribe Sr/a.",AllTrim(mae_cli->nombre),""
If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
   ?? aTD[mae_cli->tipodoc]
else
   ?? "DNI "
endif
?? "",str(mae_cli->codigo)
? "   viene por la presente a RENUNCIAR en forma expresa e irre-"
? "   vocable  al derecho de inembargabilidad de sus haberes ju-"
? "   bilatorios y/o pensi¢n, y/o cualquier  otra  compensaci¢n,"
? "   establecido por el art. 49 y  otros de la Ley  8024 de  la"
? "   Provincia de C¢rdoba, en su caracter de  beneficiario/afi-"
? "   liado N§",PadR(AllTrim(mae_cred->NJub),15,"_"),"de la Caja de Jubilaciones,  Pen-"
? "   siones y Retiros de la Provincia de C¢rdoba."
?
?
? "                            ATTE.-"
?
?
? "                               FIRMA: ___________________________"
?
? "                          ACLARACION: ___________________________"
?
? "                                 DNI: ___________________________"
setnegrita(.f.)
setlpi()
setcourier(.f.)
eject
EndPrint()
Return

Procedure OrdCompra()
local xfact
local xcp
local xp
local fpago
local r1:= ""
local r2:= ""
local r3:= ""
local CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "}
xFact:= left(mae_Cred->factura,1)+"-"+strzero(val(substr(mae_Cred->factura,2,1)),4)+"-"+strzero(val(substr(mae_Cred->factura,4)),8)
xcp:= 1
do case
case mae_cred->codop=="00 "
   fpago:= myDate()+2
case mae_cred->codop=="01 "
   if mae_cred->comercio==110 //ama
      fpago:= myDate()+15
   else
      fpago:= myDate()+30
   endif
case mae_cred->codop=="02 "
   fpago:= myDate()+30
endcase
if mae_cred->codop=="02 "
   xcp:= 2
endif


startprint(pCreditos,1)
   marg:= Space(4)
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nComprime(direcc+" - "+telef)
   ?
   setnegrita(.t.)
   ? marg,"                                     C¢rdoba, "+StrFec
   ?
   ? marg," Comercio: ("+alltrim(str(mae_cred->COMERCIO))+") "+comercio->nombre+" Orden de Compra N§ "+mae_cred->(strtran(codop+"/"+str(nrocred)," ",""))
   ?
   ? marg,"  Cliente: "+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   ? marg,"Documento: "+str(mae_cred->codsolic)
   ? marg,"Domicilio: "+mae_cli->domicilio
   ? marg,"   Barrio: "+barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   ? marg,"Localidad: "+mae_cli->localidad+"  Cod.Postal: "+str(mae_cli->codpost,5)
   ?
   ? marg,"  Credito: "+mae_cred->(strtran(codop+"/"+str(nrocred)," ",""))
   ?
   ? marg,nExpande("                     Orden de Compra por $ "+Alltrim(Str(mae_cred->capital,10,2))+".-")
   setnegrita(.t.)
   ?
   ? marg,"   Sr. Cliente: por la presente le comunicamos que  tendr  24 hs. para"
   ? marg,"anular la presente orden de compra; caso contrario entenderemos que da"
   ? marg,"por conformada la presente operacion de cr‚dito.-"
   ?
   ? marg,"   Importante: este comprobante es el medio de pago al  comercio;  por"
   ? marg,"consiguiente, la entrega del mismo da por conformada la  operaci¢n  de"
   ? marg,"cr‚dito y recepci¢n del producto.-"
   ?
   ? marg,"   FACIL S.A.: no se responsabiliza de la calidad, garantia  y  satis-"
   ? marg,"facci¢n del producto comprado. Act£a unicamente como agente de  finan-"
   ? marg,"ciaci¢n.-"
   ?
   ?
   ?
   ? marg,"    -------------------     ----------------    ----------------------"
   ? marg,"      Por FACIL S.A.          Firma Cliente        Aclaraci¢n y DNI"
   ?
For xp:= 1 to xcp
   ? marg,"----------------------------------------------------------------------"
   ? marg,"                                           Orden de Pago N§ "+mae_cred->(alltrim(str(nropago)))
   ? marg,"Comercio: ("+alltrim(str(mae_cred->COMERCIO))+") "+comercio->nombre,"Fecha de Pago",fpago
   ?
   if mae_cred->codop=="02 "
      GetNumLet(mae_cred->capital/2,2,49,43,75,'*',@r1,@r2,@r3,'la suma de $'+alltrim(str(mae_cred->capital/2,10,2))+' Pesos ')
      ? marg,"Recibi de FACIL S.A. "+r1
      ? marg,r2+" en concepto de liquidaci¢n"
      ? marg,"de Cuota N§ "+str(xp,1)+"/2 Cr‚dito N§ "+mae_cred->(strtran(codop+"/"+str(nrocred)," ",""))+" Cliente: "+mae_cli->nombre
   else
      GetNumLet(mae_cred->capital,2,49,43,75,'*',@r1,@r2,@r3,'la suma de $'+alltrim(str(mae_cred->capital,10,2))+' Pesos ')
      ? marg,"Recibi de FACIL S.A. "+r1
      ? marg,r2+" en concepto de liquidaci¢n"
      ? marg,"de Cr‚dito N§ "+mae_cred->(strtran(codop+"/"+str(nrocred)," ",""))+" Cliente: "+mae_cli->nombre
   endif
   ?
   ?
   ?
   ?
   ? marg,"    -------------------     ----------------    ----------------------"
   ? marg,"      Por FACIL S.A.         Firma Comercio       Aclaraci¢n y Cargo"
   if mae_cred->codop=="02 "
      fpago+= 30
   endif
endfor
setnegrita(.f.)
eject
do case
case mae_cred->codop=="00 "
   fpago:= myDate()+2
case mae_cred->codop=="01 "
   if mae_cred->comercio==110 //ama
      fpago:= myDate()+15
   else
      fpago:= myDate()+30
   endif
case mae_cred->codop=="02 "
   fpago:= myDate()+30
endcase
For xp:= 1 to xcp
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nComprime(direcc+" - "+telef)
   ?
   setnegrita(.t.)
   ? marg,"                                     C¢rdoba, "+StrFec
   setnegrita(.f.)
   ?
   ? Space(48),nNegrita("LIQUIDACION:   "+AllTrim(Str(mae_cred->nroPago)))
   ? Space(48),nNegrita("FECHA DE PAGO: "+DtoC(fpago))
   ?
   ? nNegrita("+---------------------------------------------------------------------------+")
   ? nNegrita("|"+PadR("ADHERENTE N§:      "+Str(Comercio->Comercio)         ,75)+"|")
   ? nNegrita("|"+PadR("RAZON SOCIAL:      "+Comercio->Nombre                ,75)+"|")
   ? nNegrita("|"+PadR("RESPONSABLE:       "+Comercio->Responsab             ,75)+"|")
   ? nNegrita("|"+PadR("DOMICILIO:         "+Comercio->Domicilio             ,75)+"|")
   ? nNegrita("|"+PadR("C.U.I.T.:          "+Comercio->Cuit                  ,75)+"|")
   ? nNegrita("|"+PadR("CARACTER IVA:      "+CondicionIva[Comercio->CondIva] ,75)+"|")
   ? nNegrita("+---------------------------------------------------------------------------|")
   ? nNegrita("| LIQUIDACION VENTAS Y FACTURACION SERVICIOS                                |")
   ? nNegrita("+---------------------------------------------------------------------------|")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("| CREDITO         NOMBRE                                |  IMPORTE VENTA    |")
   ? nNegrita("+-------------------------------------------------------+-------------------|")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
   if mae_cred->codop=="02 "
      ? nNegrita("|"+padr("Cuota N§"+str(xp,1),55)+"|                   |")
      xcrlin:= padr(mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))+": ")+mae_cli->nombre,55)+"|"+str(mae_cred->capital/2,10,2)
   else
      xcrlin:= padr(mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))+": ")+mae_cli->nombre,55)+"|"+str(mae_cred->capital,10,2)
   endif
   ? nNegrita("|"+xcrlin+"         |")
   while prow()<50
      ? nNegrita("|                                                       |                   |")
   enddo
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("+---------------------------------------------------------------------------+")
   if mae_cred->codop=="02 "
   ? nNegrita("|AUTORIZADO POR:                                                |"+Str(mae_cred->capital/2,11,2)+"|")
   else
   ? nNegrita("|AUTORIZADO POR:                                                |"+Str(mae_cred->capital,11,2)+"|")
   endif
   ? nNegrita("+---------------------------------------------------------------------------+")
   eject
   if mae_cred->codop=="02 "
      fpago+= 30
   endif
endfor
EndPrint()
Return


Procedure CartaCreCom()
local xfact
xFact:= left(mae_Cred->factura,1)+"-"+strzero(val(substr(mae_Cred->factura,2,1)),4)+"-"+strzero(val(substr(mae_Cred->factura,4)),8)
startprint(pCreditos,1)
setlpi(4)
setcourier(.t.,8)
setnegrita(.t.)
?
?
?
?
?
? "                      C¢rdoba, "+StrFec
?
mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
? "     Sr/a:",mae_cli->nombre
?
? "     Estimado cliente:"
?
? "                      Remitimos adjunto factura de credito"
? "     n§ "+xFact+" por compra de  producto(s)  en  el"
? "     comercio",alltrim(comercio->nombre)
?
? "                      Su credito ("+mae_cred->(codop+"-"+strzero(nrocred,6))+") debe ser pa-"
? "     gado en nuestras oficinas sito en la Av. Olmos 20 S.S"
? "     en "+strzero(mae_cred->cuotas,2)+" cuotas iguales y consecutivas de $"+alltrim(str(mae_cred->impcuota,10,2))+".-"
? "     venciendo la primera el dia "+dtoc(FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1)+"."
?
? "                      Sin otro particular."
?
? "                      Saludamosle muy atte."
setnegrita(.f.)
setlpi()
setcourier(.f.)
eject
EndPrint()
Return

Procedure PrintMutuo(cod,numcre,aDetaDeb,xRetEfe,solopagare)
local xtotal:= 0
local xcuota:= 0
local r1:= ""
local r2:= ""
local r3:= ""
local c1:= ""
local c2:= ""
local c3:= ""
local d1:= ""
local d2:= ""
local d3:= ""
local xvto1:= ctod("")
local xvtou:= ctod("")
local xdocu:= 0
local strFec:= ""
local aTasas:= {}
local _tna:= 0
local _cft:= 0
local _tea:= 0
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}

if mae_cred->(cmpreturn(cod+str(numcre,10),,3,.f.))

    mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))

    xvto1:= FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1

    aTasas:= CalcTasasCred()
    _tna:= aTasas[3]
    _cft:= aTasas[4]
    _tea:= aTasas[5]

    StartPrn(.f.,1)

    StrFec := ALLTRIM(Str(Day(mae_cred->fecalta),2))+' DE '+UPPER(AllTrim(tMes(Month(mae_cred->fecalta))))+' DE '+Str(year(mae_cred->fecalta),4)+'.'
    //StrFec:= '___ DE ___________ DE _____.' //9/10/2018
    
    if !solopagare

	    ? nExpande("CONTRATO DE MUTUO: "+alltrim(cod)+"/"+alltrim(str(numcre))+"     CORDOBA, "+strfec)
	    ? nNegrita("MUTUANTE: FACIL SOCIEDAD ANONIMA - CUIT 30-69429167-4")
	    ? nNegrita("          Avda Olmos 20 SS local A y B - Ciudad de C¢rdoba - Rep£blica Argentina")
	    ? nNegrita("DATOS MUTUARIO:")
	    ? "APELLIDO Y NOMBRE:",nNegrita(alltrim(mae_cli->nombre))+" "
	    If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
			?? nNegrita(alltrim(aTD[mae_cli->tipodoc])+" ")
	    else
	        ?? nNegrita("DNI ")
	    endif
	    ?? nNegrita(alltrim(str(mae_cred->codsolic)))
	    ?? " F.NAC.:",nNegrita(dtoc(mae_cli->fecnac))
	    ? "EMAIL:",nNegrita(alltrim(mae_cli->email))
	    ? "DOMICILIO:",nNegrita(alltrim(mae_cli->domicilio))
	    ?? " BARRIO:",nNegrita(alltrim(barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))))
	    ? "LOCALIDAD:",nNegrita(alltrim(mae_cli->localidad))+" ("+nNegrita(str(mae_cli->codpost,5))+")"
	    ? "TELEFONO: "+nNegrita(mae_cli->telefono)
	    if mae_cli->celular>0 
			?? " CELULAR: "+nNegrita("+"+alltrim(str(if(mae_cli->pais==0,54,mae_cli->pais)))+str(mae_cli->celular))
	    endif
	    ?
	
	    xtotal:= mae_cred->capital
	    GetNumLet(xtotal,2,108,117,117,'-',@r1,@r2,@r3,'la suma de $'+alltrim(str(xtotal,15,2))+' Pesos ')
	
	    xcuota:= mae_cred->impcuota
	    GetNumLet(xcuota,2,80,117,117,'-',@c1,@c2,@c3,'$'+alltrim(str(xcuota,15,2))+' Pesos ')
	
	    SetLPI(8)
	    SetCourier(.t.,16)
	    ? '  Entre Facil S.A. cuit 30-69429167-4 con domicilio en la calle Avda Olmos 20 SS local A y B de la Ciudad de Cordoba en'
	    ? '  adelante denominado '+nNegrita('"el mutuante"')+' y el Sr/a '+nNegrita(padr(alltrim(mae_cli->nombre),43,'-'))+' en  adelante '+nNegrita('"el mutuario"')+' se'
	    ? '  celebra el presente contrato de mutuo de acuerdo a las siguientes clausulas: '+nNegrita('PRIMERA:')+' el  mutuante  hace  entrega  al'
	    ? '  mutuario '+nNegrita(padr(alltrim(r1),108,"-"))
	    ? '  en dinero en efectivo, y este lo recibe de conformidad, sirviendo este instrumento como  formal  recibo  de  pago,  y'
	    if aDetaDeb==nil
			? '  manifiesta que el mismo sera destinado a:'
			? '                                            ___________________________________________________________________________'
			? ''
			? '  _____________________________________________________________________________________________________________________'
	    else
			? '  manifiesta que el mismo sera destinado a el pago de los siguientes servicios: '
			For d:= 1 to len(aDetaDeb)
		    	pc:= pcol()
			    _serv:= alltrim(upper(aDetaDeb[d,1]))+" $"+alltrim(str(aDetaDeb[d,2]))
			    if d<len(aDetaDeb)
					_serv+= ","
			    endif
			    if pc+len(_serv)<=119
					?? nNegrita(_serv)+" "
			    else
					? '  '+nNegrita(_serv)+" "
			    endif
			endfor
			pc:= pcol()
			?? replicate("-",119-pc)
			if xRetEfe<>0
			    ? '  y retira en efectivo para uso personal $'+alltrim(str(xRetEfe,12,2))+".-"
			endif
	    endif
	    ? ''
	    ? '  '+nNegrita('SEGUNDA:')+' el mutuario se obliga a devolver al mutuante el importe recibido mas sus intereses e impuestos en '+str(mae_cred->cuotas,3)+' cuotas'
	    ? '  iguales, mensuales y consecutivas de '+nNegrita(padr(alltrim(c1),80,"-"))
	    if VtoDia1() //vencimiento dia 1 (creditos desde FECHA_VTO_DIA1, ver consulta.prg)
		? '  cada una de ellas venciendo la primera el d¡a '+dtoc(xvto1)+' y las restantes el d¡a 1 (uno) de cada mes subsiguiente.'
		? '  No se cobrar n intereses punitorios por los pagos efectuados hasta el d¡a 10 (diez) del mes de vencimiento'
		? '  inclusive o, si ‚ste fuera inh bil, hasta el d¡a h bil inmediato anterior. Se'
	    else
		? '  cada una de ellas venciendo la primera el dia '+dtoc(xvto1)+' y las restantes el mismo dia de cada  mes  subsiguiente,  si'
		? '  alguna fecha de vencimiento fuera un d¡a no h bil, la misma se trasladar  al primer d¡a h bil inmediato anterior. Se'
	    endif
	    ? '  pacta un inter‚s compensatorio a una Tasa Nominal Anual (TNA) del '+alltrim(str(_tna,9,2))+'% y una Tasa Efectiva Anual (TEA) del'
	    ? '  '+alltrim(str(_tea,9,2))+'% (ambas sin incluir impuestos nacionales, provinciales ni municipales), generando un Costo Financiero Total'
	    ? '  Anual (CFTA) con impuestos del '+alltrim(str(_cft,9,2))+'%, los que se amortizar n mediante el sistema directo en forma proporcional de'
	    ? '  capital e intereses. '+nNegrita('TERCERA:')+' los pagos deber n ser realizados en Avda. Olmos 20 SS local A y B de la ciudad de'
	    ? '  C¢rdoba, en horario comercial o en el domicilio que se indique en el futuro. '+nNegrita('CUARTA:')+' la falta de pago de una sola'
	    ? '  cuota pactada en tiempo y forma genera la mora de pleno derecho, caducando todos los plazos conferidos para el pago'
	    ? '  de las cuotas restantes, sin necesidad de interpelaci¢n judicial o extrajudicial alguna, debiendo devolver'
	    ? '  la totalidad del saldo adeudado como si se tratare de deuda vencida, devengando en tal supuesto la tasa'
	    ? '  compensatoria m s una punitoria del 50% (cincuenta por ciento) adicional de la tasa de inter‚s compensatorio'
	    ? '  detallada en la cl usula segunda sobre lo adeudado. Las partes acuerdan, en los t‚rminos del art¡culo 770 del'
	    ? '  C¢digo Civil y Comercial de la Naci¢n, que ambos intereses ser n capitalizables cada seis meses. '+nNegrita('QUINTA:')+' los'
	    ? '  pagos parciales o a cuenta que haga el mutuario no implican en ning£n caso quita, espera ni novaci¢n, y se'
	    ? '  aplicar n primero a gastos, honorarios profesionales, y en forma proporcional a intereses y capital (m‚todo directo).'
	    ? '  Se firman dos ejemplares de un solo tenor y a un solo efecto, en la Ciudad de C¢rdoba a '+str(day(mae_cred->fecalta),3)+' d¡as del mes de '+alltrim(tMes(mae_cred->fecalta))
	    ? '  de '+str(year(mae_cred->fecalta),4)+'.-'
	    ?
	    ?
	    ?
	    ? '          Mutuario: Firma: ___________________                Mutuante: Firma: ___________________'
	    ? 
	    ? '          Aclaracion: ________________________                Aclaracion: ________________________'
	    ? 
	    ? '          DNI: ______________________'
	    ? '======================================================================================================================'
	    ?

	endif

    xtotal:= mae_cred->capital

    xdocu:= round(mae_cred->(impcuota*cuotas),2)
    GetNumLet(xdocu,2,33,76,76,'-',@d1,@d2,@d3,'pesos ')


    SetCourier(.f.,10)
    SetLPI()
    ? nNegrita('                                                      ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿')
    ? nNegrita('  CORDOBA, '+padr(strfec,24)     +'    N§: '+padr(alltrim(cod)+"/"+alltrim(str(numcre)),10)+' ³'+padc('$ '+alltrim(str(xdocu,15,2))+".-",15)+'³')
    ? nNegrita('                                                      ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ')                                            
    ? '  '+nExpande('PAGAR SIN PROTESTO')
    ? 
    ? '  El d¡a ___ de ___________ de _____ pagar‚ sin protesto a la firma FACIL S.A.'
    ? '  CUIT 30-69429167-4 o a su orden la suma de '+padr(alltrim(d1),76-43,'-')
    if !empty(strtran(d2,"-",""))
	? '  '+padr(alltrim(d2),76,'-')
    endif
    if !empty(strtran(d3,"-",""))
		? '  '+padr(alltrim(d3),76,'-')
    endif
    ? '  por igual valor recibido en efectivo a mi entera satisfacci¢n,  pagadero  en'
    ? '  la ciudad de C¢rdoba, Avda.Olmos 20 SS Local A y B (Galer¡a de las Americas)'
    ? '  Rep£blica Argentina.'
    ?
    SetLPI(8)
    SetCourier(.t.,15)
    setitalico(.t.)
    ? '  El librador declara que este pagar‚ es librado en el marco de un pr‚stamo de consumo por un capital de $'+padr(alltrim(str(xtotal,10,2)),10,"-")
    ? '  con m s un inter‚s compensatorio equivalente a una Tasa Nominal Anual (TNA) del '+alltrim(str(_tna,9,2))+'% y una Tasa Efectiva'
    ? '  Anual (TEA) del '+alltrim(str(_tea,9,2))+'% (ambas sin impuestos), a pagar en '+str(mae_cred->cuotas,2)+' cuotas mensuales y consecutivas de $'+padr(alltrim(str(mae_cred->impcuota,10,2)),10,'-')
    ? '  cada una de ellas, venciendo la primera el d¡a '+dtoc(xvto1)+' y las restantes en igual d¡a de los meses subsiguientes,'
    ? '  con un Costo Financiero Total Anual (CFTA) con impuestos del '+alltrim(str(_cft,9,2))+'%, siendo el sistema de amortizaci¢n pactado'
    ? '  el m‚todo directo proporcional de capital e intereses, debidamente informado conforme el Art. 36 de la Ley 24.240.'
    setitalico(.f.) 
    ? 
    ?
    ? '          Librador: Firma: ___________________                Garante: Firma: ____________________'
    ? 
    ? '          Aclaraci¢n: ________________________                Aclaraci¢n: ________________________'
    ? 
    ? '          DNI: _______________________________                DNI: _______________________________'
    ?
    ? '          Domicilio: _________________________                Domicilio: _________________________'
    SetCourier(.f.,10)
    SetLPI()
    eject
    EndPrn(1,.f.,,,,pCreditos,,cod+str(numcre,10),,"MPTRAY")

endif
Return

Procedure Print_LiqCE(cod,numcre,aDetaDeb,xRetEfe)
local xvto1:= ctod("")
local xvtou:= ctod("")
local strFec:= ""
local aTasas:= {}
local _tna:= 0
local _cft:= 0
local _tea:= 0
local xtotal:= 0
local r1:= ""
local r2:= ""
local r3:= ""
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}
if mae_cred->(cmpreturn(cod+str(numcre,10),,3,.f.))
   xvende:= getvendedor()

   mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))

   xvto1:= FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1

   aTasas:= CalcTasasCred()
   _tna:= aTasas[3]
   _cft:= aTasas[4]
   _tea:= aTasas[5]


   For _c := 1 to 2
      StartPrn(.f.,1)

      StrFec := ALLTRIM(Str(Day(mae_cred->fecalta),2))+' DE '+UPPER(AllTrim(tMes(Month(mae_cred->fecalta))))+' DE '+Str(year(mae_cred->fecalta),4)+'.'

      ? nExpande("LIQUIDACION "+mae_cred->factura+"     CORDOBA, "+strfec)
      ?
      ? nExpande("REF: CONTRATO DE MUTUO: "+alltrim(cod)+"/"+alltrim(str(numcre)))
      ?
      ? nNegrita("MUTUANTE: FACIL SOCIEDAD ANONIMA - CUIT 30-69429167-4")
      ? nNegrita("          Av.Olmos 20 SS local A y B - Ciudad de C¢rdoba - Rep£blica Argentina")
      ? nNegrita("DATOS MUTUARIO:")
      ? "APELLIDO Y NOMBRE:",nNegrita(alltrim(mae_cli->nombre)),"DOCUMENTO: "
      If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
         ?? nNegrita(alltrim(aTD[mae_cli->tipodoc])+" ")
      else
         ?? nNegrita("DNI ")
      endif
      ?? nNegrita(alltrim(str(mae_cred->codsolic)))
      ?
      xtotal:= mae_cred->capital
      GetNumLet(xtotal,2,45,78,78,'-',@r1,@r2,@r3,'$'+alltrim(str(xtotal,15,2))+' Pesos ')

      ? "Recibi de FACIL S.A. la suma de "+r1
      if !empty(strtran(r2,"-",""))
         ? '  '+padr(r2,78,'-')
      endif
      if !empty(strtran(r3,"-",""))
         ? '  '+padr(r3,78,'-')
      endif
      ? "Detallado en Mutuo "+nNegrita(alltrim(cod)+"/"+alltrim(str(numcre)))+" en sistema de amortizacion detallado."
      ? "Manifiesto que en caso de incurrir en la falta de pago de  una  o  mas  cuotas"
      ? "autorizo a FACIL S.A. a remitir mis datos al Registro de Deudores  Morosos  de"
      ? "SEVEN S.R.L. sito en Av Colon 119 - 2§ Piso Oficina 1 - Cordoba.-"
      ?
      if aDetaDeb<>nil
         ? 'Manifiesto que el mismo sera destinado a el pago de los siguientes servicios:'
         For d:= 1 to len(aDetaDeb)
            pc:= pcol()
            _serv:= alltrim(upper(aDetaDeb[d,1]))+" $"+alltrim(str(aDetaDeb[d,2]))
            if d<len(aDetaDeb)
               _serv+= ","
            endif
            if pc+len(_serv)<=78
               ?? nNegrita(_serv)+" "
            else
               ? nNegrita(_serv)+" "
            endif
         end for
         pc:= pcol()
         ?? replicate("-",78-pc)
         if xRetEfe<>0
            ? 'y retiro en efectivo para uso personal $'+alltrim(str(xRetEfe,12,2))+".-"
         endif
      endif
      ?
      ? nExpande("Sistema de Amortizacion:")
      ?
      ? "  Capital: "+nNegrita("$"+alltrim(str(mae_cred->capital,15,2)))+" Interes: "+nNegrita("$"+alltrim(str(mae_cred->((impcuota*cuotas)-capital),15,2)))+" Sellados: "+nNegrita("$"+alltrim(str(mae_cred->sellado,15,2)))
      ? "  Cuotas: "+nNegrita(str(mae_cred->cuotas,2))+".- Monto Cuota: "+nNegrita(alltrim(str(mae_cred->impcuota,10,2)))+".- 1er Vencimiento: "+nNegrita(dtoc(FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1))+".-"
      ? "  TNA (s/imp.): "+nNegrita(alltrim(str(_tna,9,2))+"%")+" .- TEA (s/imp.): "+nNegrita(alltrim(str(_tea,9,2))+"%")+" .- CFTA (c/imp.): "+nNegrita(alltrim(str(_cft,9,2))+"%")
      ?
      setcomp(.t.)
      do case
      case mae_cred->coddev==1
         ? "  Se imputa a Capital 1 y 2§ Cuota. Se imputa Saldo Capital e Interes Cuota 3 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      case mae_cred->coddev==2
         ? "  Se imputa a Capital 1, 2 y 3§ Cuota. Se imputa Saldo Capital e Interes Cuota 4 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      case mae_cred->coddev==3
         ? "  Se imputa a Capital 1, 2, 3 y 4§ Cuota. Se imputa Saldo Capital e Interes Cuota 5 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      case mae_cred->coddev==4
         ? "  Se imputa a Capital 1, 2, 3, 4, 5, 6 y 7§ Cuota. Se imputa Saldo Capital e Interes Cuota 8 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      otherwise
         ? "  Se imputa a Capital e interes en forma proporcional en todas las cuotas"
      endcase
      setcomp(.f.)
      ?
      ?
      ?
      ?
      ? "                              _______________________________"
      ? "                                     FIRMA Y ACLARACION"
      ?
      if _c==1
         if mae_cred->debitos<>0
            ? "   TOTAL DEBITOS",mae_cred->debitos
            ? "   TOTAL RETIRO:",mae_cred->(retefe+sellado)
         endif
         ?
      /////
         ? "-------------------------------------------------------------------------------------------------------------------------------------------------"
         if mae_cred->cargos>0
            ? "Otros Cargos: ",mae_cred->cargos
         endif
         lgca:= .f.
         if Mae_Cred->Descontar>0.001 
            //ver si hay algun recibo con gca
            auxirec:= alltrim(mae_cred->recibos)
            while .t.
               pcoma:= at(",",auxirec)
               if pcoma==0
                  auxirec1:= padr(auxirec,14)
                  //ver si auxirec1 es recibo de descuento
                  if rec_fac->(cmpreturn(dtos(mae_cred->fecalta)+auxirec1,,1,.f.))
                     if rec_fac->gca>0
                        lgca:= .t.
                     endif
                  endif
                  exit
               else
                  auxirec1:= padr(left(auxirec,pcoma-1),14)
                  auxirec:= substr(auxirec,pcoma+2)
                  //ver si auxirec1 es recibo de descuento 
                  if rec_fac->(cmpreturn(dtos(mae_cred->fecalta)+auxirec1,,1,.f.))
                     if rec_fac->gca>0
                        lgca:= .t.
                        exit
                     endif
                  endif
               endif   	 
            enddo
         endif   
         if !lgca
            if Mae_Cred->PPagado<>0
               if Mae_Cred->PPagado>0
                  ? "     Pagado con PESOS: "+AllTrim(Str(Mae_Cred->(ppagado-montotr),12,2))+".-"
               else
                  ? "     Cobrar PESOS: "+AllTrim(Str(-Mae_Cred->ppagado,12,2))+".-"
               endif
            endif
            if Mae_Cred->DPagado<>0
               if Mae_Cred->DPagado>0
                  ? "     Pagado con DOLARES: "+AllTrim(Str(Mae_Cred->Dpagado,10,2))+".-"
               else
                  ? "     Cobrar DOLARES: "+AllTrim(Str(-Mae_Cred->Dpagado,10,2))+".-"
               endif
            endif
            if Mae_Cred->BPagado<>0
               if Mae_Cred->BPagado>0
                  ? "     Pagado con BONOS: "+AllTrim(Str(Mae_Cred->Bpagado,10,2))+".-"
               else
                  ? "     Cobrar BONOS: "+AllTrim(Str(-Mae_Cred->Bpagado,10,2))+".-"
               endif
            endif
         endif
         if mae_cred->montotr>0
            _banco:= ''
            if mae_cred->transf=="R"
               _banco:= 'Banco Roela'
            endif
            if mae_cred->transf=="M"
               _banco:= 'Banco Macro'
            endif
            ? nNegrita("     Pagado con Transferencia Bancaria: "+AllTrim(Str(Mae_Cred->montotr,12,2))+".- "+_banco)
            ? nNegrita("     Cuenta Bancaria: "+mae_cred->cta_banc+" CBU: "+mae_cred->cbu)
            ? nNegrita("     Alias: "+mae_cred->alias)
         endif
            if Mae_Cred->Descontar>0.001
            ? nNegrita("     Importes descontados en recibo(s) n§ "+left(mae_cred->recibos,32))
            if !empty(alltrim(substr(mae_cred->recibos,33)))
               ? nNegrita("     "+alltrim(substr(mae_cred->recibos,33)))
            endif
         endif
         /////
         //verificacion de datos
         ? "-------------------------------------------------------------------------------------------------------------------------------------------------"
         ? "    ",nNegrita("OBSERVACIONES:")
         ? "    ","CARGADO POR:",nNegrita(alltrim(n_Whoami(Mae_Cred->USERID)))
         if !empty(mae_cred->queautor)
            if substr(mae_cred->queautor,1,1)=="X"
               ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID1))+" Autoriza Confirmacion de Datos del Solicitante")
            endif
            if substr(mae_cred->queautor,3,1)=="X"
               ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID2))+" Autoriza Seven del Solicitante")
            endif
            if substr(mae_cred->queautor,5,1)=="X"
               ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID3))+" Autoriza 30% Salario Inferior a la Cuota")
            endif
         endif
         ? "    ",nNegrita("BIENES PERSONALES:")
         anexodp->(dbSetOrder(1))
         anexodp->(dbSeek(str(mae_cred->codsolic),.f.))
         while anexodp->(!Eof() .and. anexodp->dni==mae_cred->codsolic)
            if anexodp->tipobien=="V"
               ? "     PROPIEDAD UBICADA EN:",anexodp->ubicacion
            else
               ? "     VEHICULO DOMINIO:",alltrim(anexodp->DOMINIO),"MARCA:",alltrim(anexodp->MARCA),"MODELO:",alltrim(anexodp->MODELO),"AÑO",anexodp->ANO
            endif
            anexodp->(dbSkip())
         enddo
         ? "    ","Creditos Anteriores:"
         //ver creditos anteriores
         cantcr:= 0
         fcantcr:= 0
         
         cr:= mae_cred->(recno())
         rdni:= mae_Cred->codsolic
         mae_cred->(dbSetOrder(1))
         mae_Cred->(dbSeek(mae_Cred->codsolic,.f.))
         while mae_cred->(!Eof() .and. mae_cred->codsolic==rdni)
            if mae_cred->(recno())<cr
               xxprin:= .f.
               xxcre:= mae_Cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
               do case
               case mae_cred->propio=="N"
                  xxcre+=":CR"
               case mae_cred->propio=="F"
                  xxcre+=":FA"
               case mae_cred->propio=="S"
                  if mae_cred->cuotadeu>0
                     xxcre+=":SIN CANC."
                     xxprin:= .t.
                  endif
               case mae_cred->propio==" "
                  if mae_cred->cuotadeu>0
                     xxcre+=":SIN CANC."
                     xxprin:= .t.
                  endif
               endcase
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  xxprin:= .t.
                  if str(caj_Cred->abogado,1)$"045"
                     xxcre+=":EJ"
                  else
                     xxcre+=":JU"
                  endif
               else
            if mae_cred->propio$"S "
                     cantcr++
            else 
                     fcantcr++
            endif  
               endif
               if xxprin
                  if pcol()+len(xxcre)>100
                     ? "     "
                  endif
                  ?? nComprime(xxcre+" ")
               endif
            endif
            mae_cred->(dbSkip())
         Enddo
         if cantcr>0
            if pcol()+len("Creditos Cartera Activa: "+str(cantcr,3))>100
               ? "     "
            endif
            ?? nComprime("Creditos Cartera Activa: "+str(cantcr,3))
         endif
         if fcantcr>0
            if pcol()+len("Creditos FM: "+str(fcantcr,3))>100
               ? "     "
            endif
            ?? nComprime("Creditos FM: "+str(fcantcr,3))
         endif
         gcantcr:= 0
         fgcantcr:= 0
         mae_cred->(dbSetOrder(2))
         mae_Cred->(dbSeek(rdni,.f.))
         while mae_cred->(!Eof() .and. mae_cred->codgara==rdni)
            if mae_cred->(recno())<cr
               xxprin:= .f.
               xxcre:= mae_Cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
               do case
               case mae_cred->propio=="N"
                  xxcre+=":CR"
               case mae_cred->propio=="F"
                  xxcre+=":FA"
               case mae_cred->propio=="S"
                  if mae_cred->cuotadeu>0
                     xxcre+=":SIN CANC."
                     xxprin:= .t.
                  endif
               case mae_cred->propio==" "
                  if mae_cred->cuotadeu>0
                     xxcre+=":SIN CANC."
                     xxprin:= .t.
                  endif
               endcase
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  xxprin:= .t.
                  if str(caj_Cred->abogado,1)$"045"
                     xxcre+=":EJ"
                  else
                     xxcre+=":JU"
                  endif
               else
            if mae_cred->propio$"S "
                     gcantcr++
            else 
                     fgcantcr++
            endif  
               endif
               if xxprin
                  if pcol()+len(xxcre)>100
                     ? "     "
                  endif
                  ?? nComprime(xxcre+" ")
               endif
            endif
            mae_cred->(dbSkip())
         Enddo
         if gcantcr>0
            if pcol()+len("Garante Cartera Activa: "+str(gcantcr,3))>100
               ? "     "
            endif
            ?? nComprime("Garante Cartera Activa: "+str(gcantcr,3))
         endif
         if fgcantcr>0
            if pcol()+len("Garante FM: "+str(fgcantcr,3))>100
               ? "     "
            endif
            ?? nComprime("Garante FM: "+str(fgcantcr,3))
         endif

         mae_cred->(dbSetOrder(1))
         mae_cred->(dbgoto(cr))

         //fin ver creditos
         //ver tarjeta
         if tarjetas->(cmpreturn(mae_cred->codsolic,,1,.f.))
            __titu:= tarjetas->titular
            //if tarjetas->titular==tarjetas->dni
               //ver tarjeta de credito
               if en_ajt(tarjetas->titular,,tarjetas->ntarj)
                  if T_en_Abo()
                     ? "      TARJETA EN ABOGADO"
                  else
                     ? "      TARJETA EN EXTRAJUDICIAL"
                  endif
                  if !Empty(caj_tarj->Cancela)
                     ?? " Canc. "+dtoc(caj_tarj->Cancela)
                  endif
                  if !Empty(caj_tarj->Fec1)
                     ?? " Ex.J. "+dtoc(caj_tarj->Fec1)
                  endif
                  if !Empty(caj_tarj->Fec3)
                     ?? " Inc. "+dtoc(caj_tarj->Fec3)
                  endif
                  if !Empty(caj_tarj->Fec2)
                     ?? " Jud. "+dtoc(caj_tarj->Fec2)
                  endif
               else
                  ? "      TARJETA N§ "+Tarjetas->ntarj
                  //ver si pago la ultima liquidacion echa antes del dia de liquidacion del credito
                  liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
                  liquida->(ordSetFocus(2))
                  liquida->(dbSkip(-1))
                  while liquida->(!bof() .and. titular==tarjetas->titular)
                     if liquida->feccierre<mae_Cred->fecAlta
                        exit
                     endif
                     liquida->(dbSkip(-1))
                  enddo
                  liquida->(ordSetFocus(1))
                  if liquida->Titular==tarjetas->titular .and. liquida->feccierre<mae_Cred->fecAlta
                     /////////////
                     dano:= liquida->ano
                     dmes:= liquida->mes
                     if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
                        ? "Error Archivo de cierres de Tarjeta"
                     endif
                     dCierreAct:= cierres->fecCierre
                     cierres->(dbSkip(-1))
                     if !cierres->(bof())
                        dCierreAnt:= cierres->fecCierre
                        dVencAnt:= cierres->fecVenc
                        cierres->(dbSkip())
                     else
                        dCierreAnt:= ctod('')
                        dVencAnt:= ctod('')
                     endif
                     xAjuste:= 0
                     xDAjuste:= 0
                     xUltPago:= dCierreAnt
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
                     While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=mae_Cred->fecAlta)
                           do case
                           Case cta_tarj->codint==2 .or. cta_tarj->codint==10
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
                     xDias:= 0
                     if Round(xSaldo,2)>0 .and. mae_Cred->fecAlta>dVencAnt
                        xdias:= mae_Cred->fecAlta-xUltPago
                        xInteres+= Round(xSaldo*(dTasa*xdias),2)
                     endif
                     if Round(xDSaldo,2)>0 .and. mae_Cred->fecAlta>dVencAnt
                        xdias:= mae_Cred->fecAlta-xUltPago
                        xDInteres+= Round(xDSaldo*(dTasa*xdias),2)
                     endif
                     dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
                     dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xDInteres+xDOtrosGastos-xDDescuAcu+xDAjuste,2)

                     if dSaldoAlDia>0 .or. dDSaldoAlDia>0
                        ?? "  CON SALDO"
                     endif
                     ////////////////////
                  else
                     ?? " SIN LIQUIDACIONES"
                  endif
               //endif
            endif
         endif

         //ver tarjeta BLUE CARD
         if btarjeta->(cmpreturn(mae_cred->codsolic,,1,.f.))
            if btarjeta->titular==btarjeta->dni
               //ver tarjeta de credito
               if en_ajt_blue(btarjeta->titular,,btarjeta->ntarj)
                  if str(bcaj_tar->abogado)$"045"
                     ? "      TARJETA BLUE CARD EN EXTRAJUDICIAL"
                  else
                     ? "      TARJETA BLUE CARD EN ABOGADO"
                  endif
                  if !Empty(bcaj_tar->Cancela)
                     ?? " Canc. "+dtoc(bcaj_tar->Cancela)
                  endif
                  if !Empty(bcaj_tar->Fec1)
                     ?? " Ex.J. "+dtoc(bcaj_tar->Fec1)
                  endif
                  if !Empty(bcaj_tar->Fec3)
                     ?? " Inc. "+dtoc(bcaj_tar->Fec3)
                  endif
                  if !Empty(bcaj_tar->Fec2)
                     ?? " Jud. "+dtoc(bcaj_tar->Fec2)
                  endif
               else
                  ? "      TARJETA BLUE CARD N§ "+bTarjeta->ntarj
               endif
            endif
         endif

         ?

         SetLPI(12)
         SetComp(.t.)
         infocome->(dbSetOrder(1))
         if infocome->(dbSeek(mae_Cred->codsolic,.f.))
            ? "     INFORMES DE INFOCOME:"
            while infocome->(!Eof() .and. dni==mae_Cred->codsolic)
               if infocome->codop==mae_cred->codop .and. infocome->nrocred==mae_Cred->nrocred
                  ? "    ","PEDIDO: "+dtoc(infocome->fecha)+" x "+n_whoami(infocome->peduserid)
                  if infocome->status=="V"
                     ?? "  SIN VERIFICAR"
                  else
                     if infocome->DATOSOK=="S"
                        ?? "  ACEPTADO"
                     else
                        ?? "  RECHAZADO"
                     endif
                     if infocome->IMPRESO=="S"
                        ?? "  PAPELERIA IMPRESA"
                     else
                        ?? "  PAPELERIA SIN IMPRIMIR"
                     endif
                     ?? " x "+n_whoami(infocome->userid)
                  endif
                  if !empty(infocome->observ)
                     ? "    ","OBS: "+infocome->observ
                  endif
               endif
               infocome->(dbSkip())
            enddo
         endif

         ? "    ","PEDIDO DE INFORME: "+n_whoami(xvende[1])

         confdat->(dbSetOrder(1))
         confdat->(dbSeek(mae_Cred->codsolic,.f.))
         while confdat->(!Eof() .and. dni==mae_Cred->codsolic)
            if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_Cred->nrocred
               //opciones "1 de domicilio y trabajo"
               //        ,"2 de domicilio"
               //        ,"3 de trabajo"
               //        ,"4 a GESER"
               //        ,"5 YA PEDIDO a GESER"
               do case
               case confdat->opcion==1
                  ? "     ----------------------------------"
                  if empty(confdat->userid)
                     ? "     SIN CONF. DOMICILIO"
                  else
                     if confdat->datosok=="S"
                        ? "     DOMICILIO OK"
                     else
                        ? "     ERROR EN DOMICILIO"
                     endif
                     ? "    ",confdat->domicilio
                     ? "    ",confdat->barrio
                     ? "    ",confdat->localidad
                     ? "    ",confdat->telefono
                     if !empty(confdat->obs1)
                        ? "    ",confdat->obs1
                     endif
                     if !empty(confdat->obs2)
                        ? "    ",confdat->obs2
                     endif
                     if !empty(confdat->obs3)
                        ? "    ",confdat->obs3
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserID))
                  ? "     ----------------------------------"
                  if empty(confdat->useridemp)
                     ? "     SIN CONF. TRABAJO"
                  else
                     if confdat->datosokemp=="S"
                        ? "     TRABAJO OK"
                     else
                        ? "     ERROR EN TRABAJO"
                     endif
                     ? "    ",confdat->empresa
                     ? "    ",confdat->domiemp
                     ? "    ",confdat->barrioemp
                     ? "    ",confdat->locaemp
                     ? "    ",confdat->teleemp
                     if !empty(confdat->obs1emp)
                        ? "    ",confdat->obs1emp
                     endif
                     if !empty(confdat->obs2emp)
                        ? "    ",confdat->obs2emp
                     endif
                     if !empty(confdat->obs3emp)
                        ? "    ",confdat->obs3emp
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
               case confdat->opcion==2
                  ? "     ----------------------------------"
                  if empty(confdat->userid)
                     ? "     SIN CONF. DOMICILIO"
                  else
                     if confdat->datosok=="S"
                        ? "     DOMICILIO OK"
                     else
                        ? "     ERROR EN DOMICILIO"
                     endif
                     ? "    ",confdat->domicilio
                     ? "    ",confdat->barrio
                     ? "    ",confdat->localidad
                     ? "    ",confdat->telefono
                     if !empty(confdat->obs1)
                        ? "    ",confdat->obs1
                     endif
                     if !empty(confdat->obs2)
                        ? "    ",confdat->obs2
                     endif
                     if !empty(confdat->obs3)
                        ? "    ",confdat->obs3
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserID))
               case confdat->opcion==3
                  ? "     ----------------------------------"
                  if empty(confdat->useridemp)
                     ? "     SIN CONF. TRABAJO"
                  else
                     if confdat->datosokemp=="S"
                        ? "     TRABAJO OK"
                     else
                        ? "     ERROR EN TRABAJO"
                     endif
                     ? "    ",confdat->empresa
                     ? "    ",confdat->domiemp
                     ? "    ",confdat->barrioemp
                     ? "    ",confdat->locaemp
                     ? "    ",confdat->teleemp
                     if !empty(confdat->obs1emp)
                        ? "    ",confdat->obs1emp
                     endif
                     if !empty(confdat->obs2emp)
                        ? "    ",confdat->obs2emp
                     endif
                     if !empty(confdat->obs3emp)
                        ? "    ",confdat->obs3emp
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
               case confdat->opcion==4
                  ? "     ----------------------------------"
                  ? "     PEDIDO A GESER NO REALIZADO (TRAB. Y DOMICILIO)"
                  rta:= .f.
               case confdat->opcion==5
                  ? "     ----------------------------------"
                  ? "     PEDIDO A GESER NO REALIZADO (DOMICILIO)"
                  rta:= .f.
               case confdat->opcion==6
                  ? "     ----------------------------------"
                  ? "     PEDIDO A GESER NO REALIZADO (TRABAJO)"
                  rta:= .f.
               case confdat->opcion==7
                  ? "     ----------------------------------"
                  if empty(confdat->userid)
                     ? "     SIN CONF. DOMICILIO (G)"
                  else
                     if confdat->datosok=="S"
                        ? "     DOMICILIO OK (G)"
                     else
                        ? "     ERROR EN DOMICILIO (G)"
                     endif
                     ? "    ",confdat->domicilio
                     ? "    ",confdat->barrio
                     ? "    ",confdat->localidad
                     ? "    ",confdat->telefono
                     if !empty(confdat->obs1)
                        ? "    ",confdat->obs1
                     endif
                     if !empty(confdat->obs2)
                        ? "    ",confdat->obs2
                     endif
                     if !empty(confdat->obs3)
                        ? "    ",confdat->obs3
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserID))
                  ? "     ----------------------------------"
                  if empty(confdat->useridemp)
                     ? "     SIN CONF. TRABAJO (G)"
                  else
                     if confdat->datosokemp=="S"
                        ? "     TRABAJO OK (G)"
                     else
                        ? "     ERROR EN TRABAJO (G)"
                     endif
                     ? "    ",confdat->empresa
                     ? "    ",confdat->domiemp
                     ? "    ",confdat->barrioemp
                     ? "    ",confdat->locaemp
                     ? "    ",confdat->teleemp
                     if !empty(confdat->obs1emp)
                        ? "    ",confdat->obs1emp
                     endif
                     if !empty(confdat->obs2emp)
                        ? "    ",confdat->obs2emp
                     endif
                     if !empty(confdat->obs3emp)
                        ? "    ",confdat->obs3emp
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
               case confdat->opcion==8
                  ? "     ----------------------------------"
                  if empty(confdat->userid)
                     ? "     SIN CONF. DOMICILIO (G)"
                  else
                     if confdat->datosok=="S"
                        ? "     DOMICILIO OK (G)"
                     else
                        ? "     ERROR EN DOMICILIO (G)"
                     endif
                     ? "    ",confdat->domicilio
                     ? "    ",confdat->barrio
                     ? "    ",confdat->localidad
                     ? "    ",confdat->telefono
                     if !empty(confdat->obs1)
                        ? "    ",confdat->obs1
                     endif
                     if !empty(confdat->obs2)
                        ? "    ",confdat->obs2
                     endif
                     if !empty(confdat->obs3)
                        ? "    ",confdat->obs3
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserID))
               case confdat->opcion==9
                  ? "     ----------------------------------"
                  if empty(confdat->useridemp)
                     ? "     SIN CONF. TRABAJO (G)"
                  else
                     if confdat->datosokemp=="S"
                        ? "     TRABAJO OK (G)"
                     else
                        ? "     ERROR EN TRABAJO (G)"
                     endif
                     ? "    ",confdat->empresa
                     ? "    ",confdat->domiemp
                     ? "    ",confdat->barrioemp
                     ? "    ",confdat->locaemp
                     ? "    ",confdat->teleemp
                     if !empty(confdat->obs1emp)
                        ? "    ",confdat->obs1emp
                     endif
                     if !empty(confdat->obs2emp)
                        ? "    ",confdat->obs2emp
                     endif
                     if !empty(confdat->obs3emp)
                        ? "    ",confdat->obs3emp
                     endif
                  endif
                  ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
               endcase
            endif
            confdat->(dbSkip())
         enddo
         //fotos
         fotos->(dbsetorder(2))
         fotos->(dbseek(str(mae_cred->codsolic),.f.))
         parimpar:= .t.
         while fotos->(!eof() .and. dni==mae_cred->codsolic)
            if parimpar
               ? "     "
            endif
            parimpar:= !parimpar
            ?? fotos->fecha,fotos->tipo,fotos->foto,""
            fotos->(dbskip())
         enddo
         ur:= 0
         maximo->(dbsetorder(1))
         if maximo->(dbseek(mae_Cred->codsolic,.f.)) 
            while maximo->(!eof() .and. dni==mae_cred->codsolic)
               if (mae_cred->fecalta>=maximo->fecha .and. mae_cred->fecalta<=maximo->vto)
                  ur:= maximo->(recno())
               endif	    
               maximo->(dbskip())
            enddo
            if ur>0
               maximo->(dbgoto(ur))
               ? "      ****** MAXIMO AUTORIZADO POR "+n_whoami(maximo->userid)+" $"+alltrim(str(maximo->maximo,10,2))+" "+dtoc(maximo->fecha)+" "+alltrim(maximo->obs)
            endif
         endif      
         setlpi()
      endif
      /////
      eject
      EndPrn(1,.f.,,,,pCreditos,,cod+str(numcre,10),,"MPTRAY")
   end for

    if mae_cred->debitos<>0
      StartPrn(.f.,1)
      ? nExpande("REF: CONTRATO DE MUTUO: "+alltrim(cod)+"/"+alltrim(str(numcre))),mydate()
      ? 
      ? "PARA PAGO DE IMPUESTOS Y SERVICIOS"
      ?
      ? "APELLIDO Y NOMBRE:",nNegrita(alltrim(mae_cli->nombre)),"DOCUMENTO: "
      If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
         ?? nNegrita(alltrim(aTD[mae_cli->tipodoc])+" ")
      else
            ?? nNegrita("DNI ")
      endif
      ?? nNegrita(alltrim(str(mae_cred->codsolic)))
      ?
      ? "DETALLE DE IMPUESTOS Y SERVICIOS"
      ?
      For d:= 1 to len(aDetaDeb)
         _serv:= padr("   "+alltrim(upper(aDetaDeb[d,1])),40)+" $"+str(aDetaDeb[d,2],12,2)
         ? nNegrita(_serv),"_____________"
      endfor
      ?
      ? "                                  TOTAL:"+str(mae_cred->debitos,12,2)
      eject
      EndPrn(1,.f.,,,,pCreditos,,cod+str(numcre,10),,"MPTRAY")
    endif
endif
Return


Procedure Print_Sol(cod,numcre,lpdf)
local aTasas:= {}
local _tna:= 0
local _cft:= 0
local _tea:= 0
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}
local nsol:= ""
local ngar:= ""
local cr:= 0
local aEstCiv:= {;
"Soltero    ",;
"Casado     ",;
"Divorciado ",;
"Separado   ",;
"Viudo      ",;
"Concubinato";
}


ifnil(@lpdf,.f.)

if mae_cred->(cmpreturn(cod+str(numcre,10),,3,.f.))
   aTasas:= CalcTasasCred()
   _tna:= aTasas[3]
   _cft:= aTasas[4]
   _tea:= aTasas[5]
   xvende:= getvendedor()

   if __rpv
      StartPrn(.f.,2)
   else
      StartPrn(.f.,1)
   endif
   ? nExpande(Empresa)
   ? nNegrita(Direcc),nExpande("    MANIFESTACION DE DATOS PERSONALES")
   if !__rpv
      ?
   endif
   ? nNegrita("Fecha de Entrada:"+dtoc(mae_Cred->fecAlta))+"                      "+nExpande("Credito:"+alltrim(cod)+"/"+alltrim(str(numcre,10)))+if(mae_cred->seguro>0,"  (CON SEGURO)","")
   ? "--------------------------------------------------------------------------------"
   ? nExpande("     SOLICITANTE/DEUDOR")
   xrow:= prow()+1
   @ xRow,5 Say "Documento:"
   mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
   If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
      @ xrow,16 Say nNegrita(aTD[mae_cli->tipodoc])
   else
      @ xrow,16 Say nNegrita("DNI ")
   endif
   @ xrow,20 Say nNegrita(str(mae_cred->codsolic))
   ?? "                             ÄÙ   ÀÄÄÄÄÄÄÙ   ÀÄ"
   xrow++
   @ xrow,5 Say "Apellido y Nombre(s): "+nNegrita(alltrim(mae_cli->nombre))
   nsol:= mae_cli->nombre
   xrow++
   @ xrow,5 Say "Fec.Nac.: "+nNegrita(dtoc(mae_cli->fecnac))+" Est.Civil: "
   if mae_cli->estciv>=1 .and. mae_cli->estciv<=6
      ?? nNegrita(aEstCiv[mae_cli->estciv])
   else
      ?? space(11)
   endif
   ?? "           Ä¿   ÚÄÄÄÄÄÄ¿   ÚÄ"
   xrow++
   @ xrow,5 Say "Domicilio: "+nNegrita(mae_cli->domicilio)
   ?? "  ³   ³      ³   ³"
   xrow++
   @ xrow,5 Say "Barrio: "+str(mae_cli->barrio)+"-"+nNegrita(barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.)))
   ?? "               ³   ³      ³   ³"
   xrow++
   @ xrow,5 Say "Localidad: "+nNegrita(mae_cli->localidad)+" C.P.: "+nNegrita(str(mae_cli->codpost,5))
   ?? "         ÄÙ   ÀÄÄÄÄÄÄÙ   ÀÄ"
   xrow++
   @ xrow,5 Say "Telefono: "+nNegrita(mae_cli->telefono)
   if mae_cli->celular>0 
	?? "Cel: +"+alltrim(str(if(mae_cli->pais==0,54,mae_cli->pais)))+str(mae_cli->celular)
   endif
   xrow++
   @ xrow,5 Say "EMail: "+nNegrita(mae_cli->email)
   ?? "     Ä¿   ÚÄÄÄÄÄÄ¿   ÚÄ"
   xrow+=2
   @ xrow,5 Say "Empleo/Profesion/Comercio            |2do. Empleo/Profesion/Comercio"
   
    esautonomo1:= .f.
    esautonomo2:= .f.
   if mae_cred->empre2>0
      empresas->(cmpReturn(mae_cred->empre2,,1,.f.))
      _e2nombre:= empresas->nombre
      _e2domicilio:= empresas->domicilio
      _e2barrio:= empresas->barrio
      _e2localidad:= empresas->localidad
      _e2codpost:= empresas->codpost
      _e2telefono:= empresas->telefono
	esautonomo2:= empresas->rubro==5
   else
      _e2nombre:= space(30)
      _e2domicilio:= space(25)
      _e2barrio:= 0
      _e2localidad:= space(20)
      _e2codpost:= 0
      _e2telefono:= space(15)
   endif
   
   empresas->(cmpReturn(mae_cred->emprecod,,1,.f.))
   _e1nombre:= empresas->nombre
   _e1domicilio:= empresas->domicilio
   _e1barrio:= empresas->barrio
   _e1localidad:= empresas->localidad
   _e1codpost:= empresas->codpost
   _e1telefono:= empresas->telefono
    esautonomo1:= empresas->rubro==5

    if esautonomo1 .or. esautonomo2
	if autonomo->(dbseek(mae_cred->codsolic,.f.,.t.))
	    _a1 := PadR("Categoria Autonomo: "+nNegrita(autonomo->categoria),37)
	    _a2 := nNegrita("P1:"+autonomo->(substr(dtoc(fecha1),4)+" "+str(monto1,12,2)+" "+lugar1))
	    _a3 := nNegrita("P2:"+autonomo->(substr(dtoc(fecha2),4)+" "+str(monto2,12,2)+" "+lugar2))
	    _a4 := nNegrita("P3:"+autonomo->(substr(dtoc(fecha3),4)+" "+str(monto3,12,2)+" "+lugar3))
	else
	    _a1 := PadR("Error en registros de autonomos",37)
	    _a2 := space(37)
	    _a3 := space(37)
	    _a4 := space(37)
	endif
	if esautonomo1 .and. esautonomo2
	    //los dos autonomos
	    //mostrar solo 1
	    xrow++
	    @ xrow,5 Say nNegrita(_e1nombre)+"       |"
	    //mostrar los ultimos pagos de autonomos 
	    xrow++
	    @ xrow,5 Say _a1+"|"
	    xrow++
	    @ xrow,5 Say _a2+"|"
	    xrow++
	    @ xrow,5 Say _a3+"|"
	    xrow++
	    @ xrow,5 Say _a4+"|"
	else
	    //mostrar autonomo y empresa
	    if esautonomo1
		//autonomo y empresa 2
		xrow++
		@ xrow,5 Say nNegrita(_e2nombre)+"       |"+nNegrita(_e1nombre)
		xrow++
		@ xrow,5 Say "Domicilio: "+nNegrita(_e2domicilio)+" |"+_a1
		xrow++
		@ xrow,5 Say "Barrio:"+str(_e2barrio,4)+"-"+nNegrita(BARRIOS(_e2barrio))+"|"+_a2
		xrow++
		@ xrow,5 Say "Loc: "+nNegrita(_e2localidad)+" CP:"+nNegrita(str(_e2codpost,5))+"   |"+_a3
		xrow++
		@ xrow,5 Say "Telefono: "+nNegrita(_e2telefono)+" ID:"+str(mae_cred->empre2,8)+"|"+_a4
	    else
		//autonomo y empresa 1
		xrow++
		@ xrow,5 Say nNegrita(_e1nombre)+"       |"+nNegrita(_e2nombre)
		xrow++
		@ xrow,5 Say "Domicilio: "+nNegrita(_e1domicilio)+" |"+_a1
		xrow++
		@ xrow,5 Say "Barrio:"+str(_e1barrio,4)+"-"+nNegrita(BARRIOS(_e1barrio))+"|"+_a2
		xrow++
		@ xrow,5 Say "Loc: "+nNegrita(_e1localidad)+" CP:"+nNegrita(str(_e1codpost,5))+"   |"+_a3
		xrow++
		@ xrow,5 Say "Telefono: "+nNegrita(_e1telefono)+" ID:"+str(mae_cred->emprecod,8)+"|"+_a4
	    endif
	endif
    else
	xrow++
	@ xrow,5 Say nNegrita(_e1nombre)+"       |"+nNegrita(_e2nombre)
	xrow++
	@ xrow,5 Say "Domicilio: "+nNegrita(_e1domicilio)+" |"+nNegrita(_e2domicilio)
	xrow++
	@ xrow,5 Say "Barrio:"+str(_e1barrio,4)+"-"+nNegrita(BARRIOS(_e1barrio))+"|"+str(_e2barrio,4)+"-"+nNegrita(BARRIOS(_e2barrio))
	xrow++
	@ xrow,5 Say "Loc: "+nNegrita(_e1localidad)+" CP:"+nNegrita(str(_e1codpost,5))+"   |"+nNegrita(_e2localidad)+" CP:"+nNegrita(str(_e2codpost,5))
	xrow++
	@ xrow,5 Say "Telefono: "+nNegrita(_e1telefono)+" ID:"+str(mae_cred->emprecod,8)+"|"+nNegrita(_e2telefono)+" ID:"+str(max(mae_cred->empre2,0),6)
    endif

    xrow++
    //ver salario
    @ xrow,5 Say "Legajo: "+nNegrita(str(mae_cred->legajo))+" Fec.Ing.: "+nNegrita(dtoc(mae_cred->FecIng))+"|"+nNegrita(str(mae_cred->slegajo))+" Fec.Ing.: "+nNegrita(dtoc(mae_cred->sFecIng))
    xrow++
    @ xrow,5 Say "Seccion: "+nNegrita(mae_cred->Seccion)+"             |"+nNegrita(mae_cred->sSeccion)
    xrow++
    @ xrow,5 Say "Cargo: "+nNegrita(mae_cred->cargo)+"               |"+nNegrita(mae_cred->sCargo)
    xrow++
    @ xrow,5 Say "Tur.:"+nNegrita(mae_cred->Turno)+" CUIL:"+nNegrita(left(mae_cred->NJub,11))+"|"+nNegrita(mae_cred->sTurno)
    xrow++
    @ xrow,5 Say "Ingr.: "+nNegrita(str(mae_cred->sueldo,10,2))+" Vto.Cont.: "+dtoc(getVencCont(mae_cred->codsolic))+"|"+nNegrita(str(mae_cred->ssueldo,10,2))
    xrow++
   @ xrow,5 Say "Cargado por:"
   ?? nComprime(alltrim(n_Whoami(Mae_Cred->UserID)))
   ? "    ",nNegrita("BIENES PERSONALES:")
   anexodp->(dbSetOrder(1))
   anexodp->(dbSeek(str(mae_cred->codsolic),.f.))
   while anexodp->(!Eof() .and. anexodp->dni==mae_cred->codsolic)
      if anexodp->tipobien=="V"
         ? "     PROPIEDAD UBICADA EN:",anexodp->ubicacion
      else
         ? "     VEHICULO DOMINIO:",alltrim(anexodp->DOMINIO),"MARCA:",alltrim(anexodp->MARCA),"MODELO:",alltrim(anexodp->MODELO),"AÑO",anexodp->ANO
      endif
      anexodp->(dbSkip())
   enddo
   ? "    ",nNegrita("OBSERVACIONES:")
   if !empty(mae_cred->queautor)
      if substr(mae_cred->queautor,1,1)=="X"
         ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID1))+" Autoriza Confirmacion de Datos del Solicitante")
      endif
      if substr(mae_cred->queautor,3,1)=="X"
         ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID2))+" Autoriza Seven del Solicitante")
      endif
      if substr(mae_cred->queautor,5,1)=="X"
         ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID3))+" Autoriza 30% Salario Inferior a la Cuota")
      endif
   endif
   ? "    ","Creditos Anteriores:"
   //ver creditos anteriores
   cantcr:= 0
   fcantcr:= 0
   
   cr:= mae_cred->(recno())
   rdni:= mae_Cred->codsolic
   mae_cred->(dbSetOrder(1))
   mae_Cred->(dbSeek(mae_Cred->codsolic,.f.))
   while mae_cred->(!Eof() .and. mae_cred->codsolic==rdni)
      if mae_cred->(recno())<cr
         xxprin:= .f.
         xxcre:= mae_Cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
         do case
         case mae_cred->propio=="N"
            xxcre+=":CR"
         case mae_cred->propio=="F"
            xxcre+=":FA"
         case mae_cred->propio=="S"
            if mae_cred->cuotadeu>0
               xxcre+=":SIN CANC."
               xxprin:= .t.
            endif
         case mae_cred->propio==" "
            if mae_cred->cuotadeu>0
               xxcre+=":SIN CANC."
               xxprin:= .t.
            endif
         endcase
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            xxprin:= .t.
            if str(caj_Cred->abogado,1)$"045"
               xxcre+=":EJ"
            else
               xxcre+=":JU"
            endif
         else
	    if mae_cred->propio$"S "
               cantcr++
	    else 
               fcantcr++
	    endif  
         endif
         if xxprin
            if pcol()+len(xxcre)>100
               ? "     "
            endif
            ?? nComprime(xxcre+" ")
         endif
      endif
      mae_cred->(dbSkip())
   Enddo
   if cantcr>0
      if pcol()+len("Creditos Cartera Activa: "+str(cantcr,3))>100
         ? "     "
      endif
      ?? nComprime("Creditos Cartera Activa: "+str(cantcr,3))
   endif
   if fcantcr>0
      if pcol()+len("Creditos FM: "+str(fcantcr,3))>100
         ? "     "
      endif
      ?? nComprime("Creditos FM: "+str(fcantcr,3))
   endif
   gcantcr:= 0
   fgcantcr:= 0
   mae_cred->(dbSetOrder(2))
   mae_Cred->(dbSeek(rdni,.f.))
   while mae_cred->(!Eof() .and. mae_cred->codgara==rdni)
      if mae_cred->(recno())<cr
         xxprin:= .f.
         xxcre:= mae_Cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
         do case
         case mae_cred->propio=="N"
            xxcre+=":CR"
         case mae_cred->propio=="F"
            xxcre+=":FA"
         case mae_cred->propio=="S"
            if mae_cred->cuotadeu>0
               xxcre+=":SIN CANC."
               xxprin:= .t.
            endif
         case mae_cred->propio==" "
            if mae_cred->cuotadeu>0
               xxcre+=":SIN CANC."
               xxprin:= .t.
            endif
         endcase
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            xxprin:= .t.
            if str(caj_Cred->abogado,1)$"045"
               xxcre+=":EJ"
            else
               xxcre+=":JU"
            endif
         else
	    if mae_cred->propio$"S "
               gcantcr++
	    else 
               fgcantcr++
	    endif  
         endif
         if xxprin
            if pcol()+len(xxcre)>100
               ? "     "
            endif
            ?? nComprime(xxcre+" ")
         endif
      endif
      mae_cred->(dbSkip())
   Enddo
   if gcantcr>0
      if pcol()+len("Garante Cartera Activa: "+str(gcantcr,3))>100
         ? "     "
      endif
      ?? nComprime("Garante Cartera Activa: "+str(gcantcr,3))
   endif
   if fgcantcr>0
      if pcol()+len("Garante FM: "+str(fgcantcr,3))>100
         ? "     "
      endif
      ?? nComprime("Garante FM: "+str(fgcantcr,3))
   endif

   mae_cred->(dbSetOrder(1))
   mae_cred->(dbgoto(cr))
   //fin ver creditos
   //ver tarjeta
   if tarjetas->(cmpreturn(mae_cred->codsolic,,1,.f.))
      __titu:= tarjetas->titular
      //if tarjetas->titular==tarjetas->dni
         //ver tarjeta de credito
         if en_ajt(tarjetas->titular,,tarjetas->ntarj)
            if T_en_Abo()
               ? "      TARJETA EN ABOGADO"
            else
               ? "      TARJETA EN EXTRAJUDICIAL"
            endif
            if !Empty(caj_tarj->Cancela)
               ?? " Canc. "+dtoc(caj_tarj->Cancela)
            endif
            if !Empty(caj_tarj->Fec1)
               ?? " Ex.J. "+dtoc(caj_tarj->Fec1)
            endif
            if !Empty(caj_tarj->Fec3)
               ?? " Inc. "+dtoc(caj_tarj->Fec3)
            endif
            if !Empty(caj_tarj->Fec2)
               ?? " Jud. "+dtoc(caj_tarj->Fec2)
            endif
         else
            ? "      TARJETA N§ "+Tarjetas->ntarj
            //ver si pago la ultima liquidacion echa antes del dia de liquidacion del credito
            liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
            liquida->(ordSetFocus(2))
            liquida->(dbSkip(-1))
            while liquida->(!bof() .and. titular==tarjetas->titular)
               if liquida->feccierre<mae_Cred->fecAlta
                  exit
               endif
               liquida->(dbSkip(-1))
            enddo
            liquida->(ordSetFocus(1))
            if liquida->Titular==tarjetas->titular .and. liquida->feccierre<mae_Cred->fecAlta
               /////////////
               dano:= liquida->ano
               dmes:= liquida->mes
               if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
                  ? "Error Archivo de cierres de Tarjeta"
               endif
               dCierreAct:= cierres->fecCierre
               cierres->(dbSkip(-1))
               if !cierres->(bof())
                  dCierreAnt:= cierres->fecCierre
                  dVencAnt:= cierres->fecVenc
                  cierres->(dbSkip())
               else
                  dCierreAnt:= ctod('')
                  dVencAnt:= ctod('')
               endif
               xAjuste:= 0
               xDAjuste:= 0
               xUltPago:= dCierreAnt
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
               While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=mae_Cred->fecAlta)
                      do case
                      Case cta_tarj->codint==2 .or. cta_tarj->codint==10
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
               xDias:= 0
               if Round(xSaldo,2)>0 .and. mae_Cred->fecAlta>dVencAnt
                  xdias:= mae_Cred->fecAlta-xUltPago
                  xInteres+= Round(xSaldo*(dTasa*xdias),2)
               endif
               if Round(xDSaldo,2)>0 .and. mae_Cred->fecAlta>dVencAnt
                  xdias:= mae_Cred->fecAlta-xUltPago
                  xDInteres+= Round(xDSaldo*(dTasa*xdias),2)
               endif
               dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
               dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xDInteres+xDOtrosGastos-xDDescuAcu+xDAjuste,2)

               if dSaldoAlDia>0 .or. dDSaldoAlDia>0
                  ?? "  CON SALDO"
               endif
               ////////////////////
            else
               ?? " SIN LIQUIDACIONES"
            endif
         //endif
      endif
   endif

   //ver tarjeta BLUE CARD
   if btarjeta->(cmpreturn(mae_cred->codsolic,,1,.f.))
      if btarjeta->titular==btarjeta->dni
         //ver tarjeta de credito
         if en_ajt_blue(btarjeta->titular,,btarjeta->ntarj)
            if str(bcaj_tar->abogado)$"045"
               ? "      TARJETA BLUE CARD EN EXTRAJUDICIAL"
            else
               ? "      TARJETA BLUE CARD EN ABOGADO"
            endif
            if !Empty(bcaj_tar->Cancela)
               ?? " Canc. "+dtoc(bcaj_tar->Cancela)
            endif
            if !Empty(bcaj_tar->Fec1)
               ?? " Ex.J. "+dtoc(bcaj_tar->Fec1)
            endif
            if !Empty(bcaj_tar->Fec3)
               ?? " Inc. "+dtoc(bcaj_tar->Fec3)
            endif
            if !Empty(bcaj_tar->Fec2)
               ?? " Jud. "+dtoc(bcaj_tar->Fec2)
            endif
         else
            ? "      TARJETA BLUE CARD N§ "+bTarjeta->ntarj
         endif
      endif
   endif
   //verificacion de datos
   ?
   SetLPI(12)
   SetComp(.t.)
   infocome->(dbSetOrder(1))
   if infocome->(dbSeek(mae_Cred->codsolic,.f.))
      ? "     INFORMES DE INFOCOME:"
      while infocome->(!Eof() .and. dni==mae_Cred->codsolic)
         if infocome->codop==mae_cred->codop .and. infocome->nrocred==mae_Cred->nrocred
            ? "    ","PEDIDO: "+dtoc(infocome->fecha)+" x "+n_whoami(infocome->peduserid)
            if infocome->status=="V"
               ?? "  SIN VERIFICAR"
            else
               if infocome->DATOSOK=="S"
                  ?? "  ACEPTADO"
               else
                  ?? "  RECHAZADO"
               endif
               if infocome->IMPRESO=="S"
                  ?? "  PAPELERIA IMPRESA"
               else
                  ?? "  PAPELERIA SIN IMPRIMIR"
               endif
               ?? " x "+n_whoami(infocome->userid)
            endif
            if !empty(infocome->observ)
               ? "    ","OBS: "+infocome->observ
            endif
         endif
         infocome->(dbSkip())
      enddo
   endif
   //xvende:= getvendedor()
   ? "    ","PEDIDO DE INFORME: "+n_whoami(xvende[1])

   confdat->(dbSetOrder(1))
   confdat->(dbSeek(mae_Cred->codsolic,.f.))
   while confdat->(!Eof() .and. dni==mae_Cred->codsolic)
      if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_Cred->nrocred
         //opciones "1 de domicilio y trabajo"
         //        ,"2 de domicilio"
         //        ,"3 de trabajo"
         //        ,"4 a GESER"
         //        ,"5 YA PEDIDO a GESER"
         do case
         case confdat->opcion==1
            ? "     ----------------------------------"
            if empty(confdat->userid)
               ? "     SIN CONF. DOMICILIO"
            else
               if confdat->datosok=="S"
                  ? "     DOMICILIO OK"
               else
                  ? "     ERROR EN DOMICILIO"
               endif
               ? "    ",confdat->domicilio
               ? "    ",confdat->barrio
               ? "    ",confdat->localidad
               ? "    ",confdat->telefono
               if !empty(confdat->obs1)
                  ? "    ",confdat->obs1
               endif
               if !empty(confdat->obs2)
                  ? "    ",confdat->obs2
               endif
               if !empty(confdat->obs3)
                  ? "    ",confdat->obs3
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserID))
            ? "     ----------------------------------"
            if empty(confdat->useridemp)
               ? "     SIN CONF. TRABAJO"
            else
               if confdat->datosokemp=="S"
                  ? "     TRABAJO OK"
               else
                  ? "     ERROR EN TRABAJO"
               endif
               ? "    ",confdat->empresa
               ? "    ",confdat->domiemp
               ? "    ",confdat->barrioemp
               ? "    ",confdat->locaemp
               ? "    ",confdat->teleemp
               if !empty(confdat->obs1emp)
                  ? "    ",confdat->obs1emp
               endif
               if !empty(confdat->obs2emp)
                  ? "    ",confdat->obs2emp
               endif
               if !empty(confdat->obs3emp)
                  ? "    ",confdat->obs3emp
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
         case confdat->opcion==2
            ? "     ----------------------------------"
            if empty(confdat->userid)
               ? "     SIN CONF. DOMICILIO"
            else
               if confdat->datosok=="S"
                  ? "     DOMICILIO OK"
               else
                  ? "     ERROR EN DOMICILIO"
               endif
               ? "    ",confdat->domicilio
               ? "    ",confdat->barrio
               ? "    ",confdat->localidad
               ? "    ",confdat->telefono
               if !empty(confdat->obs1)
                  ? "    ",confdat->obs1
               endif
               if !empty(confdat->obs2)
                  ? "    ",confdat->obs2
               endif
               if !empty(confdat->obs3)
                  ? "    ",confdat->obs3
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserID))
         case confdat->opcion==3
            ? "     ----------------------------------"
            if empty(confdat->useridemp)
               ? "     SIN CONF. TRABAJO"
            else
               if confdat->datosokemp=="S"
                  ? "     TRABAJO OK"
               else
                  ? "     ERROR EN TRABAJO"
               endif
               ? "    ",confdat->empresa
               ? "    ",confdat->domiemp
               ? "    ",confdat->barrioemp
               ? "    ",confdat->locaemp
               ? "    ",confdat->teleemp
               if !empty(confdat->obs1emp)
                  ? "    ",confdat->obs1emp
               endif
               if !empty(confdat->obs2emp)
                  ? "    ",confdat->obs2emp
               endif
               if !empty(confdat->obs3emp)
                  ? "    ",confdat->obs3emp
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
         case confdat->opcion==4
            ? "     ----------------------------------"
            ? "     PEDIDO A GESER NO REALIZADO (TRAB. Y DOMICILIO)"
            rta:= .f.
         case confdat->opcion==5
            ? "     ----------------------------------"
            ? "     PEDIDO A GESER NO REALIZADO (DOMICILIO)"
            rta:= .f.
         case confdat->opcion==6
            ? "     ----------------------------------"
            ? "     PEDIDO A GESER NO REALIZADO (TRABAJO)"
            rta:= .f.
         case confdat->opcion==7
            ? "     ----------------------------------"
            if empty(confdat->userid)
               ? "     SIN CONF. DOMICILIO (G)"
            else
               if confdat->datosok=="S"
                  ? "     DOMICILIO OK (G)"
               else
                  ? "     ERROR EN DOMICILIO (G)"
               endif
               ? "    ",confdat->domicilio
               ? "    ",confdat->barrio
               ? "    ",confdat->localidad
               ? "    ",confdat->telefono
               if !empty(confdat->obs1)
                  ? "    ",confdat->obs1
               endif
               if !empty(confdat->obs2)
                  ? "    ",confdat->obs2
               endif
               if !empty(confdat->obs3)
                  ? "    ",confdat->obs3
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserID))
            ? "     ----------------------------------"
            if empty(confdat->useridemp)
               ? "     SIN CONF. TRABAJO (G)"
            else
               if confdat->datosokemp=="S"
                  ? "     TRABAJO OK (G)"
               else
                  ? "     ERROR EN TRABAJO (G)"
               endif
               ? "    ",confdat->empresa
               ? "    ",confdat->domiemp
               ? "    ",confdat->barrioemp
               ? "    ",confdat->locaemp
               ? "    ",confdat->teleemp
               if !empty(confdat->obs1emp)
                  ? "    ",confdat->obs1emp
               endif
               if !empty(confdat->obs2emp)
                  ? "    ",confdat->obs2emp
               endif
               if !empty(confdat->obs3emp)
                  ? "    ",confdat->obs3emp
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
         case confdat->opcion==8
            ? "     ----------------------------------"
            if empty(confdat->userid)
               ? "     SIN CONF. DOMICILIO (G)"
            else
               if confdat->datosok=="S"
                  ? "     DOMICILIO OK (G)"
               else
                  ? "     ERROR EN DOMICILIO (G)"
               endif
               ? "    ",confdat->domicilio
               ? "    ",confdat->barrio
               ? "    ",confdat->localidad
               ? "    ",confdat->telefono
               if !empty(confdat->obs1)
                  ? "    ",confdat->obs1
               endif
               if !empty(confdat->obs2)
                  ? "    ",confdat->obs2
               endif
               if !empty(confdat->obs3)
                  ? "    ",confdat->obs3
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserID))
         case confdat->opcion==9
            ? "     ----------------------------------"
            if empty(confdat->useridemp)
               ? "     SIN CONF. TRABAJO (G)"
            else
               if confdat->datosokemp=="S"
                  ? "     TRABAJO OK (G)"
               else
                  ? "     ERROR EN TRABAJO (G)"
               endif
               ? "    ",confdat->empresa
               ? "    ",confdat->domiemp
               ? "    ",confdat->barrioemp
               ? "    ",confdat->locaemp
               ? "    ",confdat->teleemp
               if !empty(confdat->obs1emp)
                  ? "    ",confdat->obs1emp
               endif
               if !empty(confdat->obs2emp)
                  ? "    ",confdat->obs2emp
               endif
               if !empty(confdat->obs3emp)
                  ? "    ",confdat->obs3emp
               endif
            endif
            ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
         endcase
      endif
      confdat->(dbSkip())
   enddo
   //fotos
   fotos->(dbsetorder(2))
   fotos->(dbseek(str(mae_cred->codsolic),.f.))
   parimpar:= .t.
   while fotos->(!eof() .and. dni==mae_cred->codsolic)
      if parimpar
         ? "     "
      endif
      parimpar:= !parimpar
      ?? fotos->fecha,fotos->tipo,fotos->foto,""
      fotos->(dbskip())
   enddo
   ur:= 0
   maximo->(dbsetorder(1))
   if maximo->(dbseek(mae_Cred->codsolic,.f.)) 
      while maximo->(!eof() .and. dni==mae_cred->codsolic)
         if (mae_cred->fecalta>=maximo->fecha .and. mae_cred->fecalta<=maximo->vto)
	         ur:= maximo->(recno())
         endif	    
	      maximo->(dbskip())
      enddo
      if ur>0
         maximo->(dbgoto(ur))
	      ? "      ****** MAXIMO AUTORIZADO POR "+n_whoami(maximo->userid)+" $"+alltrim(str(maximo->maximo,10,2))+" "+dtoc(maximo->fecha)+" "+alltrim(maximo->obs)
      endif
   endif      
   While Prow()<70
      ?
   enddo
   ? "-------------------------------------------------------------------------------------------------------------------------------------------------"
   SetComp(.t.)
   do case
   case mae_oper->moneda==1
      ? "        Recibi de "+empresa+" la suma de Pesos "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+".-"
   case mae_oper->moneda==2
      ? "        Recibi de "+empresa+" la suma de USD "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+".-"
   otherwise
      ? "        Recibi de "+empresa+" la suma de Pesos "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+".-"
   endcase
   ? "        Liquidacion de Credito N§"+nNegrita(alltrim(cod)+"/"+alltrim(str(numcre,10)))+".- Cuotas: "+nNegrita(str(mae_cred->cuotas,2))+".- Monto Cuota: "+nNegrita(alltrim(str(mae_cred->impcuota,10,2)))+".- 1er Vencimiento: "+nNegrita(dtoc(FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1))+".-"
   ? "        TNA (sin imp.): "+nNegrita(alltrim(str(_tna,9,2))+"%")+" .- TEA (sin imp.): "+nNegrita(alltrim(str(_tea,9,2))+"%")+" .- CFTA (con imp.): "+nNegrita(alltrim(str(_cft,9,2))+"%")+" .- Amort.: Metodo Directo.-"
   do case
   case mae_cred->coddev==1
      ? "        Sistema de Amortizaci¢n:"
      ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
      ? "        Se imputa a Capital 1 y 2ª Cuota. Se imputa Saldo Capital e Interes Cuota 3 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
   case mae_cred->coddev==2
      ? "        Sistema de Amortizaci¢n:"
      ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
      ? "        Se imputa a Capital 1, 2 y 3ª Cuota. Se imputa Saldo Capital e Interes Cuota 4 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
   case mae_cred->coddev==3
      ? "        Sistema de Amortizaci¢n:"
      ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
      ? "        Se imputa a Capital 1, 2, 3 y 4ª Cuota. Se imputa Saldo Capital e Interes Cuota 5 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
   case mae_cred->coddev==4
      ? "        Sistema de Amortizaci¢n:"
      ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
      ? "        Se imputa a Capital 1, 2, 3, 4, 5, 6 y 7ª Cuota. Se imputa Saldo Capital e Interes Cuota 8 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
      ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
   otherwise
      ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
      ?
      ?
   endcase
   SetComp(.f.)
   SetLPI()
   ? "    ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
   ? "    ³                              ³ Acepto vencimiento dia "+alltrim(str(DiaVtoDoc()))+" de cada mes."
   ? "    ³                              ³"
   ? "    ³                              ³"
   ? "    ÀÄ´SOLICITANTEÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
   ? nComprime("         "+nsol)
   Eject
   if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_Cred->codsolic
      ? nExpande(Empresa)
      ? nNegrita(Direcc),nExpande("    MANIFESTACION DE DATOS PERSONALES")
      if !__rpv
         ?
      endif
      ? nNegrita("Fecha de Entrada:"+dtoc(mae_Cred->fecAlta))+"                      "+nExpande("Credito:"+alltrim(cod)+"/"+alltrim(str(numcre,10)))
      ? "--------------------------------------------------------------------------------"
      mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
      ? nExpande("     GARANTE/CODEUDOR")
      xrow:= prow()+1
      @ xRow,5 Say "Documento:"
      mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
      If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
         @ xrow,16 Say nNegrita(aTD[mae_cli->tipodoc])
      else
         @ xrow,16 Say nNegrita("DNI ")
      endif
      @ xrow,20 Say nNegrita(str(mae_cred->codgara))
      ?? "                             ÄÙ   ÀÄÄÄÄÄÄÙ   ÀÄ"
      xrow++
      @ xrow,5 Say "Apellido y Nombre(s): "+nNegrita(alltrim(mae_cli->nombre))
      ngar:= mae_cli->nombre
      xrow++
      @ xrow,5 Say "Fec.Nac.: "+nNegrita(dtoc(mae_cli->fecnac))+" Est.Civil: "
      if mae_cli->estciv>=1 .and. mae_cli->estciv<=6
         ?? nNegrita(aEstCiv[mae_cli->estciv])
      else
         ?? space(11)
      endif
      ?? "           Ä¿   ÚÄÄÄÄÄÄ¿   ÚÄ"
      xrow++
      @ xrow,5 Say "Domicilio: "+nNegrita(mae_cli->domicilio)
      ?? "  ³   ³      ³   ³"
      xrow++
      @ xrow,5 Say "Barrio: "+str(mae_cli->barrio)+"-"+nNegrita(barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.)))
      ?? "               ³   ³      ³   ³"
      xrow++
      @ xrow,5 Say "Localidad: "+nNegrita(mae_cli->localidad)+" C.P.: "+nNegrita(str(mae_cli->codpost,5))
      ?? "         ÄÙ   ÀÄÄÄÄÄÄÙ   ÀÄ"
      xrow++
      @ xrow,5 Say "Telefono: "+nNegrita(mae_cli->telefono)
      if mae_cli->celular>0 
	 ?? "Cel: +"+alltrim(str(if(mae_cli->pais==0,54,mae_cli->pais)))+str(mae_cli->celular)
      endif
      xrow++
      @ xrow,5 Say "EMail: "+nNegrita(mae_cli->email)
      ?? "     Ä¿   ÚÄÄÄÄÄÄ¿   ÚÄ"
      xrow+=2
      @ xrow,5 Say "Empleo/Profesion/Comercio            |2do. Empleo/Profesion/Comercio"
   
      esautonomo1:= .f.
      esautonomo2:= .f.
      if mae_cred->empregar2>0
         empresas->(cmpReturn(mae_cred->empregar2,,1,.f.))
         _e2nombre:= empresas->nombre
         _e2domicilio:= empresas->domicilio
         _e2barrio:= empresas->barrio
         _e2localidad:= empresas->localidad
         _e2codpost:= empresas->codpost
         _e2telefono:= empresas->telefono
         esautonomo2:= empresas->rubro==5
      else
         _e2nombre:= space(30)
         _e2domicilio:= space(25)
         _e2barrio:= 0
         _e2localidad:= space(20)
         _e2codpost:= 0
         _e2telefono:= space(15)
      endif
   
      empresas->(cmpReturn(mae_cred->empregar,,1,.f.))
      _e1nombre:= empresas->nombre
      _e1domicilio:= empresas->domicilio
      _e1barrio:= empresas->barrio
      _e1localidad:= empresas->localidad
      _e1codpost:= empresas->codpost
      _e1telefono:= empresas->telefono
      esautonomo1:= empresas->rubro==5
   
      if esautonomo1 .or. esautonomo2
	if autonomos->(dbseek(mae_cred->codgara,.f.,.t.))
	    _a1 := PadR("Categoria Autonomo: "+nNegrita(autonomo->categoria),37)
	    _a2 := nNegrita("P1:"+autonomo->(substr(dtoc(fecha1),4)+" "+str(monto1,12,2)+" "+lugar1))
	    _a3 := nNegrita("P2:"+autonomo->(substr(dtoc(fecha2),4)+" "+str(monto2,12,2)+" "+lugar2))
	    _a4 := nNegrita("P3:"+autonomo->(substr(dtoc(fecha3),4)+" "+str(monto3,12,2)+" "+lugar3))
	else
	    _a1 := PadR("Error en registros de autonomos",37)
	    _a2 := space(37)
	    _a3 := space(37)
	    _a4 := space(37)
	endif
	if esautonomo1 .and. esautonomo2
	    //los dos autonomos
	    //mostrar solo 1
	    xrow++
	    @ xrow,5 Say nNegrita(_e1nombre)+"       |"
	    //mostrar los ultimos pagos de autonomos 
	    xrow++
	    @ xrow,5 Say _a1+"|"
	    xrow++
	    @ xrow,5 Say _a2+"|"
	    xrow++
	    @ xrow,5 Say _a3+"|"
	    xrow++
	    @ xrow,5 Say _a4+"|"
	else
	    //mostrar autonomo y empresa
	    if esautonomo1
		//autonomo y empresa 2
		xrow++
		@ xrow,5 Say nNegrita(_e2nombre)+"       |"+nNegrita(_e1nombre)
		xrow++
		@ xrow,5 Say "Domicilio: "+nNegrita(_e2domicilio)+" |"+_a1
		xrow++
		@ xrow,5 Say "Barrio:"+str(_e2barrio,4)+"-"+nNegrita(BARRIOS(_e2barrio))+"|"+_a2
		xrow++
		@ xrow,5 Say "Loc: "+nNegrita(_e2localidad)+" CP:"+nNegrita(str(_e2codpost,5))+"   |"+_a3
		xrow++
		@ xrow,5 Say "Telefono: "+nNegrita(_e2telefono)+" ID:"+str(mae_cred->empre2,8)+"|"+_a4
	    else
		//autonomo y empresa 1
		xrow++
		@ xrow,5 Say nNegrita(_e1nombre)+"       |"+nNegrita(_e2nombre)
		xrow++
		@ xrow,5 Say "Domicilio: "+nNegrita(_e1domicilio)+" |"+_a1
		xrow++
		@ xrow,5 Say "Barrio:"+str(_e1barrio,4)+"-"+nNegrita(BARRIOS(_e1barrio))+"|"+_a2
		xrow++
		@ xrow,5 Say "Loc: "+nNegrita(_e1localidad)+" CP:"+nNegrita(str(_e1codpost,5))+"   |"+_a3
		xrow++
		@ xrow,5 Say "Telefono: "+nNegrita(_e1telefono)+" ID:"+str(mae_cred->emprecod,8)+"|"+_a4
	    endif
	endif
      else
        xrow++
        @ xrow,5 Say nNegrita(_e1nombre)+"       |"+nNegrita(_e2nombre)
        xrow++
        @ xrow,5 Say "Domicilio: "+nNegrita(_e1domicilio)+" |"+nNegrita(_e2domicilio)
        xrow++
        @ xrow,5 Say "Barrio:"+str(_e1barrio,4)+"-"+nNegrita(BARRIOS(_e1barrio))+"|"+str(_e2barrio,4)+"-"+nNegrita(BARRIOS(_e2barrio))
        xrow++
        @ xrow,5 Say "Loc: "+nNegrita(_e1localidad)+" CP:"+nNegrita(str(_e1codpost,5))+"   |"+nNegrita(_e2localidad)+" CP:"+nNegrita(str(_e2codpost,5))
        xrow++
        @ xrow,5 Say "Telefono: "+nNegrita(_e1telefono)+" ID:"+str(mae_cred->empregar,8)+"|"+nNegrita(_e2telefono)+" ID:"+str(max(mae_cred->empregar2,0),6)
      endif
   
      xrow++
      //ver salario
      @ xrow,5 Say "Legajo: "+nNegrita(str(mae_cred->glegajo))+" Fec.Ing.: "+nNegrita(dtoc(mae_cred->gFecIng))+"|"+nNegrita(str(mae_cred->g2legajo))+" Fec.Ing.: "+nNegrita(dtoc(mae_cred->g2FecIng))
      xrow++
      @ xrow,5 Say "Seccion: "+nNegrita(mae_cred->gSeccion)+"             |"+nNegrita(mae_cred->g2Seccion)
      xrow++
      @ xrow,5 Say "Cargo: "+nNegrita(mae_cred->gcargo)+"               |"+nNegrita(mae_cred->g2Cargo)
      xrow++
      @ xrow,5 Say "Tur.:"+nNegrita(mae_cred->gTurno)+" CUIL:"+nNegrita(left(mae_cred->gNJub,11))+"|"+nNegrita(mae_cred->g2Turno)
      xrow++
      @ xrow,5 Say "Ingr.: "+nNegrita(str(mae_cred->gsueldo,10,2))+" Vto.Cont.: "+dtoc(getVencCont(mae_cred->codgara))+"|"+nNegrita(str(mae_cred->g2sueldo,10,2))
      xrow++
      @ xrow,5 Say "Cargado Por:"
      ?? nComprime(alltrim(n_Whoami(Mae_Cred->UserID)))
      ? "    ",nNegrita("BIENES PERSONALES:")
      anexodp->(dbSetOrder(1))
      anexodp->(dbSeek(str(mae_cred->codgara),.f.))
      while anexodp->(!Eof() .and. anexodp->dni==mae_cred->codgara)
         if anexodp->tipobien=="V"
            ? "     PROPIEDAD UBICADA EN:",anexodp->ubicacion
         else
            ? "     VEHICULO DOMINIO:",alltrim(anexodp->DOMINIO),"MARCA:",alltrim(anexodp->MARCA),"MODELO:",alltrim(anexodp->MODELO),"AÑO",anexodp->ANO
         endif
         anexodp->(dbSkip())
      enddo
      ? "    ",nNegrita("OBSERVACIONES:")
      if !empty(mae_cred->queautor)
         if substr(mae_cred->queautor,2,1)=="X"
            ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID1))+" Autoriza Confirmacion de Datos del Garante")
         endif	
         if substr(mae_cred->queautor,4,1)=="X"
            ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID2))+" Autoriza Seven del Garante")
         endif	
         if substr(mae_cred->queautor,6,1)=="X"
            ? "    ",nNegrita(alltrim(n_Whoami(Mae_Cred->SuperID4))+" Autoriza 30% Salario Inferior a la Cuota")
         endif
      endif
      ? "    ","Creditos Anteriores:"
      //ver creditos anteriores
      cantcr:= 0
      cr:= mae_cred->(recno())
      rdni:= mae_Cred->codgara
      mae_cred->(dbSetOrder(1))
      mae_Cred->(dbSeek(mae_Cred->codgara,.f.))
      while mae_cred->(!Eof() .and. mae_cred->codsolic==rdni) //error decia codgara 04/05/2006
         if mae_cred->(recno())<cr
            xxprin:= .f.
            xxcre:= mae_Cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
            do case
            case mae_cred->propio=="N"
               xxcre+=":CR"
            case mae_cred->propio=="F"
               xxcre+=":FA"
            case mae_cred->propio=="S"
               if mae_cred->cuotadeu>0
                  xxcre+=":SIN CANC."
                  xxprin:= .t.
               endif
            case mae_cred->propio==" "
               if mae_cred->cuotadeu>0
                  xxcre+=":SIN CANC."
                  xxprin:= .t.
               endif
            endcase
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               xxprin:= .t.
               if str(caj_Cred->abogado,1)$"045"
                  xxcre+=":EJ"
               else
                  xxcre+=":JU"
               endif
            else
               cantcr++
            endif
            if xxprin
               if pcol()+len(xxcre)>100
                  ? "     "
               endif
               ?? nComprime(xxcre+" ")
            endif
         endif
         mae_cred->(dbSkip())
      Enddo
      if cantcr>0
         if pcol()+len("Creditos Cartera Activa: "+str(cantcr,3))>100
            ? "     "
         endif
         ?? nComprime("Creditos Cartera Activa: "+str(cantcr,3))
      endif
      gcantcr:= 0
      mae_cred->(dbSetOrder(2))
      mae_Cred->(dbSeek(rdni,.f.))
      while mae_cred->(!Eof() .and. mae_cred->codgara==rdni)
         if mae_cred->(recno())<cr
            xxprin:= .f.
            xxcre:= mae_Cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
            do case
            case mae_cred->propio=="N"
               xxcre+=":CR"
            case mae_cred->propio=="F"
               xxcre+=":FA"
            case mae_cred->propio=="S"
               if mae_cred->cuotadeu>0
                  xxcre+=":SIN CANC."
                  xxprin:= .t.
               endif
            case mae_cred->propio==" "
               if mae_cred->cuotadeu>0
                  xxcre+=":SIN CANC."
                  xxprin:= .t.
               endif
            endcase
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               xxprin:= .t.
               if str(caj_Cred->abogado,1)$"045"
                  xxcre+=":EJ"
               else
                  xxcre+=":JU"
               endif
            else
               gcantcr++
            endif
            if xxprin
               if pcol()+len(xxcre)>100
                  ? "     "
               endif
               ?? nComprime(xxcre+" ")
            endif
         endif
         mae_cred->(dbSkip())
      Enddo
      if gcantcr>0
         if pcol()+len("Garante Creditos Cartera Activa: "+str(gcantcr,3))>100
            ? "     "
         endif
         ?? nComprime("Garante Cartera Activa: "+str(gcantcr,3))
      endif

      mae_cred->(dbsetorder(1))
      mae_cred->(dbgoto(cr))
      //fin ver creditos
      //ver tarjeta
      if tarjetas->(cmpreturn(mae_cred->codgara,,1,.f.))
         if tarjetas->titular==tarjetas->dni
            //ver tarjeta de credito
            if en_ajt(tarjetas->titular,,tarjetas->ntarj)
               if T_en_Abo()
                  ? "      TARJETA EN ABOGADO"
               else
                  ? "      TARJETA EN EXTRAJUDICIAL"
               endif
               if !Empty(caj_tarj->Cancela)
                  ?? " Canc. "+dtoc(caj_tarj->Cancela)
               endif
               if !Empty(caj_tarj->Fec1)
                  ?? " Ex.J. "+dtoc(caj_tarj->Fec1)
               endif
               if !Empty(caj_tarj->Fec3)
                  ?? " Inc. "+dtoc(caj_tarj->Fec3)
               endif
               if !Empty(caj_tarj->Fec2)
                  ?? " Jud. "+dtoc(caj_tarj->Fec2)
               endif
            else
               ? "      TARJETA N§ "+Tarjetas->ntarj
               //ver si pago la ultima liquidacion echa antes del dia de liquidacion del credito
               liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
               liquida->(ordSetFocus(2))
               liquida->(dbSkip(-1))
               while liquida->(!bof() .and. titular==tarjetas->titular)
                  if liquida->feccierre<mae_Cred->fecAlta
                     exit
                  endif
                  liquida->(dbSkip(-1))
               enddo
               liquida->(ordSetFocus(1))
               if liquida->Titular==tarjetas->titular .and. liquida->feccierre<mae_Cred->fecAlta
                  /////////////
                  dano:= liquida->ano
                  dmes:= liquida->mes
                  if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
                     ? "Error Archivo de cierres de Tarjeta"
                  endif
                  dCierreAct:= cierres->fecCierre
                  cierres->(dbSkip(-1))
                  if !cierres->(bof())
                     dCierreAnt:= cierres->fecCierre
                     dVencAnt:= cierres->fecVenc
                     cierres->(dbSkip())
                  else
                     dCierreAnt:= ctod('')
                     dVencAnt:= ctod('')
                  endif
                  xAjuste:= 0
                  xDAjuste:= 0
                  xUltPago:= dCierreAnt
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
                  While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=mae_Cred->fecAlta)
                         do case
                         Case cta_tarj->codint==2 .or. cta_tarj->codint==10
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
                  xDias:= 0
                  if Round(xSaldo,2)>0 .and. mae_Cred->fecAlta>dVencAnt
                     xdias:= mae_Cred->fecAlta-xUltPago
                     xInteres+= Round(xSaldo*(dTasa*xdias),2)
                  endif
                  if Round(xDSaldo,2)>0 .and. mae_Cred->fecAlta>dVencAnt
                     xdias:= mae_Cred->fecAlta-xUltPago
                     xDInteres+= Round(xDSaldo*(dTasa*xdias),2)
                  endif
                  dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
                  dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xDOtrosGastos+xDInteres-xDescuAcu+xDAjuste,2)

                  if dSaldoAlDia>0 .or. dDSaldoAlDia>0
                     ?? "  CON SALDO"
                  endif
                  ////////////////////
               else
                  ?? " SIN LIQUIDACIONES"
               endif
            endif
         endif
      endif
      ?
      setlpi(12)
      SetComp(.t.)
      
      infocome->(dbSetOrder(1))
      if infocome->(dbSeek(mae_Cred->codgara,.f.))
        ? "     INFORMES DE INFOCOME:"
        while infocome->(!Eof() .and. dni==mae_Cred->codgara)
         if infocome->codop==mae_cred->codop .and. infocome->nrocred==mae_Cred->nrocred
            ? "    ","PEDIDO: "+dtoc(infocome->fecha)+" x "+n_whoami(infocome->peduserid)
            if infocome->status=="V"
               ?? "  SIN VERIFICAR"
            else
               if infocome->DATOSOK=="S"
                  ?? "  ACEPTADO"
               else
                  ?? "  RECHAZADO"
               endif
               if infocome->IMPRESO=="S"
                  ?? "  PAPELERIA IMPRESA"
               else
                  ?? "  PAPELERIA SIN IMPRIMIR"
               endif
               ?? " x "+n_whoami(infocome->userid)
            endif
            if !empty(infocome->observ)
               ? "    ","OBS: "+infocome->observ
            endif
         endif
         infocome->(dbSkip())
        enddo
      endif
      //xvende:= getvendedor()
      ? "    ","PEDIDO DE INFORME: "+n_whoami(xvende[1])
      confdat->(dbSetOrder(1))
      confdat->(dbSeek(mae_Cred->codgara,.f.))
      while confdat->(!Eof() .and. dni==mae_Cred->codgara)
         if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_Cred->nrocred
            //opciones "1 de domicilio y trabajo"
            //        ,"2 de domicilio"
            //        ,"3 de trabajo"
            //        ,"4 a GESER"
            //        ,"5 YA PEDIDO a GESER"
            do case
            case confdat->opcion==1
               ? "     ----------------------------------"
               if empty(confdat->userid)
                  ? "     SIN CONF. DOMICILIO"
               else
                  if confdat->datosok=="S"
                     ? "     DOMICILIO OK"
                  else
                     ? "     ERROR EN DOMICILIO"
                  endif
                  ? "    ",confdat->domicilio
                  ? "    ",confdat->barrio
                  ? "    ",confdat->localidad
                  ? "    ",confdat->telefono
                  if !empty(confdat->obs1)
                     ? "    ",confdat->obs1
                  endif
                  if !empty(confdat->obs2)
                     ? "    ",confdat->obs2
                  endif
                  if !empty(confdat->obs3)
                     ? "    ",confdat->obs3
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserID))
               ? "     ----------------------------------"
               if empty(confdat->useridemp)
                  ? "     SIN CONF. TRABAJO"
               else
                  if confdat->datosokemp=="S"
                     ? "     TRABAJO OK"
                  else
                     ? "     ERROR EN TRABAJO"
                  endif
                  ? "    ",confdat->empresa
                  ? "    ",confdat->domiemp
                  ? "    ",confdat->barrioemp
                  ? "    ",confdat->locaemp
                  ? "    ",confdat->teleemp
                  if !empty(confdat->obs1emp)
                     ? "    ",confdat->obs1emp
                  endif
                  if !empty(confdat->obs2emp)
                     ? "    ",confdat->obs2emp
                  endif
                  if !empty(confdat->obs3emp)
                     ? "    ",confdat->obs3emp
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
            case confdat->opcion==2
               ? "     ----------------------------------"
               if empty(confdat->userid)
                  ? "     SIN CONF. DOMICILIO"
               else
                  if confdat->datosok=="S"
                     ? "     DOMICILIO OK"
                  else
                     ? "     ERROR EN DOMICILIO"
                  endif
                  ? "    ",confdat->domicilio
                  ? "    ",confdat->barrio
                  ? "    ",confdat->localidad
                  ? "    ",confdat->telefono
                  if !empty(confdat->obs1)
                     ? "    ",confdat->obs1
                  endif
                  if !empty(confdat->obs2)
                     ? "    ",confdat->obs2
                  endif
                  if !empty(confdat->obs3)
                     ? "    ",confdat->obs3
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserID))
            case confdat->opcion==3
               ? "     ----------------------------------"
               if empty(confdat->useridemp)
                  ? "     SIN CONF. TRABAJO"
               else
                  if confdat->datosokemp=="S"
                     ? "     TRABAJO OK"
                  else
                     ? "     ERROR EN TRABAJO"
                  endif
                  ? "    ",confdat->empresa
                  ? "    ",confdat->domiemp
                  ? "    ",confdat->barrioemp
                  ? "    ",confdat->locaemp
                  ? "    ",confdat->teleemp
                  if !empty(confdat->obs1emp)
                     ? "    ",confdat->obs1emp
                  endif
                  if !empty(confdat->obs2emp)
                     ? "    ",confdat->obs2emp
                  endif
                  if !empty(confdat->obs3emp)
                     ? "    ",confdat->obs3emp
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
            case confdat->opcion==4
               ? "     ----------------------------------"
               ? "     PEDIDO A GESER NO REALIZADO (TRAB. Y DOMICILIO)"
               rta:= .f.
            case confdat->opcion==5
               ? "     ----------------------------------"
               ? "     PEDIDO A GESER NO REALIZADO (DOMICILIO)"
               rta:= .f.
            case confdat->opcion==6
               ? "     ----------------------------------"
               ? "     PEDIDO A GESER NO REALIZADO (TRABAJO)"
               rta:= .f.
            case confdat->opcion==7
               ? "     ----------------------------------"
               if empty(confdat->userid)
                  ? "     SIN CONF. DOMICILIO (G)"
               else
                  if confdat->datosok=="S"
                     ? "     DOMICILIO OK (G)"
                  else
                     ? "     ERROR EN DOMICILIO (G)"
                  endif
                  ? "    ",confdat->domicilio
                  ? "    ",confdat->barrio
                  ? "    ",confdat->localidad
                  ? "    ",confdat->telefono
                  if !empty(confdat->obs1)
                     ? "    ",confdat->obs1
                  endif
                  if !empty(confdat->obs2)
                     ? "    ",confdat->obs2
                  endif
                  if !empty(confdat->obs3)
                     ? "    ",confdat->obs3
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserID))
               ? "     ----------------------------------"
               if empty(confdat->useridemp)
                  ? "     SIN CONF. TRABAJO (G)"
               else
                  if confdat->datosokemp=="S"
                     ? "     TRABAJO OK (G)"
                  else
                     ? "     ERROR EN TRABAJO (G)"
                  endif
                  ? "    ",confdat->empresa
                  ? "    ",confdat->domiemp
                  ? "    ",confdat->barrioemp
                  ? "    ",confdat->locaemp
                  ? "    ",confdat->teleemp
                  if !empty(confdat->obs1emp)
                     ? "    ",confdat->obs1emp
                  endif
                  if !empty(confdat->obs2emp)
                     ? "    ",confdat->obs2emp
                  endif
                  if !empty(confdat->obs3emp)
                     ? "    ",confdat->obs3emp
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
            case confdat->opcion==8
               ? "     ----------------------------------"
               if empty(confdat->userid)
                  ? "     SIN CONF. DOMICILIO (G)"
               else
                  if confdat->datosok=="S"
                     ? "     DOMICILIO OK (G)"
                  else
                     ? "     ERROR EN DOMICILIO (G)"
                  endif
                  ? "    ",confdat->domicilio
                  ? "    ",confdat->barrio
                  ? "    ",confdat->localidad
                  ? "    ",confdat->telefono
                  if !empty(confdat->obs1)
                     ? "    ",confdat->obs1
                  endif
                  if !empty(confdat->obs2)
                     ? "    ",confdat->obs2
                  endif
                  if !empty(confdat->obs3)
                     ? "    ",confdat->obs3
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserID))
            case confdat->opcion==9
               ? "     ----------------------------------"
               if empty(confdat->useridemp)
                  ? "     SIN CONF. TRABAJO (G)"
               else
                  if confdat->datosokemp=="S"
                     ? "     TRABAJO OK (G)"
                  else
                     ? "     ERROR EN TRABAJO (G)"
                  endif
                  ? "    ",confdat->empresa
                  ? "    ",confdat->domiemp
                  ? "    ",confdat->barrioemp
                  ? "    ",confdat->locaemp
                  ? "    ",confdat->teleemp
                  if !empty(confdat->obs1emp)
                     ? "    ",confdat->obs1emp
                  endif
                  if !empty(confdat->obs2emp)
                     ? "    ",confdat->obs2emp
                  endif
                  if !empty(confdat->obs3emp)
                     ? "    ",confdat->obs3emp
                  endif
               endif
               ?? " por:",alltrim(n_Whoami(confdat->UserIDemp))
            endcase
         endif
         confdat->(dbSkip())
      enddo
      fotos->(dbseek(str(mae_cred->codgara),.f.))
      parimpar:= .t.
      while fotos->(!eof() .and. dni==mae_cred->codgara)
         if parimpar
            ? "     "
         endif
         parimpar:= !parimpar
         ?? fotos->fecha,fotos->tipo,fotos->foto,""
         fotos->(dbskip())
      enddo
      While Prow()<70
         ?
      enddo
      ? "--------------------------------------------------------------------------------"
      SetComp(.t.)
      do case
      case mae_oper->moneda==1
         ? "        Recibi de "+empresa+" la suma de Pesos "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+".-"
      case mae_oper->moneda==2
         ? "        Recibi de "+empresa+" la suma de USD "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+".-"
      otherwise
         ? "        Recibi de "+empresa+" la suma de Pesos "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+".-"
      endcase
      ? "        Liquidacion de Credito N§"+nNegrita(alltrim(cod)+"/"+alltrim(str(numcre,10)))+".- Cuotas: "+nNegrita(str(mae_cred->cuotas,2))+".- Monto Cuota: "+nNegrita(alltrim(str(mae_cred->impcuota,10,2)))+".- 1er Vencimiento: "+nNegrita(dtoc(FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1))+".-"
      ? "        TNA (sin imp.): "+nNegrita(alltrim(str(_tna,9,2))+"%")+" .- TEA (sin imp.): "+nNegrita(alltrim(str(_tea,9,2))+"%")+" .- CFTA (con imp.): "+nNegrita(alltrim(str(_cft,9,2))+"%")+" .- Amort.: Metodo Directo.-"
      do case
      case mae_cred->coddev==1
         ? "        Sistema de Amortizaci¢n:"
         ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
         ? "        Se imputa a Capital 1 y 2ª Cuota. Se imputa Saldo Capital e Interes Cuota 3 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
         ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
      case mae_cred->coddev==2
         ? "        Sistema de Amortizaci¢n:"
         ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
         ? "        Se imputa a Capital 1, 2 y 3ª Cuota. Se imputa Saldo Capital e Interes Cuota 4 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
         ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
      case mae_cred->coddev==3
         ? "        Sistema de Amortizaci¢n:"
         ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
         ? "        Se imputa a Capital 1, 2, 3 y 4ª Cuota. Se imputa Saldo Capital e Interes Cuota 5 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
         ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
      case mae_cred->coddev==4
         ? "        Sistema de Amortizaci¢n:"
         ? "        Capital: "+nNegrita(alltrim(str(mae_Cred->capital,10,2)))+" Interes: "+nNegrita(alltrim(str(mae_Cred->((impcuota*cuotas)-capital),10,2)))+".-"
         ? "        Se imputa a Capital 1, 2, 3, 4, 5, 6 y 7ª Cuota. Se imputa Saldo Capital e Interes Cuota 8 a "+alltrim(str(mae_cred->cuotas,2))+" en forma proporcional.-"
         ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
      otherwise
         ? "        Lugar y fecha: Cordoba, ",str(day(mae_Cred->fecAlta),2),"de",tmes(month(mae_Cred->fecAlta)),"de",str(year(mae_Cred->fecAlta),4)
         ?
         ?
      endcase
      SetComp(.f.)
      SetLPI()
      ? "    ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
      ? "    ³                              ³ Acepto vencimiento dia "+alltrim(str(DiaVtoDoc()))+" de cada mes."
      ? "    ³                              ³"
      ? "    ³                              ³"
      ? "    ÀÄ´GARANTEÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
      ? nComprime("         "+ngar)
      Eject
   endif
   if __rpv
      EndPrn(1,.f.,,,,'/datos/sistema/splaser/datpers')
   else
	if lpdf
    	    EndPrn(1,.f.,,,,pCreditos,,,"solicitud.pdf","MPTRAY")
	else
    	    EndPrn(1,.f.,,,,pCreditos,,,,"MPTRAY")
	endif
   endif
endif
Return

Function prnRecAmigo(dAmigo,xdni,sobs,xrec)
StartPrint(pCreditos,1)
?
? nExpande(Empresa)
?
? "                                RECIBO N§",Str(xrec,10)
?
? "     Recibi de "+empresa+" LA SUMA DE $5.00 (PESOS CINCO)"
? "     Por presentar a ",str(xdni,8),mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.))
? "    ",sobs
?
? "     CORDOBA,",myDate()
?
? "              ----------------------------------------------------------------"
? "             ",str(damigo,8),mae_cli->(cmpreturn(damigo,{|| nombre},1,.f.))
Eject
EndPrint()
Return nil

Function prnBonoEst(dAmigo,xdni,sobs,xrec)
StartPrint(pCreditos,1)
?
? nExpande(Empresa)
?
? "                                RECIBO N§",Str(xrec,10)
?
? "     Recibi de "+empresa+" LA SUMA DE $10.00 (PESOS DIEZ)"
? "     Por presentar a ",str(xdni,8),mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.))
? "    ",sobs
?
? "     CORDOBA,",myDate()
?
? "              ----------------------------------------------------------------"
? "             ",str(damigo,8),mae_cli->(cmpreturn(damigo,{|| nombre},1,.f.))
Eject
EndPrint()
Return nil

Function pclub(sdni,clubpref,cod,show)
local getlist:= {}
local _carta:= 0
local _codprom:= 0
local scr:= savescreen()
__carta:= 0
_codprom:= 0
ifnil(@show,.t.)
if clubpref:= clubpref(sdni)
   if !empty(clubpref->facti) .and. clubpref->vto>=mydate()
      nRecu(5,5,9,50,"CLUB DISTINGUIDO")
      if empty(clubpref->fecmail)
         @ 8,6 Say "Carta Numero:" Get _carta Picture "999999999" Valid _carta==abs(clubpref->numcarta) .and. _carta>0
         read
      else
         //fue por mail
	 	 _codprom:= 0
         @ 8,6 Say "Codigo de Promocion:" Get _codprom Picture "999" Valid _codprom==val(right(str(clubpref->dni,8),3))
         read
      endif
      restore screen from scr
      if lastkey()==13
         if clubpref->(cmpreturn(sdni,,1,.f.))
            clubpref->(nrlock())
	    	if _carta==0
       	       clubpref->numcarta := -1
	    	else
       	       clubpref->numcarta := -_carta
	    	endif
	    	clubpref->(dbunlock())
	    	clubpref->(dbcommit())
	 	endif
      else
	 	Error("Si al cliente no le llego la carta","Verificar domicilio","Si le llego, decirle que la proxima ves la traiga")      	
      endif
   endif
   if clubpref->numcarta<0 .and. confirm("Acepta tasa preferencial:",{"Si","No"})==1
         mae_oper->(cmpreturn("VP ",,1,.f.))
         IF MAE_OPER->ACTIVO
            Say(MAE_OPER->(CODOP+" "+DESCRIP),5,23)
            cod:= mae_oper->codop
         ELSE
            Error("Codigo Inactivo")
            mae_oper->(cmpreturn(cod,,1,.f.))
         ENDIF
         if show
            Error("Cliente en club preferencial")
         endif
   endif
endif
return clubpref

Function mercsud(sdni,mercsud,cod,show)
ifnil(@show,.t.)
sobres->(dbSetOrder(1)) //STR(DNI)+STR(CODSOB)+DTOS(FECHA)
if mercsud:= sobres->(dbSeek(str(sdni,8)+str(88,3),.f.))
   if confirm("Cliente Mercado Sud Acepta tasa preferencial:",{"Si","No"})==1
      mae_oper->(cmpreturn("MS ",,1,.f.))
      IF MAE_OPER->ACTIVO
         Say(MAE_OPER->DESCRIP,5,27)
         cod:= "MS "
         redrawget(getlist)
      ELSE
         Error("Codigo Inactivo")
         mae_oper->(cmpreturn(cod,,1,.f.))
      ENDIF
   endif
   if show
      Error("Cliente Mercado SUD")
   endif
endif
return mercsud

Function WhenCuota(mcuot,capi,cod)
local xtasa
xtasa:= GetTasa(COD,CUOT)
if mae_oper->comercio
   MCUOT:= Round(if(xtasa==0,CAPI/CUOT,CAPI*xtasa),0) //,2 6/ene/21
else
   MCUOT:= Round((CAPI*(1+(CUOT*xtasa)))/CUOT,0) //,2 6/ene/21
endif
Say("TOTAL:"+Transform(MCUOT*CUOT,"9999999.99"),11,40)
return .f.

Function GetCuota(capi,cod,cuot)
local xtasa,mcuot:= 0
xtasa:= GetTasa(COD,CUOT)
if mae_oper->comercio
   MCUOT:= Round(if(xtasa==0,CAPI/CUOT,CAPI*xtasa),0)  //,2 6/ene/21
else
   MCUOT:= Round((CAPI*(1+(CUOT*xtasa)))/CUOT,0)  //,2 6/ene/21
endif
return mcuot

Procedure CargaCircular()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
ll:= 40
nRecu(5,5,24,6+ll)
circular->(dbGoTop())
cNotas:= circular->circular
oc:= setcursor(2)
cnotas:= memoedit(cNotas,6,6,23,5+ll,.t.,"EDITMEMO",ll-1)
setcursor(oc)
circular->(nrlock())
circular->circular:= cnotas
circular->(dbcommit())
circular->(dbunlock())
Return

*******************************************
Procedure Presupuesto()
Local SCR:= SaveScreen()
Local CAPI:= CUOT:= MCUOT:= 0
Local COD:= Space(3),FPV:= CtoD('')
Local xPos,xrow,xcol,aCambio,xCta,aRta,auxScr
Local cNotas
Local ll
Local lc
Local l
local _dni:= _ultdni
nRecu(4,5,24,75)
auxscr:= saveScreen()
//circular->(dbGoTop())
//cNotas:= circular->circular
//ll:= 40
//lc:= mlcount(cNotas,ll)
//for l:= 1 to lc
//   Say(memoline(cNotas,ll,l),5+l,7)
//endfor
While .t.
	mae_oper->(dbSetFilter({|| activo}))
	mae_oper->(dbGotop())
	if ayuda2("CODIGO DESCRIPCION","CODOP+'|'+DESCRIP",,"MAE_OPER",{{"Nombre:",2},{"C¢digo:",1}})
		cod:= mae_oper->codop
		Say(MAE_OPER->DESCRIP,5,27)
		mae_oper->(dbClearFil())
		Restore Screen From AuxScr
	else
		mae_oper->(dbClearFil())
		Restore Screen From AuxScr
		return
	endif
	@ 6, 6 Say "CODIGO.........:" Color nGetColor(6) Get COD     Picture "@!"         when .f. //valid {|| xx:= ayuCodOper(COD,"A") .and. mae_oper->activo,Say(MAE_OPER->DESCRIP,5,27),xx}
	@ 7, 6 Say "FECHA PRIM.VENC:" Color nGetColor(6) Get FPV                          when {|| FPV:= GetFecVenc(),.f.}
	@ 7,35 Say "DNI: (-1 sin dni)" Color nGetColor(6) Get _dni Picture "99999999" valid _dni==-1 .or. ayucli(@_dni)
	read
	if lastkey()==27
		return
	endif
	if _dni<>-1
		_ultdni:= _dni
	endif
	esppcvip:= .f.
	actualizarlimites:= .f.
    mensactlim:= ""
    if _dni>0
		esppcvip := VerSiEsPPCVip(_dni)
		if esppcvip
			Error("Es PPC VIP")
		endif
		if left(cod,2)=="CE" .or. cod=="AE "
			alc:= GetLimCre(_dni)
			if !empty(alc[3])
				@ 5,6 Say "LIMITES: "+str(alc[1],15,2)+" "+str(alc[2],15,2)+" "+DTOC(alc[3])+" "+n_whoami(alc[4])+if(alltrim(alc[4])=="CARGAAUT","CARGA AUTOMATICA","")
				if alc[3]<date()-365
					actualizarlimites:= .t.
					mensactlim:= "Limites cargados el "+dtoc(alc[3])+" (mas de un a¤o)"
				endif
				if alc[3]==date() .and. "^"+alltrim(n_whoami(alc[4]))+"^"$"^CESAR^MARIANA^MATILDE^"
					actualizarlimites:= .t.
					mensactlim:= "Limites cargados hoy, puede modificar"
				endif
			endif
		endif
    endif
	xDato:= {}
	auxscr:= saveScreen()
    if actualizarlimites
		if confirm(mensactlim,{"Dejar asi","Actualiza Limites"})==2
			xautorizado:= .f.
			while .t.
				if !n_Login()
					exit
				endif
				if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
					Error("llame a un supervisor")
				else
					xautorizado:= .t.
					exit
				endif
			enddo
			if xautorizado
            //se puede actualizar con un salario cargado antes marzo 2023
            //
				xsalario:= getsalario(_dni,,ctod("30/03/2023"))
            /*
				@ 8,6 Say "Salario:" Get xsalario Picture "9999999.99" valid xsalario>0
				Read
				if lastkey()==27
					Loop
				endif
				addsalario(_dni,xsalario)
            */
            if alc[1]<(xsalario*0.3) .or. alc[2]<xsalario*1.80
				   addlimite(_dni,max(xsalario*0.3,alc[1]),max(xsalario*1.80,alc[2])) //cambiado por matilde 6/3/2019 0.3 antes 0.6
            else
               error("No se puede actualizar el limite","Ver con Matilde")
            endif
			endif
        endif
    endif
	While .t.
		restore screen from auxscr
		if _dni>0
			alc:= GetLimCre(_dni)
			if !empty(alc[3])
				@ 5,6 Say "LIMITES: "+str(alc[1],15,2)+" "+str(alc[2],15,2)+" "+DTOC(alc[3])+" "+n_whoami(alc[4])+if(alltrim(alc[4])=="CARGAAUT","CARGA AUTOMATICA","")
			endif
		endif
		@ 8, 6 Say "CAPITAL........:" Color nGetColor(6) Get CAPI    Picture "9999999.99" valid valiCapi(CAPI,COD)
		read
		if lastkey()==27
			exit
		endif
		xcol:= 6
		xrow:= 11
		aCambio:= {}
		for xCta:= 1 to mae_oper->maxcuotas
			if ValiCuot(COD,xCta)
				//control de cambios
				aRta:= CtrlTasas(cod,xcta)
				if aRta<>nil
					xPos:= aScan(aCambio,{|x| x[1]==aRta[2] .and. x[2]==aRta[3] })
					if xPos==0
						aAdd(aCambio,{aRta[2],aRta[3]})
						xPos:= len(aCambio)
					endif
					xQuien:= "("+AllTrim(Str(xPos))+")"
				else
					xQuien:= ""
				endif
				//
				xmcuo:= GetCuota(capi,cod,xCta)
				if mae_oper->descpunt<>0
					@ xrow,xcol Say Str(xcta,2)+" x "+Str(xmcuo,7,0)+" "+"BP:"+Str(xmcuo-(xmcuo*(mae_oper->descpunt/100)),7,0)+" "+xQuien color nGetColor(6)
					xrow ++
					if xrow >= 20
						xrow:= 11
						xcol+= 28
					endif
				else
					@ xrow,xcol Say Str(xcta,2)+" x "+Str(xmcuo,7,0)+" "+xQuien color nGetColor(6)
					xrow ++
					if xrow >= 20
						xrow:= 11
						xcol+= 17
					endif
				endif
			endif
		endfor
		if len(aCambio)>0
			@ 20,6 Say "Cambios Realizados por:"
			xml:= 0
			xrow:= 21
			xcol:= 6
			for xPos:= 1 to len(aCambio)
				xren:= "("+AllTrim(Str(xPos))+") "+n_WhoAmi(aCambio[xPos,1])+">"+DtoC(aCambio[xPos,2])
				if len(xren) > xml
					xml:= len(xren)
				endif
				@ xrow,xcol Say xren color nGetColor(6)
				xrow ++
				if xrow>=24
					xrow:= 21
					xcol+= xml+3
					xml:= 0
				endif
			endfor
		endif
		xIndi:= 1
		MCUOT:= GetCuota(capi,cod,cuot)
		While xIndi<=3
			xSellado:= 0
			xCargo:= 0
			@ 9, 6 Say "CUOTAS.........:" Color nGetColor(6) Get CUOT    Picture "99"         valid {|| xx:= ValiCuot(COD,CUOT),if(!xx,Error("Cantidad de cuotas no registradas"),nil),xx}
			@10, 6 Say "MONTO DE CUOTA.:" Color nGetColor(6) Get MCUOT   Picture "9999999.99" when {|| MCUOT:= GetCuota(capi,cod,cuot), xCargo:= GetCargo(cod,capi,cuot), GetSellado(@xSellado,cod,capi,mcuot,cuot) ,Say("M.Docum:"+Transform(MCUOT*CUOT,"9999999.99"),10,50),Say("Sellado:"+Str(xSellado,10,2),7,50), Say("  Cargo:"+Str(xCargo,10,2),8,50),Say("Capital:"+Str(Capi,10,2),6,50),Say("  Total:"+Str(Capi-xSellado-xCargo,10,2),9,50),printppc(mcuot,esppcvip),.f.}
			Read
			if lastkey()==27
				exit
			endif
			if aScan(xDato,{|x| x[1]==cuot .and. x[3]==capi})==0
				aAdd(xDato,{CUOT,MCUOT,CAPI})
				xIndi++
			endif
			if left(cod,2)=="CE" .or. cod=="AE "
				ValiCuot(Cod,Cuot,capi,_dni,fpv)
			endif
		EndDo
	EndDo
	if len(xDato)>0 .and. confirm("imprime presupuesto",{"Si","No"})==1
		PrintPresu(cod,fpv,xdato)
	endif

Enddo
Restore Screen From Scr
Return

Procedure PrintPPC(mcuot,esppcvip)
if mae_oper->descpunt>0
    //cuota ppc
    @ 09,34 Say "   BP:"+str(mcuot-(mcuot*(mae_oper->descpunt/100)),9,0) Color nGetColor(6)
endif
if esppcvip .and. mae_oper->descpuntvp>0
    //cuota ppc vip
    @ 10,34 Say "BPVIP:"+str(mcuot-(mcuot*(mae_oper->descpuntvp/100)),9,0) Color nGetColor(6)
endif
return

Procedure PrintPresu(xcod,fpv,xdato)
local fh
local xcta
local x
local c
local agrilla:= {}
   while file("TKT.TXT")
   enddo
   fh:= fCreate("TKT.TXT")
   fWrite(fh,"~"+chr(27)+"!0"+"Facil S.A.  "+dtoc(myDate())+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   fWrite(fh,"Prestamos Personales"+chr(13)+chr(10))
   fWrite(fh,chr(27)+"!"+chr(1)+"Av. Olmos 20 2§ SubSuelo - Cel 351-5551330"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   fWrite(fh,"                                         "+chr(13)+chr(10))
   fWrite(fh,chr(27)+"!0"+"Requisitos:"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   fWrite(fh,"A) D.N.I.                                "+chr(13)+chr(10))
   fWrite(fh,"B) Ultimo recibo de sueldo.              "+chr(13)+chr(10))
   fWrite(fh,"C) Impuesto o servicio para verificar do-"+chr(13)+chr(10))
   fWrite(fh,"   micilio.                              "+chr(13)+chr(10))
   fWrite(fh,"D) Resumen de AFJP (solo empleados priv.)"+chr(13)+chr(10))
   fWrite(fh,"E) Carnet Obra Social.                   "+chr(13)+chr(10))
   fWrite(fh,"                                         "+chr(13)+chr(10))
   fWrite(fh,chr(27)+"!0"+"Condiciones:"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   fWrite(fh,"* Para empleados:                        "+chr(13)+chr(10))
   fWrite(fh,"  - Antigüedad m¡nima 1 año.             "+chr(13)+chr(10))
   fWrite(fh,"  - el monto de la cuota no puede superar"+chr(13)+chr(10))
   fWrite(fh,"    el 30% de sus ingresos.              "+chr(13)+chr(10))
   fWrite(fh,"                                         "+chr(13)+chr(10))
   fWrite(fh,"* Para Jubilados:                        "+chr(13)+chr(10))
   fWrite(fh,"  - tener menos de 70 años.              "+chr(13)+chr(10))
   fWrite(fh,"  - el monto de la cuota no puede superar"+chr(13)+chr(10))
   fWrite(fh,"    el 30% de sus ingresos.              "+chr(13)+chr(10))
   fWrite(fh,"                                         "+chr(13)+chr(10))
   fWrite(fh,chr(27)+"!0"+"Presupuestos:"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   if mae_oper->comercio
      fWrite(fh,"L¡nea de Cr‚ditos: "+xcod+" COMERCIOS"+chr(13)+chr(10))
   else
      fWrite(fh,"L¡nea de Creditos: "+xcod+" "+alltrim(mae_oper->descrip)+""+chr(13)+chr(10))
   endif
   fWrite(fh,"1§ Vto.: "+dtoc(fpv)+""+chr(13)+chr(10))
   fWrite(fh,""+chr(13)+chr(10))
   //GRILLA
   //+-------------------------------------------------+
   //|CAPITAL | EJEMPLO 1 | EJEMPLO 2  |  EJEMPLO 3    |
   //+--------+-----------+------------+---------------|
   //| $500   | 3 X $150  | 5 X $400   |               |
   //| $600   |           |            |               |
   //+-------------------------------------------------+
   for x:= 1 to len(xdato)
      xcapi := xdato[x,3]
      xpos:= ascan(agrilla,{|p| p[1]==xcapi})
      if xpos==0
         aAdd(aGrilla,{xcapi,{xdato[x,1]}})
      else
         aAdd(aGrilla[xpos,2],xdato[x,1])
      endif
   endfor
   fWrite(fh,chr(27)+"!"+chr(1)+"+--------------------------------------------------+"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   fWrite(fh,chr(27)+"!"+chr(1)+"| Capital|  Ejemplo 1  |  Ejemplo 2  |  Ejemplo 3  |"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   fWrite(fh,chr(27)+"!"+chr(1)+"+--------+-------------+-------------+-------------+"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   for x:= 1 to len(aGrilla)
      xcapi := agrilla[x,1]
      strlin:= "|$"+str(xcapi,7,2)+"|"
      for c:= 1 to len(aGrilla[x,2])
         xcta:= aGrilla[x,2,c]
         if ValiCuot(xCOD,xCta)
            xmcuo:= GetCuota(xcapi,xcod,xCta)
            if mae_oper->descpunt<>0
               xmcuo:= xmcuo-(xmcuo*(mae_oper->descpunt/100))
            endif
            strlin+= str(xcta,2)+" x $"+str(xmcuo,7,0)+"|"
         endif
      endfor
      for c:= len(aGrilla[x,2])+1 to 3
         strlin+= "             |"
      endfor
      fWrite(fh,chr(27)+"!"+chr(1)+strlin+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   endfor
   fWrite(fh,chr(27)+"!"+chr(1)+"+--------------------------------------------------+"+chr(27)+"!"+chr(2)+""+chr(13)+chr(10))
   //FIN GRILLA
   /*
   fWrite(fh,"Por ejemplo: Capital $"+alltrim(str(xcapi,10,2))+""+chr(13)+chr(10))
   for x:= 1 to len(xdato)
       xcta:= xDato[x,1]
       if ValiCuot(xCOD,xCta)
          xmcuo:= GetCuota(xcapi,xcod,xCta)
          if mae_oper->descpunt<>0
             fWrite(fh,"   en "+Str(xcta,2)+" cuotas de $"+alltrim(Str(xmcuo-(xmcuo*(mae_oper->descpunt/100)),7,2))+""+chr(13)+chr(10))
          else
             fWrite(fh,"   en "+Str(xcta,2)+" cuotas de $"+alltrim(Str(xmcuo,7,2))+""+chr(13)+chr(10))
          endif
       endif
   endfor
   */
   fWrite(fh,"Consulte por otros planes.               "+chr(13)+chr(10))
   fWrite(fh,"                                         "+chr(13)+chr(10))
   fWrite(fh,"* Los requisitos, condiciones y/o presu- "+chr(13)+chr(10))
   fWrite(fh,"  puestos, pueden ser modificados por la "+chr(13)+chr(10))
   fWrite(fh,"  empresa sin previo aviso.              "+chr(13)+chr(10))
   fClose(fh)
return

Function CtrlTasas(cod,xcta)
local aRta:= nil,rn:= 0
modi_tas->(dbSetOrder(1))
if modi_tas->(dbSeek(cod+str(xcta,2),.f.))
   While modi_tas->(!Eof() .and. codop==cod .and. cuotas==xcta)
      rn:= modi_tas->(recno())
      modi_tas->(dbSkip())
      work()
   enddo
   modi_tas->(dbGoto(rn))
   aRta:= {rn,modi_tas->userid,modi_tas->fecha,modi_tas->hora}
endif
return aRta


***************************************
procedure creditoExento()
local rx:=28,ry:=14
local pa
private ncodop,nrocrr
save screen to pa
fec1=fec2:=myDate()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
do while .t.
  lexen:= " "
  ncodop="   "
  nrocrr=0
  cajas(ry-1,rx-2,ry+4,rx+44)
  @ry,rx say "Ingrese Cr‚dito:" color ngetcolor(6) Get ncodop Picture "@!" Valid {|| xx:= ayuCodOper(nCodop),Say(MAE_OPER->DESCRIP,ry+1,rx),xx}
  @ry,rx+21 say "-" color ngetcolor(6) Get nrocrr Picture "9999999999" Valid mae_cred->(cmpreturn(nCodOp+Str(nroCrr,10),,3,.f.))
  @ry+2,rx say "Exento:" Get lexen Picture "!" valid lexen$"SN" when {|| lexen:= mae_cred->exento,Say(GetSolic(mae_cred->CodSolic),ry+3,rx),.t.}
  Read
  if (lastkey()=27)
    exit
  endif
  if mae_cred->(cmpreturn(nCodOp+Str(nroCrr,10),,3,.f.))
     mae_cred->(nrlock())
     mae_cred->exento:= lexen
     mae_cred->(ndbunlock())
     auditor(n_UserID(),if(lexen=="S","EXENTO     ","GRAVADO    "),"",ncodop,nroCrr,nil)
  endif
  rest scree from pa
enddo
rest scree from pa
return

***************************************
procedure SacodeMutual()
local rx:=28,ry:=14
local pa
private ncodop,nrocrr
save screen to pa
fec1=fec2:=myDate()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
do while .t.
  lmodo:= " "
  ncodop="   "
  nrocrr=0
  cajas(ry-1,rx-2,ry+4,rx+44)
  @ry,rx say "Ingrese Cr‚dito:" color ngetcolor(6) Get ncodop Picture "@!" Valid {|| xx:= ayuCodOper(nCodop) .and. mae_oper->mutual,Say(MAE_OPER->DESCRIP,ry+1,rx),xx}
  @ry,rx+21 say "-" color ngetcolor(6) Get nrocrr Picture "9999999999" Valid mae_cred->(cmpreturn(nCodOp+Str(nroCrr,10),,3,.f.))
  @ry+2,rx say "Ingreso/Egreso:" Get lmodo Picture "!" valid lmodo$"IE" when {|| lmodo:= if(mae_cred->mutual=="N","I","E"),Say(GetSolic(mae_cred->CodSolic),ry+3,rx),.t.}
  Read
  if (lastkey()=27)
    exit
  endif
  if mae_cred->(cmpreturn(nCodOp+Str(nroCrr,10),,3,.f.))
     mae_cred->(nrlock())
     mae_cred->mutual:= if(lmodo=="I","S","N")
     mae_cred->(ndbunlock())
  endif
  rest scree from pa
enddo
rest scree from pa
return

***************************************
procedure GaranMutual()
local rx:=28,ry:=14
local pa
private ncodop,nrocrr
save screen to pa
fec1=fec2:=myDate()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
do while .t.
  lmodo:= " "
  ncodop="   "
  nrocrr=0
  cajas(ry-1,rx-2,ry+4,rx+44)
  @ry,rx say "Ingrese Cr‚dito:" color ngetcolor(6) Get ncodop Picture "@!" Valid {|| xx:= ayuCodOper(nCodop) .and. mae_oper->mutual .and. left(nCodOp,2)=="MT",Say(MAE_OPER->DESCRIP,ry+1,rx),xx}
  @ry,rx+21 say "-" color ngetcolor(6) Get nrocrr Picture "9999999999" Valid mae_cred->(cmpreturn(nCodOp+Str(nroCrr,10),,3,.f.))
  @ry+2,rx say "Mutual Garante:" Get lmodo Picture "!" valid lmodo$"SN" when {|| lmodo:= mae_cred->mutuGaran,Say(GetSolic(mae_cred->CodSolic),ry+3,rx),.t.}
  Read
  if (lastkey()=27)
    exit
  endif
  if mae_cred->(cmpreturn(nCodOp+Str(nroCrr,10),,3,.f.))
     mae_cred->(nrlock())
     mae_cred->mutugaran:= lmodo
     mae_cred->(ndbunlock())
  endif
  rest scree from pa
enddo
rest scree from pa
return

***********************
Function CImprime_Pago(lpt,tprn)
local aComp:= {"ORIGINAL","DUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0
local CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "}
StartPrint(lpt,tprn)
Comercio->(cmpReturn(Pagos->Comercio,,1,.f.))
for i:= 1 to 2
   ?
   ?
   ?
   ?
   ? Space(52),nNegrita(aComp[i])
   ?
   ? Space(48),nNegrita("FECHA:         "+dtoc(myDate()))
   ?
   ? Space(48),nNegrita("LIQUIDACION:   "+AllTrim(Str(dnroPago)))
   ? Space(48),nNegrita("FACTURA....:   "+AllTrim(mae_cred->factura))
   ? Space(48),nNegrita("FECHA DE PAGO: "+DtoC(dFecPago))
   ?
   ? nNegrita("+---------------------------------------------------------------------------+")
   ? nNegrita("|"+PadR("ADHERENTE N§:      "+Str(Comercio->Comercio)         ,75)+"|")
   ? nNegrita("|"+PadR("RAZON SOCIAL:      "+Comercio->Nombre                ,75)+"|")
   ? nNegrita("|"+PadR("RESPONSABLE:       "+Comercio->Responsab             ,75)+"|")
   ? nNegrita("|"+PadR("DOMICILIO:         "+Comercio->Domicilio             ,75)+"|")
   ? nNegrita("|"+PadR("C.U.I.T.:          "+Comercio->Cuit                  ,75)+"|")
   ? nNegrita("|"+PadR("CARACTER IVA:      "+CondicionIva[Comercio->CondIva] ,75)+"|")
   ? nNegrita("+---------------------------------------------------------------------------|")
   ? nNegrita("| LIQUIDACION VENTAS Y FACTURACION SERVICIOS                                |")
   ? nNegrita("+---------------------------------------------------------------------------|")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("| CREDITO         NOMBRE                                |  IMPORTE VENTA    |")
   ? nNegrita("+-------------------------------------------------------+-------------------|")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|"+pagos->codop+"-"+Str(pagos->nrocred)+" "+mae_cli->nombre+"|                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |        "+Str(pagos->total,11,2)+"|")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   if pagos->BajoRes=="S"
      ? nNegrita("|CREDITO BAJO RESERVA POR: "+Mae_Res->(cmpReturn(pagos->ResMotivo,{|| descrip},1,.f.))+"         |                   |")
   else
      ? nNegrita("|                                                       |                   |")
   endif
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                       --------------------------      |                   |")
   ? nNegrita("|                           Firma y Aclaraci¢n          |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|                                                       |                   |")
   ? nNegrita("|    Recib¡ de Conformidad el importe de la presen-     |                   |")
   ? nNegrita("|    te factura.                                        |                   |")
   ? nNegrita("+---------------------------------------------------------------------------+")
   ? nNegrita("|AUTORIZADO POR:                                                |"+Str(pagos->total,11,2)+"|")
   ? nNegrita("+---------------------------------------------------------------------------+")
   Eject
endfor
EndPrint()
Return

*********************
Function Print_Fact(cod,numcre,xuserauto,lpdf)
local aTasas:= {}
local _tna:= 0
local _cft:= 0
local _tea:= 0
local cTasas:= ""

ifnil(@lpdf,.f.)

if !mae_cred->(cmpReturn(cod+Str(numcre,10),,3,.f.))
	Error("CREDITO:"+AllTrim(Cod)+'-'+AllTrim(Str(numcre)),;
			"NO REGISTRADO","VERIFIQUE")
	Return
endif
aTasas:= CalcTasasCred()
_tna:= aTasas[3]
_cft:= aTasas[4]
_tea:= aTasas[5]
xmoneda:= "$"
if mae_oper->moneda==2
	xmoneda:= "USD"
endif
if __rpv
	Startprn(.f.,2)
else
	StartPrint(pCreditos,1)
endif
topeform:= 2
For III:= 1 to topeform
	? nExpande("Facil S.A.")
	? nNegrita("  Av Olmos 20 SubSuelo Local A       |          Liquidaci¢n de Cr‚dito")
	? nNegrita("C¢rdoba - Rep.Arg. - Cel 351-5551330 |          N§ "+mae_cred->factura)
	? nNegrita("                                     |          Fecha: "+dtoc(mae_cred->fecalta)+" "+ntot(mae_cred->horaalta))
	? nNegrita("   IVA RESPONSABLE INSCRIPTO         |          CUIT: 30-69429167-4")
	? nNegrita("                                     |          Ing.Brutos: 27003881-6")
	? nNegrita("                                     |          Inic.de Act.: 20/04/99")
	? nNegrita("----------------------------------------------------------------------------")
	if III==1
		? nNegrita("                                              Original para el Cliente")
	else
		? nNegrita("                                                Copia para Facil S.A.")
	endif
	? "Credito:",nNegrita(padc(mae_Cred->(AllTrim(codop)+"-"+AllTrim(Str(nrocred))),15))
	mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
	?
	? "Solicitante:",nNegrita(mae_cli->nombre),"N§ Documento:",nNegrita(str(mae_cli->codigo))
	? "Domicilio:",mae_cli->domicilio
	? "          ",barrios->(cmpReturn(mae_cli->barrio,{|| alltrim(descrip) },1,.f.)),alltrim(mae_cli->localidad),"("+alltrim(str(mae_cli->codpost))+")"
	if !empty(mae_Cred->comercio)
		Comercio->(CmpReturn(mae_Cred->Comercio,,1,.f.))
		?? " Comercio:",AllTrim(Comercio->Nombre),If(Mae_Cred->Reserva=="S","BAJO RESERVA","")
		if Mae_Cred->nAutor>0
			?? " N§Autoriz.:",Mae_Cred->nAutor
		endif
	endif
	if !empty(mae_cred->codgara)
		mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
		?
		? "Garante:",nNegrita(mae_cli->nombre),"N§ Documento:",nNegrita(str(mae_cli->codigo))
		? "Domicilio:",mae_cli->domicilio
		? "          ",barrios->(cmpReturn(mae_cli->barrio,{|| alltrim(descrip) },1,.f.)),alltrim(mae_cli->localidad),"("+alltrim(str(mae_cli->codpost))+")"
	endif
	?
	? "Datos de Liquidaci¢n:"
	?
	? "Capital:",nNegrita(xmoneda+Str(Mae_Cred->Capital,10,2)),"Intereses Devengados:",nNegrita(AllTrim(Str(Mae_Cred->((ImpCuota*Cuotas)-Capital),10,2)))
	? "Monto Cta:",nNegrita(AllTrim(Str(Mae_Cred->ImpCuota,10,2))),"Can.Cuotas:",nNegrita(Str(Mae_Cred->Cuotas,2)),"Monto Doc.:",nNegrita(AllTrim(Str(Mae_Cred->(ImpCuota*Cuotas),10,2))),"1§Vto:",nNegrita(dtoc(FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1))
	cTasas:= "TNA (s/imp): "+alltrim(str(_tna,9,2))+"% | TEA (s/imp): "+alltrim(str(_tea,9,2))+"%"
	? nNegrita(cTasas)+space(max(1,52-len(cTasas)))+"Ultimo Vto:",nNegrita(dtoc(incMonth(FstDay(Mae_Cred->FecVto),mae_cred->cuotas-1)+DiaVtoDoc()-1))
	? "CFTA (c/imp): "+nNegrita(alltrim(str(_cft,9,2))+"%")+" | Sistema de Amortizacion: "+nNegrita("Metodo Directo")
	/*
   ? "Cargos por otorgamiento:",nNegrita(alltrim(str(mae_cred->Cargos,10,2)))
	if mae_cred->seguro>0
		? "Seguro de Vida: "+nNegrita(alltrim(str(mae_cred->seguro,10,2))),"por",nNegrita(Str(Mae_Cred->Cuotas,2)),"cuotas."
		// 1§Vto:",nNegrita(dtoc(FstDay(Mae_Cred->FecVto)+DiaVtoDoc()-1))
	endif
   */
	?
	? nNegrita("El pago de Interes y Capital se generan en el vto. de cada cuota seg£n la")
	? nNegrita("cantidad de las mismas. El atraso de una cuota, faculta a  Facil  S.A.  a")
	? nNegrita("reclamar la deuda como si fuera vencida, generando gastos por la  gesti¢n")
	? nNegrita("de cobranzas y honorarios de abogados. La mora en el pago de  las  cuotas")
	? nNegrita("origina cobro de Intereses resarcitorios desde la fecha de vencimiento  a")
	? nNegrita("la fecha de efectivo pago. Tasa de Interes: "+str((mae_oper->TasaInt*100)/30,6,4)+"% diaria (CFT).")
	? nNegrita("      *** el presente prestamo va a ser destinado para uso personal ***")
	if mae_oper->moneda==3
		? nNegrita("Los pagos realizados en Bonos LECOR Cba, ser n realizados en PESOS en")
		? nNegrita("caso que los mismos no circulen como moneda transable.-")
		?
	endif
	if mae_oper->puntual .and. mae_cred->porcpunt<>0
		if mae_cred->montopunt==0
			? "   ",nComprime("Su credito goza el BENEFICIO PUNTUALIDAD. Si es pagado en termino en todas")
			? "   ",nComprime("sus cuotas y mantiene el saldo de su FACIL CARD al dia, "+empresa+" le devol-")
			? "   ",nComprime("vera junto con el pago de la £ltima cuota el "+str(mae_cred->porcpunt,5,2)+"% del capital otorgado.")
			?
		else
			? "   ",nComprime("Su credito goza el BENEFICIO PUNTUALIDAD. Si es pagado en termino en todas")
			? "   ",nComprime("sus cuotas y mantiene el saldo de su FACIL CARD al dia, "+empresa+" le devol-")
			? "   ",nComprime("vera junto con el pago de la £ltima cuota el monto de $"+alltrim(str(mae_cred->montopunt,10,2))+".-")
			?
		endif
	else
		if mae_cred->codop=="PP " .or. mae_cred->codop=="PPS" 
			? "   ",nComprime("Su credito goza el BENEFICIO PUNTUALIDAD, LA ULTIMA CUOTA NO LA PAGA. Para acceder al mismo ud. deber  abonar")
			? "   ",nComprime("todas y cada una de las cuotas antes del dia 10 (Diez) del mes de vencimiento de las mismas ¢  el  dia  h bil")
			? "   ",nComprime("ANTERIOR. Y si posee saldo en FACIL CARD deber  encontrarse abonado.")
			?
		endif
		if mae_cred->descpunt>0
			//aca ver el texto
			? "   ",nComprime('SU CREDITO GOZA DE BENEFICIO DE "CUOTA PUNTUAL": El importe de su cuota se reducir  a $'+alltrim(str(mae_cred->(impcuota-(impcuota*(mae_cred->descpunt/100))),10,0))+' si es pagado antes')
			? "   ",nComprime("del dia de vencimiento de la misma. Si usted posee otros creditos, deb‚n estar abonados todos los vencimientos")
			? "   ",nComprime('del mes en curso.')
			?
		endif
	endif
	if mae_cred->seguro>0
		? "   ",nComprime('Este credito cuenta con un Seguro de Cobertura de Vida por el saldo deudor.')
		? "   ",nComprime('El seguro consiste en cubrir el saldo adeudado de las cuotas a vencer en caso de fallecimiento del titular.')
		? "   ",nComprime('Para que el seguro tenga validez se deben dar las siguientes condiciones:')
		? "   ",nComprime('   1) Presentar el certificado de defuncion correspondiente.')
		? "   ",nComprime('   2) Tener abonadas todas las cuotas con fecha de vencimiento anterior a la defuncion.')
		? "   ",nComprime('   3) El credito debe estar en cartera activa.')
		? "   ",nComprime('   4) Tener abonadas todas las cuotas del seguro con fecha de vencimiento anterior a la defuncion.')
		?
	endif
   //mover abajo
   //fin mover abajo
	?
	? nNegrita("Recibi el importe "+xmoneda+Str(Mae_Cred->Capital,10,2)+" de conformidad.")
	? nNegrita("Autorizo a FACIL S.A. a descontar las cuotas de este cr‚dito de mis haberes.")
	? nNegrita("La firma del cliente da conformidad a lo expresado ut supra")
	if xuserauto==nil
		xuserauto:= "NA"
		confdat->(dbSetOrder(1))
		confdat->(dbSeek(mae_Cred->codsolic,.f.))
		while confdat->(!Eof() .and. dni==mae_Cred->codsolic)
			if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_Cred->nrocred
				if !empty(confdat->capuserid)
					xuserauto:= confdat->capuserid
				endif
			endif
			confdat->(dbSkip())
		enddo
	endif
	?
	SetComp(.t.)
	setlpi(12)
	?? "+---------------------------------------------------------------------------------------------------------------------+"
	? "|       Operador          |      P/Facil S.A.       |                Cliente                 |      Sello de Caja     |"
	? "|-------------------------+-------------------------+----------------------------------------+------------------------|"
	? "|                         |                         |                                        |                        |"
	? "|                         |                         |                                        |                        |"
	? "|                         |                         |                                        |                        |"
	? "|                         |                         |                                        |                        |"
	? "|                         |                         |                                        |                        |"
	? "|                         |                         |                                        |                        |"
	? "|                         |                         |                                        |                        |"
	? "|"+PadC(n_Whoami(Mae_Cred->UserID),25)+"|"+PadC(if(xuserauto=="NA","",n_Whoami(xuserauto)),25)+"|"+padc(alltrim(mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))),40)+"|                        |"
	? "+---------------------------------------------------------------------------------------------------------------------+"
	if III==2
		? "-----------------------------------------------------------------------------------------------------------------------"
		?
		confdat->(dbSetOrder(1))
		confdat->(dbSeek(mae_Cred->codsolic,.f.))
		while confdat->(!Eof() .and. dni==mae_Cred->codsolic)
			if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_Cred->nrocred
				? "MAXIMO AUTORIZADO $"+alltrim(str(confdat->capauto,10,0))+" "+alltrim(n_whoami(confdat->capuserid))
				if confsue->(cmpreturn(confdat->id,,1,.f.))
					//if confdat->sueldo<>0
					? "RECIBO DE SUELDO $"+alltrim(str(confsue->sueldo,10,2))+" "+alltrim(n_whoami(confsue->saluserid))
					? "LEGAJO: "+alltrim(str(confsue->legajo)),"SECCION: "+alltrim(confsue->seccion),"CARGO: "+alltrim(confsue->cargo),"TURNO: "+alltrim(confsue->turno),"FEC.ING: "+dtoc(confsue->FecIng)
					? "N§ JUB:"+alltrim(confsue->NJUB),"CUIL: "+alltrim(str(confsue->cuil))
				endif
				//ver papeleria
				papelcd->(dbSetOrder(1))
				papelcd->(dbSeek(str(confdat->id),.f.))
				while papelcd->(!eof() .and. conf_id==confdat->id)
					? papeles->(cmpreturn(papelcd->papel_id,{|| alltrim(papeles->papel)+": " },1,.f.))+papelcd->estado+" "+alltrim(papelcd->obs)+" "+dtoc(papelcd->fecha)+" "+papelcd->hora+" "+n_whoami(papelcd->userid)
					papelcd->(dbSkip())
				enddo
			endif
			confdat->(dbSkip())
		enddo
		if !empty(mae_cred->codgara)
			confdat->(dbSetOrder(1))
			confdat->(dbSeek(mae_Cred->codgara,.f.))
			while confdat->(!Eof() .and. dni==mae_Cred->codgara)
				if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_Cred->nrocred
					? "MAXIMO AUTORIZADO $"+alltrim(str(confdat->capauto,10,0))+" "+alltrim(n_whoami(confdat->capuserid))
					if confsue->(cmpreturn(confdat->id,,1,.f.))
						? "RECIBO DE SUELDO $"+alltrim(str(confsue->sueldo,10,2))+" "+alltrim(n_whoami(confsue->saluserid))
						? "LEGAJO: "+alltrim(str(confsue->legajo)),"SECCION: "+alltrim(confsue->seccion),"CARGO: "+alltrim(confsue->cargo),"TURNO: "+alltrim(confsue->turno),"FEC.ING: "+dtoc(confsue->FecIng)
						? "N§JUB: "+alltrim(confsue->NJUB),"CUIL: "+alltrim(str(confsue->cuil))
					endif
					//ver papeleria
					papelcd->(dbSetOrder(1))
					papelcd->(dbSeek(str(confdat->id),.f.))
					while papelcd->(!eof() .and. conf_id==confdat->id)
						? papeles->(cmpreturn(papelcd->papel_id,{|| alltrim(papeles->papel)+": " },1,.f.))+papelcd->estado+" "+alltrim(papelcd->obs)+" "+dtoc(papelcd->fecha)+" "+papelcd->hora+" "+n_whoami(papelcd->userid)
						papelcd->(dbSkip())
					enddo
				endif
				confdat->(dbSkip())
			enddo
		endif
		ur:= 0
		maximo->(dbsetorder(1))
		if maximo->(dbseek(mae_Cred->codsolic,.f.)) 
			while maximo->(!eof() .and. dni==mae_cred->codsolic)
				if (mae_cred->fecalta>=maximo->fecha .and. mae_cred->fecalta<=maximo->vto)
					ur:= maximo->(recno())
				endif	    
				maximo->(dbskip())
			enddo
			if ur>0
				maximo->(dbgoto(ur))
				? "      ****** MAXIMO AUTORIZADO POR "+n_whoami(maximo->userid)+" $"+alltrim(str(maximo->maximo,10,2))+" "+dtoc(maximo->fecha)+" "+alltrim(maximo->obs)
			endif
		endif
	endif
	setlpi()
	SetComp(.f.)
	if mae_oper->mutual .and. III==2
		? "----------------------------------------------------------------------------"
		? "AUTORIZACION A",alltrim(mae_oper->Descrip),"PARA DESCUENTO DE HABERES DE CUOTAS"
		? "ADEUDADAS A FACIL S.A."
		?
		? "SE¥ORES:"
		? alltrim(mae_oper->Descrip)
		?
		? "Por la presente autorizo a descontar de mis  haberes  mensuales  las  cuotas"
		? "adeudadas por el credito personal designado como "+padr(mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))),12,"-")+" obtenido en la"
		? "firma FACIL S.A., como asi tambi‚n que en caso de despido o renuncia autori-"
		? "zo a descontar la totalidad del saldo adeudado."
		?
		?
		?
		? "         -------------     --------------      ---------"
		? "             FIRMA           ACLARACION           DNI"
	endif
	if iii==1
		? "   Estimado cliente: usted puede abonar este credito en efectivo o tarjeta de"
		? "   debito en nuestras oficinas Av Olmos 20 2do SubSuelo o San Martin 180 L.60"
		? "   O bien puede efectuar transferencia bancaria en las siguientes cuentas:"
		? "   Banco Macro: ALIAS: FACIL.PLATA.DINERO - CC$ 375400007008334"
		? "   Banco Roela: ALIAS: FACIL.PRESTAMOS"
		? "   Si efectua una transferencia bancaria, debe informar por mail a:"
		? "   facilcardsa@gmail.com adjuntando el comprobante y colocando su  numero  de"
		? "   DNI, nombre completo y hacer referencia al numero de credito "+mae_Cred->(AllTrim(codop)+"-"+AllTrim(Str(nrocred)))
   else
      //bloque nuevo
      ?
      if mae_cred->Cargos>0 .or. mae_cred->seguro>0 .or. mae_cred->sellado>0
         ? "Otros Cargos"
      endif
      if mae_cred->Sellado>0
         ? "Sellado:",nNegrita(alltrim(str(mae_cred->sellado,10,2)))
      endif
      if mae_cred->Cargos>0
         ? "Cargos por otorgamiento:",nNegrita(alltrim(str(mae_cred->Cargos,10,2)))
      endif
      if mae_cred->seguro>0
         ? "Seguro de Vida: "+nNegrita(alltrim(str(mae_cred->seguro,10,2))),"por",nNegrita(Str(Mae_Cred->Cuotas,2)),"cuotas."
      endif  
      ?
      //movido de arribo
      if !empty(mae_cred->cheque) //Mae_Cred->Pagado>1000
         if "^"+AllTrim(mae_cred->cheque)+"^"$"^BONOS^EFE^"
            if Mae_Cred->bpagado<>0
               if Mae_Cred->bPagado>0
                  ? nNegrita("     Pagado con BONOS: "+AllTrim(Str(Mae_Cred->bpagado,10,2))+".-")
               else
                  ? nNegrita("     Cobrar BONOS: "+AllTrim(Str(-Mae_Cred->bpagado,10,2))+".-")
               endif
            endif
            if Mae_Cred->PPagado<>0
               if Mae_Cred->PPagado>0
                  ? nNegrita("     Pagado con PESOS: "+AllTrim(Str(Mae_Cred->(ppagado-montotr),12,2))+".-")
               else
                  ? nNegrita("     Cobrar PESOS: "+AllTrim(Str(-Mae_Cred->ppagado,12,2))+".-")
               endif
            endif
            if Mae_Cred->DPagado<>0
               if Mae_Cred->DPagado>0
                  ? nNegrita("     Pagado con DOLARES: "+AllTrim(Str(Mae_Cred->Dpagado,10,2))+".-")
               else
                  ? nNegrita("     Cobrar DOLARES: "+AllTrim(Str(-Mae_Cred->Dpagado,10,2))+".-")
               endif
            endif
         else
            ? nNegrita("     Monto en Cheque: "+xmoneda+AllTrim(Str(Mae_Cred->PPagado,10,2))+". Ch. N§: "+mae_cred->cheque+".-")
            if Mae_Cred->DPagado<>0
               if Mae_Cred->DPagado>0
                  ? nNegrita("     Pagado con DOLARES: "+AllTrim(Str(Mae_Cred->Dpagado,10,2))+".-")
               else
                  ? nNegrita("     Cobrar DOLARES: "+AllTrim(Str(-Mae_Cred->Dpagado,10,2))+".-")
               endif
            endif
            if Mae_Cred->BPagado<>0
               if Mae_Cred->BPagado>0
                  ? nNegrita("     Pagado con BONOS: "+AllTrim(Str(Mae_Cred->Bpagado,10,2))+".-")
               else
                  ? nNegrita("     Cobrar BONOS: "+AllTrim(Str(-Mae_Cred->Bpagado,10,2))+".-")
               endif
            endif
         endif
      else
         lgca:= .f.
         if Mae_Cred->Descontar>0.001 
            //ver si hay algun recibo con gca
            auxirec:= alltrim(mae_cred->recibos)
            while .t.
               pcoma:= at(",",auxirec)
               if pcoma==0
                  auxirec1:= padr(auxirec,14)
                  //ver si auxirec1 es recibo de descuento
                  if rec_fac->(cmpreturn(dtos(mae_cred->fecalta)+auxirec1,,1,.f.))
                     if rec_fac->gca>0
                        lgca:= .t.
                     endif
                  endif
                  exit
               else
                  auxirec1:= padr(left(auxirec,pcoma-1),14)
                  auxirec:= substr(auxirec,pcoma+2)
                  //ver si auxirec1 es recibo de descuento 
                  if rec_fac->(cmpreturn(dtos(mae_cred->fecalta)+auxirec1,,1,.f.))
                     if rec_fac->gca>0
                        lgca:= .t.
                        exit
                     endif
                  endif
               endif   	 
            enddo
         endif   
         if !lgca
            if Mae_Cred->PPagado<>0
               if Mae_Cred->PPagado>0
                  ? nNegrita("     Pagado con PESOS: "+AllTrim(Str(Mae_Cred->(ppagado-montotr),12,2))+".-")
               else
                  ? nNegrita("     Cobrar PESOS: "+AllTrim(Str(-Mae_Cred->ppagado,12,2))+".-")
               endif
            endif
            if Mae_Cred->DPagado<>0
               if Mae_Cred->DPagado>0
                  ? nNegrita("     Pagado con DOLARES: "+AllTrim(Str(Mae_Cred->Dpagado,10,2))+".-")
               else
                  ? nNegrita("     Cobrar DOLARES: "+AllTrim(Str(-Mae_Cred->Dpagado,10,2))+".-")
               endif
            endif
            if Mae_Cred->BPagado<>0
               if Mae_Cred->BPagado>0
                  ? nNegrita("     Pagado con BONOS: "+AllTrim(Str(Mae_Cred->Bpagado,10,2))+".-")
               else
                  ? nNegrita("     Cobrar BONOS: "+AllTrim(Str(-Mae_Cred->Bpagado,10,2))+".-")
               endif
            endif
         endif
      endif
      if mae_cred->montotr>0
         _banco:= ''
         if mae_cred->transf=="R"
            _banco:= 'Banco Roela'
         endif
         if mae_cred->transf=="M"
            _banco:= 'Banco Macro'
         endif
         ? nNegrita("     Pagado con Transferencia Bancaria: "+AllTrim(Str(Mae_Cred->montotr,12,2))+".- "+_banco)
         ? nNegrita("     Cuenta Bancaria: "+mae_cred->cta_banc+" CBU: "+mae_cred->cbu)
         ? nNegrita("     Alias: "+mae_cred->alias)
      endif
      if Mae_Cred->Descontar>0.001
         ? nNegrita("     Importes descontados en recibo(s) n§"+mae_cred->recibos)
      endif  
      //fin bloque nuevo
	endif
	Eject()
endFor
if __rpv
	endprn(1,.f.,,,,'/datos/sistema/splaser/fact')
else
    if lpdf
		EndPrint(,,"factura.pdf","MPTRAY")
    else
		EndPrint(,,,"MPTRAY")
    endif
endif
Return

Function valiAutor(DNAUTOR,COD,SDNI,GDNI,CAPI,CUOT,MCUOT)
if Empty(dnAutor)
	Return .t.
else
	if autoriza->(cmpreturn(dNAutor,,1,.f.)) .and. empty(autoriza->nrocred) .and. empty(autoriza->codopcre)
		COD:=   autoriza->codop
		SDNI:=  autoriza->codigo
		GDNI:=  0
		CAPI:=  autoriza->capital
		CUOT:=  autoriza->cuotas
		MCUOT:= autoriza->(total/cuotas)
		// redibujo los gets
		ReDrawGet(getList)
		return .t.
	else
		Error("AUTORIZACION NO EXISTE","O AUTORIZACION YA UTILIZADA")
		COD:=   '   '
		SDNI:=  0
		GDNI:=  0
		CAPI:=  0
		CUOT:=  0
		MCUOT:= 0
		ReDrawGet(getList)
		return .f.
	endif
endif


Function GetFecVenc()
local dd:=mm:=aa:= 0
if Day(myDate())>Mae_oper->DiaCorte
	dd:= mae_oper->DiaVenc
	mm:= Month(myDate())+Mae_oper->Periodo+1
	aa:= year(myDate())
else
	dd:= mae_oper->DiaVenc
	mm:= Month(myDate())+Mae_oper->Periodo
	aa:= year(myDate())
endif
if mm>12
	mm-=12
	aa++
endif
Return aToD({dd,mm,aa})

Function GetTasa(Cod,Cuot)
Return val(Mae_Tas->(cmpReturn(cod+Str(cuot,2),{|| TasaInt},1,.f.)))

Function ValiCuot(Cod,Cuot,_capi,_dni,fpv)
Local rta := .f.
Local mcuot:= 0
Local _scr
local aDispo
local _error:= ""
mae_oper->(cmpreturn(cod,,1,.f.))
rta := Mae_Tas->(cmpReturn(cod+Str(cuot,2),,1,.f.)) .and. Cuot<=Mae_Oper->maxcuotas
if rta .and. (left(cod,2)=="CE" .or. cod=="AE ") .and. _capi<>nil
    //ver si para este capital para este dni y para estas cuotas hay limite disponible
    MCUOT:= Round((_capi*(1+(CUOT*mae_tas->tasaint)))/CUOT,2)
    _scr:= savescreen()
    nRecu(15,5,26,75)
    @ 11,23 Say str(mcuot,10,2)+"  "+str(mcuot*cuot,10,2)
    if _dni>0
		aDispo:= creddispo(_dni,.t.,fpv)
	endif
    mae_oper->(cmpreturn(cod,,1,.f.)) //para volver a posicionar a mae_oper
    _error:= ""
    if _dni>0
		if aDispo[1]<=mcuot
			_error+= "Cuota Exedida"
			rta:= .f.
		endif
		if aDispo[2]<=mcuot*cuot
			if !empty(_error)
				_error+= "|"
			endif
			_error+= "Total Exedido"
			rta:= .f.
		endif
	endif
	if _capi<mae_oper->capmin
		if !empty(_error)
			_error+= "|"
		endif
		_error+= "Retiros minimo ("+alltrim(str(mae_oper->capmin,15,2))+")"
		rta:= .f.
    else
		if _dni>0
			if (round(mae_oper->capmax-aDispo[3],2))<_capi
				if !empty(_error)
					_error+= "|"
				endif
				_error+= "Retiros en Efectivo Exedidos Disp: "+alltrim(str(mae_oper->capmax-aDispo[3],15,2))
				rta:= .f.
			endif
		endif
    endif
    @ 25,6 Say _error
    ninkey(0)
    restore screen from _scr
endif
return rta


Function ValiCapi(capi,cod,xcapauto,xuserauto,xdni)
Local rta:= .f.
Local getlist:= {}
local userant
local usernew
local xcargaauto
local xcapaux
local scr:= saveScreen()
mae_oper->(cmpReturn(cod,,1,.f.))
if left(cod,2)=="CE" .or. cod=="AE "
    //son creditos express
    //se autoriza igual que un adelanto
    //el capital se compara contra el maximo autorizado para CE, esto se hace mas abajo
    //el monto de cuota y el saldo se comparan contra el disponible mensual y total
    //luego de cargar la cantidad de cuotas
endif
if xcapauto<>nil
   if xuserauto!="NA"
      if xcapauto<>-1
         if capi>xcapauto
            if Confirm("El capital maximo autorizado es de $"+str(xcapauto,10,0),{"Continuar","Modificar"})==2
               userant:= n_userid()
               usernew:= userant
               xcargaauto:= .f.
               if n_login()
                  if Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
                     xcargaauto:= .t.
                  endif
                  usernew:= n_userid()
               endif
               n_ReLogin(userant)
               if xcargaauto
                  xcapaux:= xcapauto
                  nRecu(5,5,10,70)                                          
                  @ 6,6 Say "MONTO MAXIMO AUTORIZADO:" get xcapaux Picture "9999999999" valid xcapaux >= capi
                  Read
                  restore screen From scr
                  if lastkey()<>27
                     if xcapaux>=0
                        confdat->(dbSetOrder(1))
                        if confdat->(dbSeek(xdni,.f.,.t.))
                           confdat->(nrlock())
                           confdat->capauto:= xcapaux
                           confdat->capuserid:= usernew
                           confdat->(dbunlock())
                           confdat->(dbCommit())
                           xcapauto:= confdat->capauto
                           xuserauto:= confdat->capuserid
                        else
                           rta:= .f.
                           return .f.
                        endif
                     else
                        rta:= .f.
                        return .f.
                     endif
                  else
                     rta:= .f.
                     return .f.
                  endif
               else
                  rta:= .f.
                  return .f.
               endif
            else
               rta:= .f.
               return .f.
            endif
         endif
      endif
   endif
endif
if rangos(capi,mae_oper->capmin,mae_oper->capmax)
   if mae_oper->rango>0
      if round(capi/mae_oper->rango,2)==round(int(capi/mae_oper->rango),2)
         rta:= .t.
      endif
   else
      rta:= .t.
   endif
endif
if !rta
   Error("CAPITAL NO REGISTRADO","VERIFIQUE")
else
   if cod=="RM "
      //ver si hay saldo disponible
      xcredrm:= -(getsaldorm())
      if (xcredrm+capi) > param->rmdispo
         Error("Monto excedido para prestamos RM","Disponible: "+str(param->rmdispo-xcredrm,10,2))
	 rta:= .f.
      endif
      //
   endif
endif
Return rta

Function AyuCliCarga(x,TITU,Fila,Columna,lAmigo,forzado)
local rta:= AyuCli(@x)
ifnil(@forzado,.f.)
if rta
   if uif->(cmpreturn(x,,1,.f.))
      Error("Persona no autorizada por FACIL")
      rta:= .f.
   else
      rta:= CtrlDNI(x,,forzado)
      if Rta
         Modi_Cli(@x,TITU)
      endif
   endif
else
   rta:= Carga_cli(@X,TITU,lAmigo,forzado)
endif
if rta
   Say(MAE_CLI->NOMBRE,Fila,Columna)
else
   Say(Space(30),Fila,Columna)
endif
Return rta

Function AyuCli(x)
local rta
if Empty(x)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'|'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      x:= MAE_CLI->CODIGO
      _UltDni:= x
      if uif->(cmpreturn(x,,1,.f.))
         Error("Persona no autorizada por FACIL")
	      return .f.
      endif      
      return .t.
   else
      return .f.
   endif
endif
rta:= mae_cli->(cmpReturn(x,,1,.f.))
_ultdni:= x
if uif->(cmpreturn(x,,1,.f.))
   Error("Persona no autorizada por FACIL")
   rta:= .f.    
endif      
return rta

Function ayuMotivoRes(x)
if Empty(x)
   if Ayuda2("CODIGO DESCRIPCION","STR(CODIGO)+'|'+DESCRIP",,"MAE_RES",{{"NOMBRE:",2},{"CODIGO:",1}})
      x:= MAE_RES->CODIGO
      return .t.
   else
      return .f.
   endif
endif
Return mae_res->(cmpReturn(x,,1,.f.))


Function AyuEmpre(x)
local ok7
local ok8
local scr
local dCuit:= space(11)
local GetList:= {}
nEmp:= Space(20)
nDom:= Space(20)
if Empty(x)
   ok7:= SetKey(K_F7,{|| buscaempresa()})
   ok8:= SetKey(K_F8,{|| buscacompempresa()})
   if Ayuda2("CODIGO    RAZON SOCIAL  DOMICILIO      OBS.","STR(CODIGO)+'|'+PadR(AllTrim(NOMBRE)+'/'+AllTrim(DOMICILIO)+'/'+AllTrim(DescSit(SITUACION))+'/'+DTOC(FECHA)+'/'+AllTrim(OBS),60)",,"EMPRESAS",{{"NOMBRE:",2},{"CODIGO:",1},{"DOMIC.:",3}})
      x:= EMPRESAS->CODIGO
      if Empresas->Situacion>0
         Error("Atencion:"+Empresas->Nombre,"Sit.:"+AllTrim(DescSit(Empresas->Situacion))+" - "+Dtoc(Empresas->Fecha),"Observ.:"+Empresas->Obs)
      elseif !Empty(Empresas->Obs)
         Error("Atencion:"+Empresas->Nombre,"Observ.:"+Empresas->Obs)
      endif
      empresas->(dbClearFil())
      setkey(K_F7,ok7)
      setkey(K_F8,ok8)
      return .t.
   else
      empresas->(dbClearFil())
      setkey(K_F7,ok7)
      setkey(K_F8,ok8)
      return .f.
   endif
else
   Rta:= empresas->(cmpReturn(x,,1,.f.))
   if Rta
      if Empresas->Situacion>0
         Error("Atencion:"+Empresas->Nombre,"Situaci¢n:"+DescSit(Empresas->Situacion),"Fecha:"+Dtoc(Empresas->Fecha))
      endif
   endif
   if rta
      if empty(empresas->cuit)
         scr:= saveScreen()
         dCuit:= empresas->cuit
         nRecu(5,5,7,23)
         @ 6,6 Say "Cuit:" get dCuit
         read
         if lastkey()==13
            empresas->(nrlock())
            empresas->cuit:= dcuit
            empresas->(dbunlock())
            empresas->(dbcommit())
         endif
         restore screen from scr
      endif
   endif
   Return Rta
endif

Function BuscaEmpresa()
local scr:= saveScreen(),ok,getlist:= {}
ok:= setkey(K_F7,nil)
While .t.
   nRecu(10,10,13,75)
   @ 11,11 Say "EMPRESA:" get nEmp Picture "@!"
   @ 12,11 Say "DOMICILIO:" get nDom Picture "@!"
   Read
   if lastkey()==27
      empresas->(dbClearFil())
      exit
   endif
   do case
   case !empty(nEmp) .and. !empty(nDom)
       empresas->(dbSetFilter({|| AllTrim(nEmp)$Nombre .or. AllTrim(nDom)$Domicilio}))
   case !empty(nDom)
       empresas->(dbSetFilter({|| AllTrim(nDom)$Domicilio}))
   otherwise
       empresas->(dbSetFilter({|| AllTrim(nEmp)$Nombre}))
   endcase
   empresas->(dbGoTop())
   exit
enddo
setkey(K_F7,ok)
Restore Screen From scr
keyboard(chr(K_CTRL_PGUP))
Return

Function BuscaCompEmpresa()
local scr:= saveScreen(),ok,getlist:= {}
local i,aStr
local clr:= mae_cli->(recno())
local crr:= mae_cred->(recno())
ok:= setkey(K_F8,nil)
While .t.
   _xempre:= empresas->codigo
   aDni:= {}
   aStr:= {}
   mendesde("filtrando datos")
   mae_cred->(dbEval({|| xdni:= if(emprecod==_xempre,codsolic,codgara),if(aScan(aDni,xdni)==0,aAdd(aDni,xdni),nil)},{|| emprecod==_xempre .or. empregar==_xempre }))
   menhasta()
   if len(aDni)==0
      Error("Empresa sin creditos otorgados")
   else
      for i:= 1 to len(aDni)
         aAdd(aStr,mae_cli->(cmpreturn(adni[i],{|| nombre},1,.f.)))
      endfor
      Confirm("Compa¤eros de Trabajo",aStr,4,4,"M")
   endif
   exit
enddo
mae_cli->(dbGoto(clr))
mae_cred->(dbGoto(crr))
setkey(K_F8,ok)
Restore Screen From scr
Return

************************
Function Carga_Cli(x,titu,lAmigo,forzado)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dCasada:= SPACE(15)
Local dBarrio:= 0
Local dDomicilio:= SPACE(40)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dPais:= 54
Local dCelular:= 0
Local dLocalidad:= Space(20)
Local dEmail:= Space(40)
Local dEmpleo:= 0
Local dEmpleo2:= -1
Local dTipoDoc:= 3
Local dSexo:= " "
Local dFecNac:= ctod('')
Local dAmigo:= 0
Local dApeCas:= space(15)
Local dEstCiv:= 0
Local dTipo:= " "
Local nKnow
Local aKnow
Local xOk
Local aBienes:= {}
Local aAutonomo:= nil
ifnil(@forzado,.f.)
if !empty(x)
   if uif->(cmpreturn(x,,1,.f.))
      Error("Persona no autorizada por FACIL")
      return .f.
   else
      if !CtrlDNI(x,,forzado)
         Return .f.
      endif
      if mae_cli->(cmpReturn(X,,1,.f.))
         Return Modi_cli(@x,TITU)
      endif
   endif
else
   Return .f.
endif
//buscar en confdat
auxbarrio:= space(30)
confdat->(dbsetorder(1))
if confdat->(dbseek(x,.f.,.t.))
   //prueba 20872853
   dNombre:= padr(alltrim(confdat->nombre),30)
   dSexo:= confdat->sexo
   dDomicilio:= padr(alltrim(confdat->domicilio),40)
   dLocalidad:= padr(alltrim(confdat->localidad),20)
   dTelefono:= padr(alltrim(confdat->telefono),15)
   dPais:= confdat->pais
   dCelular:= confdat->celular
   dEmail:= padr(alltrim(confdat->email),40)
   auxbarrio:= confdat->barrio
endif
esautonomo1:= .f. //empresas->rubro==5
esautonomo2:= .f. //empresas->rubro==5
nRecu(10,10,25,78)
@ 10,12 Say Titu color nGetColor(6)
@ 11,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@ 11,45 Say "TIPO:"                 Color nGetColor(6) Get dTipoDoc   Picture "9"          Valid ayutipdoc(@dtipodoc)
@ 12,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
@ 13,60 Say "E.CIV.:" Color nGetColor(6) Get dEstCiv Picture "9" Valid ayuEstCiv(@dEstCiv)
@ 13,11 Say "SEXO:" Color nGetColor(6) Get dsexo      Picture "!"          Valid dSexo$"FM"
@ 13,19 Say "APE.CAS.:" Color nGetColor(6) Get dApeCas Picture "@!"        WHEN dSexo=="F" .and. dEstCiv<>1
@ 13,45 Say "F.NAC.:" Color nGetColor(6) Get dFecNac
@ 14,37 Say left(auxbarrio,25)
@ 14,11 Say "BARRIO..............:" Color nGetColor(6) Get dBarrio    Picture "9999"       Valid {|| xx:= ayuBarrio2(@dBarrio,auxBarrio),xx:= if(!xx,xx:=Carga_Barrios(@dBarrio,auxBarrio),xx), if(xx,Say(BARRIOS->DESCRIP,14,37),Say(Space(25),14,37)), xx}
@ 15,11 Say "DOMICILIO...........:" Color nGetColor(6) Get dDomicilio Picture "@!"         Valid !Empty(dDomicilio)
@ 16,11 Say "C.POSTAL............:" Color nGetColor(6) Get dCodPost   Picture "9999999999" Valid !Empty(dCodPost)
@ 17,11 Say "TELEFONO............:" Color nGetColor(6) Get dTelefono  Picture "@!"
@ 17,49 Say "CELULAR: +"
@ 17,59 Get dpais Picture "9999" valid dpais >= 0
@ 17,63 Get dcelular Picture "9999999999" valid lastkey()==K_UP .or. len(alltrim(str(dcelular)))==10 when dpais>0
@ 18,11 Say "LOCALIDAD...........:" Color nGetColor(6) Get dLocalidad Picture "@!"         Valid !Empty(dLocalidad)
@ 19,11 Say "EMAIL...............:" Color nGetColor(6) Get dEMail     Picture "@!@S30" valid alltrim(demail)=="SIN MAIL" .or.  (empty(demail) .or. (len(alltrim(demail))>7 .and. "@"$demail .and. "."$demail))
@ 20,11 Say "[A]ctivo/[J]ubilado/[P]ensionado:" Color nGetColor(6) Get dTipo Picture "!" valid dTipo$"AJP"
@ 21,11 Say "EMPLEO1:" Color nGetColor(6) Get dEmpleo    Picture "999999"      valid {|| xx:= ayuEmpre(@DEmpleo),xx:= if(!xx,xx:=Carga_Empre(@dEmpleo),xx),esautonomo1:= empresas->rubro==5, if(xx,Say(EMPRESAS->NOMBRE,21,27),Say(Space(30),21,27)), xx}
@ 22,11 Say "EMPLEO2:" Color nGetColor(6) Get dEmpleo2   Picture "999999"      valid {|| xx:= dempleo2==-1 .or. ayuEmpre(@DEmpleo2),xx:= if(!xx,xx:=Carga_Empre(@dEmpleo2),xx),esautonomo2:= empresas->rubro==5, if(xx .and. dempleo2>0,Say(EMPRESAS->NOMBRE,22,27),Say(Space(30),22,27)), xx}
if lAmigo<>nil .and. lAmigo
   @ 23,11 Say "PRESENTADO POR......:" Color nGetColor(6) Get dAmigo     Picture "99999999"   valid ctrlamigo(@damigo)
endif
dCBU:= space(22)
@ 24,11 Say "CBU/CVU:" Color nGetColor(6) Get dCBU   Picture "9999999999999999999999" valid len(strtran(dCBU," ",""))==22 .or. empty(dCBU)
nKnow:= 1
aKnow:= {{"TV      ",1},;
         {"DIARIO  ",2},;
         {"DIA.BOL.",11},;
         {"RADIO   ",3},;
         {"CARTA   ",4},;
         {"AMIGO   ",5},;
         {"PROMOTOR",6},;
         {"INTERNET",7},;
         {"VIDRIERA",8},;
         {"COMERCIO",10},;
         {"OTROS   ",9}}
/*	
@ 14,62 Say "COMO NOS CONOCIO" Color nGetColor(6)
@ 15,65,20,77 Get nKnow listBox aKnow ScrollBar
*/
Read
xok:= lastkey()!=27
if xok
   cargabienes(x,@aBienes)
    if esautonomo1 .or. esautonomo2
	cargaautonomo(x,@aAutonomo)
	xok:= aAutonomo<>nil
    endif
endif
if xok .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1
   mae_cli->(ndbAppend())
   replace mae_cli->codigo     with X
   replace mae_cli->nombre     with dNombre
   replace mae_cli->apecas     with dApeCas
   replace mae_cli->estciv     with dEstCiv
   replace mae_cli->barrio     with dBarrio
   replace mae_cli->domicilio  with dDomicilio
   replace mae_cli->codpost    with dCodPost
   replace mae_cli->telefono   with dTelefono
   replace mae_cli->pais       with dPais
   replace mae_cli->celular    with dCelular
   replace mae_cli->localidad  with dLocalidad
   replace mae_cli->email      with dEmail
   replace mae_cli->EmpreCod   with dEmpleo
   if dEmpleo2>0
      replace mae_cli->EmpreCod2   with dEmpleo2
   endif
   empresas->(cmpreturn(dEmpleo,,1,.f.))
   replace mae_cli->TRAB with empresas->nombre
   replace mae_cli->DIRT with alltrim(empresas->domicilio)+" "+BARRIOS(Empresas->Barrio)
   replace mae_cli->CODT with empresas->CodPost
   replace mae_cli->TELT with empresas->telefono
   replace mae_cli->SEXO with dSexo
   replace mae_cli->FECNAC With dFecNac
   replace mae_cli->TIPODOC with dTipoDoc
   replace mae_cli->CONOCIO with aknow[nKnow,2]
   replace mae_cli->ALTA with myDate()
   if lAmigo<>nil .and. lAmigo
      replace mae_cli->AMIGO with damigo
   endif
   replace mae_cli->tipo with dtipo
   replace mae_cli->CBU with dCBU
   grababienes(x,aBienes)
   if esautonomo1 .or. esautonomo2
      grabaautonomo(x,aAutonomo)
   endif
   mae_Cli->(ndbunlock())
   mae_cli->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

Procedure cargaautonomo(x,aAutonomo)
local ascr:= savescreen()
local xp1:= xp2:= xp3:= "  /  " //ctod("")
local xm1:= xm2:= xm3:= 0
local xcat:= "    "
local getlist:= {}
local ultper1
local ultper2
local ultper3
local xl1:= xl2:= xl3:= space(15)
aAutonomo:= nil
while .t.

    ultper1:= fstday(fstday(mydate())-45)
    ultper2:= fstday(ultper1-1)
    ultper3:= fstday(ultper2-1)

    nRecu(5,5,18,60,"ULTIMOS 3 PAGOS DE AUTONOMOS")
    @ 8,6 Say "Ultimo Pago Fecha:" Get xp1 Picture "99/99" valid {|| auxfec:= ctod("01/"+xp1), !empty(auxfec) .and. auxfec<=fstday(mydate()) .and. auxfec>=ultper1 }
    @ 9,6 Say "            Monto:" Get xm1 valid xm1 > 0
    @10,6 Say "            Lugar:" Get xl1 valid !empty(xl1) Picture "@!"
    @11,6 Say "Penultimo...Fecha:" Get xp2 Picture "99/99" when {|| xp2:= substr(dtoc(fstday(ctod("01/"+xp1)-1)),4),.f.}
    @12,6 Say "            Monto:" Get xm2 valid xm2 > 0
    @13,6 Say "            Lugar:" Get xl2 valid !empty(xl2) when {|| xl2:= xl1,.t.} Picture "@!"
    @14,6 Say "Antepenult..Fecha:" Get xp3 Picture "99/99" when {|| xp3:= substr(dtoc(fstday(ctod("01/"+xp2)-1)),4),.f.}
    @15,6 Say "            Monto:" Get xm3 valid xm3 > 0
    @16,6 Say "            Lugar:" Get xl3 valid !empty(xl3) when {|| xl3:= xl2,.t.} Picture "@!"
    @17,6 Say "Categoria:" Get xcat Picture "@!" valid !empty(xcat)
    read
    if lastkey()==K_ENTER
	aAutonomo:= {ctod("01/"+xp1),xm1,ctod("01/"+xp2),xm2,ctod("01/"+xp3),xm3,xcat,xl1,xl2,xl3}
	exit
    endif
enddo
restore screen from ascr
return

Procedure grabaautonomo(x,aAutonomo)
autonomo->(ndbappend())
autonomo->userid:= n_userid()
autonomo->dni:= x
autonomo->fecha:= date()
autonomo->fecha1:= aAutonomo[1]
autonomo->monto1:= aAutonomo[2]
autonomo->fecha2:= aAutonomo[3]
autonomo->monto2:= aAutonomo[4]
autonomo->fecha3:= aAutonomo[5]
autonomo->monto3:= aAutonomo[6]
autonomo->categoria:= aAutonomo[7]
autonomo->lugar1:= aAutonomo[8]
autonomo->lugar2:= aAutonomo[9]
autonomo->lugar3:= aAutonomo[10]
autonomo->(dbcommit())
autonomo->(dbunlock())
return

Function Ctrlamigo(damigo)
local xxok
if dAmigo==0
   return .t.
else
   if ayucli(@dAmigo)
      //controlar que el presentador tenga credito o tarjeta
      xxok:= .f.
      while .t.
         if tarjetas->(cmpreturn(damigo,,1,.f.))
            xxok:= .t.
            exit
         endif
         if tarjetas->(cmpreturn(damigo,,4,.f.))
            xxok:= .t.
            exit
         endif
         if btarjeta->(cmpreturn(damigo,,1,.f.))
            xxok:= .t.
            exit
         endif
         if btarjeta->(cmpreturn(damigo,,4,.f.))
            xxok:= .t.
            exit
         endif
         if mae_Cred->(cmpreturn(damigo,,1,.f.))
            xxok:= .t.
            exit
         endif
         if mae_Cred->(cmpreturn(damigo,,2,.f.))
            xxok:= .t.
            exit
         endif
         exit
      enddo
      return xxok
   else
      return .f.
   endif
endif
return .f.


Function ayutipdoc(xtipodoc)
local aTipos:= {;
"1 - Libreta de Enrolamiento ",;
"2 - Libreta Civica          ",;
"3 - DNI                     ",;
"4 - Cedula de Identidad     ",;
"5 - Pasaporte               ",;
"6 - Certificado de Migraci¢n";
}
xtipodoc:= Confirm("Tipos de Doc.",aTipos,3,42,"M",,xtipodoc)
return rangos(xtipodoc,1,6)


Function ayuEstCiv(xEstCiv)
local aTipos:= {;
"1 - Soltero                 ",;
"2 - Casado                  ",;
"3 - Divorciado              ",;
"4 - Separado                ",;
"5 - Viudo                   ",;
"6 - Concubinato             ";
}
xEstCiv:= Confirm("Estado Civil.",aTipos,3,42,"M",,xEstCiv)
return rangos(xEstCiv,1,6)


************************
Function Modi_Cli(x,TITU,impre)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dApeCas:= Space(15)
Local dEstCiv:= 0
Local dBarrio:= 0
Local dDomicilio:= SPACE(40)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dLocalidad:= Space(20)
Local dEmail:= Space(40)
Local dTipoDoc:= 0
Local dSexo:= " "
Local dFecNac:= ctod('')
Local aBienes:= {}
Local ximp
local gl
local __scr
ifnil(@impre,.f.)
if empty(x)
   Return .f.
endif
if !mae_cli->(cmpReturn(X,,1,.f.))
   Return .f.
endif
dNombre:= mae_cli->nombre
dApeCas:= mae_cli->apecas
dEstCiv:= mae_cli->estciv
dBarrio:= mae_cli->barrio
dDomicilio:= mae_cli->domicilio
dCodPost:= mae_cli->codpost
dTelefono:= mae_cli->Telefono
dLocalidad:= mae_cli->Localidad
dEmail:= mae_cli->EMail
dEmpleo:= mae_cli->EmpreCod
dEmpleo2:= mae_cli->emprecod2
if dEmpleo2==0
   dEmpleo2:= -1
endif
dSexo:= mae_cli->SEXO
dFecNac:= mae_cli->FECNAC
dTipoDoc:= mae_cli->TIPODOC
dTipo:= mae_cli->tipo
dCelular:= mae_cli->celular
dPais:= mae_cli->pais
dCBU:= mae_cli->CBU

if empty(dpais)
    dpais:= 54
endif

esautonomo1:= .f.
esautonomo2:= .f.

nRecu(5,10,19,75)
@  5,12 Say Titu color nGetColor(6)
@  6,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@  6,45 Say "TIPO:"                 Color nGetColor(6) Get dTipoDoc   Picture "9"          Valid ayutipdoc(@dtipodoc)
@  7,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
@  8,60 Say "E.CIV.:" Color nGetColor(6) Get dEstCiv Picture "9" Valid ayuEstCiv(@dEstCiv)
@  8,11 Say "SEXO:" Color nGetColor(6) Get dsexo      Picture "!"          Valid dSexo$"FM"
@  8,19 Say "APE.CAS.:" Color nGetColor(6) Get dApeCas Picture "@!"        WHEN dSexo=="F" .and. dEstCiv<>1
@  8,45 Say "F.NAC.:" Color nGetColor(6) Get dFecNac
@  9,11 Say "BARRIO..............:" Color nGetColor(6) Get dBarrio    Picture "9999"       Valid {|| xx:= ayuBarrio2(@dBarrio),xx:= if(!xx,xx:=Carga_Barrios(@dBarrio),xx), if(xx,Say(BARRIOS->DESCRIP,9,37),Say(Space(25),9,37)), xx}
@ 10,11 Say "DOMICILIO...........:" Color nGetColor(6) Get dDomicilio Picture "@!"         Valid !Empty(dDomicilio)
@ 11,11 Say "C.POSTAL............:" Color nGetColor(6) Get dCodPost   Picture "9999999999" Valid !Empty(dCodPost)
@ 12,11 Say "TELEFONO............:" Color nGetColor(6) Get dTelefono  Picture "@!"
@ 12,49 Say "CELULAR: +"
@ 12,59 Get dpais Picture "9999" valid dpais >= 0
@ 12,63 Get dcelular Picture "9999999999" valid lastkey()==K_UP .or. len(alltrim(str(dcelular)))==10 when dpais>0
@ 13,11 Say "LOCALIDAD...........:" Color nGetColor(6) Get dLocalidad Picture "@!"         Valid !Empty(dLocalidad)
@ 14,11 Say "EMAIL...............:" Color nGetColor(6) Get dEMail     Picture "@!"
@ 15,11 Say "EMPLEO1:" Color nGetColor(6) Get dEmpleo    Picture "999999"      valid {|| xx:= ayuEmpre(@DEmpleo),xx:= if(!xx,xx:=Carga_Empre(@dEmpleo),xx),esautonomo1:= empresas->rubro==5, if(xx,Say(EMPRESAS->NOMBRE,15,27),Say(Space(30),15,27)), xx .and. !empty(dEmpleo)}
@ 16,11 Say "EMPLEO2:" Color nGetColor(6) Get dEmpleo2   Picture "999999"      valid {|| xx:= dempleo2==-1 .or. ayuEmpre(@DEmpleo2),xx:= if(!xx,xx:=Carga_Empre(@dEmpleo2),xx),esautonomo2:= empresas->rubro==5 .and. xx .and. dempleo2<>-1, if(xx .and. dempleo2<>-1,Say(EMPRESAS->NOMBRE,16,27),Say(Space(30),16,27)), xx .and. !empty(dEmpleo2)}
@ 17,11 Say "[A]ctivo/[J]ubilado/[P]ensionado:" Color nGetColor(6) Get dTipo Picture "!" valid dTipo$"AJP"
@ 18,11 Say "CBU/CVU:" Color nGetColor(6) Get dCBU   Picture "9999999999999999999999" valid len(strtran(dCBU," ",""))==22 .or. empty(dCBU)

Say(barrios(mae_cli->barrio),9,37)
empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
Say(EMPRESAS->NOMBRE,15,27)
if Empresas->Situacion>0
   Error("Atencion:"+Empresas->Nombre,"Sit.:"+AllTrim(DescSit(Empresas->Situacion))+" - "+Dtoc(Empresas->Fecha),"Observ.:"+Empresas->Obs)
elseif !Empty(Empresas->Obs)
   Error("Atencion:"+Empresas->Nombre,"Observ.:"+Empresas->Obs)
endif
if mae_cli->emprecod2>0
   empresas->(cmpReturn(mae_cli->emprecod2,,1,.f.))
   Say(EMPRESAS->NOMBRE,16,27)
   if Empresas->Situacion>0
      Error("Atencion:"+Empresas->Nombre,"Sit.:"+AllTrim(DescSit(Empresas->Situacion))+" - "+Dtoc(Empresas->Fecha),"Observ.:"+Empresas->Obs)
   elseif !Empty(Empresas->Obs)
      Error("Atencion:"+Empresas->Nombre,"Observ.:"+Empresas->Obs)
   endif
endif
if domic->(cmpreturn(str(x,8),,1,.f.))
   xmodi:= Confirm("Modifica Datos?",{"No","Si","VER CAMBIOS DE DOMICILIO"})
else
   xmodi:= Confirm("Modifica Datos?",{"No","Si"})
endif
if xmodi<=1
   if mae_cli->emprecod>0
      empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      if empty(empresas->cuit)
         __scr:= saveScreen()
         dCuit:= empresas->cuit
         gl:= getlist
         getlist:= {}
         nRecu(5,5,8,23)
         @ 6,6 Say empresas->nombre
         @ 7,6 Say "Cuit:" get dCuit
         read
         if lastkey()==13
            empresas->(nrlock())
            empresas->cuit:= dcuit
            empresas->(dbunlock())
            empresas->(dbcommit())
         endif
         restore screen from __scr
         getlist:= gl
      endif
   endif
   if mae_cli->emprecod2>0
      empresas->(cmpReturn(mae_cli->emprecod2,,1,.f.))
      if empty(empresas->cuit)
         __scr:= saveScreen()
         dCuit:= empresas->cuit
         gl:= getlist
         getlist:= {}
         nRecu(5,5,8,23)
         @ 6,6 Say empresas->nombre
         @ 7,6 Say "Cuit:" get dCuit
         read
         if lastkey()==13
            empresas->(nrlock())
            empresas->cuit:= dcuit
            empresas->(dbunlock())
            empresas->(dbcommit())
         endif
         restore screen from __scr
         getlist:= gl
      endif
   endif
endif
if xmodi==2
   if n_Login()
      Read
      __auxok:= lastkey()==K_ENTER
      aAutonomo:= nil
      if __auxok
	if esautonomo1 .or. esautonomo2
	    cargaautonomo(x,@aAutonomo)
	    __auxok:= aAutonomo<>nil
	endif
      endif
      if __auxok .and. Confirm("CONFIRMA DATOS?",{"SI","NO"})==1
         if dEmpleo2==-1
	    dEmpleo2:= 0
	 endif
         dnombre:= dnombre
         mae_cli->(nRlock())
         if mae_cli->barrio<>dBarrio ;
            .or. mae_cli->domicilio<>dDomicilio ;
            .or. mae_cli->codpost<>dCodPost ;
            .or. mae_cli->localidad<>dLocalidad ;
            .or. mae_cli->EmpreCod<>dEmpleo ;
            .or. mae_cli->EmpreCod2<>dEmpleo2

            ximp:= .f.
            if autorizado("EXTRASUP")
               if confirm("Imprime Comprobante de Actualizacion",{"No","Si"})==2
                  ximp:= .t.
               endif
            else
               if impre
                  ximp:= .t.
               else
                  if confirm("Imprime Comprobante de Actualizacion",{"No","Si"})==2
                     ximp:= .t.
                  endif
               endif
            endif
            if ximp
               startprint(pCreditos,1)
               ? nExpande(empresa)
               ?
               ? nExpande("                   ACTUALIZACION DE DOMICILIO")
               ?
               ? "                                               FECHA",nNegrita(dtoc(myDate()))
               ?
               ? "   CLIENTE:",nNegrita(str(x,8)),nNegrita(dnombre)
               ?
               SetComp(.t.)
               ? "     Por la presente declaro que mi domicilio Particular/Laboral al d¡a de la fecha es el que figura a continuaci¢n,"
               ? "     y me comprometo a informar todo cambio de domicilio en el t‚rmino de 48 hs de producido el mismo."
               SetComp(.f.)
               ?
               ? nExpande("   DOMICILIO PARTICULAR")
               ?
               ? "   Calle.....:",dDomicilio
               ? "   Barrio....:",Barrios(dBarrio)
               ? "   Localidad.:",dLocalidad
               ? "   Cod.Postal:",dCodPost
               ? "   Telefono..:",dTelefono
		if dPais>0
            	    ? "   Celular...:","+"+alltrim(str(dPais))+str(dcelular,10)
		endif
               ?
               ? nExpande("   DOMICILIO LABORAL")
               ?
                empresas->(cmpReturn(dempleo,,1,.f.))
                ? "   Empresa...:",empresas->nombre
		if empresas->rubro==5
		    ? "   Categoria Autonomo:",aAutonomo[7]
		    ? "   Ultimo Pago:",substr(dtoc(aAutonomo[1]),4),str(aAutonomo[2],12,2),aAutonomo[8]
		    ? "   Penultimo..:",substr(dtoc(aAutonomo[3]),4),str(aAutonomo[4],12,2),aAutonomo[9]
		    ? "   Antepenult.:",substr(dtoc(aAutonomo[5]),4),str(aAutonomo[6],12,2),aAutonomo[10]
		else
            	    ? "   Calle.....:",empresas->Domicilio
            	    ? "   Barrio....:",Barrios(Empresas->Barrio)
            	    ? "   Localidad.:",Empresas->Localidad
            	    ? "   Cod.Postal:",Empresas->CodPost
            	    ? "   Telefono..:",Empresas->Telefono
		endif
	        if dempleo2>0
	    	    ?
            	    empresas->(cmpReturn(dempleo2,,1,.f.))
            	    ? "   Empresa...:",empresas->nombre
		    if empresas->rubro==5
			? "   Categoria Autonomo:",aAutonomo[7]
			? "   Ultimo Pago:",substr(dtoc(aAutonomo[1]),4),str(aAutonomo[2],12,2),aAutonomo[8]
			? "   Penultimo..:",substr(dtoc(aAutonomo[3]),4),str(aAutonomo[4],12,2),aAutonomo[9]
			? "   Antepenult.:",substr(dtoc(aAutonomo[5]),4),str(aAutonomo[6],12,2),aAutonomo[10]
		    else
            		? "   Calle.....:",empresas->Domicilio
            		? "   Barrio....:",Barrios(Empresas->Barrio)
            		? "   Localidad.:",Empresas->Localidad
            		? "   Cod.Postal:",Empresas->CodPost
            		? "   Telefono..:",Empresas->Telefono
	    	    endif
		endif
                ?
                ? nExpande("                   PLANO DE UBICACION DEL INMUEBLE")
                ?
                ? "      ³     ³ PARTICULAR ³     ³    ³    ³     ³   LABORAL  ³     ³  "
                ? "    ÄÄÙ     ÀÄÄÄÄÄÄÄÄÄÄÄÄÙ     ÀÄÄ  ³  ÄÄÙ     ÀÄÄÄÄÄÄÄÄÄÄÄÄÙ     ÀÄÄ"
                ? "                                    ³                                "
                ? "    ÄÄ¿     ÚÄÄÄÄÄÄÄÄÄÄÄÄ¿     ÚÄÄ  ³  ÄÄ¿     ÚÄÄÄÄÄÄÄÄÄÄÄÄ¿     ÚÄÄ"
                ? "      ³     ³            ³     ³    ³    ³     ³            ³     ³  "
                ? "      ³     ³            ³     ³    ³    ³     ³            ³     ³  "
                ? "      ³     ³            ³     ³    ³    ³     ³            ³     ³  "
                ? "      ³     ³            ³     ³    ³    ³     ³            ³     ³  "
                ? "    ÄÄÙ     ÀÄÄÄÄÄÄÄÄÄÄÄÄÙ     ÀÄÄ  ³  ÄÄÙ     ÀÄÄÄÄÄÄÄÄÄÄÄÄÙ     ÀÄÄ"
                ? "                                    ³                                "
                ? "    ÄÄ¿     ÚÄÄÄÄÄÄÄÄÄÄÄÄ¿     ÚÄÄ  ³  ÄÄ¿     ÚÄÄÄÄÄÄÄÄÄÄÄÄ¿     ÚÄÄ"
                ? "      ³     ³            ³     ³    ³    ³     ³            ³     ³  "
                ?
                if dempleo2<=0
            	    ?
            	    ?
            	    ?
	        endif
                ?
                ?
                ?
                ?
                ? "   OPERADOR:",nNegrita(n_whoami())
                ? "                                      -----------------------"
                ? "                                         Firma y Aclaracion  "
                eject
                endprint()
            endif
            domic->(ndbAppend())
            domic->codigo   := x
            domic->fecha    := myDate()
            domic->hora     := time()
            domic->barrio   := mae_cli->barrio
            domic->domicilio:= mae_cli->domicilio
            domic->codpost  := mae_cli->codpost
            domic->telefono := mae_cli->telefono
	    domic->celular  := mae_cli->celular
	    domic->pais	    := mae_cli->pais
            domic->localidad:= mae_cli->localidad
            domic->EmpreCod := mae_cli->EmpreCod
	    if mae_cli->Emprecod2>0
               domic->EmpreCod2 := mae_cli->EmpreCod2
	    endif
            domic->userid   := n_userid()
            domic->impreso  := if(ximp,"S","N")
         endif
         replace mae_cli->codigo     with X
         replace mae_cli->nombre     with dNombre
         replace mae_cli->apecas     with dApeCas
         replace mae_cli->estciv     with dEstCiv
         replace mae_cli->barrio     with dBarrio
         replace mae_cli->domicilio  with dDomicilio
         replace mae_cli->codpost    with dCodPost
         replace mae_cli->telefono   with dTelefono
	      replace mae_cli->pais       with dPais
	      replace mae_cli->celular    with dCelular
         replace mae_cli->localidad  with dLocalidad
         replace mae_cli->email      with demail
         replace mae_cli->EmpreCod   with dEmpleo
	      if dEmpleo2>0
            replace mae_cli->EmpreCod2   with dEmpleo2
         else	
            replace mae_cli->EmpreCod2   with 0
	      endif
         empresas->(cmpReturn(dempleo,,1,.f.))
         replace mae_cli->TRAB with empresas->nombre
         replace mae_cli->DIRT with alltrim(empresas->domicilio)+" "+BARRIOS(Empresas->Barrio)
         replace mae_cli->CODT with empresas->CodPost
         replace mae_cli->TELT with empresas->telefono
         replace mae_cli->SEXO with dSexo
         replace mae_cli->FECNAC with dFecNac
         replace mae_cli->TIPODOC with dTipoDoc
	      replace mae_cli->tipo with dTipo
         replace mae_cli->cbu with dCBU
	      if esautonomo1 .or. esautonomo2
    	      grabaautonomo(x,aAutonomo)
	      endif
         mae_Cli->(ndbunlock())
         mae_cli->(dBCommit())
         rta:= .t.
      Endif
   else
      getlist:= {}
      rta:= .t.
   EndIf
Else
   if xmodi==3
      //ver cambios de domicilio
      verCambio(x)
   endif
   getlist:= {}
   rta:= .t.
EndIf
if confirm("Posee Bienes Personales",{"Si","No"})==1
   cargabienes(x,@aBienes)
   if Confirm("CONFIRMA DATOS DE BIENES PERSONALES?",{"SI","NO"})==1
      grababienes(x,aBienes)
   endif
endif
Restore Screen From Scr
Return rta

Procedure verCambio(x)
Local Scr:= SaveScreen()
Local GetList:= {}
local campos:= {}
local descris:= {}
local indices:= {}
local tmp:= "",ca
//local control:= {.f.,.f.,.t.,"nborra()"}
local control:= {.f.,.f.,.f.,.f.}

aAdd(campos,'{"DOMICILIO"           ,"M"  ,".f.",".f."}')
aAdd(campos,'{"BARRIOS(barrio)"     ,"M"  ,".f.",".f."}')
aAdd(campos,'{"LOCALIDAD"           ,"M"  ,".f.",".f."}')
aAdd(campos,'{"CODPOST"             ,"M"  ,".f.",".f."}')
aAdd(campos,'{"TELEFONO"            ,"M"  ,".f.",".f."}')
aAdd(campos,'{"CELULAR"             ,"M"  ,".f.",".f."}')
aAdd(campos,'{"GETEMPRESA(emprecod)","M"  ,".f.",".f."}')
aAdd(campos,'{"GETEMPRESA(emprecod2)","M"  ,".f.",".f."}')
aAdd(campos,'{"n_WhoAmi(userid)"    ,"M"  ,".f.",".f."}')
aAdd(campos,'{"FECHA"               ,"M"  ,".f.",".f."}')
aAdd(campos,'{"HORA"                ,"M"  ,".f.",".f."}')

aAdd(descris,'{"DOMICILIO ANTER.  ",""    , "@!"        }')
aAdd(descris,'{"BARRIO            ",""    , "@!"        }')
aAdd(descris,'{"LOCALIDAD         ",""    , "@!"        }')
aAdd(descris,'{"C.P.              ",""    , "9999999999"}')
aAdd(descris,'{"TELEFONO ANTER.   ",""    , "@!"        }')
aAdd(descris,'{"CELULAR ANTER.    ",""    , "9999999999"        }')
aAdd(descris,'{"EMPRESA ANTER.    ",""    , "@!"        }')
aAdd(descris,'{"EMPRESA2 ANTER.   ",""    , "@!"        }')
aAdd(descris,'{"ACTU.POR          ",""    , "@!"        }')
aAdd(descris,'{"FECHA             ",""    , ""          }')
aAdd(descris,'{"HORA              ",""    , ""          }')

domic->(dbSetOrder(1))
if domic->(dbSeek(Str(x,8),.f.))
   domic->(ordscope(0,Str(x,8)))
   domic->(ordscope(1,Str(x,8)))
   domic->(AbmInSitu(Campos,Descris,Indices,Control,1,1,10,MaxCol()-1))
   domic->(ordscope(0,nil))
   domic->(ordscope(1,nil))
endif
Restore Screen From Scr
Return

Function GetEmpresa(x)
Return empresas->(cmpReturn(x,{|| nombre},1,.f.))

Procedure cargabienes(x,aBienes)
Local aStru:= {}
Local tmpdbf
Local CA:= select()
Local aDatos:= {}
Local scr:= saveScreen()
Local J
aAdd(aStru,{"TIPOBIEN   ","C", 1 ,0})
aAdd(aStru,{"UBICACION  ","C",50 ,0})
aAdd(aStru,{"DOMINIO    ","C",10 ,0})
aAdd(aStru,{"MARCA      ","C",20 ,0})
aAdd(aStru,{"MODELO     ","C",20 ,0})
aAdd(aStru,{"ANO        ","N", 4 ,0})
aAdd(aStru,{"FECHA      ","D", 8 ,0})
aAdd(aStru,{"REG        ","N", 8 ,0})
tmpdbf:= Getnomdbfaux("BP")
dbCreate(tmpdbf,aStru)
nuse(tmpdbf,{},.t.,.t.,,"BP")
select anexodp
dbSeek(str(x,8))
While !Eof() .and. dni==x
   bp->(ndbAppend())
   bp->TIPOBIEN  := TIPOBIEN
   bp->UBICACION := UBICACION
   bp->DOMINIO   := DOMINIO
   bp->MARCA     := MARCA
   bp->MODELO    := MODELO
   bp->ANO       := ANO
   bp->FECHA     := FECHA
   bp->REG       := RECNO()
   dbSkip()
Enddo
For j:= 1 to 10
   bp->(ndbAppend())
EndFor

aAdd(aDatos,{"TIPO;V/A ","M","TIPOBIEN ","!"    ,".T.","TIPOBIEN$SN",Nil   })
aAdd(aDatos,{"UBICACION","M","UBICACION","@!"   ,"TIPOBIEN=='V'",".T.",Nil   })
aAdd(aDatos,{"DOMINIO  ","M","DOMINIO  ","@!"   ,"TIPOBIEN=='A'",".T.",Nil   })
aAdd(aDatos,{"MARCA    ","M","MARCA    ","@!"   ,"TIPOBIEN=='A'",".T.",Nil   })
aAdd(aDatos,{"MODELO   ","M","MODELO   ","@!"   ,"TIPOBIEN=='A'",".T.",Nil   })
aAdd(aDatos,{"ANO      ","M","ANO      ","9999" ,"TIPOBIEN=='A'",".T.",Nil   })
aAdd(aDatos,{"FECHA    ","V","FECHA    ",""     ,".F.",".F.",Nil   })

sn:= "VA"
nRecu(1,5,4,75)
@ 2,6 SAY "CARGA DE BIENES PERSONALES DE: "+mae_cli->(cmpreturn(x,{|| nombre},1,.f.))
bp->(abmTabla(5,5,20,75,aDatos,1))
aBienes:= {}
Select bp
dbGoTop()
While !Eof()
   if !empty(TIPOBIEN)
      aAdd(aBienes,{TIPOBIEN,UBICACION,DOMINIO,MARCA,MODELO,ANO,FECHA,REG})
      //               1        2        3        4    5     6    7     8
   endif
   dbSkip()
EndDo
bp->(dbclosearea())
ferase(tmpdbf)
Select (CA)
Restore Screen From Scr
Return

Procedure grababienes(x,aBienes)
Local xpos
select anexodp
dbSeek(str(x,8))
While !Eof() .and. dni==x
   xpos:= aScan(aBienes,{|x| x[8]==recno()})
   if xpos>0
      //ver si cambio algo
      if aBienes[xpos,1]<>TIPOBIEN       ;
         .or. aBienes[xpos,2]<>UBICACION ;
         .or. aBienes[xpos,3]<>DOMINIO   ;
         .or. aBienes[xpos,4]<>MARCA     ;
         .or. aBienes[xpos,5]<>MODELO    ;
         .or. aBienes[xpos,6]<>ANO

         af:= GETAFIELD2()
         modianex->(PUTAFIELD2(AF,1))
         modianex->(nrlock())
         modianex->NTIPOBIEN  := aBienes[xpos,1]
         modianex->NUBICACION := aBienes[xpos,2]
         modianex->NDOMINIO   := aBienes[xpos,3]
         modianex->NMARCA     := aBienes[xpos,4]
         modianex->NMODELO    := aBienes[xpos,5]
         modianex->NANO       := aBienes[xpos,6]
         modianex->NFECHA     := myDate()
         nrlock()
         anexodp->TIPOBIEN  := aBienes[xpos,1]
         anexodp->UBICACION := aBienes[xpos,2]
         anexodp->DOMINIO   := aBienes[xpos,3]
         anexodp->MARCA     := aBienes[xpos,4]
         anexodp->MODELO    := aBienes[xpos,5]
         anexodp->ANO       := aBienes[xpos,6]
         anexodp->FECHA     := myDate()

      endif
   else
      af:= GETAFIELD2()
      modianex->(PUTAFIELD2(AF,1))
      modianex->(nrlock())
      modianex->NFECHA := myDate()
      nrlock()
      dbDelete()
   endif
   dbSkip()
Enddo
For xpos:= 1 to len(aBienes)
   if aBienes[xpos,8]==0
      ndbAppend()
      anexodp->DNI       := x
      anexodp->TIPOBIEN  := aBienes[xpos,1]
      anexodp->UBICACION := aBienes[xpos,2]
      anexodp->DOMINIO   := aBienes[xpos,3]
      anexodp->MARCA     := aBienes[xpos,4]
      anexodp->MODELO    := aBienes[xpos,5]
      anexodp->ANO       := aBienes[xpos,6]
      anexodp->FECHA     := myDate()
   endif
endfor
Return

************************
Function Carga_Empre(x)
   Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
   Local dNombre:= SPACE(30)
   Local dBarrio:= 0
   Local dDomicilio:= SPACE(25)
   Local dLocalidad:= Space(20)
   Local dCodPost:= 0
   Local dTelefono:= Space(15)
   local dcuit:= space(11)
   empresas->(ordSetFocus(1))
   empresas->(dbGoBottom())
   X:= empresas->codigo+1
   nRecu(9,10,18,70)
   @  9,12 Say "EMPRESA" Color nGetColor(6)
   @ 10,11 Say "CODIGO..............:" Color nGetColor(6) Get X          Picture "999999"      When .f.
   @ 11,11 Say "CUIT................:" Color nGetColor(6) Get dCuit      Picture "99999999999" Valid empty(dCuit) .or. (len(alltrim(dcuit))==11 .and. left(dcuit,1)<>"0")
   @ 12,11 Say "RAZON SOCIAL........:" Color nGetColor(6) Get dnombre    Picture "@!"          Valid !Empty(dNombre)
   @ 13,11 Say "BARRIO..............:" Color nGetColor(6) Get dBarrio    Picture "9999"        Valid {|| xx:= ayuBarrio2(@dBarrio),xx:= if(!xx,xx:=Carga_Barrios(@dBarrio),xx), if(xx,Say(BARRIOS->DESCRIP,13,37),Say(Space(25),13,37)), xx}
   @ 14,11 Say "DOMICILIO...........:" Color nGetColor(6) Get dDomicilio Picture "@!"          Valid !Empty(dDomicilio)
   @ 15,11 Say "C.POSTAL............:" Color nGetColor(6) Get dCodPost   Picture "9999999999"  Valid !Empty(dCodPost)
   @ 16,11 Say "TELEFONO............:" Color nGetColor(6) Get dTelefono  Picture "@!"
   @ 17,11 Say "LOCALIDAD...........:" Color nGetColor(6) Get dLocalidad Picture "@!"          Valid !Empty(dLocalidad)
   Read
   if LastKey()!=27 .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1
      empresas->(ordSetFocus(1))
      empresas->(dbGoBottom())
      X:= empresas->codigo+1
      empresas->(ndbAppend())
      replace empresas->codigo     with X
      replace empresas->nombre     with dNombre
      replace empresas->barrio     with dBarrio
      replace empresas->domicilio  with dDomicilio
      replace empresas->codpost    with dCodPost
      replace empresas->telefono   with dTelefono
      replace empresas->localidad  with dLocalidad
      replace empresas->cuit       with dcuit
      replace empresas->userid     with n_UserId()
      empresas->(ndbunlock())
      empresas->(dBCommit())
      rta:= .t.
   Endif
   Restore Screen From Scr
   Return rta
   
************************
Function Carga_Barrios(x)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(25),i,dZona:= 0,nZona:= space(20)
barrios->(ordSetFocus(1))
barrios->(dbGoTop())
for i:= 1 to 9999
   if !barrios->(dbSeek(i,.f.))
      x:= i
      exit
   endif
endfor
nRecu(10,10,15,70)
@ 10,12 Say "BARRIO" Color nGetColor(6)
@ 11,11 Say "CODIGO......:" Color nGetColor(6) Get X          Picture "9999" when .f.
@ 12,11 Say "BARRIO......:" Color nGetColor(6) Get dnombre    Picture "@!" Valid !Empty(dNombre)
@ 13,11 Say "COD.ZONA....:" Color nGetColor(6) Get dZona      Picture "999" Valid {|| xx:= AyuZonas(dZona),nzona:= zonas->zona ,xx}
@ 14,11 Say "ZONA........:" Color nGetColor(6) Get nZona      Picture "@!" when .f.
Read
if LastKey()!=27 .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1
   barrios->(ordSetFocus(1))
   for i:= 1 to 9999
      if !barrios->(dbSeek(i,.f.))
         x:= i
         exit
      endif
   endfor
   barrios->(ndbAppend())
   replace barrios->codigo     with X
   replace barrios->descrip    with dNombre
   replace barrios->zona       with dzona
   replace barrios->userid     with n_UserId()
   barrios->(ndbunlock())
   barrios->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

Function ayuplantilla(x,xmen)
local rta
if x==-1
   return .t.
endif
if x==0
   if Ayuda2("COD PLANTILLA","STR(ID)+'|'+LEFT(MENSAJE,60)",,"PLANTI",{{"CODIGO:",1}})
      x:= PLANTI->ID
      xmen:= planti->mensaje
      return .t.
   else
      x:= -1
      return .f.
   endif
endif
rta:= planti->(cmpReturn(x,,1,.f.))
if rta
   xmen:= planti->mensaje
endif
return rta

Function borrarmensajes()
local xAbog:= 0
local xPlantilla:= 0
local xFecha1:= mydate()
local xFecha2:= mydate()
local xmen:= ""
if !n_login()
   return .f.
endif
if !Autorizado("EXTRASUP")
   return .f.
endif
while .t.
   nRecu(3,5,8,70)
   @ 4,6 Say "Abogado:" Get xAbog Picture "99" Valid AyuAbogado(@xAbog)
   @ 5,6 Say "Plantilla:" Get xPlantilla Picture "999" valid (ayuplantilla(@xPlantilla,@xmen) .and. xPlantilla>=100)
   @ 6,6 Say "Fecha desde:" Get xFecha1 valid !empty(xFecha1)
   @ 7,6 Say "      hasta:" Get xFecha2 valid xFecha2>=xFecha1
   read
   if lastkey()==27
      exit
   endif
   xcant:= 0
   mensajes->(dbSetOrder(2))
   mensajes->(dbseek(dtos(xFecha1),.f.))
   while mensajes->(!eof() .and. fecha<=xFecha2)
      if mensajes->codint==xplantilla .and. mensajes->abogado==xabog
         mensajes->(nrlock())
	 mensajes->(dbdelete())
         mensajes->(ndbunlock())
         mensajes->(dbCommit())
	 xcant++
      endif
      mensajes->(dbskip())
   enddo
   Error(alltrim(str(xcant,10))+" MENSAJES BORRADOS")
enddo
Return

Function GetCuenta(xdni,xabog)
local rta:= ""
local fup:= ""
mae_cred->(dbSetOrder(1))
mae_cred->(dbSeek(xdni,.f.))
while mae_cred->(!eof() .and. codsolic==xdni)
    if en_ajc(mae_cred->codop,mae_cred->nrocred)
	if caj_cred->abogado==xabog 
	    if empty(caj_cred->cancela) 
		 //ver fecha ultimo pago de este credito
        	if !empty(rta)
        	    rta+= ", "
		endif
      	        rta+= "CREDITO "+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))
	    endif     
        endif
    endif
    mae_cred->(dbskip())
enddo
if en_ajt(xdni)
    if caj_tarj->abogado==xabog
	if empty(caj_tarj->cancela) 
            if !empty(rta)
        	rta+= ", "
	    endif
            rta+= "TARJETA"
	endif
    endif
endif
return rta



Function GetFPase(xdni,xabog)
local rta:= ""
local fup:= ""
mae_cred->(dbSetOrder(1))
mae_cred->(dbSeek(xdni,.f.))
while mae_cred->(!eof() .and. codsolic==xdni)
    if en_ajc(mae_cred->codop,mae_cred->nrocred)
	if caj_cred->abogado==xabog 
	    if empty(caj_cred->cancela) 
		 //ver fecha ultimo pago de este credito
 		xfecabo:= caj_cred->fecabog
		cam_abo->(dbSetOrder(2))
		if cam_abo->(dbSeek(mae_cred->(codop+"/"+str(nrocred)),.f.))
    		    while cam_abo->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
        		if cam_abo->abognue==xabog
			   xfecabo:= cam_abo->fecha
			endif
        		cam_abo->(dbSkip())
    		    enddo
		endif
        	if !empty(rta)
        	    rta+= ", "
		endif
      	        rta+= "CREDITO "+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" PASADO EL "+DTOC(XFECABO)
	    endif     
        endif
    endif
    mae_cred->(dbskip())
enddo
if en_ajt(xdni)
    if caj_tarj->abogado==xabog
	if empty(caj_tarj->cancela) 
	    xfecabo:= caj_tarj->fecabog
            if cam_abo->(dbSeek(str(caj_tarj->titular),.f.))
               while cam_abo->(!eof() .and. titular==caj_tarj->titular)
                   if cam_abo->abognue==xabog
		      xfecabo:= cam_abo->fecha
                   endif
                   cam_abo->(dbskip())
               enddo
	    endif
            if !empty(rta)
        	rta+= ", "
	    endif
            rta+= "TARJETA PASADA EL "+DTOC(xfecabo)
	endif
    endif
endif
return rta

Function GetFUP(xdni,xabog,concuenta)
local rta:= ""
local fup:= ""
mae_cred->(dbSetOrder(1))
mae_cred->(dbSeek(xdni,.f.))
while mae_cred->(!eof() .and. codsolic==xdni)
    if en_ajc(mae_cred->codop,mae_cred->nrocred)
		if caj_cred->abogado==xabog 
		    if empty(caj_cred->cancela) 
				//ver fecha ultimo pago de este credito
		 		xfecabo:= caj_cred->fecabog
				cam_abo->(dbSetOrder(2))
				if cam_abo->(dbSeek(mae_cred->(codop+"/"+str(nrocred)),.f.))
    			    while cam_abo->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
        				if cam_abo->abognue==xabog
						   xfecabo:= cam_abo->fecha
						endif
		        		cam_abo->(dbSkip())
    			    enddo
				endif
				fup:= ctod("")
	        	cta_cte->(dbSeek(Caj_cred->(codop+str(nrocred)),.t.))
    	    	while cta_cte->(!eof()) .and. cta_cte->codop==caj_cred->codop .and. cta_cte->nrocred==caj_cred->nrocred
            	    if cta_cte->codint==2
        	        	if fup<cta_cte->fecalt .and. cta_cte->fecalt>=xfecabo
                    	    fup:= cta_cte->fecalt
            	    	endif
            	    endif
            	    cta_cte->(dbSkip())
	        	EndDo
    	    	if !empty(rta)
        		    rta+= ", "
					__pv:= .f.
				else
					__pv:= .t.
				endif
				if concuenta
				   if empty(fup)
				       rta+= "CREDITO "+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" SIN PAGOS"
				   else
	    		       rta+= "ULTIMO PAGO DE CREDITO "+mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred)))+": "+DTOC(fup)
		   			endif
				else
				   if empty(fup)
	    	    	   rta+= "CREDITO SIN PAGOS"
				   else
	    		       rta+= "ULTIMO PAGO DE CREDITO: "+DTOC(fup)
				   endif
				endif
		    endif     
        endif
    endif
    mae_cred->(dbskip())
enddo
if en_ajt(xdni)
    if caj_tarj->abogado==xabog
		if empty(caj_tarj->cancela) 
		    xfecabo:= caj_tarj->fecabog
            if cam_abo->(dbSeek(str(caj_tarj->titular),.f.))
               while cam_abo->(!eof() .and. titular==caj_tarj->titular)
                   if cam_abo->abognue==xabog
				      xfecabo:= cam_abo->fecha
                   endif
                   cam_abo->(dbskip())
               enddo
	    	endif
	    	fup:= ctod("")
    	    aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
        		if aj_tarj->codint==2
            	    if aj_Tarj->fecmov>fup .and. aj_tarj->fecmov>=xfecabo
                		fup:= aj_Tarj->fecmov
            	    endif
        		endif
	        	aj_tarj->(dbSkip())
            endDo
            if !empty(rta)
    	    	rta+= ", "
	    endif
	    if empty(fup)
	       rta+= "TARJETA SIN PAGOS"
	    else
	       rta+= "ULTIMO PAGO DE TARJETA: "+DTOC(fup)
	    endif
	endif
    endif
endif
return rta

Function alta_mensaje(paranota,pdni)
Local Scr:= SaveScreen(),xdni:= 0,xpro:= ctod("")
local getlist:= {}
local xEM:= " "
xmen:= ""
ifnil(@paranota,0)
xPlantilla:= -1
if paranota==1
   xPlantilla:= 0
endif
xAbog:= 0
if n_login()
   xdni:= _ultdni
   if paranota==1
      nRecu(3,5,22,70)
      @ 4,6 Say "Abogado:" Get xAbog Picture "99" Valid AyuAbogado(@xAbog)
      @ 5,6 Say "Plantilla:" Get xPlantilla Picture "999" valid (ayuplantilla(@xPlantilla,@xmen) .and. xPlantilla>=100)
      @ 5,40 Say "Edita Mensaje:" Get xEM Picture "!" valid xEM$"SN"
      read
      if lastkey()==27
         restore screen from scr
	 return          
      endif
   endif
   if paranota==2
      xEM:= "S"
      nRecu(3,5,22,70)
      @ 5,6 Say "Plantilla: (-1 nueva) " Get xPlantilla Picture "999" valid xplantilla==-1 .or. (ayuplantilla(@xPlantilla,@xmen) .and. xPlantilla>=100)
      read
      if lastkey()==27
         restore screen from scr
	 return          
      endif
   endif
   while .t.
      if xplantilla>=100
         xmen:= planti->mensaje
      endif
      xcob:= -1
      xpro:= ctod("")
      xGP:= "N"
      if paranota>0
         nRecu(3,5,22,70)
         if paranota==1
            @ 4,6 Say "Abogado:" Get xAbog Picture "99" when .f.
	 endif
         @ 5,6 Say "Plantilla:" Get xPlantilla Picture "999" when .f.
      else
         nRecu(5,5,21,70)
	 xEM:= "S"
      endif
      if paranota<>2 
         if pdni==nil
            @ 6,6 Say "Cliente........:" Get xdni Picture "99999999" Valid AyuCli(@xdni) .and. verultpago(xdni,xabog,7,32)
         else
	    xdni:= pdni
	 endif	    
      endif
      @ 7,6 Say "Nuevo Mensaje..:" Memo xmen TOP 8 LEFT 6 BOTTOM 17 RIGHT 42 LONG 35 When {|| nSay(6,35,mae_cli->nombre),xEM=="S"}
      if paranota==0
         @19,6 Say "Cobrador:" Get xCob Picture "999" valid {|| xxx:= xcob==-1 .or. AyuCobrador(@xCob),if(xcob==-1,Say(Space(30)),Say(Cobrador->Nombre)),xxx}
         @20,6 Say "Promete venir:" Get xpro Picture "@!" Valid empty(xpro) .or. (xpro>=myDate() .and. if(Autorizado("EXTRASUP"),.t.,xPro<=myDate()+60))
      endif
      if paranota==1
         xGP:= "S"
         @21,6 Say "Grabar: (SN)" Get xGP Picture "!" valid xGP$"SN" 
      endif	 
      if paranota==2
         xGP:= "S"
         if xplantilla==-1
            @21,6 Say "Nueva Plantilla: (SN)" Get xGP Picture "!" valid xGP$"SN" 
         else  	    
            @21,6 Say "Graba Plantilla: (SN)" Get xGP Picture "!" valid xGP$"SN" 
         endif 	    
      endif	 
      Read
      if lastkey()!=K_ENTER
         exit
      endif
      xmen:= xmen
      if paranota==2
         if xGP=="S"
            if xPlantilla>=100
               planti->(nrlock())
               planti->mensaje:= xmen
               planti->(ndbunlock())
               planti->(dbcommit())
	    else    
               planti->(dbsetorder(1))
   	       planti->(dbgobottom())
   	       xPlantilla:= planti->id
	       if xPlantilla==0
	          xPlantilla:= 100
	       else
	          xPlantilla++
	       endif
	       planti->(ndbappend())
	       planti->id:= xPlantilla
	       planti->mensaje:= xmen
	       planti->(ndbunlock())
	       planti->(dbcommit())
            endif
         endif	 
      endif
      xcuenta:= ""
      xfup:= ""
      xfpa:= ""
      if paranota<>2
         if paranota==1
	   	    if "[FUP]"$xmen
		       xfup:= getfup(xdni,xabog,.T.)
   	    	   xmen:= strtran(xmen,"[FUP]",xfup)
	  	    endif
   		    if "[FUP*]"$xmen
	    	   xfup:= getfup(xdni,xabog,.F.)
	   	       xmen:= strtran(xmen,"[FUP*]",xfup)
  		    endif
   	    	if "[FPA]"$xmen
		       xfpa:= getfpase(xdni,xabog)
   		       xmen:= strtran(xmen,"[FPA]",xfpa)
	  	    endif
   		    if "[CUENTA]"$xmen
	    	   xcuenta:= getcuenta(xdni,xabog)
	   	       xmen:= strtran(xmen,"[CUENTA]",xcuenta)
  		    endif
		 endif
         nromen:= actrecurso(61)
         _ml:= mlcount( xmen , 35 , 4)
         for _lin:= 1 to _ml
            xren:= memoLine(xmen,35,_lin,4,.t.)
            if !empty(xren)
               mensajes->(ndbAppend())
               mensajes->id:= nromen
               mensajes->FECHA:= myDate()
               mensajes->CODIGO:= xdni
               mensajes->MENSAJE:= xren
               mensajes->userid:= n_UserId()
               if xcob<>-1
                  mensajes->codcob:= xcob
               endif
		       if paranota==1
  	    	      mensajes->codint:= xplantilla
                  mensajes->abogado:= xabog
   	       		endif
               mensajes->(ndbunlock())
               mensajes->(dbCommit())
            endif
         endfor
	 if !empty(xfup)
	    mensvar->(ndbappend())
	    mensvar->id:= nromen
	    mensvar->var:= "FUP"
	    mensvar->val:= xfup
	    mensvar->(dbunlock())
	    mensvar->(dbcommit())
	 endif
	 if !empty(xfpa)
	    mensvar->(ndbappend())
	    mensvar->id:= nromen
	    mensvar->var:= "FPA"
	    mensvar->val:= xfpa
	    mensvar->(dbunlock())
	    mensvar->(dbcommit())
	 endif
	 if !empty(xcuenta)
	    mensvar->(ndbappend())
	    mensvar->id:= nromen
	    mensvar->var:= "CUENTA"
	    mensvar->val:= xcuenta
	    mensvar->(dbunlock())
	    mensvar->(dbcommit())
	 endif
      endif
      if paranota==0
         if !empty(xpro)
            promesas->(ndbAppend())
            promesas->CODIGO:= xdni
            promesas->FECHA:= myDate()
            promesas->FECPAGO:= xpro
            promesas->userid:= n_UserId()
            promesas->(ndbunlock())
            promesas->(dbCommit())
         endif
      endif
      if paranota==2
         exit
      endif
      if pdni<>nil
         exit
      endif
   endDo
endif
Restore Screen From Scr
Return

Function verultpago(xdni,xabog,xrow,xcol)
if xdni>0
    @ xrow,xcol say getfup(xdni,xabog,.T.)
endif
return .t.

Function Borra(oB)
local ca:= select()
if !n_login()
   select (ca)
   return .f.
endif
if !Autorizado("EXTRASUP")
   select (ca)
   return .f.
endif
mensajes->(nrlock())
mensajes->(dbDelete())
mensajes->(ndbunlock())
mensajes->(dbCommit())
select (ca)
oB:RefreshAll()
oB:ForceStable()
oB:RefreshAll()
return .f.

Function filtroemp2(e)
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

Select quiebras
dbgotop()
Set Filter To  matchemp2(aw)>70
dbgotop()

count to xcount

go top

if xcount == 0
   rta:= .f.
else
   if ayuda2("RAZON SOCIAL: "+alltrim(e),"RS+'³'+DTOC(FECHA)",,"QUIEBRAS",{{"Nombre:",1},{"Carga.:",1}})
      rta:= .t.
   else
      rta:= .f.
   endif
endif

set filter to
menhasta()
select (ca)
return rta

Function matchemp2(aw)
local rta:= 0
For i:= 1 to len(aw)
   if aw[i]$rs
      rta++
   endif
EndFor
Return 100/len(aw)*rta

function contrato_en_legales(x,f,s)
local rta:= .f.
local fexjud:= ctod("")
local fjud:= ctod("")
local fcanc:= ctod("")
ifnil(@f,date())
s:= {}
//xuse("contleg",.t.,.t.)
//xuse("abogado",.t.,.t.)
contleg->(dbsetorder(2))
if contleg->(dbseek(str(x,10),.f.))
   while contleg->(!eof() .and. contratoid==x .and. fecha<=f)
      if alltrim(contleg->status)=="ACTIVO"
		rta:= .f.
		fexjud:= ctod("")
		fjud:= ctod("")
      else
		if alltrim(contleg->status)=="EX.JUD"
			fexjud:= contleg->fecha
			fjud:= ctod("")
		endif
		if alltrim(contleg->status)=="JUICIO"
			fjud:= contleg->fecha
		endif
		rta:= .t.
      endif
      if alltrim(contleg->status)=="CANCELADO"
			fcanc:= contleg->cancela
      endif
      abogado->(dbsetorder(1))
      abogado->(dbseek(contleg->abogado,.f.))
      s:= {contleg->abogado,contleg->fecha,alltrim(contleg->status),abogado->nombre,contleg->entllave,contleg->cancela,fexjud,fjud,fcanc}
      contleg->(dbskip())
   enddo
endif
contleg->(dbsetorder(1))
return rta


Function VerAlquileres(x)
local aAlq:= {}
openalq()
if apersonas->(dbseek(x,.t.))
	contrato->(dbgotop())
	while contrato->(!eof())
		_status:= ""
		if contrato->locador==x
			_status:= "INQUILINO"
		endif
		if contrato->locador2==x
			_status:= "INQUILINO"
		endif
		if contrato->locador3==x
			_status:= "INQUILINO"
		endif
		if contrato->garante==x
			_status:= "GARANTE"
		endif
		if contrato->garante2==x
			_status:= "GARANTE"
		endif
		if contrato->garante3==x
			_status:= "GARANTE"
		endif
		if !empty(_status)
			_prop:= contrato->PROP_ID+" "+contrato->DEPTO_ID
			_leg:= ""
			statusleg:= {}
			enleg:= contrato_en_legales(contrato->id,,@statusleg)
			_leg:= ""
			if enleg
				_leg:= "Abo:"+left(statusleg[4],10)+"-"+statusleg[3]
			endif
			aAdd(aAlq,_status+" "+_prop+" Desde: "+dtoc(contrato->desde)+" Ent.Llave: "+dtoc(contrato->entllave)+" "+_leg)
		endif
		contrato->(dbskip())
	enddo
	if !empty(aAlq)
		confirm("Contratos de Alquiler "+alltrim(apersonas->nombre),aAlq,5,1,"M")
	endif
endif
Return


Function CtrlDNI(x,pregunta,fseven,sinseven)
Local Rta:= .t.,scr:= saveScreen()
Local aDatos:= {},aIndices:= {}
local bc
Local Seven:= GTarjeta:= nnBlue:= nntarj:= OtroCredito:= AJTB:= AJT:= mborr:= lPromesa:= ltlp:= lwsp:= .T.,aStr:= {},auxil:= 0,;
      creditos:= {},credpos:= 0,tarjPos1:=tarjPos2:= 0,tCreditos:= {},;
      GTarjPos1:= GTarjPos2:= 0,;
      dajt:= {},msaldo:= 0,pAJTEJ,pAJT,pAJTB,pmborr,pPromesa,ptlp,pWsp,aTarj:= {}
Local Str:= 'VERIFIQUE: ',xOpc:= 0,xOpc2:= 0,bTitTarj:= TitTarj:= 0,scraux
Local btarj:= {|| !PROPIO$NOPROPIO}
local clubpref:= .f.
local cc:= ""
local ct:= ""
local rxr
local xfec
local xarch
local xfin:= .f.
local xposcc:= 0
local xposct:= 0
local auxstrsev:= ""
local mrta:= nil
local frta:= nil
local pos_bp:= 0

ifnil(@fseven,.f.)
ifnil(@sinseven,.f.)

__a:= maxcol()-5 

if Empty(x)
   Return .f.
endif


veralquileres(x)

//ver datos
xcapsol:= 0
VERSICONFIRMA(X,,,,,,,,,@xcapsol)


/*
_data := consultaAfip(x)
if len(_data)>0
   confirm("Datos en Afip",_data,5,5,"M")
endif
*/


if clubpref:= clubpref(x)
   error("Cliente en club preferencial")
endif

//buscar en mutuos
deudorcp->(dbsetorder(2))
if deudorcp->(dbseek(X))
   Error("Cliente con MUTUOS")
   __run(browser+" http://localhost/cgi-bin/c?param1="+alltrim(str(deudorcp->cuit)))
endif
//fin mutuos


versegvida(x)

if muni->(dbSeek(x,.f.))
   muni->(Error("Ag.Mun."+alltrim(nombres),alltrim(alltrim(calle)+" "+alltrim(nro)+" "+alltrim(piso)+" "+alltrim(dpto)+" "+alltrim(locali)),alltrim(reparti)))
endif
rxr:= mae_cli->(recno())
if mae_cli->(cmpreturn(x,,1,.f.))
   Private WW:= X
   filtroemp2(mae_cli->nombre)
   

   VerCheques(x)
   verSolTarj(x)
   verCartas(x)   
   ActualizaMail()
   
   //ver la base de cuits del central
   //solo si no esta validado
   xcuil:= val(strtran(strtran(strtran(mae_cli->cuit,"-","")," ",""),"/",""))
   if mae_cli->sexo$"FM"
      if cuil->(dbseek(str(x,8)+mae_cli->sexo,.f.))
         xcuil:= val(cuil->cuil)
      endif          
   endif
   strcuits:= vercuitbcra(x,xcuil)
   for bc:= 1 to len(strcuits)
       aAdd(aStr,PadR("BCRA:"+strcuits[bc],__a))
       deudores->(dbseek(left(strcuits[bc],11),.f.))
       while deudores->(!eof() .and. iden==left(strcuits[bc],11))
          maeent->(dbseek(deudores->codigo_ent,.f.))
          aAdd(aStr,PadR(deudores->fec_inf+" "+left(maeent->men_noment,50)+" "+deudores->situacion+" "+str(deudores->prestamos),__a))
          //aAdd(aStr,PadR(deudores->fec_inf+" "+left("",50)+" "+deudores->situacion+" "+str(deudores->prestamos),__a))
          deudores->(dbskip())
       enddo
   endfor
else
   verSolTarj(x)
   strcuits:= vercuitbcra(x,0)
   if !empty(strcuits)
      __op:= confirm("Base de datos del bcra",strcuits,5,5,"M")
      if __op>0
         //consulta situacion bcra
         deudores->(dbseek(left(strcuits[__op],11),.f.))
		 while deudores->(!eof() .and. iden==left(strcuits[__op],11))
		    maeent->(dbseek(deudores->codigo_ent,.f.))
            aAdd(aStr,PadR(deudores->fec_inf+" "+left(maeent->men_noment,50)+" "+deudores->situacion+" "+str(deudores->prestamos),__a))
            //aAdd(aStr,PadR(deudores->fec_inf+" "+left("",50)+" "+deudores->situacion+" "+str(deudores->prestamos),__a))
	    	deudores->(dbskip())
		 enddo
      endif
   endif
endif
//buscar en deudores

mae_cli->(dbGoto(rxr))

posseven:= 0
ifnil(@pregunta,.t.)
/*
if !sinseven
   fh:= ctod("")
   xfec:= ctod("")
   auxstrsev:= ""
   Seven:= CtrlSeven(x,@aStr,fseven,@fh,@xfec,@auxstrsev,@mrta,@frta)
   if Seven
      posseven:= len(aStr)
   else
      auxstrsev:= "NO ESTA EN SEVEN   Fec."+dtoc(fh)
      if !empty(xfec)
         aAdd(aStr,PadR("NO ESTA EN SEVEN   Fec."+dtoc(fh)+"  Ultimo Seven Grabado:"+dtoc(xfec),__a))
      else
         aAdd(aStr,PadR("NO ESTA EN SEVEN   Fec."+dtoc(fh),__a))
      endif
      posseven:= len(aStr)
   endif
   seven:= .t.
else
   Seven:= .F.
   auxstrsev:= "SIN CONTROL DEL SEVEN"
   aAdd(aStr,PadR("SIN CONTROL DEL SEVEN",__a))
   posseven:= len(aStr)
endif
*/
if len(aStr)!=auxil
   aAdd(aStr,Replicate('-',__a))
   auxil:= len(aStr)
endif
tarjpos1:= len(aStr)+1
tarjpos2:= len(aStr)+1
xda:= ""
nntarj:= CtrlTarjeta(x,@aStr,@TitTarj,@xda)
nnblue:= CtrlBlue(x,@aStr,@bTitTarj)
if len(aStr)!=auxil
   tarjpos2:= len(aStr)
   aAdd(aStr,PadL(xda,__a,'-'))
   auxil:= len(aStr)
else
   tarjPos1:=0
   tarjPos2:=0
endif
GTarjpos1:= len(aStr)+1
GTarjpos2:= len(aStr)+1
GTarjeta:= CtrlGarTarjeta(x,@aStr,@aTarj)
if len(aStr)!=auxil
   GTarjpos2:= len(aStr)
   aAdd(aStr,Replicate('-',__a))
   auxil:= len(aStr)
else
   GTarjPos1:=0
   GTarjPos2:=0
endif
credpos:= len(aStr)+2
fultcre:= ctod("")
OtroCredito:= CtrlCredito(x,@aStr,@creditos,@tCreditos,@fultcre)
if len(aStr)==auxil
   aStr:= adel(aStr,len(aStr))
   aStr:= aSize(aStr,len(aStr)-1)
   credpos:=0
endif
//
msaldo:= 0
AJT:= Ctrl_AJ_Tarj(x,@msaldo)
if AJT
   xda:= ""
   descauto->(dbsetorder(2))
   if descauto->(dbseek(x,.f.,.t.))
      if descauto->importe>0 .and. descauto->fecha>=mydate()
         xda:= "-DA$"+alltrim(str(descauto->importe))
      endif
   endif
   descauto->(dbsetorder(1))
   if t_en_abo()
      _ab:= ""
      adriblan->(dbsetorder(1)) //ordenados por dni
      if adriblan->(dbseek(x,.f.,.t.))
         if empty(adriblan->fecout)
		    _ab:= " *** ADRIANA BLANCO ***"
		 endif
      endif
      aAdd(aStr,PadR("TARJETA EN LEGALES "+Abogado->(cmpReturn(caj_tarj->abogado,{|| alltrim(Nombre)+_ab},1,.f.))+if(!empty(caj_tarj->cancela)," Canc.","")+if(!empty(caj_tarj->fec3)," Incob.","")+xda,__a))
      pajt:= len(aStr)
   else
      aAdd(aStr,PadR("TARJETA EN "+Abogado->(cmpReturn(caj_tarj->abogado,{|| alltrim(Nombre)},1,.f.))+if(!empty(caj_tarj->cancela)," Canc.","")+if(!empty(caj_tarj->fec3)," Incob.","")+xda,__a))
      pajtej:= len(aStr)
   endif
else
   //ver si no se reactivo
   if haj_tarj->(dbseek(x,.f.,.t.))
      aAdd(aStr,PadR("TARJ REACT. "+dtoc(haj_tarj->fecpase)+" ANTES EN "+Abogado->(cmpReturn(haj_tarj->abogado,{|| alltrim(Nombre)},1,.f.))+if(!empty(haj_tarj->cancela)," Canc.","")+if(!empty(haj_tarj->fec3)," Incob.",""),__a))
      pajtej:= len(aStr)
   endif
endif
ajtb:= Ctrl_AJ_Blue(x,msaldo,aDatos)
if AJTB
   aAdd(aStr,PadR("BLUE CARD EN LEGALES",__a))
   pajtb:= len(aStr)
endif

anexodp->(dbSetOrder(1))
if anexodp->(dbSeek(str(x,8),.f.))
   aAdd(aStr,PadR("BIENES PERSONALES",__a))
   pos_bp:= len(aStr)
endif

mborr:= mensajes->(cmpreturn(Str(x,8),,1,.f.))
if mborr
   //monto para cancelar tarj: cred:
   //mostrar ultimo mensaje borrado
   mensajes->(dbSetOrder(1))
   mensajes->(dbSeek(str(x+1,8),.t.))
   mensajes->(dbSkip(-1))
   fmb:= ctod("")
   cc:= ""
   ct:= ""
   smb:= ""
   xfin:= .f.
   while mensajes->(!bof() .and. codigo==x)
      do case
      case left(mensajes->mensaje,25)=="MONTO PARA CANCELAR CRED:" 
         if empty(cc)
            cc:= dtoc(mensajes->fecha)+":"+alltrim(mensajes->mensaje)+" - "+n_whoami(mensajes->userid)
         endif	    
      case left(mensajes->mensaje,25)=="MONTO PARA CANCELAR TARJ:" 
         if empty(ct)
            ct:= dtoc(mensajes->fecha)+":"+alltrim(mensajes->mensaje)+" - "+n_whoami(mensajes->userid)
         endif	    
      otherwise
         if empty(fmb)
            fmb:= mensajes->fecha
	 endif
	 if fmb==mensajes->fecha
            smb:= alltrim(mensajes->mensaje)+" "+smb
	 else
	    xfin:= .t.
	 endif
      endcase
      if !empty(cc) .and. !empty(ct) .and. xfin
         exit
      endif
      mensajes->(dbSkip(-1))
   enddo
   if !empty(cc)
      aAdd(aStr,PadR(cc,__a))
      xposcc:= len(aStr)
   endif     
   if !empty(ct)
      aAdd(aStr,PadR(ct,__a))
      xposct:= len(aStr)
   endif    
   if !empty(fmb) 
      aAdd(aStr,PadR(dtoc(fmb)+":"+smb,__a))
      pmborr:= len(aStr)
   endif
endif
aAdd(aStr,PadC("CARGA NUEVO MENSAJE",__a))
newmsg:= len(aStr)
lpromesa:= promesas->(cmpreturn(Str(x,8),,1,.f.))
if lpromesa
   promesas->(dbSetOrder(1))
   promesas->(dbSeek(Str(x+1,8),.t.))
   promesas->(dbSkip(-1))
   if promesas->(empty(recibo))
      aAdd(aStr,PadR("PROMETIO VENIR EL "+DTOC(promesas->FECPAGO),__a))
   else
      aAdd(aStr,PadR("PROMESA CUMPLIDA EL "+DTOC(promesas->FECRECIBO),__a))
   endif
   pPromesa:= len(aStr)
endif
ltlp:= tpcall->(cmpreturn(Str(x,8),,2,.f.))
if ltlp
   tpcall->(dbSetOrder(2))
   tpcall->(dbSeek(Str(x+1,8),.t.))
   tpcall->(dbskip(-1))
   if tpcall->rta==1
      if empty(tpcall->llamadafec)
         aAdd(aStr,PadR("TEL OK:"+tpcall->(alltrim(telcli)+" -"+dtoc(fecha)+" SIN LLAMAR"),__a))
      else	 
         aAdd(aStr,PadR("TEL OK:"+tpcall->(alltrim(telcli)+" -"+dtoc(llamadafec)+" "+llamadahor+" "+alltrim(TPRTA)),__a))
      endif
   else
      aAdd(aStr,PadR("TEL MAL:"+tpcall->(alltrim(telcli)+" -"+dtoc(fecha)),__a))
   endif	 
   ptlp:= len(aStr)
endif

lwsp:= wsp_reg->(cmpreturn(Str(x,8),,2,.f.))
if lwsp
	wsp_reg->(dbSetOrder(2))
	wsp_reg->(dbSeek(Str(x+1,8),.t.))
	wsp_reg->(dbskip(-1))
	_rr:= wsp_reg->(recno())
	_xmora:= wsp_reg->mora
	__xfec:= wsp_reg->fecha
	_act_ej:= .t.
	while wsp_reg->(!bof() .and. dni==x .and. fecha==__xfec)
		if wsp_reg->mora > _xmora
			_xmora:= wsp_reg->mora
		endif
		if wsp_reg->act_ej=="E"
			_act_ej:= .f.
		endif
		wsp_reg->(dbskip(-1))
	enddo
	wsp_reg->(dbgoto(_rr))
	if _act_ej
		_es_act:= "ACT. "
	else
		_es_act:= "E.J. "
	endif
	if wsp_reg->escelular 
		if !wsp_reg->sinwsp
			aAdd(aStr,PadR("WSP ENV: "+_es_act+"MORA: "+str(_xmora,2)+" - "+wsp_reg->(alltrim(telefono)+" -"+dtoc(fecha)+" "+left(hora,5)),__a))
		else
			aAdd(aStr,PadR("SIN WSP: "+_es_act+"MORA: "+str(_xmora,2)+" - "+wsp_reg->(alltrim(telefono)+" -"+dtoc(fecha)+" "+left(hora,5)),__a))
		endif
	else
		aAdd(aStr,PadR("TEL.FIJ: "+_es_act+"MORA: "+str(_xmora,2)+" - "+wsp_reg->(alltrim(telefono)+" -"+dtoc(fecha)+" "+left(hora,5)),__a))
	endif
	pwsp:= len(aStr)
endif

if xcapsol<>0
   _xx:= "   CAP.SOL."+alltrim(str(xcapsol,10,2))
else
   _xx:= ""
endif
maximo->(dbsetorder(1))
if maximo->(dbseek(x,.f.,.t.)) .and. (maximo->vto>=mydate() .and. fultcre<maximo->fecha)
   aAdd(aStr,PadR("MAXIMO AUTORIZADO POR "+n_whoami(maximo->userid)+" $"+alltrim(str(maximo->maximo,10,2))+" "+dtoc(maximo->fecha)+" "+alltrim(maximo->obs)+_xx,__a))
   maxobs:= maximo->obs
   maxuser:= n_whoami(maximo->userid)
   maxmax:= maximo->maximo
   maxfec:= maximo->fecha
else   
   aAdd(aStr,PadR("MAXIMO AUTORIZADO"+_xx,__a))
   maxobs:= ""
   maxuser:= ""
   maxmax:= 0
   maxfec:= ctod("")
endif   
xposma:= len(aStr)

fotos:= .f.
afotos:= {}
xposf1:= 0
xposf2:= 0
//ver foto
fotos->(dbsetorder(2))
if fotos->(dbseek(str(x,8),.f.))
	while fotos->(!eof() .and. dni==x)
		if !file("/datos/fotos/"+alltrim(fotos->foto))
			xdeta:= "FOTO NO REGISTRADA"
		else
			aDir:= Directory("/datos/fotos/"+alltrim(fotos->foto))
			if len(aDir)==1
				xdeta:= "Tomada el: "+dtoc(aDir[1,3])+" "+aDir[1,4]+" "+alltrim(Str(aDir[1,2],15,0))+"kb"
			else
				xdeta:= "Error en archivo de foto"	 
			endif
		endif
		aAdd(afotos,fotos->foto)
		numfoto:= substr(fotos->foto,5,4)
		aAdd(aStr,PadR("Foto:"+numfoto+" Fecha:"+dtoc(fotos->fecha)+" Inf:"+fotos->tipo+" "+xdeta,__a))
		if xposf1==0
			xposf1:= len(aStr)
		endif
		xposf2:= len(aStr)
		fotos:= .t.
		fotos->(dbskip())
	enddo
	aAdd(afotos,"todas")
	aAdd(aStr,PadR("Ver todas las fotos",__a))
	if xposf1==0
		xposf1:= len(aStr)
	endif
	xposf2:= len(aStr)
endif

//investigacion de domicilios y empleos
aInvestig:= {}
investiga:= .f.
xposi1:= 0
xposi2:= 0
investig->(dbsetorder(3)) //POR DNI MAS DT + DOMICILIO
investig->(dbseek(str(x,8),.f.))
while investig->(!eof() .and. dni==x)
   is:= istatus()
   xstatus:= is[1]
   xdomicilio:= is[2]
   xi:= investig->(xstatus+"|"+dtoc(fecha)+"|"+alltrim(xdomicilio)+"|"+alltrim(localidad)+if(dt=="T","|("+alltrim(empresa)+")",""))
   aAdd(aStr,PadR(xi,__a))
   aAdd(aInvestig,investig->(recno()))
   if xposi1==0
      xposi1:= len(aStr)
   endif
   xposi2:= len(aStr)
   investiga:= .t.
   investig->(dbskip())   
enddo

if mae_cli->codigo==x
	if !empty(mae_cli->mailok)
		mok:= "Mail Confirmado:"
	else
		mok:= "Mail:"
	endif
	aAdd(aStr,PadR(mok+" "+alltrim(mae_cli->email),__a))
	posmail:= len(aStr)
else
	posmail:= 0
endif

if nntarj .or. nnBlue .or. OtroCredito .or. AJT .or. AJTB .or. GTarjeta .or. mborr .or. fotos
   while .t.
      xtit:= "CONSULTA DNI"
      if !empty(mae_cli->fecdef)
         xtit:= "PERSONA FALLECIDA "+DTOC(mae_cli->fecdef)
      endif
      xrm:= max(int((maxrow()/2)-((len(aStr)+1)/2)),1)
      xOpc:= Confirm(xtit,aStr,xrm,3,"M",,xOpc)
      if xopc==0
         exit
      endif
      auxf5:= setkey(K_F5,{|| nil })
      auxf7:= setkey(K_F7,{|| nil })
      do case
      Case credPos>0 .and. xOpc>=CredPos .and. xOpc<=CredPos+len(creditos)-1
           // es un credito
           consulta(creditos[xopc-CredPos+1],,x)
      Case credPos>0 .and. xOpc==CredPos-1 .and. !Empty(tCreditos)
           While .t.
              xOpc2:= Confirm("Ver Cr‚ditos",tCreditos,4,59,"M")
              if xOpc2>0
                 consulta(tcreditos[xopc2],,x)
              else
                 exit
              endif
           endDo
      Case tarjPos1>0 .and. xOpc>=TarjPos1 .and. xOpc<=TarjPos2
           // es una tarjeta
           if !left(aStr[xOpc],1)$NOPROPIO
              Proye_Deuda(tarjetas->(cmpReturn(x,{|| ntarj },1,.f.,,btarj)))
              if confirm("Ver Cuenta Corriente Cartera Activa:",{"No","Si"})==2
                 if tarjetas->(cmpReturn(x,,1,.f.,,btarj))
                    infcuetar(tarjetas->titular)
                 endif
              endif
           Else
              if confirm("Ver Cuenta Corriente BLUE CARD:",{"No","Si"})==2
                 if btarjeta->(cmpReturn(x,,1,.f.))
                    bcinfcuetar(btarjeta->titular)
                 endif
              endif
           Endif
      Case GTarjPos1>0 .and. xOpc>=GTarjPos1 .and. xOpc<=GTarjPos2
           // es una garantia de tarjeta
           if !substr(aStr[xOpc],6,1)$NOPROPIO
              Proye_Deuda(tarjetas->(cmpReturn(aTarj[xOpc-GTarjPos1+1],{|| ntarj },1,.f.,,btarj)))
           endif
      Case pAJTej==xOpc
           //Show_AJ_Tarj(x)
      Case pAJT==xOpc
           Show_AJ_Tarj(x)
      Case pAJTB==xOpc
           Sh_AJ_blue(x)
      Case pos_bp==xOpc
           ver_bp(x)
      Case pMBorr==xOpc
           VerMensajes(x)
      Case posmail==xOpc
           Error("Mail",alltrim(mae_cli->email),alltrim(mae_cli->mailok))
			//aqui para llevar al procesos de reconfirmar
      Case newmsg==xOpc
	      alta_mensaje(,x)
      Case pPromesa==xOpc
           VerPromesas(x)
      Case pTlp==xOpc
           VerTeleprom(x)
      Case pWsp==xOpc
           VerWsp(x)
      Case xposma==xOpc
           if maximoautorizado(x)
              aStr[xposma] := PadR("MAXIMO AUTORIZADO POR "+n_whoami(maximo->userid)+" $"+alltrim(str(maximo->maximo,10,2))+" "+alltrim(maximo->obs)+_xx,__a)
		   endif
      Case xposf1>0 .and. xOpc>=xposf1 .and. xOpc<=xposf2
		   if xopc=xposf2
			   verfotos(x)
		   else
	         _foto:= aFotos[xOpc-xposf1+1]
    	      if file("/datos/fotos/"+alltrim(_foto))
               verfotos(x,alltrim(_foto))
			      //fotoscr:= savescreen()
            	//__run(browser+" /datos/fotos/"+alltrim(_foto))
	            //restore screen from fotoscr
    	      else
        	      Error("Foto no registrada")
	         endif
		 endif

      Case xposi1>0 .and. xOpc>=xposi1 .and. xOpc<=xposi2
         _investig:= aInvestig[xOpc-xposi1+1]
         investig->(dbgoto(_investig))
         do case 
         case investig->dt=="D"
            do case
            case investig->status==" "
               Error("Domicilio sin investigar")
            case investig->status=="O"
               Error("Domicilio OK - Atendio: "+alltrim(investig->atendio)+" Fecha:"+dtoc(investig->fecconf),;
                     "Vivienda: "+alltrim(investig->vivienda)+" Fachada: "+alltrim(investig->fachada),;
               "Izq: "+alltrim(investig->izquierdo)+" Der: "+alltrim(investig->derecho)+" Frente: "+alltrim(investig->frente))
            case investig->status=="M"
               Error("Domicilio Mal - Atendio: "+alltrim(investig->atendio)+" Fecha:"+dtoc(investig->fecconf),;
                     "Vivienda: "+alltrim(investig->vivienda)+" Fachada: "+alltrim(investig->fachada),;
               "Izq: "+alltrim(investig->izquierdo)+" Der: "+alltrim(investig->derecho)+" Frente: "+alltrim(investig->frente))
            end case
         case investig->dt=="T"
            do case
            case investig->status==" "
               Error("Empleo sin investigar")
            case investig->status=="O"
               Error("Empleo OK - Atendio: "+alltrim(investig->atendio)+" Fecha:"+dtoc(investig->fecconf),;
                     "Obs: "+alltrim(investig->obs))
            case investig->status=="M"
               Error("Empleo Mal - Atendio: "+alltrim(investig->atendio)+" Fecha:"+dtoc(investig->fecconf),;
                     "Obs: "+alltrim(investig->obs))
            end case
         end case
      OtherWise
           // es el seven o renglones sin datos
           Error("NO HAY MAS INFORMACION DISPONIBLE")
      endCase
      
      setkey(K_F5,auxf5)
      setkey(K_F7,auxf7)

   endDo
   Restore Screen From Scr
   rta:= .f.
   if pregunta
      rta:= Confirm("Seleccione:",{"Continuar","Abortar"})==1
   endif
endif
if !pregunta
   okCtrl:= .t.
else
   okCtrl:= rta
endif
if okCtrl .and. nntarj .and. titTarj!=x
   rrr:= mae_cli->(RecNo())
   mae_cli->(dbSeek(titTarj,.f.))
   rta:= CtrlDni(titTarj,pregunta)
   mae_cli->(dbGoto(rrr))
endif
if !pregunta
   okCtrl:= .t.
   rta:= .t.
else
   okCtrl:= rta
endif
if okCtrl .and. GTarjeta
   For i:= 1 to len(aTarj)
      rrr:= mae_cli->(RecNo())
      mae_cli->(dbSeek(aTarj[i],.f.))
      Rta:= CtrlDni(aTarj[i],pregunta)
      mae_cli->(dbGoto(rrr))
      if !Rta
         exit
      endif
   EndFor
endif
mae_cli->(dbgoto(rxr))
KeyBoard(Chr(0))
nInkey()
Return Rta

function ver_bp(x)
local astr:= {}
    anexodp->(dbSetOrder(1))
    anexodp->(dbSeek(str(x,8),.f.))
    while anexodp->(!Eof() .and. anexodp->dni==x)
        if anexodp->tipobien=="V"
            aAdd(astr,"PROPIEDAD UBICADA EN: "+alltrim(anexodp->ubicacion))
        else
            aAdd(astr,"VEHICULO DOMINIO: "+alltrim(anexodp->DOMINIO)+" MARCA: "+alltrim(anexodp->MARCA)+" MODELO: "+alltrim(anexodp->MODELO)+" AÑO "+str(anexodp->ANO))
        endif
        anexodp->(dbSkip())
    enddo
    if len(aStr)>0
	confirm("BIENES PERSONALES",astr,5,5,"M")
    endif
return

function verdetallessvn(xdatos,xsexo)
local scr:= savescreen()
local j
nRecu(2,30,3+len(xdatos),78)
for j:= 1 to len(xdatos)
   @ 2+j,31 Say xdatos[j,1]+" "+alltrim(xdatos[j,2]) Color nGetColor(6)
endfor
ninkey(0)
restore screen from scr
return


function rtatp()
if rta==1
   return "TEL OK."
else
   return "TEL MAL"
endif

Function detalletp()
local rta:= ""
if tpcall->rta==1
   if empty(tpcall->llamadafec)
      rta:= "SIN LLAMAR"
   else	 
      rta:= tpcall->("LLAMADO EL:"+dtoc(llamadafec)+" "+llamadahor+" "+tprta)
   endif
else
   rta:= "SIN LLAMAR-TELEFONO MAL"
endif	 
return padr(rta,40)

Function detalletp2()
local rta:= ""
rta:= tpcall->(if(!empty(codop),alltrim(codop)+alltrim(str(nrocred))+"-","")+alltrim(tarjeta)+" Mora:"+alltrim(str(mora)))
return padr(rta,40)

Function VerTeleprom(x)
local campos:= {}
local descris:= {}
local indices:= {}
local tmp:= "",ca
local control:= {.f.,.f.,.f.,.f.}

aAdd(campos,'{"FECHA"           ,"M"  ,".f.",".f."}')
aAdd(campos,'{"TELCLI"          ,"M"  ,".f.",".f."}')
aAdd(campos,'{"rtatp()"         ,"M"  ,".f.",".f."}')
aAdd(campos,'{"DETALLETP()"     ,"M"  ,".f.",".f."}')
aAdd(campos,'{"DETALLETP2()"     ,"M"  ,".f.",".f."}')

aAdd(descris,'{"FECHA;CARGA       ",""    , ""         }')
aAdd(descris,'{"TELEFONO          ",""    , "@!"       }')
aAdd(descris,'{"STATUS            ",""    , "@!"       }')
aAdd(descris,'{"DETALLE           ",""    , "@!"         }')
aAdd(descris,'{"CREDITO/TARJETA   ",""    , "@!"         }')

tpcall->(dbSetOrder(2))
if tpcall->(dbSeek(Str(x,8),.f.))
   tmp:= GetNomDbfAux("TP",".NTX")
   ca:= select()
   select tpcall
   dbSetOrder(2)
   auxi:= alltrim(str(x))
   index on Fecha To (tmp) While dni==&auxi.
   tpcall->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1))
   set Index To tpcall1,tpcall2
   ferase(tmp)
   select (ca)
endif
tpcall->(dbSetOrder(1))
Return

Function detalleWSP()
local rta:= ""
if wsp_reg->escelular
	if wsp_reg->sinwsp
		rta:= "CELULAR SIN WSP"
	else
		rta:= "CELULAR CON WSP"
	endif
else
	rta:= "TELEFONO FIJO.."
endif
return padr(rta,20)

Function detalleWSP2()
local rta:= ""
rta:= wsp_reg->(alltrim(codop)+alltrim(str(nrocred))+" "+act_ej+" Mora:"+alltrim(str(mora)))
return padr(rta,30)

Function VerWSP(x)
local campos:= {}
local descris:= {}
local indices:= {}
local tmp:= "",ca
local control:= {.f.,.f.,.f.,.f.}

aAdd(campos,'{"FECHA"           ,"M"  ,".f.",".f."}')
aAdd(campos,'{"TELEFONO"        ,"M"  ,".f.",".f."}')
aAdd(campos,'{"DETALLEWSP()"     ,"M"  ,".f.",".f."}')
aAdd(campos,'{"DETALLEWSP2()"     ,"M"  ,".f.",".f."}')

aAdd(descris,'{"FECHA;CARGA       ",""    , ""         }')
aAdd(descris,'{"TELEFONO          ",""    , "@!"       }')
aAdd(descris,'{"DETALLE           ",""    , "@!"         }')
aAdd(descris,'{"CREDITO           ",""    , "@!"         }')

wsp_reg->(dbSetOrder(2))
if wsp_reg->(dbSeek(Str(x,8),.f.))
   tmp:= GetNomDbfAux("WP",".NTX")
   ca:= select()
   select wsp_reg
   dbSetOrder(2)
   auxi:= alltrim(str(x))
   index on Fecha To (tmp) While dni==&auxi.
   wsp_reg->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1))
   set Index To wsp_reg1,wsp_reg2
   ferase(tmp)
   select (ca)
endif
wsp_reg->(dbSetOrder(1))
Return

function getabogado(a,d,f)
local rta:= ""
if a==0
   rta:= ""
else
   rta:= left(Abogado->(cmpReturn(a,{|| Nombre},1,.f.)),5)+" "
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(d,.f.))
   while mae_cred->(!eof() .and. codsolic==d)
      if en_ajc(mae_cred->codop,mae_cred->nrocred)
         if caj_cred->abogado==a 
            if empty(caj_cred->cancela) .or. caj_cred->cancela>=f
               rta+= " "+strtran(mae_cred->(codop+"/"+str(nrocred))," ","")
            endif     
         endif
      endif
      mae_cred->(dbskip())
   enddo
   if en_ajt(d)
      if caj_tarj->abogado==a
         if empty(caj_tarj->cancela) .or. caj_tarj->cancela>=f
            rta+= " TARJ"
         endif
      endif
   endif
endif
return padr(rta,15)


Function VerMensajes(x)
local campos:= {}
local descris:= {}
local indices:= {}
local tmp:= "",ca
local control:= {.f.,.f.,.t.,"nborra()"}
//local control:= {.f.,.f.,.f.,.f.}

aAdd(campos,'{"FECHA"           ,"M"  ,".f.",".f."}')
aAdd(campos,'{"MENSAJE"         ,"M"  ,".f.",".f."}')
aAdd(campos,'{"getabogado(abogado,codigo,fecha)","M"  ,".f.",".f."}')
aAdd(campos,'{"n_WhoAmi(userid)","M"  ,".f.",".f."}')
aAdd(campos,'{"codint"          ,"M"  ,".f.",".f."}')

aAdd(descris,'{"FECHA;CARGA       ",""    , ""         }')
aAdd(descris,'{"MENSAJE           ",""    , "@!"       }')
aAdd(descris,'{"ABOGADO           ",""    , "@!"       }')
aAdd(descris,'{"CARGADO;POR       ",""    , "@!"       }')
aAdd(descris,'{"NOTA              ",""    , "999"       }')

mensajes->(dbSetOrder(1))
if mensajes->(dbSeek(Str(x,8),.f.))
   tmp:= GetNomDbfAux("MEN",".NTX")
   ca:= select()
   select mensajes
   dbSetOrder(1)
   auxi:= alltrim(str(x))
   index on Fecha To (tmp) While codigo==&auxi.
   mensajes->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1))
   set Index To mensaje1,mensaje2,mensaje3
   ferase(tmp)
   select (ca)
endif
Return

Function VerPromesas(x)
local campos:= {}
local descris:= {}
local indices:= {}
local tmp:= "",ca
local control:= {.f.,.f.,.f.,.f.}
//local control:= {.f.,.f.,.t.,"nborraprom()"}

aAdd(campos,'{"FECPAGO"         ,"M"  ,".f.",".f."}')
aAdd(campos,'{"n_WhoAmi(userid)","M"  ,".f.",".f."}')
aAdd(campos,'{"FECHA"           ,"M"  ,".f.",".f."}')
aAdd(campos,'{"RECIBO"          ,"M"  ,".f.",".f."}')
aAdd(campos,'{"FECRECIBO"       ,"M"  ,".f.",".f."}')

aAdd(descris,'{"FECHA;PAGO        ",""    , ""         }')
aAdd(descris,'{"CARGADO;POR       ",""    , "@!"       }')
aAdd(descris,'{"FECHA;CARGA       ",""    , ""         }')
aAdd(descris,'{"RECIBO            ",""    , ""         }')
aAdd(descris,'{"FECHA;RECIBO      ",""    , ""         }')

promesas->(dbSetOrder(1))
if promesas->(dbSeek(Str(x,8),.f.))
   tmp:= GetNomDbfAux("MEN",".NTX")
   ca:= select()
   select promesas
   dbSetOrder(1)
   auxi:= alltrim(str(x))
   index on Fecha To (tmp) While codigo==&auxi.
   promesas->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1))
   set Index To promesa1
   ferase(tmp)
   select (ca)
endif
Return


Function VerOldMensajes(x)
local campos:= {}
local descris:= {}
local indices:= {}
local tmp:= "",ca
local control:= {.f.,.f.,.f.,.f.}

aAdd(campos,'{"MENSAJE"             ,"M"  ,".f.",".f."}')
aAdd(campos,'{"FECPAGO"             ,"M"  ,".f.",".f."}')
aAdd(campos,'{"n_WhoAmi(userid)"    ,"M"  ,".f.",".f."}')
aAdd(campos,'{"FECHA"               ,"M"  ,".f.",".f."}')
aAdd(campos,'{"n_WhoAmi(useridbaja)","M"  ,".f.",".f."}')
aAdd(campos,'{"FECHABAJA"           ,"M"  ,".f.",".f."}')

aAdd(descris,'{"MENSAJE           ",""    , "@!"       }')
aAdd(descris,'{"FECHA;PAGO        ",""    , ""         }')
aAdd(descris,'{"CARGADO;POR       ",""    , "@!"       }')
aAdd(descris,'{"FECHA;CARGA       ",""    , ""         }')
aAdd(descris,'{"BORRADO;POR       ",""    , "@!"       }')
aAdd(descris,'{"FECHA;BAJA        ",""    , ""         }')

// Cajas(3,10,6,69)
oldmsg->(dbSetOrder(1))
if oldmsg->(dbSeek(Str(x,8),.f.))
   tmp:= GetNomDbfAux("MEN",".NTX")
   ca:= select()
   select oldmsg
   dbSetOrder(1)
   auxi:= alltrim(str(x))
   index on Fecha To (tmp) While codigo==&auxi.
   oldmsg->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1))
   set Index To oldmsg1,oldmsg2,oldmsg3
   ferase(tmp)
   select (ca)
endif

Return

Function nBorra()
local ca:= select()
local aRec:= {}
if !n_login()
   select (ca)
   return .f.
endif
if !Autorizado("EXTRASUP")
   select (ca)
   return .f.
endif
select (ca)
arec:= getAField2()
oldmsg->(PUTAFIELD2(arec,1))
oldmsg->(nrlock())
oldmsg->fechabaja:= myDate()
oldmsg->horabaja:= time()
oldmsg->useridbaja:= n_UserID()
oldmsg->(dbunlock())
oldmsg->(dbcommit())
select (ca)
return .t.

Function nBorraProm()
local ca:= select()
local aRec:= {}
if !n_login()
   select (ca)
   return .f.
endif
select (ca)
arec:= getAField2()
oldpro->(PUTAFIELD2(arec,1))
oldpro->(nrlock())
oldpro->fechabaja:= myDate()
oldpro->horabaja:= time()
oldpro->useridbaja:= n_UserID()
oldpro->(dbunlock())
oldpro->(dbcommit())
select (ca)
return .t.

Function CtrlSeven(x,aa,fseven,fh,xfec,str1,mrta,frta)
local rta:= .f., aStr:= {}, docu,xsexo, Str:= '', scr
local cantseven:= 0
local xarch:= ""
mrta:= nil
frta:= nil
str1:= ""
xfec:= ctod("")
docu:= rdni(x,@xsexo)
ifnil(@fseven,.f.)
fh:= ctod("")
if fseven
   cantseven:= iSeven(val(docu),xsexo,myDate(),,20,.t.,,@fh,.t.,@mrta,@frta)
else
   cantseven:= iSeven(val(docu),xsexo,myDate()-365,,,,,@fh,.t.,@mrta,@frta) //antes ctod("") 17/08/2010
endif
rta:= cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0
if Rta
   Scr:= SaveScreen()
   if cantseven[1]<0
      Str:= "ERROR EN SEVEN"
      str1:= Str
   else
      Str:= "EN SEVEN * "
      if cantseven[1]>0
         Str+= "MASC."+str(cantseven[3],2)+"/"+str(cantseven[1],2)+" * "
      endif
      if cantseven[2]>0
         Str+= "FEM."+str(cantseven[4],2)+"/"+str(cantseven[2],2)+" * "
      endif
      if !empty(fh)
         Str+= " Fec."+dtoc(fh)
      endif
      str1:= Str
   endif
   xarch:= ""
   xfec:= ctod("")
   versevhist(x,@xarch,@xfec)
   if !empty(xfec)
      Str+= "  Ultimo Seven Grabado:"+dtoc(xfec)
   endif
   aAdd(aStr,PadR(Str,__a))
   if aa==nil
      nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
      Say("CONSULTA SEVEN",5,7)
      aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr)
      Restore Screen From Scr
      rta:= Confirm("Seleccione:",{"Continuar","Abortar"})!=1
   else
      for i:= 1 to len(aStr)
          aAdd(aa,aStr[i])
      endfor
      rta:= .t.
   endif
else
   xarch:= ""
   xfec:= ctod("")
   versevhist(x,@xarch,@xfec)
endif
Return rta

*******************
Function Boletin(tarj,titu,aInfo,lstBoletin)
local rta:= .f.
ifnil(@titu,val(subStr(right(allTrim(tarj),11),1,8)))
aInfo:= {}
lstBoletin:= {'',ctod(''),''}
if Boletin->(cmpReturn(titu,,2,.f.))
   boletin->(ordSetFocus(2))
   while boletin->(!eof() .and. titular==titu)
      if boletin->ntarj==tarj
      *if right(allTrim(boletin->ntarj),2)==right(allTrim(tarj),2)
         aAdd(aInfo,{boletin->ntarj,boletin->fecha,boletin->motivo})
         if lstBoletin[2]<boletin->fecha
            lstBoletin[1]:= boletin->ntarj
            lstBoletin[2]:= boletin->fecha
            lstBoletin[3]:= boletin->motivo
         endif
         rta:= .t.
      endif
      boletin->(dbSkip())
   enddo
   boletin->(ordSetFocus(1))
endif
Return rta

**********************
Function Boletin_Dni(x,aInfo)
local rta:= .f.
aInfo:= {}
if Boletin->(cmpReturn(x,,2,.f.))
   boletin->(ordSetFocus(2))
   while boletin->(!eof() .and. titular==x)
      aAdd(aInfo,{boletin->ntarj,boletin->fecha,boletin->motivo,boletin->imprime})
      rta:= .t.
      boletin->(dbSkip())
   enddo
   boletin->(ordSetFocus(1))
endif
Return rta

**********************
Function CtrlBoletin(tarj,titu)
local lstBoletin:={}
if boletin(tarj,titu,,@lstBoletin)
   return dtoc(lstBoletin[2])+' '+lstBoletin[3]
else
   return space(16)
endif

*******************
Function CtrlTarjeta(x,aa,titu,xda)
local rta:= .f., aStr:= {}, Scr, xbole:= .f.
rta:= tarjetas->(cmpReturn(x,,1,.f.))
xda:= ""
if rta
   //tiene tarjeta de credito
   titu:= tarjetas->titular
   xda:= ""
   descauto->(dbsetorder(2))
   if descauto->(dbseek(tarjetas->titular,.f.,.t.))
      if descauto->importe>0 .and. descauto->fecha>=mydate()
         xda:= "-DA$"+alltrim(str(descauto->importe))
      endif
   endif
   descauto->(dbsetorder(1))
   tarjetas->(cmpReturn(titu,,2,.f.))
   tarjetas->(ordSetFocus(2))
   While tarjetas->(!Eof() .and. titular==titu)
      _cs:= tr_ctrlseven()
      aAdd(aStr,PadR(mae_cli->(cmpReturn(tarjetas->dni,{||tarjetas->propio+'-'+str(codigo)+'-'+left(nombre,30)},1,.f.,.t.))+if(tarjetas->dni==x,' »',' >')+tarjetas->nTarj+' '+Ctrlboletin(tarjetas->ntarj,tarjetas->titular)+" "+substr(dtoc(tarjetas->venc),4)+" "+alltrim(str(tarjetas->nrosol))+_cs,__a))
      tarjetas->(dbSkip())
   EndDo
   tarjetas->(ordSetFocus(1))
   tarjetas->(cmpReturn(titu,,2,.f.))
   if aa==nil
      Scr:= SaveScreen()
      nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
      Say("TARJETA DE CREDITO",5,7)
      aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr)
      Restore Screen From Scr
      rta:= Confirm("Seleccione:",{"Continuar","Abortar"})!=1
   else
      for i:= 1 to len(aStr)
          aAdd(aa,aStr[i])
      endfor
      rta:= .t.
   endif
endif
Return rta

*******************
Function CtrlBlue(x,aa,titu)
local rta:= .f., aStr:= {}, Scr, xbole:= .f.
rta:= btarjeta->(cmpReturn(x,,1,.f.))
if rta
   //tiene tarjeta de credito
   titu:= btarjeta->titular
   btarjeta->(cmpReturn(titu,,2,.f.))
   btarjeta->(ordSetFocus(2))
   While btarjeta->(!Eof() .and. titular==titu )
      //aAdd(aStr,PadR(mae_cli->(cmpReturn(btarjeta->dni,{||btarjeta->propio+'-'+str(codigo)+'-'+left(nombre,30)},1,.f.,.t.))+if(btarjeta->dni==x,' »',' >')+btarjeta->nTarj+' '+Ctrlboletin(btarjeta->ntarj,btarjeta->titular),__a))
      aAdd(aStr,PadR(mae_cli->(cmpReturn(btarjeta->dni,{||btarjeta->propio+'-'+str(codigo)+'-'+left(nombre,30)},1,.f.,.t.))+if(btarjeta->dni==x,' »',' >')+btarjeta->nTarj,__a))
      btarjeta->(dbSkip())
   EndDo
   btarjeta->(ordSetFocus(1))
   btarjeta->(cmpReturn(titu,,2,.f.))
   if aa==nil
      Scr:= SaveScreen()
      nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
      Say("TARJETA DE CREDITO",5,7)
      aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr)
      Restore Screen From Scr
      rta:= Confirm("Seleccione:",{"Continuar","Abortar"})!=1
   else
      for i:= 1 to len(aStr)
          aAdd(aa,aStr[i])
      endfor
      rta:= .t.
   endif
endif
Return rta

*******************
Function CtrlGarTarjeta(x,aa,aTarj)
local rta:= .f., aStr:= {}, Scr, xbole:= .f.
rta:= tarjetas->(cmpReturn(x,,4,.f.))
aTarj:= {}
if rta
   //garante tarjeta de credito
   tarjetas->(ordSetFocus(4))
   While tarjetas->(!Eof() .and. garante==x )
      _cs:= tr_ctrlseven()
      aAdd(aStr,PadR("GAR. "+mae_cli->(cmpReturn(tarjetas->dni,{||tarjetas->propio+'-'+str(codigo)+'-'+left(nombre,25)},1,.f.,.t.))+if(tarjetas->dni==x,' »',' >')+tarjetas->nTarj+' '+Ctrlboletin(tarjetas->ntarj,tarjetas->titular)+_cs,__a))
      aAdd(aTarj,tarjetas->titular)
      tarjetas->(dbSkip())
   EndDo
   tarjetas->(ordSetFocus(1))
   if aa==nil
      Scr:= SaveScreen()
      nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
      Say("TARJETA DE CREDITO GARANTIA",5,7)
      aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr)
      Restore Screen From Scr
      rta:= Confirm("Seleccione:",{"Continuar","Abortar"})!=1
   else
      for i:= 1 to len(aStr)
          aAdd(aa,aStr[i])
      endfor
      rta:= .t.
   endif
endif
Return rta

Function CtrlCredito(x,aa,cc,cc2,fultcre)
local rta:= rta1:= rta2:= .f., aStr:= {}, Scr
local auxreng:= 0
local credact:= credabog:= credexjud:= credincob:= 0
local cancact:= cancabog:= cancexjud:= cancincob:= 0
local enaj,stacta
fultcre:= ctod("")
if cc==nil
   cc:= {}
endif
if cc2==nil
   cc2:= {}
endif
// me fijo por solicitante
rta1:= mae_Cred->(cmpReturn(x,,1,.f.))
// me fijo por garante
rta2:= mae_Cred->(cmpReturn(x,,2,.f.))
if rta1 .or. rta2
   //existen credito personales
   aAdd(aStr,mae_cli->(str(codigo)+'-'+left(nombre,30)+' CREDITOS '))
   auxreng:= len(aStr)
   if rta1
      mae_Cred->(cmpReturn(x,,1,.f.))
      mae_cred->(ordSetFocus(1))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==x
            if fultcre<mae_cred->fecalta
	       fultcre:= mae_cred->fecalta
	    endif
            enaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
            stacta:= statusacta()
            if !mae_cred->propio$nopropio
               if malPago() .or. enaj  .or. str(stacta,1)$"12"
	          if mae_cred->cuotadeu>0
	             xxx:= ' Venc:'+dtoc(VencimCuot(PrimCuotAdeu()))
		  else
		     xxx:= ' Venc:'+dtoc(VencimCuot(mae_cred->cuotas))
		  endif
		  xda:= ""
		  descauto->(dbsetorder(1))
 	          if descauto->(dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.))
	             if descauto->importe>0 .and. descauto->fecha>=mydate()
	                xda:= "-DA$"+alltrim(str(descauto->importe))
	             endif
	          endif
		  _mens:= ""
		  if menscr->(cmpReturn(mae_cred->codop+Str(mae_cred->nrocred),,1,.f.))		  
		     _mens:= "(tiene mensaje)"
		  endif
		  _cs:= cr_ctrlseven()
                  aAdd(aStr,PadR(mae_cred->propio+'-'+"Sol.>"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cta.:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+xxx+if(str(stacta,1)$"12"," ACTA","")+_cs+if(enaj," Abo."+str(caj_cred->abogado,2)+if(empty(caj_cred->cancela),""," Can."),"")+xda+_mens,__a))
                  aAdd(cc,mae_cred->(codop+Str(nrocred)))
               endif
               if enaj
                  if !empty(caj_cred->fec3)
                     credincob++
                     if !empty(caj_cred->cancela)
                        cancincob++
                     endif
                  else
                     if str(caj_cred->abogado,1)$"045" .or. caj_cred->abogado==30
                        credexjud++
                        if !empty(caj_cred->cancela)
                           cancexjud++
                        endif
                     else
                        credabog++
                        if !empty(caj_cred->cancela)
                           cancabog++
                        endif
                     endif
                  endif
               else
                  credact++
                  if mae_cred->cuotadeu==0
                     if !str(stacta,1)$"12"
                        cancact++
                     endif
                  endif
               endif
            endif
            aAdd(cc2,mae_cred->(codop+Str(nrocred)))
            mae_Cred->(dbSkip())
      EndDo
   endif
   if rta2
      mae_Cred->(cmpReturn(x,,2,.f.))
      mae_cred->(ordSetFocus(2))
      While mae_cred->(!Eof()) .and. mae_Cred->codGara==x
            if fultcre<mae_cred->fecalta
	       fultcre:= mae_cred->fecalta
	    endif
            enaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
            stacta:= statusacta()
            if !mae_cred->propio$nopropio
               if malPago() .or. enaj  .or. str(stacta,1)$"12"
	          if mae_cred->cuotadeu>0
	             xxx:= ' Venc:'+dtoc(VencimCuot(PrimCuotAdeu()))
		  else
		     xxx:= ' Venc:'+dtoc(VencimCuot(mae_cred->cuotas))
		  endif
		  xda:= ""
		  descauto->(dbsetorder(1))
 	          if descauto->(dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.))
	             if descauto->importe>0 .and. descauto->fecha>=mydate()
	                xda:= "-DA$"+alltrim(str(descauto->importe))
	             endif
	          endif
		            _cs:= cr_ctrlseven()
                  aAdd(aStr,PadR(mae_cred->propio+'-'+"Gar.>"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cta.:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+xxx+if(str(stacta,1)$"12"," ACTA","")+_cs+if(enaj," Abo."+str(caj_cred->abogado,2)+if(empty(caj_cred->cancela),""," Can.")+xda,""),__a))
                  aAdd(cc,mae_cred->(codop+Str(nrocred)))
               endif
               if enaj
                  if !empty(caj_cred->fec3)
                     credincob++
                     if !empty(caj_cred->cancela)
                        cancincob++
                     endif
                  else
                     if str(caj_cred->abogado,1)$"045" .or. caj_cred->abogado==30
                        credexjud++
                        if !empty(caj_cred->cancela)
                           cancexjud++
                        endif
                     else
                        credabog++
                        if !empty(caj_cred->cancela)
                           cancabog++
                        endif
                     endif
                  endif
               else
                  credact++
                  if mae_cred->cuotadeu==0
                     if !str(stacta,1)$"12"
                        cancact++
                     endif
                  endif
               endif
            endif
            aAdd(cc2,mae_cred->(codop+Str(nrocred)))
            mae_Cred->(dbSkip())
      EndDo
   endif
   if credact>0
      aStr[auxreng]+= "ACT."+alltrim(str(cancAct))+"/"+alltrim(str(credAct))+"-"
   endif
   if credexjud>0
      aStr[auxreng]+= "EJ."+alltrim(str(cancexjud))+"/"+alltrim(str(credexjud))+"-"
   endif
   if credabog>0
      aStr[auxreng]+= "Abo."+alltrim(str(cancabog))+"/"+alltrim(str(credabog))+"-"
   endif
   if credincob>0
      aStr[auxreng]+= "Inc."+alltrim(str(cancincob))+"/"+alltrim(str(credincob))+"-"
   endif
   aStr[auxreng]:= padr(aStr[auxreng],__a)
   if aa==nil
      Scr:= SaveScreen()
      mae_cred->(ordSetFocus(1))
      nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
      Say("OTROS CREDITOS",5,7)
      aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr)
      Restore Screen From Scr
      rta:= Confirm("Seleccione:",{"Continuar","Abortar"})!=1
   else
      for i:= 1 to len(aStr)
          aAdd(aa,aStr[i])
      endfor
      rta:= .t.
   endif
endif
Return rta

function malPago()
local rta:= .f.
rta:=  mae_cred->cuotAdeu>0 .or. mae_cred->cartas>0 .or. ctrl_cre->(cmpReturn(mae_cred->codop+Str(mae_cred->nrocred),,1,.f.)) .or. menscr->(cmpReturn(mae_cred->codop+Str(mae_cred->nrocred),,1,.f.))
Return rta

*********************
* anulaci¢n de creditos
*
Function Anula_Cred()
local scr:= saveScreen(),cod:= Space(3),cre:= 0,xsaldo:= 0
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
While .t.
   xsaldo:= 0
   nRecu(10,10,20,70)
   @ 10,11 Say "INGRESO CODIGO 999 PARA CARGA DE FACTURA ANULADA"
   @ 11,11 Say "CODIGO.:" Get Cod Picture "@!"         Valid cod=="999" .or. ayudaCred(@Cre,@Cod,1)
   @ 12,11 Say "CREDITO:" Get Cre Picture "9999999999" When  cod!="999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if lastkey()==27
      exit
   endif
   if cod=="999"
      if Confirm("Confirma carga de factura anulada?",{"No","Si"})==2
         Start_TTS()
         if val(getenv("SUC"))==1
            numfac:= ActRecurso(1)      // tomo numerador factura y sumo 1
         else
            numfac:= ActRecurso(26)      // tomo numerador factura y sumo 1
         endif
         fact_anu->(ndbAppend())
         replace fact_anu->CODOP    with COD
         replace fact_anu->USERID   with n_UserID()
         replace fact_anu->FECHA    with myDate()
         replace fact_anu->FECMOV   with myDate()
         replace fact_anu->FACTURA  with "B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(numfac))
         fact_anu->(ndbunlock())
         fact_anu->(dbCommit())
         End_TTS()
         Error("FACTURA:"+AllTrim(Str(numfac)))
      endif
      loop
   endif
   if !mae_cred->(cmpReturn(cod+str(cre,10),,3,.f.))
      error("credito no encontrado")
      loop
   endif
   if mae_cred->fecAlta<>myDate()
      error("Credito no es del dia")
      loop
   endif
   @ 11,30 Say Mae_oper->(cmpReturn(Cod,{|| descrip },1,.f.)) Picture "@!"
   @ 12,30 Say Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
   @ 13,30 Say "FECHA Y HORA: "+DToC(Mae_Cred->FecAlta)+' '+Str(Mae_Cred->HoraAlta)
   @ 14,30 Say "CAPITAL..: "+Str(mae_cred->capital)
   @ 15,30 Say "CUOTAS...: "+Str(mae_cred->cuotas)
   @ 17,30 Say "IMP.CUOTA: "+Str(mae_cred->ImpCuota)
   @ 18,30 Say "AUTORIZ..: "+Str(mae_cred->nAutor)
   @ 19,30 Say "FACTURA..: "+mae_cred->factura
   xsaldo:= 0
   xcantmov:= 0
   if cta_cte->(cmpReturn(cod+str(cre,10),,1,.f.))
      cta_cte->(ordSetFocus(1))
      while cta_cte->(!eof() .and. codop==cod .and. nrocred==cre)
         xsaldo+= cta_cte->(debe-haber)
         xcantmov++
         cta_cte->(dbSkip())
      enddo
   endif
   if xcantmov>1
      error("IMPOSIBLE ANULAR FACTURA","CREDITO CON MOVIMIENTOS")
      loop
   endif
   if confirm("Confirma Anulaci¢n:",{"No","Si"})!=2
      loop
   endif
   Start_TTS()
   mae_cred->(nRLock())
   fact_anu->(ndbAppend())
   replace fact_anu->CODOP    with COD
   replace fact_anu->NROCRED  with CRE
   replace fact_anu->USERID   with n_UserID()
   replace fact_anu->FECHA    with myDate()
   replace fact_anu->FECMOV   with mae_cred->fecAlta
   replace fact_anu->IMPCUOTA with mae_cred->impCuota
   replace fact_anu->CUOTAS   with mae_cred->cuotas
   replace fact_anu->CAPITAL  with mae_cred->capital
   replace fact_anu->FACTURA  with mae_cred->factura
   replace fact_anu->CODSOLIC with mae_cred->CODSOLIC
   replace fact_anu->CODGARA  with mae_cred->CODGARA
   replace fact_anu->NAUTOR   with mae_cred->NAUTOR
   replace fact_anu->FECVTO   with mae_cred->FECVTO
   replace fact_anu->COMERCIO with mae_cred->COMERCIO
   replace fact_anu->VUSERID  with mae_cred->USERID
   xmes:= month(mae_cred->fecvto)
   xano:= year(mae_cred->fecvto)
   if !empty(mae_cred->(NAutor))
      if autoriza->(cmpreturn(mae_cred->NAutor,,1,.f.))
         autoriza->(nRLock())
         Replace autoriza->nrocred  with 0
         Replace autoriza->codopcre with ""
         Replace autoriza->reserva  with ""
      endif
   endif
   if cta_cte->(cmpReturn(cod+str(cre,10),,1,.f.))
      cta_cte->(ordSetFocus(1))
      while cta_cte->(!eof() .and. codop==cod .and. nrocred==cre)
         cta_cte->(nRLock())
         cta_cte->(dbDelete())
         cta_cte->(dbSkip())
      enddo
   endif
   if mae_Cred->nropago>0 .and. pagos->(cmpReturn(mae_cred->nropago,,1,.f.))
      pagos->(dbSetOrder(1))
      while pagos->(!eof() .and. nropago==mae_Cred->nropago)
         pagos->(nrlock())
         replace pagos->anulado with .t.
         pagos->(dbskip())
      enddo
   endif
   //anular pago de premio presentacion
   recamigo:= 0
   amigo->(dbSetOrder(2))
   if amigo->(cmpReturn(cod+str(cre,10),,2,.f.))
      amigo->(nRLock())
      recamigo:= amigo->recibo
      amigo->(dbDelete())
   endif
   if !empty(mae_cred->cheque)
      if !("^"+AllTrim(mae_cred->cheque)+"^"$"^BONOS^EFE^")
         //borrar movimientos en banco
         ctaban->(dbSetOrder(4)) // CTABANC+CODMOV+COMPID
         if ctaban->(dbSeek(mae_cred->bco+"CHQ"+padr(mae_cred->cheque,15),.f.))
            ctaban->(nrlock())
            if !empty(ctaban->nroint)
	            //exe_proc_remoto("anulacred",str(ctaban->nroint,8))	       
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
                  car_caja->(nrlock())
                  car_caja->(dbDelete())
                  car_Caja->(dbSkip())
                  work()
               Enddo
               car_caja->(dbSetOrder(1))
            endif
            ctaban->(dbDelete())
         endif
      endif
      //exe_proc_remoto("borracheque",mae_cred->cheque)
      if mae_bank->(cmpreturn(mae_cred->cheque,,2,.f.))
         mae_bank->(nrlock())
         mae_bank->(dbDelete())
      endif 
   endif
   if mae_cred->codop=="RM "
      mae_cred->(addmoviRM(codop,nrocred,capital,0,"ANULA CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
   endif
   //anular las confirmaciones
   Confdat->(dbSetOrder(1))
   if confdat->(dbSeek(mae_cred->codsolic,.f.))
      while confdat->(!Eof() .and. dni==mae_cred->codsolic)
         if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_cred->nrocred
            confdat->(nrlock())
            confdat->codop:= ""
            confdat->nrocred:= 0
            confdat->fecotor:= ctod("")
            confdat->horaotor:= ""
            confdat->useridotor:= ""
         endif
         confdat->(dbSkip())
      enddo
   endif
   if mae_cred->codgara>0 .and. confdat->(dbSeek(mae_cred->codgara,.f.))
      while confdat->(!Eof() .and. dni==mae_cred->codgara)
         if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_cred->nrocred
            confdat->(nrlock())
            confdat->codop:= ""
            confdat->nrocred:= 0
            confdat->fecotor:= ctod("")
            confdat->horaotor:= ""
            confdat->useridotor:= ""
         endif
         confdat->(dbSkip())
      enddo
   endif
   infocome->(dbSetOrder(1))
   if infocome->(dbSeek(mae_cred->codsolic,.f.))
      while infocome->(!Eof() .and. dni==mae_cred->codsolic)
         if infocome->codop==mae_cred->codop .and. infocome->nrocred==mae_cred->nrocred
            infocome->(nrlock())
            infocome->codop:= ""
            infocome->nrocred:= 0
            infocome->fecotor:= ctod("")
            infocome->horaotor:= ""
            infocome->useridotor:= ""
         endif
         infocome->(dbSkip())
      enddo
   endif
   if mae_cred->codgara>0 .and. infocome->(dbSeek(mae_cred->codgara,.f.))
      while infocome->(!Eof() .and. dni==mae_cred->codgara)
         if infocome->codop==mae_cred->codop .and. infocome->nrocred==mae_cred->nrocred
            infocome->(nrlock())
            infocome->codop:= ""
            infocome->nrocred:= 0
            infocome->fecotor:= ctod("")
            infocome->horaotor:= ""
            infocome->useridotor:= ""
         endif
         infocome->(dbSkip())
      enddo
   endif
   //anular transferencia
   if mae_cred->montotr>0
      //anular pase de caja
      if mae_cred->pase_id>0
         transval->(dbSetOrder(1))
         if !transval->(dbSeek(DTOS(mae_cred->fecalta)+STR(mae_cred->pase_id,10),.f.))
            error("Pase de Caja no encontrado",str(mae_cred->pase_id))
         else
            transval->(nrlock())
            transval->(dbDelete())
         endif
      else
         error("No existe pase")
      endif
      //anular egreso del banco
      if mae_cred->exrt_id>0
         depobco->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
         if !depobco->(dbSeek(DTOS(mae_cred->fecalta)+str(mae_cred->exrt_id,7),.f.))
            Error("Extraccion no encontrada",str(mae_cred->exrt_id))
         else
            depobco->(nrlock())
            //borrar movimientos en banco
            ctaban->(dbSetOrder(2)) //CTABANC+dtos(fecemis)
            xbuscar:= depobco->(BCO+dtos(mae_cred->fecalta))
            if ctaban->(dbSeek(xbuscar,.f.))
               While ctaban->(!Eof() .and. CTABANC+DTOS(FECEMIS)==xbuscar)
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
         endif
      else
         Error("No existe Extraccion")
      endif
   endif
   //fin de anular confirmaciones
   mae_cred->(dbDelete())
   dbunlockall()
   dbCommitall()
   End_TTS()
   if recamigo<>0
      error("Atencion","Anular recibo "+alltrim(str(recamigo,10)),"PREMIO AMIGO")
   endif
enddo
Restore Screen From Scr
Return

Function MClientes()
local xdni:= 0, scr:= saveScreen()
local xrn:= 0
While .t.
   nRecu(10,10,20,70)
   @ 12,12 Say "DNI (0 -> ayuda): " color nGetColor(6) get xdni picture "99999999" valid {|| xx:= ayucli(@xdni),xx}
   read
   if lastkey()!=27
      modi_cli(xdni,"MODIFICACION DE DATOS",.t.)
      //modificar datos del ultimo credito registrado
      mae_cred->(ordSetFocus(1))
      mae_Cred->(cmpReturn(xDni,,1,.f.))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if !mae_cred->propio$nopropio
            if mae_cred->(recno())>xrn
               xrn:= mae_cred->(recno())
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
      if xrn>0
         mae_cred->(dbGoto(xrn))
         modicred(mae_cred->codop,mae_cred->nrocred)
      endif
   else
      exit
   endif
enddo
restore screen from scr
Return


Function ModiCred(pcod,pcre)
Local Scr:= SaveScreen(),Cod:= '   ',Cre:= 0,oldColor:= SetColor(nGetColor(6))
Local rrr:= 0
xvenContr:= ctod('')
xsvenContr:= ctod('')
if pcod==nil
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
else
   cod:= pcod
   cre:= pcre
endif
while .t.
   SetPos(0,0)
Text
 +---------------------------------------------------------------------------+
 |CODIGO:    CREDITO:                 DESCRIPCION:                           |
 +---------------------------------------------------------------------------|
 |SOLICITANTE:                                         TE:                   |
 |GARANTE....:                                         TE:                   |
 +---------------------------------------------------------------------------|
 |                                                                           |
 |                                                                           |
 |                                                                           |
 |                                                                           |
 +---------------------------------------------------------------------------|
 |                                                                           |
 |                                                                           |
 |                                                                           |
 |                                                                           |
 |                                                                           |
 |                                                                           |
 |                                                                           |
 |                                                                           |
 |                                                                           |
 +---------------------------------------------------------------------------+
EndText
	if pcod==nil
		@ 2,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
		@ 2,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
		Read
		if LastKey()==27
			exit
		endif
	endif
	Cod:= mae_cred->codop
	@ 2,10 Say Cod Picture "@!"
	@ 2,22 Say Cre Picture "9999999999"
	@ 2,51 Say Mae_oper->(cmpReturn(Cod,{|| descrip },1,.f.)) Picture "@!"
	if mae_cred->comercio>0
		@ 3,30 Say " COMERCIO: "+Comercio->(cmpReturn(mae_cred->comercio,{|| nombre },1,.f.))
	endif
	@ 4,15 Say Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
	@ 4,59 Say Mae_Cli->Telefono
	@ 5,15 Say Mae_Cli->(cmpreturn(Mae_cred->codgara ,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
	@ 5,59 Say Mae_Cli->Telefono
	rrr:= mae_cred->(RecNo())
	xCodGara:= Mae_Cred->codGara
	empre:= mae_cred->emprecod
	empre2:= mae_cred->empre2
	empreg:= mae_cred->empregar
	salario:= mae_Cred->sueldo
	ssalario:= mae_Cred->ssueldo
   g2Salario:= mae_Cred->g2SUELDO
	if left(cod,2)=="MT"
		xjub:= mae_cred->JUBILADO
		xgar:= mae_cred->MUTUGARAN
	endif
	xLegajo  := mae_cred->Legajo
	xSeccion := mae_cred->Seccion
	xCargo   := mae_cred->Cargo
	xTurno   := mae_cred->Turno
	xFecIng  := mae_cred->FecIng
	xNJub    := mae_cred->NJub
	gsalario := mae_cred->gSUELDO
	xgLegajo := mae_cred->gLegajo
	xgSeccion:= mae_cred->gSeccion
	xgCargo  := mae_cred->gCargo
	xgTurno  := mae_cred->gTurno
	xgFecIng := mae_cred->gFecIng
	xgNJub   := mae_cred->gNJub
	if pcod==nil
		if empre2==0
			empre2:= -1
		endif
		@ 5,15 Get xCodGara Picture "99999999" when (mae_oper->Firmas>1 .or. mae_oper->Firmas==0) valid {|| xx:= ayuCliCarga(@xCodGara,"GARANTE",5,24),mae_cred->(dbgoto(rrr)), xx .or. (empty(xCodGara) .and. mae_oper->Firmas==0)}
		@ 7, 6 Say "EMPRESA........:" Color nGetColor(6) Get EMPRE   Picture "999999"      valid {|| xx:= ayuEmpre(@EMPRE),xx:= if(!xx,xx:=Carga_Empre(@EMPRE),xx), if(xx,Say(EMPRESAS->NOMBRE,7,30),Say(Space(30),7,30)), xx}
		@ 8, 6 Say "EMPRESA 2......:" Color nGetColor(6) Get EMPRE2  Picture "999999"      valid {|| xx:= empre2==-1 .or. ayuEmpre(@EMPRE2),xx:= if(!xx,xx:=Carga_Empre(@EMPRE2),xx), if(xx .and. empre2>0,Say(EMPRESAS->NOMBRE,8,30),Say(Space(30),8,30)), xx}
		@ 9, 6 Say "EMPRESA GARANTE:" Color nGetColor(6) Get EMPREG  Picture "999999"      when xCodGara>0 valid {|| xx:= ayuEmpre(@EMPREG),xx:= if(!xx,xx:=Carga_Empre(@EMPREG),xx), if(xx,Say(EMPRESAS->NOMBRE,9,30),Say(Space(30),9,30)), xx}
		@10, 6 Say "SALARIO:" Color nGetColor(6) Get SALARIO Picture "9999999.99" valid if(Autorizado("EXTRASUP") .or. empre2>0,.T.,Rangos(Mae_Cred->impCuota,,Round(SALARIO*.30,2),{|| Error("El 30% del Sueldo tiene que ser","mayor que el valor de la cuota")}))
		@10,28 Get sSALARIO Picture "9999999.99" when empre2>0 valid if(Autorizado("EXTRASUP"),.T.,Rangos(Mae_Cred->impCuota,,Round((SALARIO+Ssalario)*.30,2),{|| Error("El 30% del Sueldo tiene que ser","mayor que el valor de la cuota")}))
		@12,06 Say "LEGAJO.:" Color nGetColor(6) Get xLegajo  Picture "9999999999"
		@15,06 Say "SECCION:" Color nGetColor(6) Get xSeccion Picture "@!"
		@16,06 Say "CARGO..:" Color nGetColor(6) Get xCargo   Picture "@!"
		@17,06 Say "TURNO..:" Color nGetColor(6) Get xTurno   Picture "@!"
		@18,06 Say "VTO.CON:" Color nGetColor(6) Get xVenContr valid empty(xvencontr) .or. xvencontr>=incmonth(mae_cred->FECVTO,MAE_CRED->CUOTAS-1) .or. Autorizado("EXTRASUP") when {|| xVenContr := getVencCont(mae_cred->codsolic),.t.}
	endif
	@19,06 Say "F.INGR.:" Color nGetColor(6) Get xFecIng
	if pcod==nil
		@20,06 Say "N§CUIL.:" Color nGetColor(6) Get xNJub    Picture "@!"
	endif
	Read
	if lastkey()!=27
		if xCodGara<>0
			if pcod==nil
				@10,52 Say "SALARIO GARANTE:" Color nGetColor(6) Get GSALARIO Picture "9999999.99" valid if(Autorizado("EXTRASUP"),.T.,Rangos(Mae_Cred->impCuota,,Round(GSALARIO*.30,2),{|| Error("El 30% del Sueldo tiene que ser","mayor que el valor de la cuota")}))
				@12,52 Say "LEGAJO.:" Color nGetColor(6) Get xgLegajo  Picture "9999999999"
				@15,52 Say "SECCION:" Color nGetColor(6) Get xgSeccion Picture "@!"
				@16,52 Say "CARGO..:" Color nGetColor(6) Get xgCargo   Picture "@!"
	         @17,52 Say "TURNO..:" Color nGetColor(6) Get xgTurno   Picture "@!"
	         @18,52 Say "VTO.CON:" Color nGetColor(6) Get xsVenContr valid empty(xsvencontr) .or. xsvencontr>=incmonth(mae_cred->FECVTO,MAE_CRED->CUOTAS-1) .or. Autorizado("EXTRASUP")  when {|| xsVenContr := getVencCont(mae_cred->codgara),.t.}
			endif
			@19,52 Say "F.INGR.:" Color nGetColor(6) Get xgFecIng
			if pcod==nil
				@20,52 Say "N§CUIL.:" Color nGetColor(6) Get xgNJub    Picture "@!"
			endif
			Read
		endif
	endif
	if lastKey()!=27
		Mae_cred->(nRLock())
		if pcod==nil
			Replace mae_Cred->CodGara with xCodGara
			Replace mae_cred->emprecod with empre
			if empre2==-1
				empre2:= 0
			endif
			Replace mae_cred->empre2 with empre2
			Replace mae_Cred->empregar with empreg
			Replace mae_Cred->sueldo with salario
			Replace mae_Cred->ssueldo with ssalario
			if left(cod,2)=="MT"
				replace mae_cred->JUBILADO  with xjub
				replace mae_cred->MUTUGARAN with xgar
			endif
			replace mae_cred->Legajo   with xLegajo
			replace mae_cred->Seccion  with xSeccion
			replace mae_cred->Cargo    with xCargo
			replace mae_cred->Turno    with xTurno
			replace mae_cred->NJub     with xNJub
			replace mae_cred->gSUELDO  with gsalario
			replace mae_cred->g2SUELDO  with g2salario
			replace mae_cred->gLegajo  with xgLegajo
			replace mae_cred->gSeccion with xgSeccion
			replace mae_cred->gCargo   with xgCargo
			replace mae_cred->gTurno   with xgTurno
			replace mae_cred->gNJub    with xgNJub
			addSalario(mae_cred->codsolic,salario+Ssalario)
			addSalario(mae_cred->codgara,gsalario+g2Salario)
			//actualizar el contrato
			xvco:= getVencCont(mae_cred->codsolic)
			if !empty(xVenContr)
				GrabaVtoCont(mae_cred->codsolic,mae_cred->EMPRECOD,xvenContr)
			else
				if !empty(xvco)
					BorraVtoCont(mae_cred->codsolic,mae_cred->EMPRECOD)
				endif
			endif
			if mae_cred->codgara>0
				xvco:= getVencCont(mae_cred->codgara,mae_cred->EMPREGAR)
				if !empty(xsVenContr)
					GrabaVtoCont(mae_cred->codgara,mae_cred->EMPREGAR,xsvenContr)
				else
					if !empty(xvco)
						BorraVtoCont(mae_cred->codgara,mae_cred->EMPREGAR)
					endif
				endif
			endif
		endif
		replace mae_cred->FecIng   with xFecIng
		replace mae_cred->gFecIng  with xgFecIng
		Mae_Cred->(ndbunlock())
		Mae_Cred->(dbCommit())
		if pcod==nil
			if Mae_Cli->(cmpreturn(Mae_cred->codsolic,,1,.f.))
				empresas->(cmpReturn(empre,,1,.f.))
				Mae_Cli->(nRLock())
				Replace Mae_Cli->emprecod with empre
				Replace Mae_Cli->emprecod2 with empre2
				replace mae_cli->TRAB with empresas->nombre
				replace mae_cli->DIRT with alltrim(empresas->domicilio)+" "+BARRIOS(Empresas->Barrio)
				replace mae_cli->CODT with empresas->CodPost
				replace mae_cli->TELT with empresas->telefono
            replace mae_cli->cuit with xnjub
				Mae_Cli->(ndbunlock())
				Mae_Cli->(dbCommit())
			endif
			if Mae_Cli->(cmpreturn(Mae_cred->codgara ,,1,.f.))
				empresas->(cmpReturn(empreg,,1,.f.))
				Mae_Cli->(nRLock())
	            Replace Mae_Cli->emprecod with empreg
	            replace mae_cli->TRAB with empresas->nombre
	            replace mae_cli->DIRT with alltrim(empresas->domicilio)+" "+BARRIOS(Empresas->Barrio)
	            replace mae_cli->CODT with empresas->CodPost
	            replace mae_cli->TELT with empresas->telefono
               replace mae_cli->cuit with xgnjub
	            Mae_Cli->(ndbunlock())
	            Mae_Cli->(dbCommit())
			endif
		endif
	endif
	if pcod<>nil
		exit
	endif
enddo
Restore Screen From Scr
Return


*******************************************
Procedure PresAdel()
Local SCR:= SaveScreen()
Local CAPI:= CUOT:= MCUOT:= 0
Local COD:= Space(3),FPV:= CtoD('')
Local xPos,xrow,xcol,aCambio,xCta,aRta,auxScr
Local cNotas
Local ll
Local lc
Local l
if !n_Login()
   Return
endif
/*
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
*/
xdni:= _ultdni
While .t.
   nRecu(4,5,24,75)
   @ 6, 6 Say "CODIGO.........:" Color nGetColor(6) Get COD Picture "@!" valid ayuplantarj(cod) //p_tarj->(cmpreturn(cod,,1,.f.)) .and. p_tarj->habilitado<>"N"
   @ 7, 6 Say "CAPITAL........:" Color nGetColor(6) Get CAPI    Picture "9999999.99"
   @ 6, 45 Say "DNI:" Get xdni Picture "99999999" Valid AyuCli(@xdni) .and. tarjetas->(cmpreturn(xdni,,1,.f.))
   read
   if lastkey()==27
      exit
   endif
   //ver boletin
   @ 7,45 Say "Boletin: "+Ctrlboletin(tarjetas->ntarj,tarjetas->titular)
   CredDispo(tarjetas->titular,.t.)
   xcol:= 6
   xrow:= 8
   xcodaux:= cod
   For ii:= 1 to 2
      if ii==2
         cod:= "J  "
      endif
      c_tarj->(dbSetOrder(1))
      c_tarj->(dbSeek(cod,.f.))
      xplus:= 0
      while c_tarj->(!Eof() .and. plan==cod)
         if capi <= c_tarj->maximo
            xmcuo:= round((capi*(1+c_tarj->coef))/c_tarj->cuotas,2)
            xcta:= c_tarj->cuotas
            if cod=="J  "
               xplus:= 14
               @ xrow,xcol Say Str(xcta,2)+" x "+Str(xmcuo,7,2)+" Desc. "+Str(((xmcuo*c_tarj->cuotas)-capi)/c_tarj->cuotas,7,2)  color nGetColor(6)
            else
               @ xrow,xcol Say Str(xcta,2)+" x "+Str(xmcuo,7,2) color nGetColor(6)
            endif
         else
            xcta:= c_tarj->cuotas
            @ xrow,xcol Say Str(xcta,2)+" CAP.EXCED" color nGetColor(6)
         endif
         xrow ++
         if xrow >= 16
            xrow:= 8
            xcol+= 17+xplus
            xplus:= 0
         endif
         c_tarj->(dbSkip())
      enddo
   endfor
   cod:= xcodaux
   nInkey(0)
EndDo
Restore Screen From Scr
Return
