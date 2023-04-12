#include "print.ch"
#include "inkey.ch"

*****************************************
Procedure VerFechaPres()
Local SCR:= SaveScreen()
Local DCUOTAS:= COMERC:= CSUCUR:= DIMPORTE:= MCUOT:= NUMAUTOR:= DIMPCUOTA:= 0
Local cvend:= space(20)
Local DNTARJ:= Space(19),dDni:= 0
Local DFecMov:= myDate()
Local xPer:= {},DPLAN:= Space(3)
Local bTarj:= {|| !PROPIO$NOPROPIO}
Local dMONEDA:= "P"
Local dMONTOBASE:= 0
Local clubpref:= .f.
Local xplanesp:= .f.
Local auxplan:= ""
nRecu(7,5,23,75)
while .t.
   @ 8, 6 Say "COMERCIO:" Color nGetColor(6) Get COMERC    Picture "99999"      valid {|| xx:= ayuComercios(@COMERC),Say(COMERCIO->NOMBRE,8,35),xx .and. comerc<>213}
   @ 9, 6 Say "CUOTAS..:" Color nGetColor(6) Get DCUOTAS   Picture "99" valid DCUOTAS>0 .AND. if(empty(dplan),ptgral(COMERC,DCUOTAS,@xplanesp,@auxplan),c_tarj->(cmpreturn(dplan+str(dcuotas,2),,1,.f.)))
   Read
   if LastKey()==27
      exit
   endif
   //ptgral(COMERC,DCUOTAS,@xplanesp,@auxplan)
   DFECPRES:= myDate()
   DFECPAGO:= GetFecPago(DFECPRES,DCUOTAS,COMERC,DPLAN,AUXPLAN)
   @10,6 Say "Fecha de Pago: "+dtoc(dfecpago)
enddo
Restore Screen From Scr
Return

****************
Procedure Autoxx()
Local Scr:= SaveScreen(),ddni:= 0
Local bTarj:= {|| !PROPIO$NOPROPIO}
if !n_Login()
   Return
endif
if !( Autorizado("FACTURACION") .or. Autorizado("AUTORIZACION") )
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   Restore Screen From Scr
   ddni:= _UltDni
   nRecu(10,10,20,70)
   @ 11,11 Say "DNI:" Get ddni Picture "99999999" valid {|| ayucli(@ddni),!empty(ddni)}
   Read
   if lastkey()==27
      exit
   endif
   if mae_cli->nomandardo .or. mae_cli->nomandartr
      if mae_cli->nomandardo
         Error("Problemas con el domicilio")
      endif
      if mae_cli->nomandartr
         Error("Problemas con el domicilio del trabajo")
      endif
   endif
   if tarjetas->(cmpReturn(ddni,,1,.f.,,btarj))
      if defunc->(dbseek(tarjetas->titular,.f.))
         Error("Titular fallecido")
      else
         autoriz_cupones(ddni)
      endif
   else
      if defunc->(dbseek(ddni,.f.))
         Error("Titular fallecido")
      else
         autorizaciones(ddni)
      endif
   endif
   exit
enddo

Restore Screen From Scr
Return

*****************************************
Procedure Autorizaciones(XDNI)
Local SCR:= SaveScreen()
Local SDNI:= CUOT:= COMERC:= CSUCUR:= CAPI:= MCUOT:= 0
Local COD:= Space(3),xx:= .t.,tAutoPend:= 0,cautopend:= 0,tCred:= {}
Local cvend:= space(20)
nRecu(5,5,20,75)
IF xdni!=nil
   sDni:= xdni
   @ 6, 6 Say "DNI SOLICITANTE: "+Str(sDni,8) Color nGetColor(6)
   if !ayuCliComercio(@SDNI)
      Return
   Endif
   Say(n_WhoAmi(),5,7)
Else
   Error("Error en parametros")
   Return
EndIf
// mostrar autorizaciones y creditos pendientes, etc
   tCred:= CalculosCred(sdni,ctod(''))
   tautopend:= 0
   cautopend:= 0
   autoriza->(ordSetFocus(2))
   autoriza->(cmpReturn(str(sdni,8),,2,.f.))
   while autoriza->(!eof() .and. codigo==sdni)
      if empty(autoriza->nrocred) .and. autoriza->fecha>=myDate()-30
         tautopend+= autoriza->total
         cautopend++
      endif
      autoriza->(dbSkip())
   enddo
   autoriza->(ordSetFocus(1))
   @ 16,6 Say "CREDITOS COMO SOLICITANTE: $"+Str(tCred[1],10,2)  Color nGetColor(6)
   @ 17,6 Say "CREDITOS COMO GARANTE....: $"+Str(tCred[2],10,2)  Color nGetColor(6)
   @ 18,6 Say "AUTORIZACIONES PENDIENTES: $"+Str(tautopend,10,2) Color nGetColor(6)
   @ 19,6 Say "TOTAL ...................: $"+Str(tautopend+tCred[1]+tCred[2],10,2) Color nGetColor(6)
// fin
@ 7, 6 Say "COMERCIO.......:" Color nGetColor(6) Get COMERC  Picture "99999"      valid {|| xx:= ayuComercios(@COMERC),Say(COMERCIO->NOMBRE,7,35),xx}
@ 8, 6 Say "SUCURSAL.......:" Color nGetColor(6) Get CSUCUR  Picture "99999"      valid vercsuc(comerc,@csucur,8,35)
@ 9, 6 Say "CODIGO.........:" Color nGetColor(6) Get COD     Picture "@!"         when  {|| xx:= whenOperComercio(COMERC,@COD), Say(MAE_OPER->DESCRIP,9,27) ,xx } ;
                                                                                  valid {|| xx:= ayuOperComercio(COMERC,COD), Say(MAE_OPER->DESCRIP,9,27) ,xx }
@10, 6 Say "CAPITAL........:" Color nGetColor(6) Get CAPI    Picture "9999999.99" valid valiCapi(CAPI,COD)
@11, 6 Say "CUOTAS.........:" Color nGetColor(6) Get CUOT    Picture "99"         valid {|| xx:= ValiCuot(COD,CUOT),if(!xx,Error("Cantidad de cuotas no registradas"),nil),xx}
@12, 6 Say "MONTO DE CUOTA.:" Color nGetColor(6) Get MCUOT   Picture "9999999.99" when WhenCuota(@mcuot,capi,cod)
@13, 6 Say "VENDEDOR.......:" Color nGetColor(6) Get CVEND   Picture "@!"
Read
if LastKey()!=27 .And. Confirm("CONFIRMA LA AUTORIZACION?",{"SI","NO"})==1
   Start_TTS()
   numautor:= ActRecurso(4) // tomo numerador de autorizaciones
   autoriza->(ndbAppend())
   replace autoriza->USERID    with n_UserId()
   replace autoriza->NAUTOR    with numautor
   replace autoriza->CODIGO    with SDNI
   replace autoriza->FECHA     with myDate()
   replace autoriza->HORA      with TToN(Time())
   replace autoriza->COMERCIO  with COMERC
   replace autoriza->SUCURSAL  with CSUCUR
   replace autoriza->CUOTAS    with CUOT
   replace autoriza->CAPITAL   with CAPI
   replace autoriza->TOTAL     with MCUOT*CUOT
   replace autoriza->CODOP     with COD
   replace autoriza->TASAINT   with MAE_OPER->TASAINT
   replace autoriza->VENDEDOR  with cvend
   autoriza->(ndbunlock())
   autoriza->(dbCommit())
   End_TTS()
   Error("N§ AUTORIZACION:"+AllTrim(Str(numautor)))
endif
Restore Screen From Scr
Return

Function vercsuc(comer,csucur,r,c)
local rta:= .f.
if r<>nil
   say(space(40),r,c)
endif
if csucur<>0
   if com_sucu->(cmpreturn(str(comer,5)+str(csucur,5),,1,.f.))
      rta:= .t.
      if r<>nil
         com_sucu->(say(padr(alltrim(fantasia)+"/"+alltrim(domicilio),40),r,c))
      endif
   endif
else
   rta:= .t.
   if Str(comer,5)$"^   99^   98^  100^  101^  103^  106^ 3000^ 3001^"
      csucur:= val(GETENV("SUC"))
      if r<>nil
         say(padr("SUCURSAL "+GETENV("SUC"),40),r,c)
      endif
   else
      if r<>nil
         say(padr("CASA CENTRAL",40),r,c)
      endif
   endif
endif
return rta

**********************
Function WhenOperComercio(com,cod)
local ca,xx,rta:= .t.,rr
ca:= select()
select com_oper
set filter to comercio==com
go top
count to xx
if xx==1
   go top
   cod:=codop
   rta:= .f.
endif
set filter to
select (ca)
com_oper->(cmpReturn(str(com,5)+cod,,1,.f.))
mae_oper->(cmpReturn(cod,,1,.f.))
return rta

**********************
Function ayuOperComercio(com,cod)
local ca,xx
if empty(cod)
   ca:= select()
   select com_oper
   set filter to comercio==com
   go top
   count to xx
   do case
   case xx>1
      ayuda2("CODIGO DESCRIPCION","CODOP+'³'+codoper(CODOP)","CODOP","COM_OPER",0)
   case xx==1
      go top
      keyboard (CODOP+CHR(13))
   endcase
   set filter to
   select (ca)
   return .f.
else
   mae_oper->(cmpReturn(cod,,1,.f.))
   return com_oper->(cmpReturn(str(com,5)+cod,,1,.f.))
endif


Function AyuCliComercio(x)
local rta,ayu:=AyuCli(@x)
rta:= CtrlDNI(x,,.t.)
if ayu
   Say(MAE_CLI->NOMBRE,6,35)
else
   Say(Space(30),6,35)
endif
Return rta

Function WMoneda(MON)
local mmm:= 0, rta:= .f., cnt:= 0, qqq:= 0
if !EMPTY(COMERCIO->CODOP1)
   cnt++
   qqq:= 1
endif
if !EMPTY(COMERCIO->CODOP2)
   cnt++
   qqq:= 2
endif
do Case
Case cnt==0
     Error("COMERCIO NO OPERA CON LA EMPRESA","VERIFIQUE CODIGOS DE OPERACION","DEL COMERCIO ELEGIDO.")
     rta:= .f.
     MON:= 0
     SAY("     ",7,35)
Case cnt==1
     MON:= qqq
     If MON==1
        SAY("PESOS",7,35)
     else
        SAY("DOLAR",7,35)
     EndIf
     rta:= .f.
Case cnt==2
     SAY("     ",7,35)
     rta:= .t.
endCase
Return rta

Function WCodop(COD,MON)
local rta:= .f.
do Case
Case MON==0
     KEYBOARD chr(K_CTRL_HOME) // esto es para que vuelva a pedir empresa
     COD:= '   '
     rta:= .t.
Case MON==1
     COD:= COMERCIO->CODOP1
Case MON==2
     COD:= COMERCIO->CODOP2
endCase
If !Empty(cod)
   if !MAE_OPER->(cmpReturn(COD,,1,.F.))
      Error("CODIGOS DE OPERACION DE LA EMPRESA","NO EXISTE EN ARCHIVO DE OPERACIONES","VERIFIQUE.")
      KEYBOARD chr(K_CTRL_HOME) // esto es para que vuelva a pedir empresa
      COD:= '   '
      MON:= 0
      SAY(SPACE(25),8,35)
      rta:= .t.
   Else
      SAY(MAE_OPER->DESCRIP,8,35)
   endif
endif
Return rta

Function AyuComercios(x)
local rta
local ca:= select()
select comercio
set filter to Upper(habilitado)<>"N"
if Empty(x)
   if Ayuda2("CODIGO COMERCIO","STR(COMERCIO)+'³'+NOMBRE",,"COMERCIO",{{"NOMBRE:",2},{"CODIGO:",1}})
      x:= COMERCIO->COMERCIO
      rta:= .t.
   else
      rta:= .f.
   endif
else
   Rta:= comercio->(cmpReturn(x,,1,.f.))
endif
set filter to
select (ca)
return rta

Function VersiPago150(xtitular)
//si tiene en los ultimos tres resumenes un cupon de 150 sin interes
//entonces ver si pago el 50% del resumen
Local rta := .t.
Local xper
Local xcierre
local crn:= cierres->(recno())
//primero buscar el ultimo resumen
xper:= GetCAct()
cierres->(dbskip(-1))
xcierre:= cierres->feccierre

if liquida->(cmpreturn(str(xtitular)+str(xper[1],4)+str(xper[2],2),,2,.f.))
   //solo los que tienen resumen pueden tener cupones....
   //buscar si hay un cupon de 150 y es la tercer cuota
   xfeccup:= ctod("")
   x3c:= 0
   if cup_item->(cmpreturn(str(xtitular)+str(xper[1],4)+str(xper[2],2),,3,.f.))
      cup_item->(dbSetOrder(3))
      while cup_item->(!eof() .and. titular==xtitular .and. ano==xper[1] .and. mes==xper[2])
         if cupones->(cmpreturn(cup_item->nrocupon,,2,.f.))
            if cupones->comercio==3000 .and. cupones->plan=="PRO"
               //este es un cupon de promocion
               xfeccup:= cupones->fecmov
               if cup_item->cuota==3
                  x3c:= 1
               else
                  x3c:= 2
               endif
               exit
            endif
         endif
         cup_item->(dbskip())
      enddo
   endif
   if x3c==1 .or. x3c==2
      //entonces hay un cupon de 150
      //ver si ese dia saco un credito tambien... y es el unico credito sacado a esa fecha
      if mae_cred->(cmpreturn(xtitular,,1,.f.))
         if mae_Cred->fecalta<>xfeccup
            x3c:=0
         endif
      endif
   endif
   do case
   case x3c==1
      //ver si pago la mitad del resumen
      if verpag(xtitular,ctod("01/"+strzero(xPer[2],2)+"/"+strzero(xPer[1],4)),xcierre+1,mydate())
         rta:= .t.
      else
         rta:= .f.
         Error("No pago la tercer cuota del cupon de $150")
      endif
   case x3c==2
      //tiene cupon de 150 pero va por la 1 o 2 cuota
      rta:= .f.
      Error("Falta entrar la tercer cuota del cupon de $150")
   otherwise
      //no tiene cupon de 150
      rta:= .t.
   endcase
endif
cierres->(dbgoto(crn))
Return rta


*****************************************
Procedure Autoriz_Cupones(XDNI)
Local SCR:= SaveScreen()
Local DCUOTAS:= COMERC:= CSUCUR:= DIMPORTE:= MCUOT:= NUMAUTOR:= DIMPCUOTA:= 0
Local cvend:= space(20)
Local DNTARJ:= Space(19),dDni:= 0
Local DFecMov:= myDate()
Local xPer:= {},DPLAN:= Space(3)
Local bTarj:= {|| !PROPIO$NOPROPIO}
Local dMONEDA:= "P"
Local dMONTOBASE:= 0
Local clubpref:= .f.
Local xplanesp:= .f.
Local auxplan:= ""
Local __carta:= 0
Local xretefe:= 0
Local xretZE:= 0
Local xCantZE:= 0
local gl
local _scr
nRecu(5,5,23,75)
IF xdni!=nil
   dDni:= xdni
   @ 6, 6 Say "DNI.....: "+Str(dDni,8) Color nGetColor(6)
   autoseven:= file('autoseven')
   xretefe:= 0
   xRetZE:= 0
   xCantZe:= 0
   if !Eval({|| xx:= ayuTarj(@dDNI,@DNTarj,,,,@xretefe,@xretze,@xCantZe), tarjetas->(cmpReturn(dntarj,,3,.f.,,btarj)),mae_cli->(cmpreturn(tarjetas->dni,,1,.f.)),If(xx,Say(mae_cli->nombre,6,35),Say(space(50),6,35)),If(xx,Say(tarjetas->ntarj,7,35),Say(space(50),7,35)),If(xx,Say(substr(dtoc(tarjetas->venc),4),8,35),Say(space(50),8,35)),mae_cli->(cmpreturn(tarjetas->titular,,1,.f.)),tarjetas->(cmpReturn(dDni,,1,.f.,,btarj)),if(xx,xx:= ctrlDni(tarjetas->titular,,.t.,autoseven),nil),xx})
      Return
   Endif
   // muestro valores de saldos y otros
   tarjetas->(cmpReturn(dDni,,1,.f.))
   clubpref:= clubpref(tarjetas->titular)
   clubpref:= .f.
   if clubpref
      if clubpref->numcarta > 0
         gl:= getlist
         getlist:= {}
         __carta:= 0
         _scr:= savescreen()
         nRecu(5,5,9,50,"CLUB DISTINGUIDO")
         @ 8,6 Say "Carta Numero:" Get __carta Picture "999999999" Valid __carta==clubpref->numcarta .and. __carta>0
         read
         restore screen from _scr
         getlist:= gl
         if lastkey()<>27 .and. __carta>0
            if clubpref->(cmpreturn(tarjetas->titular,,1,.f.))
               clubpref->(nrlock())
     	       clubpref->numcarta := -clubpref->numcarta
	       clubpref->(dbunlock())
	       clubpref->(dbcommit())
	    endif
         else
	    __carta:= 0
  	    Error("Si al cliente no le llego la carta","Verificar domicilio","Si le llego, decirle que la proxima ves la traiga")
         endif
      endif
      if clubpref->numcarta < 0
         Error("Cliente en club preferencial","Solo Plan ZD","para adelantos en efectivo")
	 __carta:= clubpref->numcarta
      end if
   endif

   ai:= {}
   tautor:= autor_dni(tarjetas->titular,@ai)
   t2autor:= 0
   aEval(ai,{|x| t2autor+= x[7]})
   calc:= CalculosTarj(tarjetas->titular,,,,,,.t.)
   xPer:= GetCAct()
   liquida->(cmpreturn(str(tarjetas->titular)+str(xper[1],4)+str(xper[2],2),,2,.f.))
   salresu:= calc[6]
   if liquida->fecvenc >= myDate()
      //el saldo es a vencer y positivo
      if myDate() < fstday(liquida->fecvenc) //esto agrego matilde el
         if salresu>0                      //29/10/04
            salresu:= 0                    //si estoy entre el 21 y el 1
         endif                             //no tomar el monto que vence el dia 10
      else
         if salresu > 0 .and. liquida->(sald_act+dsald_act)/2 < salresu
            salresu:= liquida->(sald_act+dsald_act)/2
         endif
      endif
   endif
   if !empty(xPer)
      xPer[2]++
      if xPer[2]>12
         xPer[2]:= 1
         xPer[1]++
      endif
      tCompras:= ComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
      t2Compras:= fComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
   else
      tCompras:= 0
      t2Compras:= 0
   ENDIF
   fecsal:= ctod("")
   sal:= getsalario(tarjetas->titular,@fecsal,ctod("30/03/2023")) //fecha top para salarios como limites
   lc:= getlimcre(tarjetas->titular)
   IF lc[1]==0 .AND. lc[2]==0
      IF sal>0
         lc[1]:= round(sal*0.30,2)
         lc[2]:= round(sal*2,2)
      ENDIF
   ENDIF

   //tCred:= CalculosCred(tarjetas->titular,atod({01,xper[2],xper[1]})) //13/1/04
   tCred:= nCalcCred(tarjetas->titular,atod({01,xper[2],xper[1]})) //13/1/04
   tDisp:= Round(lc[1]-salresu-tAutor-tCred[1]-tCompras,2)
   t2Disp:= Round(lc[2]-calc[6]-t2Autor-((tCred[3]-tCred[6])*.50)-tCred[6]-t2Compras,2)

   @ 16,06 Say "L¡m. Cr‚d./Compra: "+Str(lc[1],10,2)+" "+Str(lc[2],10,2) color nGetColor(6)
   @ 17,06 Say "Saldo de Tarjeta.: "+Str(salresu,10,2)+" "+Str(calc[6],10,2)           color nGetColor(6)
   @ 18,06 Say "Autorizaciones...: "+Str(tAutor,10,2)+" "+Str(t2Autor,10,2)            color nGetColor(6)
   @ 19,06 Say "Compras..........: "+Str(tCompras,10,2)+" "+Str(t2Compras,10,2)        color nGetColor(6)
   @ 20,06 Say "Cr‚ditos Express.: "+Str(tCred[5],10,2)+" "+Str(tCred[6],10,2)         color nGetColor(6)
   @ 21,06 Say "Cr‚ditos Solicit.: "+Str(tCred[1]-tCred[5],10,2)+" "+Str((tCred[3]-tCred[6])*.50,10,2)+" (50%) Total:"+Str(tCred[3]-tCred[6],10,2)         color nGetColor(6)
   @ 22,06 Say "   Cr‚ditos Garante.: "+Str(tCred[2],10,2)+" "+Str(tCred[4],10,2)         color nGetColor(6)
   @ 23,06 Say "Disp. Mens./Total: "+Str(tDisp,10,2)+" "+Str(t2Disp,10,2)              color nGetColor(6)
   if tDisp<0 .or. t2Disp<0
      @ 24,30 SAY " >> SALDO EN ROJO << " COLOR "W+/N*"
   endif
   @ 17,50 SAY "RETIROS EFEC.: $"+alltrim(str(xRetEfe,10,2)) Color nGetColor(6)
   @ 18,50 SAY "RETIROS ZE("+str(xCantZE,1)+"): $"+alltrim(str(xRetZE,10,2)) Color nGetColor(6)

   @ 10,40 Say "Salario: "+str(sal,10,2)+" "+dtoc(fecsal)
   if !empty(mae_cli->emprecod)
      empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      @ 11,40 Say "Empresa: "+empresas->nombre
   endif
   Say(n_WhoAmi(),5,7)
Else
   Error("Error en parametros")
   Return
EndIf
//ver si le puedo dar un cupon de 150 en 3 pagos sin interes
x150:= .f.
/*
cupprom->(dbsetorder(1))
if cupprom->(dbseek(xdni,.f.))
   if empty(cupprom->cupon) .and. empty(cupprom->autoriza) .and. !en_ajt(tarjetas->titular)
      Error("Cliente con promocion para obtener","150 pesos en tres pagos sin interes")
      if Confirm("Tomar la promocion?",{"Si","No"})==1
         x150:= .t.
         comerc:= 3000
         dimporte:= 150
         dmoneda:= "P"
         dplan:= "PRO"
         dcuotas:= 3
         csucur:= val(GETENV("SUC"))
      endif
   endif
endif
*/

@ 8, 6 Say "COMERCIO:" Color nGetColor(6) Get COMERC    Picture "99999"      valid {|| xx:= ayuComercios(@COMERC),Say(COMERCIO->NOMBRE,8,35),xx .and. comerc<>213} when !x150
@ 9, 6 Say "SUCURSAL:" Color nGetColor(6) Get CSUCUR  Picture "99999"      valid vercsuc(comerc,@csucur,9,35) when !x150
@10, 6 Say "PLAN....:" Color nGetColor(6) Get DPLAN     Picture "@!" valid (empty(DPLAN) .or. (ayuPlanTarj(DPLAN)) .and. if(clubpref .and. comerc==3000 .and. __carta<0,.t.,!dplan$"^ZD ^")) .and. dplan<>"PRO" when !x150
@11, 6 Say "IMPORTE.:" Color nGetColor(6) Get DIMPORTE  Picture "9999999.99" valid ValiImpoAut(dimporte,comerc,dplan,xRetEfe,xRetZE,xCantZE) when !x150
@12, 6 Say "[P]esos/[D]olares:" Color nGetColor(6) Get DMONEDA Picture "!" valid DMONEDA$"PD" when {|| dMoneda:= if(!empty(dplan),p_tarj->(cmpreturn(dplan,{|| moneda},1,.f.)),dmoneda),empty(dplan)}
//@13, 6 Say "CUOTAS..:" Color nGetColor(6) Get DCUOTAS   Picture "99" valid DCUOTAS>0 .AND. if(empty(dplan),ptgral(COMERC,DCUOTAS,@xplanesp,@auxplan,,.t.),c_tarj->(cmpreturn(dplan+str(dcuotas,2),,1,.f.))) when !x150
@13, 6 Say "CUOTAS..:" Color nGetColor(6) Get DCUOTAS   Picture "99" when !x150 valid vercuotas(dcuotas,dplan,comerc,@xplanesp,@auxplan,dimporte,dmoneda,t2disp,tdisp)
@14, 6 Say "VENDEDOR:" Color nGetColor(6) Get CVEND   Picture "@!"
Read
if lastkey()!=27
   DMONTOBASE:= DIMPORTE
   if !empty(DPLAN)
      if c_tarj->(cmpreturn(dplan+str(dcuotas,2),,1,.f.))
         if dimporte <= c_tarj->maximo
            dImporte:= round(dImporte*(1+c_tarj->coef),2)
            dImporte:= Round(Round(dImporte/dcuotas,2)*dCuotas,2)
            Error("Importe del cupon:"+str(dImporte,10,2),"Importe de Cuota:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         else
            Error("Capital excedido")
            Restore Screen From Scr
            Return
         endif
      else
         Error("error en plan especial")
         Restore Screen From Scr
         return
      endif
   else
      if xplanesp
         if dmoneda=="P"
            dImporte:= round(dImporte*(1+plantarj->pcoef),2)
            //dImporte:= round(round(dImporte/dcuotas,2)*dCuotas,2)
            Error("Importe del cupon:"+str(dImporte,10,2),"Importe de Cuota:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         else
            dImporte:= round(dImporte*(1+plantarj->dcoef),2)
            //dImporte:= round(round(dImporte/dcuotas,2)*dCuotas,2)
            Error("Importe del cupon u$s:"+str(dImporte,10,2),"Importe de Cuota u$s:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         endif
      else
         if dmoneda=="P"
            dImporte:= round(dImporte*(1+planGral->pcoef),2)
            //dImporte:= round(round(dImporte/dcuotas,2)*dCuotas,2)
            Error("Importe del cupon:"+str(dImporte,10,2),"Importe de Cuota:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         else
            dImporte:= round(dImporte*(1+planGral->dcoef),2)
            //dImporte:= round(round(dImporte/dcuotas,2)*dCuotas,2)
            Error("Importe del cupon u$s:"+str(dImporte,10,2),"Importe de Cuota u$s:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         endif
      endif
   endif
   if dimporte>t2disp
      Error("Estoy superando el limite de Credito Total")
      /*
      if dimporte>t2disp+50
         if !Autorizado("SUPER")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            return
         endif
      endif
      */
   endif
   if round(dimporte/dcuotas,2)>tdisp
      Error("Estoy superando el limite de compras por mes","intente con un plan con mas cuotas")
      /*
      if round(dimporte/dcuotas,2)>tdisp+50
         if !Autorizado("SUPER")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            return
         endif
      endif
      */
   endif

endif
if LastKey()!=27 .And. Confirm("CONFIRMA LA AUTORIZACION?",{"SI","NO"})==1
   DIMPCUOTA:=Round(dImporte/dCuotas,2)
   Start_TTS()
   numautor:= ActRecurso(3) // tomo numerador de autorizaciones de cupones
   auto_cup->(ndbAppend())
   replace auto_cup->USERID    with n_UserId()
   replace auto_cup->NAUTOR    with numautor
   replace auto_cup->CODIGO    with tarjetas->titular
   replace auto_cup->FECHA     with DFecMov
   replace auto_cup->HORA      with TToN(Time())
   replace auto_cup->COMERCIO  with COMERC
   replace auto_cup->SUCURSAL  with CSUCUR
   replace auto_cup->CUOTAS    with DCUOTAS
   replace auto_cup->IMPCUOTA  with DIMPCUOTA
   replace auto_cup->TOTAL     with DIMPORTE
   replace auto_cup->MONTOBASE with DMONTOBASE
   replace auto_cup->nTarj     with DNTarj
   replace auto_cup->PLAN      with DPLAN
   replace auto_cup->MONEDA    with DMONEDA
   replace auto_cup->VENDEDOR  with CVEND
   replace auto_cup->TIPOPLAN  with auxplan
   if x150
      cupprom->(nrlock())
      cupprom->autoriza:= numautor
      cupprom->(ndbunlock())
      cupprom->(dbcommit())
   endif
   auto_cup->(ndbunlock())
   auto_cup->(dbCommit())
   End_TTS()
   If Empty(dplan)
      Error("N§ AUTORIZACION:"+AllTrim(Str(numautor)),"PLAN:"+alltrim(auxplan)+"-"+str(dcuotas,2))
   else
      Error("Importe del cupon:"+str(dImporte,10,2),"Importe de Cuota:"+str(dImporte/dcuotas,10,2),"N§ AUTORIZACION: "+AllTrim(dplan)+AllTrim(Str(dcuotas))+"/"+AllTrim(Str(numautor)))
   endif
else
   xmotivo:= 0
   xobs:= space(60)
   //registrar por que no se da la autorizacion
   @13,6 Say "                                                    "
   @14,6 Say "                                                    "
   @13,6 Say "Motivo del Rechazo:" Get xmotivo Picture "99999" valid ayumotrech(@xmotivo)
   @14,6 Say "Obs:" get xobs Picture "@!"
   Read
   if lastkey()<>27
      rechatar->(ndbappend())
      rechatar->(ndbappend())
      rechatar->fecha:= myDate()
      rechatar->hora:= time()
      rechatar->titular:= tarjetas->titular
      rechatar->dni:= tarjetas->dni
      rechatar->ntarj:= tarjetas->ntarj
      rechatar->motivo:= xmotivo
      rechatar->dispcre:= tdisp
      rechatar->dispcom:= t2disp
      rechatar->obs:= xobs
      rechatar->userid:= n_userid()
      rechatar->(dbunlock())
      rechatar->(dbcommit())
   else
      rechatar->(ndbappend())
      rechatar->fecha:= myDate()
      rechatar->hora:= time()
      rechatar->titular:= tarjetas->titular
      rechatar->dni:= tarjetas->dni
      rechatar->ntarj:= tarjetas->ntarj
      rechatar->motivo:= -1
      rechatar->dispcre:= tdisp
      rechatar->dispcom:= t2disp
      rechatar->obs:= "SIN MOTIVO"
      rechatar->userid:= n_userid()
      rechatar->(dbunlock())
      rechatar->(dbcommit())
   endif
endif
Restore Screen From Scr
Return

Function vercuotas(dcuotas,dplan,comerc,xplanesp,auxplan,dimporte,dmoneda,t2disp,tdisp)
local rr:= row(),cc:= col()
local rta
rta:= DCUOTAS>0 .AND. if(empty(dplan),ptgral(COMERC,DCUOTAS,@xplanesp,@auxplan,,.t.),c_tarj->(cmpreturn(dplan+str(dcuotas,2),,1,.f.)))
if rta
   if !empty(DPLAN)
      if c_tarj->(cmpreturn(dplan+str(dcuotas,2),,1,.f.))
         if dimporte <= c_tarj->maximo
            dImporte:= round(dImporte*(1+c_tarj->coef),2)
            dImporte:= Round(Round(dImporte/dcuotas,2)*dCuotas,2)
            Error("Importe del cupon:"+str(dImporte,10,2),"Importe de Cuota:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         else
            Error("Capital excedido")
	    rta:= .f.
         endif
      else
         Error("error en plan especial")
	 rta:= .f.
      endif
   else
      if xplanesp
         if dmoneda=="P"
            dImporte:= round(dImporte*(1+plantarj->pcoef),2)
            Error("Importe del cupon:"+str(dImporte,10,2),"Importe de Cuota:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         else
            dImporte:= round(dImporte*(1+plantarj->dcoef),2)
            Error("Importe del cupon u$s:"+str(dImporte,10,2),"Importe de Cuota u$s:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         endif
      else
         if dmoneda=="P"
            dImporte:= round(dImporte*(1+planGral->pcoef),2)
            Error("Importe del cupon:"+str(dImporte,10,2),"Importe de Cuota:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         else
            dImporte:= round(dImporte*(1+planGral->dcoef),2)
            Error("Importe del cupon u$s:"+str(dImporte,10,2),"Importe de Cuota u$s:"+str(dImporte/dcuotas,10,2),"Informe estos datos al comercio")
         endif
      endif
   endif
   if dimporte>t2disp
      Error("Estoy superando el limite de Credito Total")
   endif
   if round(dimporte/dcuotas,2)>tdisp
      Error("Estoy superando el limite de compras por mes","intente con un plan con mas cuotas")
   endif
   @ rr,cc+5 Say str(dImporte,10,2)
endif
return rta



Function ValiImpoAut(dimporte,comerc,dplan,xRetEfe,xRetZE,xCantZE)
local rta:= .f.
if !empty(dplan)
   p_tarj->(cmpreturn(dplan,,1,.f.))
   xmaximo:= p_tarj->maximo
else
   xmaximo:= 0
endif

if comerc==3000
   if dplan=="ZE "
      //antes maximo 700 ahora cambio por p_tarj->maximo 10/8/2010
      rta:= round(dImporte,2)<=round(xmaximo-xRetZE,2) .and. dImporte>=100 .and. xCantZE<=2 .and. versipago150(tarjetas->titular)
   else      
      if dplan=="ZX "
         if !Autorizado({"SUPER","SUPLENTE"})
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
	 else
	    Error("Retiros en efectivo suman:"+str(xRetEfe,10,2),"Total:"+str(xRetEfe+dImporte,10,2))
            rta:= dImporte>0
	 endif    
      else
         //antes maximo 700 ahora cambio por p_tarj->maximo 10/8/2010
         rta:= round(dImporte,2)<=round(xmaximo-xRetEfe,2) .and. dImporte>0
	 if !rta .and. dImporte>0
            if Autorizado("EXTRASUP")
   	       Error("Retiros en efectivo suman:"+str(xRetEfe,10,2),"Total:"+str(xRetEfe+dImporte,10,2))
	       rta:= .t.
	    endif
	 endif
      endif	 
   endif
else
   rta:= DIMPORTE>0
endif

Return rta

Function CredDispo(xtitu,show,fpv)

   local ai        := {}
   local tautor    := 0
   local t2autor   := 0
   local calc      := {}
   local xper      := {}
   local tcompras  := 0
   local t2compras := 0
   local tcred     := 0
   local tdisp     := 0
   local tdisp2    := 0
   local dfeccorte := ctod("")
   local xRetEfe   := 0
   local xRetZE    := 0
   local xCantZE   := 0


   local rntarj:= tarjetas->(recno())

   ifnil(@show,.f.)

   IF tarjetas->(cmpreturn(xtitu,,1,.f.))
      //xtitu:= tarjetas->titular
      ai:= {}
      tautor:= autor_dni(tarjetas->titular,@ai)
      t2autor:= 0
      aEval(ai,{|x| t2autor+= x[7]})
      calc:= CalculosTarj(tarjetas->titular,,,,,,.t.)

      xPer:= GetCAnt()
      dFecCorte:= cierres->feccierre
      xPer:= GetCAct()
      liquida->(cmpreturn(str(tarjetas->titular)+str(xper[1],4)+str(xper[2],2),,2,.f.))
      salresu:= calc[6]
      if liquida->fecvenc >= myDate()
         //el saldo es a vencer y positivo
         if myDate() < fstday(liquida->fecvenc) //esto agrego matilde el
            if salresu>0                      //29/10/04
               salresu:= 0                    //si estoy entre el 21 y el 1
            endif                             //no tomar el monto que vence el dia 10
         else
            if salresu > 0 .and. liquida->(sald_act+dsald_act)/2 < salresu
               salresu:= liquida->(sald_act+dsald_act)/2
            endif
         endif
      endif
      if !empty(xPer)
         xPer[2]++
         if xPer[2]>12
            xPer[2]:= 1
            xPer[1]++
         endif
         tCompras:= ComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
         t2Compras:= fComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
      else
         tCompras:= 0
         t2Compras:= 0
      ENDIF
   ELSE
      salresu:= 0
      tautor:= 0
      tcompras:= 0
      t2autor:= 0
      t2Compras:= 0
      calc:= {0,0,0,0,0,0}
      xPer:= GetCAct()
      if !empty(xPer)
         xPer[2]++
         if xPer[2]>12
            xPer[2]:= 1
            xPer[1]++
         endif
      ENDIF
   endif
   lc:= getlimcre(xtitu)
   IF lc[1]==0 .AND. lc[2]==0
      sal:= getsalario(xtitu,,ctod("30/03/2023")) //fecha top para salarios como limites
      IF sal>0
         lc[1]:= round(sal*0.30,2)
         lc[2]:= round(sal*2,2)
      ENDIF
   ENDIF
   if fpv<>nil
      tCred:= nCalcCred(xtitu,fpv) //11/06/2019
   else
      tCred:= nCalcCred(xtitu,atod({01,xper[2],xper[1]})) //13/1/04
   endif
   tDisp:= Round(lc[1]-salresu-tAutor-tCred[1]-tCompras,2)
   t2Disp:= Round(lc[2]-calc[6]-t2Autor-((tCred[3]-tCred[6])*.50)-tCred[6]-t2Compras,2)

   if show
      @ 16,06 Say "L¡m. Cr‚d./Compra: "+Str(lc[1],10,2)+" "+Str(lc[2],10,2) color nGetColor(6)
      @ 17,06 Say "Saldo de Tarjeta.: "+Str(salresu,10,2)+" "+Str(calc[6],10,2)           color nGetColor(6)
      @ 18,06 Say "Autorizaciones...: "+Str(tAutor,10,2)+" "+Str(t2Autor,10,2)            color nGetColor(6)
      @ 19,06 Say "Compras..........: "+Str(tCompras,10,2)+" "+Str(t2Compras,10,2)        color nGetColor(6)
      @ 20,06 Say "Cr‚ditos Express.: "+Str(tCred[5],10,2)+" "+Str(tCred[6],10,2)         color nGetColor(6)
      @ 21,06 Say "Cr‚ditos Solicit.: "+Str(tCred[1]-tCred[5],10,2)+" "+Str((tCred[3]-tCred[6])*.50,10,2)+" (50%) Total:"+Str(tCred[3]-tCred[6],10,2)         color nGetColor(6)
      @ 22,06 Say "   Cr‚ditos Garante.: "+Str(tCred[2],10,2)+" "+Str(tCred[4],10,2)         color nGetColor(6)
      @ 23,06 Say "Disp. Mens./Total: "+Str(tDisp,10,2)+" "+Str(t2Disp,10,2)              color nGetColor(6)
      if tDisp<0 .or. t2Disp<0
         @ 24,30 SAY " >> SALDO EN ROJO << " COLOR "W+/N*"
      endif
      //agregar saldo disponible de 103
      //que tenga gastos de resumen
      if gtores->(dbSeek(str(tarjetas->titular,8),.f.,.t.))
         @ 16,50 SAY "DEB.S/INTERES: NO PUEDE" Color nGetColor(6)
      else
         cup103:= 0
	 cup103_mayor3:= 0
         //que no sume mas de 130 en el mes sobre el monto total del cupon
         cupones->(dbSetOrder(1))
         cupones->(dbSeek(str(tarjetas->titular),.f.))
         while cupones->(!eof() .and. titular==tarjetas->titular)
            if cupones->comercio==103
               if cupones->DIACORTE == dFecCorte
                  cup103+= cupones->total
               endif
            endif
            cupones->(dbSkip())
         enddo
         @ 16,50 SAY "DEB.S/INTERES: $"+alltrim(str(cup103,10,2)) Color nGetColor(6)
      endif
      //agregar saldo disponible de retiros en efectivo
   endif
   xRetZE:= 0
   xCantZE:= 0
   xRetEfe:= round(verRetEfe(xtitu,dFecCorte+1,@xRetZE,@xCantZE),2)
   xCantZE:= round(xCantZE,2)
   xRetZE:= round(xRetZE,2)
   if show
      @ 17,50 SAY "RETIROS EFEC.: $"+alltrim(str(xRetEfe,10,2)) Color nGetColor(6)
      @ 18,50 SAY "RETIROS ZE("+str(xCantZE,1)+"): $"+alltrim(str(xRetZE,10,2)) Color nGetColor(6)
   endif
   tarjetas->(dbGoto(rntarj))

Return {tDisp,t2Disp,xRetEfe}

Function AnulaAutoTar()
Local SCR:= SaveScreen()
Local NUMAUTOR:= 0
if !n_Login()
   Return
endif
if !( Autorizado("SUPER"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nRecu(5,5,23,75)
@ 6, 6 Say "AUTORIZACION:" color nGetColor(6) Get numautor  Picture "9999999999" valid auto_cup->(cmpReturn(numautor,,1,.f.)) .and. auto_cup->nrocupon==0 .and. !auto_cup->anulado
Read
@ 7, 6 Say "COMERCIO: "+Str(auto_cup->comercio)
@ 8, 6 Say "FECHA...: "+dtoc(auto_cup->fecha)
@ 9, 6 Say "HORA....: "+Str(auto_cup->hora)
@10, 6 Say "CUOTAS..: "+Str(auto_cup->cuotas)
@11, 6 Say "IMPORTE.: "+Str(auto_cup->total)
@12, 6 Say "DNI.....: "+Str(auto_cup->Codigo)
@13, 6 Say "TARJETA.: "+auto_cup->ntarj
if LastKey()!=27 .And. Confirm("CONFIRMA ANULACION DE LA AUTORIZACION?",{"SI","NO"})==1
   Start_TTS()
   auto_cup->(nrLock())
   replace auto_cup->USERID    with n_UserId()
   replace auto_cup->ANULADO   with .t.
   //buscar cupprom
   cupprom->(dbsetorder(1))
   if cupprom->(dbseek(auto_cup->CODIGO,.f.))
      if empty(cupprom->cupon) .and. cupprom->autoriza==numautor
         cupprom->(nrlock())
	 cupprom->autoriza:= 0
         cupprom->(ndbunlock())
         cupprom->(dbCommit())
      endif
   endif
   auto_cup->(ndbunlock())
   auto_cup->(dbCommit())
   End_TTS()
   Error("N§ AUTORIZACION:"+AllTrim(Str(numautor)))
endif
Restore Screen From Scr
Return

*******************************************
Function CtaCteCom()
Local Scr:= SaveScreen(),xComercio:= 0,aStru:= {},nArea:= 0,xFec1:= myDate()
aAdd(aStru,{"Fecha","D",8,0})
aAdd(aStru,{"NroPago","N",10,0})
aAdd(aStru,{"NroFact","N",10,0})
aAdd(aStru,{"Cupon  ","N", 7,0})
aAdd(aStru,{"Debe   ","N",10,2})
aAdd(aStru,{"Haber  ","N",10,2})
aAdd(aStru,{"Descrip","C",20,0})
aAdd(aStru,{"Forma  ","C", 5,0})
tmp:= GetNomDbfAux("cta")
dbCreate(tmp,aStru)
nUse(tmp,{},.f.,.t.)
nArea:= Select()
While .t.
   xModo:= " "
   (nArea)->(ndbZap())
   nRecu(10,10,14,70)
   @ 11,11 Say "Comercio:" Color nGetColor(6) Get xComercio Picture "99999" valid {|| xx:= ayuComercios(@xComercio),Say(COMERCIO->NOMBRE,8,35),xx}
   @ 12,11 Say "Fecha desde:" Color nGetColor(6) Get xFec1 Valid !Empty(xFec1)
   @ 13,11 Say "Ordenado por [F]echa/[O]rden de Pago:" Color nGetColor(6) Get xModo Picture "!" valid xModo$"FO"
   Read
   if lastkey()==27
      exit
   endif
   Select (nArea)
   if xModo=="F"
      index on Fecha to (left(tmp,8))
   else
      index on Str(nroPago)+Dtos(Fecha) to (left(tmp,8))
   endif
   Pagos->(dbSetOrder(6))
   Pagos->(dbSeek(Str(xComercio,5),.f.))
   While Pagos->(!Eof() .and. Comercio==xComercio)
      if Pagos->Anulado
         (nArea)->(ndbAppend())
         Replace (nArea)->Fecha With Pagos->FecPres
         Replace (nArea)->nropago with Pagos->nropago
         Replace (nArea)->nroFact with Pagos->nroFact
         Replace (nArea)->Descrip with "ANULADO"
      Else
         (nArea)->(ndbAppend())
         Replace (nArea)->Fecha With Pagos->FecPres
         Replace (nArea)->nropago with Pagos->nropago
         Replace (nArea)->nroFact with Pagos->nroFact
         Replace (nArea)->Descrip with "ORDEN PAGO PROV."
         Replace (nArea)->Debe with Pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_gan-Reten_iva-Reten_IBR)
         if Pagos->ImpAbona!=0
            (nArea)->(ndbAppend())
            Replace (nArea)->Fecha With Pagos->FPago
            Replace (nArea)->nropago with Pagos->nropago
            Replace (nArea)->nroFact with Pagos->nroFact
            Replace (nArea)->Descrip with "PAGO DE ORDEN"
            Replace (nArea)->Haber with Pagos->ImpAbona
            Replace (nArea)->Forma with If(Pagos->Tipo=="1","Efec.","Cheq.")
         Endif
      EndIf
      Pagos->(dbSkip())
      Work()
   EndDo
   Pagos->(dbSetOrder(1))
   Cupones->(dbSetOrder(6))
   Cupones->(dbSeek(Str(xComercio,5),.f.))
   While Cupones->(!Eof() .and. Comercio==xComercio)
      if Empty(Cupones->NroPago)
         (nArea)->(ndbAppend())
         Replace (nArea)->Fecha With Cupones->FecPres
         Replace (nArea)->Cupon with Cupones->nroCupon
         Replace (nArea)->Descrip with "CUPON SIN ORDEN"
         Replace (nArea)->Debe with Cupones->Total
      Else
         Exit
      EndIf
      Cupones->(dbSkip())
      Work()
   EndDo
   Cupones->(dbSetOrder(1))
   StartPrn(,1)
   (nArea)->(dbGoTop())
   xSaldo:= 0
   h:= 1
   pv:= .t.
   While (nArea)->(!Eof())
      if (nArea)->Fecha>xFec1
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? nExpande(empresa)
            ? "Saldos de Cuenta Corriente de Comercios     Fecha:",myDate(),"Hoja N§",Str(h++,3)
            ? "Comercio:",xComercio,COMERCIO->(cmpreturn(xComercio,{|| NOMBRE},1,.f.))
            ?
            SetComp(.t.)
            ? "  Fecha  Orden Pago N§ Factura N§Cupon Descripci¢n                Debe      Haber      Saldo Forma"
            SetComp(.f.)
            // 12345678,1234567890 1234567890 1234567 12345678901234567890 1234567890 1234567890 1234567890 12345
         endif
         if pv
            pv:= .f.
            SetComp(.t.)
            ? Space(38),"SALDO INICIAL ->    ",Space(21),Str(xSaldo,10,2)
            SetComp(.f.)
         endif
         xSaldo+= (nArea)->(debe-haber)
         SetComp(.t.)
         ? (nArea)->Fecha,;
           (nArea)->NroPago,;
           (nArea)->NroFact,;
           (nArea)->Cupon,;
           (nArea)->Descrip,;
           (nArea)->Debe,;
           (nArea)->Haber,;
           Str(xSaldo,10,2),;
           (nArea)->Forma
         SetComp(.f.)
      Else
         xSaldo+= (nArea)->(debe-haber)
      EndIf
      (nArea)->(dbSkip())
   EndDo
   if pv
      pv:= .f.
      SetComp(.t.)
      ? Space(37),"SALDO INICIAL ->    ",Space(21),Str(xSaldo,10,2)
      SetComp(.f.)
   endif
   Eject
   EndPrn()
EndDo
(nArea)->(nUse())
fErase(tmp)
fErase(left(tmp,8)+'.ntx')
Restore Screen From Scr
Return Nil

*******************************************
Function Cup_x_orden()
Local Scr:= SaveScreen(),xOrdPago:= xCupon:= 0
While .t.
   xCupon:= 0
   nRecu(10,10,14,70)
   @ 11,11 Say "Orden de Pago:" Color nGetColor(6) Get xOrdPago Picture "99999999" Valid xOrdPago==0 .or. (xOrdPago>0 .and. pagos->(cmpreturn(xOrdPago,,1,.f.)) .and. !pagos->anulado)
   @ 12,11 Say "N§ Cupon.....:" Color nGetColor(6) Get xCupon   Picture "9999999"  When xOrdPago==0 Valid xCupon>0
   Read
   if lastkey()==27
      exit
   endif
   if xCupon>0
      xOrdPago:= 0
      if cupones->(cmpreturn(xCupon,,2,.f.))
         xOrdPago:= cupones->nropago
      else
         Error("Cupon no registrado","Verifique!!!")
         Loop
      endif
      if xOrdPago==0
         Error("Cupon sin Orden de pago","Verifique!!!")
         Loop
      endif
      if !(pagos->(cmpreturn(xOrdPago,,1,.f.)) .and. !pagos->anulado)
         Error("Orden de Pago Anulada","o Error desconocido","Verifique!!!")
         Loop
      endif
   endif
   StartPrn(,1)
   ? "                                       Fecha:",myDate(),"Hora:",time()
   ? "Consulta de Orden de Pago a Comercio n§",str(xOrdPago,10)
   ? "Comercio........:",comercio->(cmpReturn(pagos->Comercio,{|| nombre},1,.f.))
   if !empty(pagos->codop)
      ? "Credito.........:",pagos->codop,pagos->nrocred
   endif
   ? "Fecha de Emisi¢n:",pagos->fecemision
   ? "Presentaci¢n....:",pagos->fecpres
   While Pagos->(!eof() .and. nropago==xordpago)
      ? "A pagar el......:",pagos->fecpago
      ? "Abonado el......:",pagos->FPago
      ? "Importe total...:",pagos->total
      ? "Ret. Ganancias..:",pagos->reten_Gan
      ? "Retenci¢n IVA...:",pagos->reten_Iva
      ? "Retenci¢n IBR...:",pagos->reten_ibr
      ? "IVA Inscripto...:",pagos->IvaInsc
      ? "IVA No Inscript.:",pagos->IvaNoInsc
      ? "Comisi¢n........:",pagos->Comision
      ? "Neto a Pagar....:",pagos->(total-(reten_Gan+reten_Iva+reten_ibr+IvaInsc+IvaNoInsc+Comision))
      pagos->(dbSkip())
   enddo
   ?
   ? " Cupon     DNI    Imp.Cuota Ct    Total"
   ? "---------------------------------------"
   Cupones->(dbSetOrder(5))
   Cupones->(dbSeek(xOrdPago,.f.))
   While Cupones->(!Eof() .and. NroPago==xOrdPago)
      ? Cupones->nroCupon,Cupones->titular,Cupones->ImpCuota,Cupones->Cuotas,Cupones->Total
      Cupones->(dbSkip())
   EndDo
   Eject
   EndPrn()
EndDo
Restore Screen From Scr
Return Nil

*****************************************
Procedure lAutoriz()
StartPrn(,1)
SetOrientation(1)
h:= 1
xxPer:= GetCAct()
Select Tarjetas
dbSetOrder(1)
dbGoTop()
While !Eof()
   xxrr:= recno()
   dDni:= Tarjetas->Titular
   if !caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
      //si no esta en legales
      clubpref:= clubpref(tarjetas->titular)
      ai:= {}
      tautor:= autor_dni(tarjetas->titular,@ai)
      t2autor:= 0
      aEval(ai,{|x| t2autor+= x[7]})
      calc:= CalculosTarj(tarjetas->titular,,,,,,.t.)
      //tCred:= CalculosCred(tarjetas->titular,lstday(myDate())+1) //13/1/04
      tCred:= nCalcCred(tarjetas->titular,atod({01,xxper[2],xxper[1]})) //13/1/04
      xPer:= aClone(xxPer)
      if !empty(xPer)
         xPer[2]++
         if xPer[2]>12
            xPer[2]:= 1
            xPer[1]++
         endif
         tCompras:= ComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
         t2Compras:= fComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
      else
         tCompras:= 0
         t2Compras:= 0
      endif
      lc:= getlimcre(tarjetas->titular)
      IF lc[1]==0 .AND. lc[2]==0
         sal:= getsalario(tarjetas->titular,,ctod("30/03/2023")) //fecha top para salarios como limites
         IF sal>0
            lc[1]:= round(sal*0.30,2)
            lc[2]:= round(sal*2,2)
         ENDIF
      ENDIF
      tDisp:= Round(lc[1]-calc[6]-tAutor-tCred[1]-tCred[2]-tCompras,2)
      t2Disp:= Round(lc[2]-calc[6]-t2Autor-tCred[3]-tCred[4]-t2Compras,2)
      tlAutoriz(@h)
      SetComp(.t.)
      ? Tarjetas->dni,;
        tarjetas->titular,;
        tarjetas->ntarj,;
        Str(Lc[2],8,2),;
        Str(lc[1],8,2),;
        Str(calc[6],8,2),;
        Str(tAutor,8,2),;
        Str(t2Autor,8,2),;
        Str(tCompras,8,2),;
        Str(t2Compras,8,2),;
        Str(tCred[1],8,2),;
        Str(tCred[3],8,2),;
        Str(tCred[2],8,2),;
        Str(tCred[4],8,2),;
        Str(tDisp,8,2)
      if tDisp<0 .OR. t2Disp<0
         ?? " ROJO -"
      endif
      if clubpref
         ?? " CLUB CD -"
      endif
      aInfoBole:= {}
      if boletin_dni(tarjetas->titular,@aInfoBole)
         for i:= 1 to len(aInfoBole)
            ? "  +> BOLETIN PROT.:",aInfoBole[i,1],aInfoBole[i,2],aInfoBole[i,3]
         endfor
      endif
      SetComp(.f.)
   endif
   Select Tarjetas
   dbSetOrder(1)
   dbGoto(xxrr)
   dbSkip()
EndDo
Eject
EndPrn()
Return

Function tlAutoriz(h)
if h==1 .or. prow()>40
   if h>1
      eject
   endif
   ? "LISTADO PARA VERIFICACION DE AUTORIZACIONES        Hoja N§",Str(h++,3)
   ? "Fecha de Emision:",myDate(),time()
   SetComp(.t.)
   ? "-------------------------------------------------------------------------------------------------------------------------------------------------------------------"
   ? "                                                                                                       Solicitante         Garante                    "
   ? "  DNI     TITULAR TARJETA             Lim.Cpa. Lim.Cre. Sal.Tar. Aut.Cta. Aut.Tot. Cpa.Mes. Cpa.Fut. Cre.Mes. Cre.Fut. Cre.Mes. Cre.Fut.  Dispon. Obs."
   ? "-------------------------------------------------------------------------------------------------------------------------------------------------------------------"
   // 12345678 12345678 1234567890123456789 12345678 12345678 12345678 12345678 12345678 12345678 12345678 12345678 12345678 12345678 12345678 12345678
   SetComp(.f.)
endif

