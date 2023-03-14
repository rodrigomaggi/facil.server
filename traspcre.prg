#INCLUDE "print.ch"

*************************
Function TCred()
//Traspaso de creditos
Local xFec1:= xFec2:= mydate()
Local i,xDeuda,xPrimCuota,xPunit,xPagCta,xFecPagCta,xGastos
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
Read
if LastKey()==27
   Return
endif
cam_abo->(dbSetOrder(2))
Select caj_cred
While !Eof()
   if abogado==xabog
      if cam_abo->(dbSeek(Caj_cred->(Codop+Str(nrocred)),.f.,.t.))
         if cam_abo->abognue==xabog
            xok:= Rangos(cam_abo->fecha,xFec1,xFec2)
         else
            xok:= .f.
         endif
      else
         xok:= Rangos(fec2,xFec1,xFec2)
      endif	 
   else
      xok:= .f.
   endif
   if xok .and. Empty(cancela)
      //grabo.
      mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
      mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
      xPrimCuota:= 0
      xDeuda:= DeudaIni(@xPrimCuota)
      xVto:= VencimCuot(xPrimCuota)
      cuentas->(ndbAppend())
      replace cuentas->ABOGADO with xabog
      replace cuentas->FECENV with mydate()
      replace cuentas->ORIGEN with 3
      replace cuentas->CUENTA with CodOp+"/"+Str(nroCred)
      replace cuentas->PLANILLA with StrTran(Right(Str(year(xVto),4),2)+Str(month(xVto),2),' ','0')
      replace cuentas->MONEDA with mae_oper->moneda<>2
      replace cuentas->SALDO with xDeuda
      mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
      personas->(ndbAppend())
      replace personas->ABOGADO with xabog
      replace personas->FECENV with mydate()
      replace personas->ORIGEN with 3
      replace personas->CUENTA with CodOp+"/"+Str(nroCred)
      replace personas->TIPO with .t.
      replace personas->TIPODOC with "DNI"
      replace personas->DOCUMENTO with mae_cred->codsolic
      replace personas->APEYNOM   with mae_cli->nombre
      replace personas->SEXO with "?"
      replace personas->DOMICILIO with mae_cli->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
      replace personas->C_POSTAL  with mae_cli->codpost
      replace personas->LOCALIDAD with mae_cli->localidad
      replace personas->PROVINCIA with "CORDOBA"
      replace personas->TELEFONO  with mae_cli->Telefono
      if mae_Cred->emprecod>0
         empresas->(cmpReturn(mae_cred->emprecod,,1,.f.))
         e_nombre:= empresas->nombre
         e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
         e_cp    := empresas->codpost
         e_te    := empresas->Telefono
         e_local := empresas->Localidad
      else
         if mae_Cli->emprecod>0
            empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
            e_nombre:= empresas->nombre
            e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
            e_cp    := empresas->codpost
            e_te    := empresas->Telefono
            e_local := empresas->Localidad
         else
            e_nombre:= mae_cli->TRAB
            e_domic := mae_cli->DIRT
            e_cp    := mae_cli->CODT
            e_te    := mae_cli->TELT
            e_local := "CORDOBA"
         endif
      endif
      replace personas->EMPRESA  with e_nombre
      replace personas->DOMEMP   with e_domic
      replace personas->C_POSEMP with e_cp
      replace personas->LOCAEMP  with e_local
      replace personas->PROVEMP  with "CORDOBA"
      replace personas->TELEMP   with e_te
      if mae_cred->codGara>0
         mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
         personas->(ndbAppend())
         replace personas->ABOGADO with xabog
         replace personas->FECENV with mydate()
         replace personas->ORIGEN with 3
         replace personas->CUENTA with CodOp+"/"+Str(nroCred)
         replace personas->TIPO with .f.
         replace personas->TIPODOC with "DNI"
         replace personas->DOCUMENTO with mae_cred->codgara
         replace personas->APEYNOM   with mae_cli->nombre
         replace personas->SEXO with "?"
         replace personas->DOMICILIO with mae_cli->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
         replace personas->C_POSTAL  with mae_cli->codpost
         replace personas->LOCALIDAD with mae_cli->localidad
         replace personas->PROVINCIA with "CORDOBA"
         replace personas->TELEFONO  with mae_cli->Telefono
         if mae_Cred->empregar>0
            empresas->(cmpReturn(mae_cred->empregar,,1,.f.))
            e_nombre:= empresas->nombre
            e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
            e_cp    := empresas->codpost
            e_te    := empresas->Telefono
            e_local := empresas->Localidad
         else
            if mae_Cli->emprecod>0
               empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
               e_nombre:= empresas->nombre
               e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
               e_cp    := empresas->codpost
               e_te    := empresas->Telefono
               e_local := empresas->Localidad
            else
               e_nombre:= mae_cli->TRAB
               e_domic := mae_cli->DIRT
               e_cp    := mae_cli->CODT
               e_te    := mae_cli->TELT
               e_local := "CORDOBA"
            endif
         endif
         replace personas->EMPRESA  with e_nombre
         replace personas->DOMEMP   with e_domic
         replace personas->C_POSEMP with e_cp
         replace personas->LOCAEMP  with e_local
         replace personas->PROVEMP  with "CORDOBA"
         replace personas->TELEMP   with e_te
      endif
      credito->(ndbAppend())
      replace credito->ABOGADO with xabog
      replace credito->FECENV with mydate()
      replace credito->ORIGEN    with 3
      replace credito->CUENTA    with CodOp+"/"+Str(nroCred)
      replace credito->CUOTAS    with mae_Cred->cuotas
      replace credito->MONEDA    with mae_oper->moneda<>2
      replace credito->FECHA     with mae_cred->fecalta
      if mae_Cred->comercio>0
         comercio->(cmpReturn(mae_cred->comercio,,1,.f.))
         replace credito->ADHERENTE with comercio->nombre
      endif
      xGastos:= mae_Cred->Gastos
      For i:= xPrimCuota to mae_cred->cuotas
         xPagCta:= 0
         xFecPagCta:= ctod('')
         xPunit:= 0
         xFecPagCta:= ctod('')
         cuotas->(ndbAppend())
         replace cuotas->ABOGADO with xabog
         replace cuotas->FECENV with mydate()
         replace cuotas->ORIGEN with 3
         replace cuotas->CUENTA with CodOp+"/"+Str(nroCred)
         replace cuotas->NROCTA with i
         replace cuotas->VENCIM with VencimCuot(I)
         replace cuotas->IMPORTE with mae_cred->ImpCuota
         xGastos:= 0
      EndFor
      dbunlockall()
      dbcommitall()
   endif
   Work()
   Skip
EndDo

Return

Procedure CtrlCtas()
startprn(,1)
cuentas->(dbgotop())
while cuentas->(!eof())
   if cuentas->origen == 3
      xcod:= left(cuentas->cuenta,3)
      xcre:= val(substr(cuentas->cuenta,5))
      mae_oper->(cmpReturn(xCod,,1,.f.))
      mae_cred->(cmpReturn(xCod+Str(xcre,10),,3,.f.))
      caj_cred->(cmpReturn(xCod+Str(xcre,10),,1,.f.))
      if mae_cred->propio$" S" .and. !str(caj_cred->abogado,1)$"0456" .and. empty(caj_cred->cancela)
         xPrimCuota:= 0
         xDeuda:= DeudaIni(@xPrimCuota)
         xVto:= VencimCuot(xPrimCuota)
         if cuentas->SALDO <> xDeuda 
	    ? xcod,xcre,xdeuda,cuentas->saldo,cuentas->planilla,xvto
         endif
      endif
   endif
   cuentas->(dbskip())
enddo    
eject
endprn()
return



Function DeudaIni(xCuotas)
local xCuotaImp:= 0,xSaldo:= 0, xSaldoCtaCte:= 0
if caj_cred->fec2<ctod('23/06/2021')
	//si paso a juicio antes de esta fecha se calcula como antes
	return DeudaIniVie(@xCuotas)
else
	xCuotas:= 0
	cta_cte->(dbSetOrder(1))
	cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
	while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=caj_cred->fec2)
    	if !((cta_cte->debe==0 .and. cta_cte->haber==0) .or. alltrim(cta_cte->userid)=="SEG")
			if cta_Cte->Cuota>xCuotas
    	    	xCuotas:= cta_Cte->Cuota
			endif
			xSaldoCtaCte+= cta_cte->(debe-haber)
    	endif
	    cta_cte->(dbSkip())
	enddo
	if xCuotas>0
	   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
	   xSaldo:= mae_cred->impcuota
	   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. cuota==xcuotas .and. fecAlt<=caj_cred->fec2)
	      xSaldo+= cta_cte->(Debe-Haber)
	      cta_cte->(dbSkip())
	   enddo
	   if Round(xSaldo,2)<=0
	      xCuotas++
	   endif
	else
	   xCuotas:= 1
	endif
	xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
	if xCuotaImp<=0
	   xDeudaIni:= 0
	   xCuotas:= 0
	endif
	xDeudaIni:= xSaldoCtaCte
endif
Return Round(xDeudaIni,2)

Function DeudaIniVie(xCuotas)
local xCuotaImp:= 0,xSaldo:= 0
xCuotas:= 0
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=caj_cred->fec2)
    if !((cta_cte->debe==0 .and. cta_cte->haber==0) .or. alltrim(cta_cte->userid)=="SEG")
		if cta_Cte->Cuota>xCuotas
    	    xCuotas:= cta_Cte->Cuota
		endif
    endif
    cta_cte->(dbSkip())
enddo
if xCuotas>0
   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
   xSaldo:= mae_cred->impcuota
   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. cuota==xcuotas .and. fecAlt<=caj_cred->fec2)
      xSaldo+= cta_cte->(Debe-Haber)
      cta_cte->(dbSkip())
   enddo
   if Round(xSaldo,2)<=0
      xCuotas++
   endif
else
   xCuotas:= 1
endif
xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
if xCuotaImp<=0
   xDeudaIni:= 0
   xCuotas:= 0
else
   xDeudaIni:= (mae_Cred->ImpCuota*xCuotaImp)
endif
Return Round(xDeudaIni,2)



Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)

Function Barrios(x)

return barrios->(cmpReturn(x,{|| DESCRIP},1,.f.))

Function LstCred()
Local xFec1:= xFec2:= mydate()
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
Read
if LastKey()==27
   Return
endif
StartPrn(,1)
h:= 1
Select Cuentas
Set Filter to Origen==3 .and. Abogado==xAbog
dbSeek(Dtos(xFec1),.t.)
xFecAux:= Cuentas->FecEnv
While !Eof() .and. FecEnv<=xFec2
   titCred(@h)
   xKey:= Cuentas->(Dtos(FecEnv)+Str(Origen)+Cuenta)
   ? Replicate("Í",80)
   ? cuentas->Origen,cuentas->Cuenta,cuentas->Planilla,if(cuentas->Moneda," $ ","U$S"),;
     cuentas->Saldo
   Personas->(dbSeek(xKey,.f.))
   While Personas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
      titCred(@h)
      SetComp(.t.)
      ? "   ",If(Personas->Tipo,"SOL.","GAR."),;
        Personas->TipoDoc,Personas->Documento,Personas->ApeyNom,Personas->Sexo
      ? "      DOM.:",personas->DOMICILIO,"C.P.:",personas->C_POSTAL,"LOC.:",personas->LOCALIDAD,"TE.:",personas->Telefono
      ? "      EMPRESAS:",personas->Empresa
      ? "      DOM.:",personas->DOMEMP,"C.P.:",personas->C_POSEMP,"LOC.:",personas->LOCAEMP,"TE.:",personas->TelEmp
      SetComp(.f.)
      Personas->(dbSkip())
   EndDo
   Credito->(dbSeek(xKey,.f.))
   ? "CUOTAS:",Credito->Cuotas,"MONEDA:",if(Credito->Moneda," $ ","U$S"),"FECHA:",Credito->Fecha
   Cuotas->(dbSeek(xKey,.f.))
   While Cuotas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
      titCred(@h)
      ? "CUOTA N§:",Cuotas->NroCta,"VTO:",Cuotas->Vencim,"$",Cuotas->Importe
      Cuotas->(dbSkip())
   EndDo
   Skip
EndDo
Set Filter To
Eject
EndPrn()
Return

Function titCred(h)
   if h==1 .or. prow()>55 .or. xFecAux!=Cuentas->FecEnv
      xFecAux:= Cuentas->FecEnv
      if h>1
         eject
      endif
      ? "FACIL S.A.                             HOJA:",Str(h,3)
      ?
      ? "TRASPASO DE CREDITOS A "+cabog+"    ",xFecAux
      ?
      h++
   endif
   Return


Function AnulaCre()
Local xFec1:= xFec2:= mydate()
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
Read
if LastKey()==27
   Return
endif
Select Cuentas
Set Filter to Origen==3 .and. abogado==xabog
dbSeek(Dtos(xFec1),.t.)
xFecAux:= Cuentas->FecEnv
While !Eof() .and. FecEnv<=xFec2
   Cuentas->(nrLock())
   xKey:= Cuentas->(Dtos(FecEnv)+Str(Origen)+Cuenta)
   Personas->(dbSeek(xKey,.f.))
   While Personas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
      Personas->(nrLock())
      Personas->(dbDelete())
      Personas->(dbSkip())
   EndDo
   Credito->(dbSeek(xKey,.f.))
   Credito->(nrLock())
   Credito->(dbDelete())
   Cuotas->(dbSeek(xKey,.f.))
   While Cuotas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
      Cuotas->(nrLock())
      Cuotas->(dbDelete())
      Cuotas->(dbSkip())
   EndDo
   Cuentas->(dbDelete())
   Skip
EndDo
Set Filter To
Return


Function ModiCre()
Local xFec1:= mydate(),xCuenta:=Space(20)
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xCod:= Space(3)
xCre:= 0
While .t.
   xCod:= Space(3)
   nRecu(02,10,23,70)
   @ 03,11 Say "Fecha:"   Get xFec1 Valid !Empty(xFec1)
   @ 04,11 Say "Credito:" Get xCod Picture "@!"
   @ 04,25 Get xCre Picture "9999999999"
   Read
   if LastKey()==27
      Exit
   endif
   xCuenta:= xcod+"/"+Str(xcre,10)
   Select Cuentas
   if dbSeek(Dtos(xFec1)+'  3'+xCuenta,.f.)
      xFecAux:= Cuentas->FecEnv
      Cuentas->(nrLock())
      @ 05,11 Say "PLANILLA:" Get Cuentas->PLANILLA
      @ 06,11 Say "SALDO...:" Get Cuentas->SALDO
      Read
      Cuentas->(dbunLock())
      Cuentas->(dbCommit())
      xKey:= Cuentas->(Dtos(FecEnv)+Str(Origen)+Cuenta)
      Personas->(dbSeek(xKey,.f.))
      While Personas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
         Personas->(nrLock())
         @ 07,11 Say "NOMBRE...:" Get Personas->APEYNOM   picture "@!"
         @ 08,11 Say "DOMICILIO:" Get Personas->DOMICILIO picture "@!"
         @ 09,11 Say "C.POSTAL.:" Get Personas->C_POSTAL  picture "9999999999"
         @ 10,11 Say "LOCALIDAD:" Get Personas->LOCALIDAD picture "@!"
         @ 11,11 Say "PROVINCIA:" Get Personas->PROVINCIA picture "@!"
         @ 12,11 Say "TELEFONO.:" Get Personas->TELEFONO  picture "@!"
         @ 13,11 Say "EMPRESA..:" Get Personas->EMPRESA   picture "@!"
         @ 14,11 Say "DOMICILIO:" Get Personas->DOMEMP    picture "@!"
         @ 15,11 Say "C.POSTAL.:" Get Personas->C_POSEMP  picture "9999999999"
         @ 16,11 Say "LOCALIDAD:" Get Personas->LOCAEMP   picture "@!"
         @ 17,11 Say "PROVINCIA:" Get Personas->PROVEMP   picture "@!"
         @ 18,11 Say "TELEFONO.:" Get Personas->TELEMP    picture "@!"
         Read
         Personas->(dbUnLock())
         Personas->(dbCommit())
         Personas->(dbSkip())
      EndDo
      xcuotas:= 0
      Cuotas->(dbSeek(xKey,.f.))
      xvto:= cuotas->vencim
      While Cuotas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
         xcuotas++
         Cuotas->(dbSkip())
      EndDo
      xcuotasAnt:= xcuotas
      Credito->(dbSeek(xKey,.f.))
      Credito->(nrLock())
      @ 19,11 Say "CUOTAS:" Get Credito->Cuotas Picture "99"
      @ 20,11 Say "FECHA.:" Get Credito->Fecha
      @ 21,11 Say "COMERCIO:" Get Credito->Adherente Picture "@!"
      @ 22,11 Say "CUOTAS PASADAS:" Get xcuotas picture "99" valid rangos(xcuotas,1,credito->cuotas)
      @ 23,11 Say "PRIMER VTO....:" Get xvto
      Read
      Credito->(dbunLock())
      Credito->(dbcommit())
      Cuotas->(dbSeek(xKey,.f.))
      xcuot:= 0
      For xcuot:= 1 to xcuotas
         if xcuot>xcuotasant
            Cuotas->(ndbappend())
            replace cuotas->ABOGADO with xabog
            Replace Cuotas->FECENV with Credito->fecenv
            Replace Cuotas->ORIGEN with Credito->origen
            Replace Cuotas->CUENTA with Credito->cuenta
         else
            Cuotas->(nrLock())
         endif
         Replace Cuotas->nrocta with Credito->cuotas-xcuotas+xcuot
         Replace Cuotas->vencim with xvto
         @ 24,11 Say "IMPORTE:" Get Cuotas->Importe Picture "9999999.99" valid cuotas->importe>0
         Read
         Cuotas->(dbunLock())
         Cuotas->(dbcommit())
         Cuotas->(dbSkip())
      EndFor
      if xcuotasant>xcuotas
         //borro las demas
         xcuot:= 0
         Cuotas->(dbSeek(xKey,.f.))
         While Cuotas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
            xcuot++
            if xcuot>xcuotas
               Cuotas->(nRLock())
               Cuotas->(dbDelete())
               Cuotas->(dbunLock())
               Cuotas->(dbcommit())
            endif
            Cuotas->(dbSkip())
         EndDo
      endif
   else
      Error("cuenta no traspasada","verfique!!")
   endif
EndDo
Return


Function DiscoCreTar()
Local xFec1:= xFec2:= mydate()
Local xMail:= " "
Local scr
Local smail:= mailabo
Local cmail:= ccmailabo
Local aCSV:= {}
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
@ 13,11 Say "Por Mail?" Get xMail Picture "!" valid xmail$"SN"
@ 14,11 Say "Email:" Get smail valid !empty(smail) when xmail=="S"
@ 15,11 Say "Con Copia:" Get cmail when xmail=="S"
Read
if LastKey()==27
   Return
endif
ErrorZ("Copiando Datos")
Select Cuentas
dbSeek(Dtos(xFec1),.t.)
Copy To /datos/traspaso/cuentas While FecEnv<=xFec2 for abogado==xabog
use /datos/traspaso/cuentas
Copy To /datos/traspaso/cuentas.csv DELIMITED
Select Personas
dbSeek(Dtos(xFec1),.t.)
Copy To /datos/traspaso/personas While FecEnv<=xFec2 for abogado==xabog
use /datos/traspaso/personas
Copy To /datos/traspaso/personas.csv DELIMITED
Select Credito
dbSeek(Dtos(xFec1),.t.)
Copy To /datos/traspaso/credito While FecEnv<=xFec2  for abogado==xabog
use /datos/traspaso/credito
Copy To /datos/traspaso/credito.csv DELIMITED
dbgotop()
while !eof()
   if origen==3
      csv:= ctactecsv(cuenta)
      if !empty(csv)
         aAdd(aCSV,csv)
      endif
   endif
   dbskip()
enddo
dbgotop()
Select Cuotas
dbSeek(Dtos(xFec1),.t.)
Copy To /datos/traspaso/cuotas While FecEnv<=xFec2   for abogado==xabog
use /datos/traspaso/cuotas
Copy To /datos/traspaso/cuotas.csv DELIMITED
Close Data
if xMail=="N"
   mntfloppy(.t.)
   Copy File /datos/traspaso/cuentas.dbf To /srv/floppy/cuentas.dbf
   Copy File /datos/traspaso/personas.dbf To /srv/floppy/personas.dbf
   Copy File /datos/traspaso/credito.dbf To /srv/floppy/credito.dbf
   Copy File /datos/traspaso/cuotas.dbf To /srv/floppy/cuotas.dbf
   mntfloppy(.f.)
else
   scr:= saveScreen()
   
   attach:= '"attachment='
   if xabog==2
      attach+= "'file:///datos/traspaso/cuentas.csv,file:///datos/traspaso/personas.csv,file:///datos/traspaso/credito.csv,file:///datos/traspaso/cuotas.csv"
   else
      attach+= "'file:///datos/traspaso/cuentas.dbf,file:///datos/traspaso/personas.dbf,file:///datos/traspaso/credito.dbf,file:///datos/traspaso/cuotas.dbf"
   endif      
   for x:= 1 to len(aCSV)
      attach+= ",file://"+aCSV[x]
   endfor
   attach+= "'"+'"'
   to:= '"to='
   to+= "'"+alltrim(smail)+"'"
   to+= '"'
   cc:= ''
   if !empty(cmail)
      cc:= '",cc='
      cc+= "'"+alltrim(cmail)+"'"
      cc+= '"'
   endif
   sj:= "traspaso de juicios "+dtoc(xfec1)+" - "+dtoc(xfec2)+" Abogado Nro:"+str(xabog,2)
   _mail := '/usr/bin/thunderbird '

   __run(_mail+" -compose "+to+cc+",subject='"+sj+"',body=ver archivo adjunto,"+attach)

   fotos->(dbsetorder(2))
   Select Personas
   dbSeek(Dtos(xFec1),.t.)
   While !eof() .and. FecEnv<=xFec2 
      if abogado==xabog 
         if fotos->(dbseek(str(personas->documento),.f.))

	         strfotos:= ""
            attach:= '"attachment='
            attach+= "'"
	         while fotos->(!eof() .and. dni==personas->documento)
               attach+= "file:///datos/fotos/"+alltrim(fotos->foto)+","
	            strfotos+= alltrim(fotos->foto)+" "
	            fotos->(dbskip())
	         enddo

	         attach:= left(attach,len(attach)-1)	    
            attach+= "'"+'"'
            to:= '"to='
            to+= "'"+alltrim(smail)+"'"
            to+= '"'
            sj:= "Fotos de "+alltrim(personas->apeynom)+" - "+alltrim(personas->tipodoc)+" "+str(personas->documento)+" Cuenta: "+alltrim(personas->cuenta)
            _mail := '/usr/bin/thunderbird '

            __run(_mail+" -compose "+to+cc+",subject='"+sj+"',body=ver archivos adjuntos... "+strfotos+","+attach)

	      endif
      endif
      dbskip()

	   restore screen from scr

   enddo

endif
restore screen from scr
Error("Datos Copiados")
restore screen from scr
Return

function ctactecsv(c)
   local cod
   local cred
   local barg
   local aRecCta:= {}
   local rta:= ""
   if !empty(c) .and. "/"$c
      cod:= left(c,3)
      cred:= val(substr(c,5))
      if mae_cred->(cmpReturn(cod+str(cred,10),,3,.f.))
         mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
         cta_cte->(dbsetorder(1))
         cta_cte->(cmpreturn(cod+str(cred,10),,1,.f.))
         while cta_cte->(!EOF() .and. codop+str(nrocred)==cod+str(cred,10))
            aAdd(aRecCta,{cta_cte->(recno()),cta_cte->(dtos(fecalt)+recibo+str(recno()))})
            cta_cte->(dbskip())
         enddo
         aRecCta:= aSort(aRecCta,,,{|x,y| x[2]<y[2]})
         
         aCSV:= ""
         tab:= chr(9)
         cr:= chr(10)
         aCSV+= tab+"CUENTA CORRIENTE CREDITO"+cr
         aCSV+= "NOMBRE"+tab+mae_cli->nombre+cr
         aCSV+= "DNI"+tab+str(mae_cli->codigo)+cr
         aCSV+= "CREDITO"+tab+alltrim(cod)+" "+alltrim(str(cred))+cr
         aCSV+= "FECHA"+tab+"DETALLE"+tab+"DEBE"+tab+"HABER"+tab+"SALDO"+cr
         
         mSald=0
         mDebe= 0
         mHaber=0
         for jj:= 1 to len(aRecCta)
            cta_cte->(dbgoto(aRecCta[jj,1]))
            aCSV+= dtoc(cta_cte->fecmov)+tab
            if cta_cte->USERID="SEG"
               if cta_cte->codint==2
                  des:= "PAGO SEG... "
               else
                  des:= "SEG. VIDA.. "
               endif
            else
               if cta_cte->USERID="CER"
                  des="ACT. X CER. "
               else
                  des=con_res->(cmpreturn(cta_cte->codint,{||alltrim(descrip)},1,.f.))
               endif
            endif
            do case
            case cta_cte->codint=1
               des+=" (F. "+alltrim(mae_cred->factura)+")"
            case cta_cte->codint>=2
               if cta_cte->USERID="SEG" .and. mae_cred->fecalta>=ctod("13/03/2013")
                  des+=" "+alltrim(str(cta_cte->cuota+1))+" "+alltrim(cta_cte->recibo)
               else
                  des+=" "+alltrim(str(cta_cte->cuota))+" "+alltrim(cta_cte->recibo)
               endif
               if !empty(cta_cte->recibo2) .and. cta_cte->recibo<>cta_cte->recibo2
                  des+="/"+alltrim(cta_cte->recibo2)
               endif
            endcase
            aCSV+= AllTrim(des)+tab
            if round(cta_cte->debe,3)<>0.000
               aCSV+= strtran(Transform(cta_cte->debe,"9999999.99"),".",",")+tab+tab
               msald=msald+cta_cte->debe
            else
               aCSV+= tab+strtran(Transform(cta_cte->haber,"9999999.99"),".",",")+tab
               msald=msald-cta_cte->haber
            endif
            mDebe+=cta_cte->debe
            mhaber+=cta_cte->haber
            aCSV+= strtran(Transform(msald,"9999999.99"),".",",")+cr
         endfor
         arch:= "cc-"+alltrim(cod)+"-"+alltrim(str(cred))+".csv"
         memowrit("/datos/traspaso/"+arch,aCSV)
         __run("chmod 777 /datos/traspaso/"+arch)
         rta:= "/datos/traspaso/"+arch
      endif
   endif
   return rta

Function EnviarFotos()
Local xFec1:= xFec2:= mydate()
Local xMail:= " "
Local scr
Local smail:= mailabo
Local cmail:= space(50)
local xnombre:= space(50)
local xdni:= 0
local xfoto:= 0
scr:= saveScreen()
while .t.
   nRecu(09,10,20,70)
   @ 10,11 Say "FOTO:" Get xFoto Picture "9999999" 
   @ 11,11 Say "DNI:" Get xDNI Valid !Empty(xDni) .and. mae_cli->(cmpreturn(xdni,,1,.f.)) when xFoto==0
   @ 12,11 Say "Nombre:" Get xnombre when {|| xnombre:= if(xfoto==0,mae_cli->nombre,space(50)),xfoto<>0}
   @ 13,11 Say "Email:" Get smail valid !empty(smail)
   @ 14,11 Say "Con Copia:" Get cmail 
   Read
   if LastKey()==27
      exit
   endif

   if xfoto<>0
      xdni:= 0
	if xfoto<10000
    	    _foto:= "100_"+strzero(xfoto,4)+".jpg"
    	else
	    sfoto:= alltrim(str(xfoto))
	    do case
	    case len(sfoto)==5
    		_foto:= "10"+left(sfoto,1)+"_"+substr(sfoto,2)+".jpg"
	    case len(sfoto)==6
    	        _foto:= "1"+left(sfoto,2)+"_"+substr(sfoto,3)+".jpg"
	    case len(sfoto)==7
    		_foto:= left(sfoto,3)+"_"+substr(sfoto,4)+".jpg"
	    end case
    	endif

      fotos->(dbsetorder(1))
      if fotos->(dbseek(_foto,.f.))
         strfotos:= ""
         attach:= '"attachment='
         attach+= "'"
         attach+= "file:///datos/fotos/"+alltrim(fotos->foto)+","
         strfotos+= alltrim(fotos->foto)+" "
         attach:= left(attach,len(attach)-1)	    
         attach+= "'"+'"'
         to:= '"to='
         to+= "'"+alltrim(smail)+"'"
         to+= '"'
         cc:= ''
         if !empty(cmail)
            cc:= '",cc='
            cc+= "'"+alltrim(cmail)+"'"
            cc+= '"'
         endif
     
         sj:= "Fotos de "+alltrim(xnombre)
         _mail := '/usr/bin/thunderbird '
         
         __run(_mail+" -compose "+to+cc+",subject='"+sj+"',body=ver archivos adjuntos... "+strfotos+","+attach)

      else
         Error("SIN FOTOS")
      endif
   else
      fotos->(dbsetorder(2))
      if fotos->(dbseek(str(xdni,8),.f.))
         strfotos:= ""
         attach:= '"attachment='
         attach+= "'"
         while fotos->(!eof() .and. dni==xdni)
            attach+= "file:///datos/fotos/"+alltrim(fotos->foto)+","
            strfotos+= alltrim(fotos->foto)+" "
            fotos->(dbskip())
         enddo
         attach:= left(attach,len(attach)-1)	    
         attach+= "'"+'"'
         to:= '"to='
         to+= "'"+alltrim(smail)+"'"
         to+= '"'
         cc:= ''
         if !empty(cmail)
            cc:= '",cc='
            cc+= "'"+alltrim(cmail)+"'"
            cc+= '"'
         endif
        
         sj:= "Fotos de "+alltrim(mae_cli->nombre)+" "+str(xdni,8)
         _mail := '/usr/bin/thunderbird '
         
         __run(_mail+" -compose "+to+cc+",subject='"+sj+"',body=ver archivos adjuntos... "+strfotos+","+attach)
   
      else
         Error("SIN FOTOS")
      endif
   endif
   restore screen from scr
enddo
restore screen from scr
Return



Function LstDocum()
Local xFec1:= xFec2:= mydate()
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
Read
if LastKey()==27
   Return
endif
h:= 1
StartPrn(,1)
? "                                 CORDOBA,",strfec
? "DR.",cabog
? "PRESENTE"
?
? "               SOLICITAMOS INICIE JUICIOS A LAS SIGUIENTES CUENTAS:"
?
Select Personas
dbSeek(Dtos(xFec1),.t.)
While !Eof() .and. FecEnv<=xFec2
   if abogado==xabog
      if prow()>60
         eject
      endif
      cuentas->(cmpreturn( personas->(DTOS(FECENV)+STR(ORIGEN)+CUENTA) ,,1,.f.))
      setcomp(.t.)
      ? If(Personas->Tipo,"SOL.","GAR."),cuenta,documento,""
      setcomp(.f.)
      setNegrita(.t.)
      ?? apeynom,""
      if Personas->Tipo
         ?? if(cuentas->moneda,"$","U$S")+alltrim(str(cuentas->saldo,10,2))
         if origen==3
            ?? "",right(cuentas->planilla,2)+"/"+left(cuentas->planilla,2)
         else
            auxiano:= val(left(cuentas->planilla,2))
            auximes:= val(right(cuentas->planilla,2))
            auximes++
            if auximes>12
               auximes:= 1
               auxiano++
            endif
            ?? "",strzero(auximes,2)+"/"+strzero(auxiano,2)
         endif
      endif
      setNegrita(.f.)
      setcomp(.t.)
      if origen==3
         //credito
         ? "  * ORIGINAL SOLICITUD DE CREDITO * INFORME DE COBRADOR * FOTOCOPIA IMPUESTOS * FOTOCOPIA DNI * FOTOCOPIA RECIBO DE SUELDO"
         ? "  * FOTOCOPIA RECIBO AFJP * FOTOCOPIA CARNET OBRA SOCIAL * PAGARE * INFORME DE SEVEN * ORIGINAL ANEXO INEMBARGABILIDAD"
	      ? "  * INVESTIGACIONES * CUENTA CORRIENTE.-"
      else
         //tarjeta
         ? "  * ORIGINAL: * SOLICITUD DE TARJETA * RECIBO * ANEXO INEMBARGABILIDAD * INFORMES DE COBRADOR * INFORME DE SEVEN"
         ? "  * FOTOCOPIA: * IMPUESTOS * DNI * RECIBO DE SUELDO * RECIBO AFJP * CARNET OBRA SOCIAL * CUPONES ___________.-"
	      ? "  * INVESTIGACIONES.-"
      endif
      fotos->(dbsetorder(2))
      if fotos->(dbseek(str(personas->documento),.f.))
         ? "  * FOTOS: "
         while fotos->(!eof() .and. dni==personas->documento)
	         if pcol()>100
	            ? "  * FOTOS: "
	         endif
	         ?? alltrim(fotos->foto)+" - "
	         fotos->(dbskip())
	      enddo
      endif
      setcomp(.f.)
      ?
   endif
   dbSkip()
enddo
Eject
EndPrn()
Return

Procedure DemEJ()
//Traspaso de creditos
Local xFec1:= xFec2:= mydate()
Local i,xDeuda,xPrimCuota,xPunit,xPagCta,xFecPagCta,xGastos
local aTD:= {"L.E.",;
             "L.C.",;
             "DNI ",;
             "C.I.",;
             "Pas.",;
             "C.M."}
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
Read
if LastKey()==27
   Return
endif
select demanda
Abogado->(cmpreturn(xAbog,,1,.f.))
Select caj_cred
While !Eof()
   if abogado==xabog .and. Rangos(fec2,xFec1,xFec2) .and. Empty(cancela)
      //grabo.
      mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
      mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
      mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
      xPrimCuota:= 0
      if mae_oper->moneda<>2
         xMoneda:= "PESOS "
         xMon:= "$"
      else
         xMoneda:= "DOLARES ESTADOUNIDENSES "
         xMon:= "USD"
      endif
      xDeuda:= DeudaIni(@xPrimCuota)
      sDeuda:= ""
      GetNumLet(xDeuda,2,110,0,0,"",@sDeuda,"","",xMoneda)
      sDeuda:= AllTrim(sDeuda)+" ("+xMon+AllTrim(Str(xDeuda,10,2))+")"
      sPagare:= ""
      GetNumLet(Mae_cred->(impcuota*cuotas),2,110,0,0,"",@sPagare,"","",xMoneda)
      sPagare:= AllTrim(sPagare)+" ("+xMon+AllTrim(Str(Mae_cred->(impcuota*cuotas),10,2))+")"
      xVto:= VencimCuot(xPrimCuota)
      //busco si no esta grabado
      if !Demanda->(dbSeek(caj_cred->nroint,.f.))
         Demanda->(ndbAppend())
         Demanda->Id         := caj_cred->nroint
         Demanda->CodOp      := caj_cred->codop
         Demanda->nrocred    := caj_cred->nrocred
         Demanda->FECHA      := caj_cred->Fec2
         Demanda->NABOG      := xabog
         Demanda->ESCRITURA  := abogado->ESCRITURA
         Demanda->ABOGADO    := abogado->nombre
         Demanda->FIANZA     := abogado->nombre
         Demanda->DEUDA      := upper(sDeuda)
         Demanda->DEUDAINI   := xDeuda
         Demanda->PAGARE     := upper(sPagare)
         Demanda->MPAGARE    := Mae_cred->(impcuota*cuotas)
         Demanda->DEUDOR     := mae_cli->nombre
         Demanda->DOCUMENTO  := mae_cli->codigo
         If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
            Demanda->TIPODOC    := aTD[mae_cli->tipodoc]
         else
            Demanda->TIPODOC    := "DNI"
         endif
         Demanda->DOMICILIO  := mae_cli->(AllTrim(domicilio)+" "+AllTrim(localidad))
         Demanda->CODPOST    := mae_cli->codpost
         Demanda->LOCALIDAD  := mae_cli->localidad

         if mae_Cli->emprecod>0
            empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
            e_nombre:= empresas->nombre
            e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
            e_cp    := empresas->codpost
            e_te    := empresas->Telefono
            e_local := empresas->Localidad
         else
            e_nombre:= mae_cli->TRAB
            e_domic := mae_cli->DIRT
            e_cp    := mae_cli->CODT
            e_te    := mae_cli->TELT
            e_local := "CORDOBA"
         endif

         Demanda->EMPRESA    := e_nombre
         Demanda->DOMIEMP    := AllTrim(e_domic)+" "+AllTrim(e_local)
         Demanda->EMBARGO    := ""
         if mae_cred->codgara > 0
            mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
            Demanda->GARANTE    := mae_cli->nombre
            Demanda->GAR_DOCUM  := mae_cli->codigo
            If mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6
               Demanda->GAR_TIPOD  := aTD[mae_cli->tipodoc]
            else
               Demanda->GAR_TIPOD  := "DNI"
            endif
            Demanda->GAR_DOMIC  := mae_cli->(AllTrim(domicilio)+" "+AllTrim(localidad))
         endif
         agenda->(dbSetOrder(1))
         agenda->(dbGoBottom())
         xId:= agenda->id+1
         agenda->(ndbappend())
         agenda->id       := xId
         agenda->activ_id := 1
         agenda->CODOP    := caj_cred->codop
         agenda->NROCRED  := caj_cred->nrocred
         agenda->FECHA    := caj_cred->Fec2
         agenda->FEC_CAR  := mydate()
         agenda->HORA_CAR := time()
         agenda->(dbunlock())
         agenda->(dbcommit())
      endif
   endif
   Work()
   Skip
EndDo
Return
