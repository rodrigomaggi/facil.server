#Include "Inkey.ch"
#Include "Print.ch"

*********************************
Function OpenCaja()
Local ca:= Select()
Local dc:= "TESO\"
Select 100
nUSE(dc+"car_caja",{dc+"codcaj",dc+"feccaj",dc+"cofecaj",dc+"caja_op",dc+"caja_rc",dc+"Car_Caj1",dc+"Car_Caj2",dc+"Car_Caj3",dc+"Car_Caj4"},.T.)
Select 101
nUSE(dc+"tab_caja",{dc+"tabcaj",dc+"descaj",dc+"cajcod"},.T.)
Select 102
nUse(dc+"cot_dola",{},.t.,,,"INTER")
Select 103
nUSE(dc+"detcuen",{dc+"detcuen1"},.T.)
Select (ca)
Return

Function CloseCaja()
Local ca:= Select()
dbCommitAll()
Select 100
nuse()
Select 101
nuse()
Select 102
nuse()
Select 103
nuse()
Select (ca)
dbCommitAll()
Return

*********************************
Function AsiIntDev(nSuc,dFecha,cNota,nIntDev,nIvaDev,nInterno)
   /*
   este es el asiento por devengamiento de intereses e iva
   Deudores por prestamo
   Intereses a Devengar
   Iva a Devengar
         a Intereses Ganados
         a Debito Fiscal Iva
         a Deud x P. A Dev
   */
   Local vBase:=Select()
   Local vInterno:= 0
   if nInterno<>nil
      vInterno:=nInterno
   else
      vInterno:=CalInterno()
   endif
   ActuCaja2(Cuenta("DPP")  ,dFecha,nIntDev+nIvaDev,0 ,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("INTP"+StrTran(Str(nSuc,2)," ","0")),dFecha,nIntDev ,0,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("IVAPROV"),dFecha,nIvaDev ,0,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("INT"+StrTran(Str(nSuc,2)," ","0")),dFecha,0,nIntDev,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("IVADEB"),dFecha,0,nIvaDev,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("DPPAD"),dFecha,0,nIntDev+nIvaDev ,cNota,0,0,.f.,,vInterno)
   Select (vBase)
Return(vInterno)


**********
Function AsiCobGM(xFecha,cnota,cod,cred,nTotal,nCAP,nINT,nGASTOS,nPUNITORIOS,nDESCUENTOS,nANTICIPOS,dVencim,dfectrasp,nCta,nInteres,IntCob,lgravado)
Local vBase:=Select()
Local nIva:= nIvaProv:= nPunNeto:= nGastNeto:= nDescEx:= nDescGr:= nDescNeto:= nNetoAux:= 0
Local IntCobDec:= intcobnodec:= 0
Local icexen:= icgrab:= 0
nPunNeto:= Round(nPunitorios/1.21,2)
nGastNeto:= Round(nGastos/1.21,2)

nNetoAux:= round((nPunitorios+nGastos)/1.21,2)
if nDescuentos>nPunitorios+nGastos
   nDescGr:= nNetoAux
   if lgravado
      nDescGr:= Round(nDescuentos/1.21,2)
      nDescEx:= 0
   else
      nDescEx:= nDescuentos-(nDescGr*1.21)
   endif
else
   nDescGr:= Round(nDescuentos/1.21,2)
   nDescEx:= 0
endif
intcobnodec:= 0
if nInt<>0
   //ver si es el total de interes cobrado supera el interes
   //de cuotas declarado en iva
   ct:=getCta(dVencim,dfectrasp) //ct es la cantidad de cuotas declaradas en
   if ct>nCta                    //iva ventas y no cobradas
      ct:= nCta
   endif
   intdec:= nInteres/nCta*ct //es el interes declarado y no cobrado en cart.act
   intcobnodec:= 0
   intcobdec:= 0
   intcobdec:= intcob-intdec-nInt
   if intcobdec>0
      intcobdec:= 0
   endif
   intcobnodec:= nint+intcobdec
   if intcobnodec<0
      intcobnodec:= 0
   endif
endif
icexen:= icgrab:= 0
if intcobnodec>0
   if lgravado
      icgrab:= Round(Intcobnodec/1.21,2)
   endif
endif
icexen:= nInt-Round(icgrab*1.21,2)

nIvaProv:= Round(nInt-(icexen+icgrab),2)
nIva:= Round(nInt-(icexen+icgrab),2)+Round((nPunitorios+nGastos)-(nPunNeto+nGastNeto),2)-Round(nDescuentos-(nDescGr+nDescEx),2)

vInterno:=CalInterno()
ActuCaja2(Cuenta("CAJGM")   ,xFecha,nTotal           ,0          ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ANTGM")   ,xFecha,nAnticipos       ,0          ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("DESGM")   ,xFecha,nDescGr+nDescEx  ,0          ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("IVAPROV") ,xFecha,nIvaProv         ,0          ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("DPPGM")   ,xFecha,0                ,nCap+nInt  ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("GASGM")   ,xFecha,0                ,nGastNeto  ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("PUNGM")   ,xFecha,0                ,nPunNeto   ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("IVADEB")  ,xFecha,0                ,nIva       ,cNota,0,0,.f.,,vInterno)
Select (vBase)
Return(vInterno)


**********
Function AsientoPaseLeg(xFecha,cNota,MC,Ant)
Local vBase:=Select()
vInterno:=CalInterno()
ActuCaja2(Cuenta("DPPGM") ,xFecha,MC ,0  ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ANTDPP"),xFecha,Ant,0  ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("DPP")   ,xFecha,0  ,MC ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ANTGM") ,xFecha,0  ,Ant,cNota,0,0,.f.,,vInterno)
Select (vBase)
Return(vInterno)

Function AsientoCredito(nSuc,dFecha,cNota,nMontoDocum,nIntNeto,nIvaInt,nEfec,nSellado)
/*
este es el asiento por prestamos de financiera no de hogar
Capital
Deudores por prestamo a devengar
      a Caja Sucursal (Efectivo o Dolar)
      a Intereses Provisorio
      a Iva Provisorio
      a Sellados
*/
Local vBase:=Select()
Local DifRedondeo:= 0,vInterno:= 0
nMontoDocum:= Round(nMontoDocum,2)
nIntNeto := Round(nIntNeto,2)
nIvaInt := Round(nIvaInt,2)
nEfec := Round(nEfec,2)
DifRedondeo:= Round(nMontoDocum-nEfec-nIntNeto-nIvaInt,2)
if Abs(DifRedondeo)>0.001
   //error no aceptado
   Error("Asientos No Balancea","La Diferencia se carga en Intereses Ganados","Informar en Administracion")
endif
nIntNeto:= Round(nIntNeto+DifRedondeo,2)
OpenCaja()
vInterno:=CalInterno()
ActuCaja2(Cuenta("DPP")  ,dFecha,nEfec,0 ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("DPPAD"),dFecha,nMontoDocum-nEfec,0 ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("CAJ"+StrTran(Str(nSuc,2)," ","0")),dFecha,0,nEfec-nSellado ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("INTP"+StrTran(Str(nSuc,2)," ","0")),dFecha,0,nIntNeto ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("IVAPROV"),dFecha,0,nIvaInt ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("SELLA"+StrTran(Str(nSuc,2)," ","0")),dFecha,0,nSellado ,cNota,0,0,.f.,,vInterno)
CloseCaja()
Select (vBase)
Return(vInterno)

Function AsientoCobranza(nSuc,dFecha,cNota,nEfec,nDolar,nCecor,aCheq,nImpCuota,nPunit,nGastos,nDescu,lExen,nIvaProv,nIntGanado,vIntCta)
/*
este es el asiento por cobranza de prestamos
Caja Sucursal (Efectivo o Dolar)
Cecor Sucursal
Chequera de Banco
Descuentos Sucursal
Valores x depositar
Anticipos (imputo anticipo a cuota)
      a Deudores Por Prestamos
      a Gastos Recuperados
      a Intereses Punitorios
      a Anticipos (Cobranza de Anticipos)
      a Iva Debito Fiscal (cuota+gasto+punit-descuentos)
*/
Local vBase:=Select()
Local DifRedondeo:= 0,vInterno:= 0,I,totcheq:= 0,nIvaDeb:= nIvaDeb1:= nIvaDeb2:= nIvaDeb3:= 0,xaux:= 0
ifnil(@nIntGanado,0)
ifnil(@vIntCta,0)
For I:= 1 to len(aCheq)
    aCheq[I,5] := Round(aCheq[I,5],2)
    totCheq:= Round(totCheq+aCheq[I,5],2)
EndFor

nPunit := Round(nPunit,2)
nGastos:= Round(nGastos,2)
nDescu:= Round(nDescu,2)

if !lExen
   //grabado el interes
   if nDescu>nPunit+nGastos+vIntCta
      xaux:= Round((nPunit+nGastos+vIntCta)/1.21,2)
      nIvaDeb3:= Round((nPunit+nGastos+vIntCta)-xaux,2)
      nDescu:= Round(nDescu-nIvaDeb3,2)
   else
      xaux:= Round(nDescu/1.21,2)
      nIvaDeb3:= Round(nDescu-xaux,2)
      nDescu:= Round(nDescu-nIvaDeb3,2)
   endif
else
   //exento el interes
   if nDescu>nPunit+nGastos
      xaux:= Round((nPunit+nGastos)/1.21,2)
      nIvaDeb3:= Round((nPunit+nGastos)-xaux,2)
      nDescu:= Round(nDescu-nIvaDeb3,2)
   else
      xaux:= Round(nDescu/1.21,2)
      nIvaDeb3:= Round(nDescu-xaux,2)
      nDescu:= Round(nDescu-nIvaDeb3,2)
   endif
endif

nImpCuota := Round(nImpCuota,2)

xaux:= Round(nPunit/1.21,2)
nIvaDeb1:= Round(nPunit-xaux,2)
nPunit := Round(nPunit-nIvaDeb1,2)

xaux:= Round(nGastos/1.21,2)
nIvaDeb2:= Round(nGastos-xaux,2)
nGastos:= Round(nGastos-nIvaDeb2,2)

nEfec := Round(nEfec,2)
nCecor := Round(nCecor,2)
nDolar := Round(nDolar,2)

nIvaDeb:= Round(nIvaDeb1+nIvaDeb2-nIvaDeb3,2)

DifRedondeo:= Round(nEfec+nCecor+nDolar+nDescu+totCheq-nImpCuota-nGastos-nPunit-nIvaDeb,2)
if Abs(DifRedondeo)>0.001
   //error no aceptado
   Error("Asientos No Balancea","La Diferencia se carga en Intereses Punitorios","Informar en Administracion")
endif
nPunit:= Round(nPunit+DifRedondeo,2)
vInterno:=CalInterno()
ActuCaja2(Cuenta("CAJ"+StrTran(Str(nSuc,2)," ","0")),dFecha,nEfec+nDolar ,0,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("DES"+StrTran(Str(nSuc,2)," ","0")),dFecha,nDescu ,0,cNota,0,0,.f.,,vInterno)
For I:= 1 to len(aCheq)
    xNota:= AllTrim(aCheq[I,1])+"|"+AllTrim(aCheq[I,2])+"|"+cNota
    ActuCaja2(Cuenta("CheqTerc"),dFecha,aCheq[I,5] ,0,xNota,0,0,.f.,,vInterno)
EndFor
ActuCaja2(Cuenta("DPP")  ,dFecha,0,nImpCuota ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("GASTOS")  ,dFecha,0,nGastos ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("INTPUN")  ,dFecha,0,nPunit ,cNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("IVADEB")  ,dFecha,0,nIvaDeb ,cNota,0,0,.f.,,vInterno)
Select (vBase)
if nIntGanado<>0
   cNota:= 'DEV/'+cNota
   AsiIntDev(nSuc,dFecha,cNota,nIntGanado,nIvaProv,vInterno)
endif
Return(vInterno)

Function AsientoTranf(nefedesde,ncecdesde,nefehasta,ncechasta,dFecha,cNota,nefec,ncecor)
/*
sucursal hasta
      a sucursal desde
*/
Local vBase:=Select()

vInterno:=CalInterno()
ActuCaja2(nEfeHasta,dFecha,0,nEfec  ,cNota,0,0,.f.,,vInterno)
ActuCaja2(nCecHasta,dFecha,0,nCecor ,cNota,0,0,.f.,,vInterno)
ActuCaja2(nEfeDesde,dFecha,nEfec  ,0,cNota,0,0,.f.,,vInterno)
ActuCaja2(nCecDesde,dFecha,nCecor ,0,cNota,0,0,.f.,,vInterno)
Select (vBase)
Return(vInterno)

**********
Function AsientoCVC(xmodo,xfecha,cnota,xfactu,xmonto,xpesos)
local nsuc:= val(substr(xFactu,3,4))
Local vBase:=Select()
Local xresult:= Round(xmonto-xpesos,2)
vInterno:=CalInterno()
if xmodo==1
   //venta de moneda
   ActuCaja2(Cuenta("CAJOP"+StrTran(Str(nsuc,2)," ","0")),xFecha,0,xpesos,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("RESOP"+StrTran(Str(nsuc,2)," ","0")),xFecha,0,xresult,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("CECOP"+StrTran(Str(nsuc,2)," ","0")),xFecha,xmonto,0,cNota,0,0,.f.,,vInterno)
else
   //compra de moneda
   ActuCaja2(Cuenta("CECOP"+StrTran(Str(nsuc,2)," ","0")),xFecha,0,xmonto,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("CAJOP"+StrTran(Str(nsuc,2)," ","0")),xFecha,xpesos,0,cNota,0,0,.f.,,vInterno)
   ActuCaja2(Cuenta("RESOP"+StrTran(Str(nsuc,2)," ","0")),xFecha,xresult,0,cNota,0,0,.f.,,vInterno)
endif
Select (vBase)
Return(vInterno)

Function CobranzaDeudores(Fecha,Anticipo,vTotal,Efectivo,Cheques,Cecor,Tarjeta,RetIva,RetGan,RetIng,RetCom,NueAnt,vNota,ArrayImputa)

Local vBase:=Select()

vInterno:=CalInterno()

ActuCaja2(Cuenta("AntiClie"),Fecha,Anticipo,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("CAJ"+StrTran(Str(Val(GetEnv("SUC")),2)," ","0")),Fecha,Efectivo,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("CheqTerc"),Fecha,Cheques ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("Cecor")   ,Fecha,Cecor   ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("TarjCred"),Fecha,Tarjeta ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ReteIva") ,Fecha,RetIva  ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ReteGana"),Fecha,RetGan  ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ReteInBr"),Fecha,RetIng  ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ReteCome"),Fecha,RetCom  ,0,vNota,0,0,.f.,,vInterno)
If Empty(ArrayImputa)
  ActuCaja2(Cuenta("DeudVent"),Fecha,0,vTotal   ,vNota,0,0,.f.,,vInterno)
Else
  vCant:=Len(ArrayImputa)
  For F= 1 To vCant
    ActuCaja2(ArrayImputa[F,1],Fecha,0,ArrayImputa[F,2],vNota,0,0,.f.,,vInterno)
  EndFor
EndIf
ActuCaja2(Cuenta("AntiClie"),Fecha,0,NueAnt  ,vNota,0,0,.f.,,vInterno)
Select (vBase)
Return(vInterno)

**********

Function CanjesVarios(Fecha,Total,Efectivo,Cheques,Cecor,vInteres,vIva,Codi1CajaP,Monto1,vNota)

Local vBase:=Select()

vInterno:=CalInterno()

ActuCaja2(Cuenta("CAJ"+StrTran(Str(Val(GetEnv("SUC")),2)," ","0")),Fecha,0,Efectivo,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("CheqTerc"),Fecha,0,Cheques ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("Cecor")   ,Fecha,0,Cecor   ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("Interes") ,Fecha,0,vInteres,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("IvaCreFi"),Fecha,0,vIva    ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Codi1CajaP        ,Fecha,Total   ,0,vNota,0,0,.f.,,vInterno)
Select (vBase)
Return(vInterno)

**********

Function IngresosVarios(Fecha,Anticipo,Total,Efectivo,Cheques,Cecor,RetIva,RetGan,RetIng,NueAnt,Codi1CajaP,Monto1,Codi2CajaP,Monto2,Codi3CajaP,Monto3,Codi4CajaP,Monto4,vNota)

Local vBase:=Select()

vInterno:=CalInterno()

ActuCaja2(Cuenta("CAJ"+StrTran(Str(Val(GetEnv("SUC")),2)," ","0")),Fecha,0,Efectivo,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("CheqTerc"),Fecha,0,Cheques ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("Cecor")   ,Fecha,0,Cecor   ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ReteIva") ,Fecha,0,RetIva  ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ReteGana"),Fecha,0,RetGan  ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Cuenta("ReteInBr"),Fecha,0,RetIng  ,vNota,0,0,.f.,,vInterno)
ActuCaja2(Codi1CajaP        ,Fecha,Monto1  ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Codi2CajaP        ,Fecha,Monto2  ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Codi3CajaP        ,Fecha,Monto3  ,0,vNota,0,0,.f.,,vInterno)
ActuCaja2(Codi4CajaP        ,Fecha,Monto4  ,0,vNota,0,0,.f.,,vInterno)
Select (vBase)
Return(vInterno)

**********

Function ContraAsiento(vInterno,nfecha)

Local vRegistro:=Recno(),vBase:=Select(),vOrden:=IndexOrd()

If vInterno==Nil .Or. Empty(vInterno)
  Return
Endif
ifnil(@nfecha,date())
Select Car_Caja
DbSetOrder(7)
If !DbSeek(vInterno).or.Empty(vInterno)
  Error("Asiento No Encontrado")
Else
  Base:=GetNomDbfAux("WERWE")
  Copy All To (Base) While Interno==vInterno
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
    Replace Ft    With ctod('')
    Skip
  Enddo
  Base2:=GetNomDbfAux("WERWE")
  Sort On Haber To (Base2)
  Use
  Select Car_Caja
  Append From (Base2)
  fErase (Base)
Endif
Select (vBase)
DbSetOrder(vOrden)
DbGoTo(vRegistro)
Return

*********

Function EliminaAsiento(vInterno)

Local vRegistro:=Recno(),vBase:=Select(),vOrden:=IndexOrd()

ContraAsiento(vInterno) //puesto para que no se hagan eliminaciones de asientos
Return                  //06/05/97

If Empty(vInterno)
  Error("Asiento No Encontrado")
Else
  Select Car_Caja
  DbSetOrder(7)
  If !DbSeek(vInterno)
    Error("Asiento No Encontrado")
  Else
    nFLock()
    Delete All While Interno==vInterno
    DbUnlock()
  Endif
Endif
Select (vBase)
DbSetOrder(vOrden)
DbGoTo(vRegistro)

**********

Function Cuenta(Texto)
local getlist:= {}
local scr:= saveScreen()
local xDesc:= space(15)
local xcta:= 0

If !DetCuen->(DbSeek(Texto,.F.))
  Clear TypeAhead
  While .t.
     nRecu(5,5,10,50,"Cuenta de caja:"+Texto+" No definida")
     @ 8,6 Say "Descripcion:" Get xDesc Picture "@!" valid !Empty(xDesc)
     @ 9,6 Say "Cuenta.....:" Get xCta  Picture "999" valid xAyuCuenta(xCta)
     read
     if lastkey()==K_ENTER
        exit
     endif
  endDo
  DetCuen->(ndbAppend())
  DetCuen->Denom := xDesc
  DetCuen->codigo:= Texto
  DetCuen->codcuen:= xCta
  DetCuen->(dbunlock())
  DetCuen->(dbcommit())
  Restore Screen From Scr
  Return(DetCuen->CodCuen)
Else
  if !tab_caja->(cmpreturn(str(DetCuen->CodCuen),,1,.f.))
     Clear TypeAhead
     While .t.
        xDesc:= detCuen->Denom
        xCta:= detCuen->codcuen
        nRecu(5,5,10,50,"Cuenta de caja:"+Texto+" Incorrecta")
        @ 8,6 Say "Descripcion:" Get xDesc when .f.
        @ 9,6 Say "Cuenta.....:" Get xCta  Picture "999" valid xAyuCuenta(xCta)
        read
        if lastkey()==K_ENTER
           exit
        endif
     endDo
     DetCuen->(nrLock())
     DetCuen->codcuen:= xCta
     DetCuen->(dbunlock())
     DetCuen->(dbcommit())
  endif
  Restore Screen From Scr
  Return(DetCuen->CodCuen)
Endif

**********

Function CargaDetCuenta()

Local Campos:={},Descris:={},Indices:={},Controles:={}
                                                                                                                                                                                                        
AaDd(Campos,'{"DENOM             ","L",".T.        ",".T.                "}')
AaDd(Campos,'{"CODCUEN           ","M",".T.        ","xAyuCuenta(CODCUEN)"}')
AaDd(Campos,'{"CODIGO            ","X",".T.        ",".T.                "}')

AaDd(Descris,'{"Concepto          ","","@X"           }')
AaDd(Descris,'{"Cod.de;Caja       ","","999"          }')
AaDd(Descris,'{"                  ","","@!"           }')

Controles:={".F.      ",".F.        ",".F.      ",".F.        "}
                                                                                                                                                                                                        
DETCUEN->(AbmInSitu(Campos,Descris,{},Controles,6,20,22,79))                                                                                                                                        
                                                                                                                                                                                                        
**********

Function CalInterno()

INTER->(nRlock())
Replace INTER->Interno With INTER->Interno+1
Return(INTER->Interno)

**********                                                                                                                                                                                              

Function xAyuCuenta(NumCaja)

Local Campos:={'{"Codigo              ","C¢digo                  ","L",".T.         ","999"}',;
               '{"Concepto            ","Nombre                  ","L",".T.         ","@!"}'}

Local Indices:={'{"Nombre             ","descaj","2"}'}

Return(!Empty(Ver(Campos,'Tab_Caja',Indices,'Codigo','Concepto',Str(NumCaja,3),4,30,17,74,1)))

**********

Function ActuCaja2(Codi,Fec1,C_Debe,C_Haber,NotaExp,Orden,Reci,Modif,FechaA,vInterno,vCheque,vBoleta)

Local Actual:=Select()

If C_Debe==0 .And. C_Haber==0
  Return
Endif
Select Car_Caja
nDbappend()
Replace Sucursal With val(GetEnv("SUC"))
Replace Codigo With Codi
Replace Fecha With Fec1
Replace Debe With C_Debe
Replace haber With c_haber
Replace Nota With Notaexp
If !Empty(Orden)
  Replace Nro_Op With Orden
Endif
If !Empty(Nro_Rec)
  Replace Nro_Rec With if(ValType(mNro_Rec)=='C',mNro_Rec,Str(mNro_Rec,8))
Endif
If fechaA<>Nil
  Replace fechaAcre WITH fechaA
Endif
If vInterno<>Nil
  Replace Interno WITH vInterno
Endif
If vCheque<>Nil
  Replace NroCheque WITH vCheque
Endif
If vBoleta<>Nil
  Replace NroDeposit WITH vBoleta
Endif
Select &Actual
Return

