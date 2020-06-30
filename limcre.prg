
Function CredDispo(xtitu,show)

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


   local rntarj:= tarjetas->(recno())

   ifnil(@show,.f.)
   tarjetas->(cmpreturn(xtitu,,1,.f.))

   ai:= {}
   tautor:= autor_dni(tarjetas->titular,@ai)
   t2autor:= 0
   aEval(ai,{|x| t2autor+= x[7]})
   calc:= CalculosTarj(tarjetas->titular,,,,,,.t.)
   xPer:= GetCAct()
   liquida->(cmpreturn(str(tarjetas->titular)+str(xper[1],4)+str(xper[2],2),,2,.f.))
   salresu:= calc[6]
   if liquida->fecvenc >= date()
      //el saldo es a vencer y positivo
      if date() < fstday(liquida->fecvenc) //esto agrego matilde el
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
   endif
   tCred:= nCalcCred(tarjetas->titular,atod({01,xper[2],xper[1]})) //13/1/04
   tDisp:= Round(tarjetas->LimCre-salresu-tAutor-tCred[1]-tCompras,2)
   t2Disp:= Round(tarjetas->LimCom-calc[6]-t2Autor-(tCred[3]*.50)-t2Compras,2)
   if show
      tb(_p,"LIMCRE"+alltrim(str(tarjetas->LimCre))+" SAL.RESU."+alltrim(str(salresu,10,2))+" AUTOR:"+alltrim(STR(tautor,10,2))+" CRED:"+alltrim(str(tCred[1],10,2))+" COMP:"+alltrim(STR(TCOMPRAS,10,2)))
      tb(_p,"LIMCOM"+alltrim(str(tarjetas->LimCom))+" SAL.RESU."+alltrim(str(calc[6],10,2))+" AUTOR:"+alltrim(STR(t2autor,10,2))+" CRED:"+alltrim(str(tCred[3]*.50,10,2))+" COMP:"+alltrim(STR(T2COMPRAS,10,2)))
   endif

   tarjetas->(dbGoto(rntarj))

Return {tDisp,t2Disp}


Function Autor_DNI(x,aInfo)
* x -> dni
local rta:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
aInfo:= {}
if auto_cup->(cmpReturn(x,,2,.f.,,btarj))
   auto_cup->(ordSetFocus(2))
   while auto_cup->(!eof() .and. codigo==x)
      if !auto_cup->anulado .and. empty(auto_cup->nrocupon) .and. auto_cup->fecha>=date()-30 ;
         .and. auto_cup->(Eval(btarj))
         rta+= auto_cup->impCuota
         auto_cup->(aAdd(aInfo,{nautor,fecha,hora,comercio,cuotas,impcuota,total,ntarj,userid}))
      endif
      auto_cup->(dbSkip())
   endDo
endif
Return rta

Function CalculosTarj(titu,dCierreAnt,dCierreAct,dVencAnt,dtasa,dSaldo,buscadatos,xAjuste,ddSaldo,xDAjuste)
local totAnti:= 0
Local rta:= {}
local xintereses:= 0
local xDintereses:= 0
local xpagos:= 0
local xdpagos:= 0
local xdDpagos:= 0
local xDescuTarj:= 0
local xDDescuTarj:= 0
local xSaldo:= dSaldo
local xdSaldo:= ddSaldo
local xUltPago:= xDUltPago:= dCierreAnt
local xdias:= xdDias:= 0
Local po:= Cta_Tarj->(IndexOrd())
Local rn:= Cta_tarj->(recNo())
Local xIF:= 0
Local xIP:= 0
Local xIntcob:=0
Local xIntcobF:=0
Local xIntcobP:=0
Local xDIntcob:=0
Local xPer
Local xOtrosGastos:= 0
Local xDOtrosGastos:= 0
Local dMes:= 0,dAno:= 0
Local hSellados:= 0
Local hDSellados:= 0
Local bTarj:= {|| !PROPIO$NOPROPIO }
ifnil(@buscadatos,.f.)
xAjuste:= 0
xDAjuste:= 0
if buscadatos
   // calculo los dias de cierre, tasas de int. y vencim segun ultima liq
   ifnil(@dtasa,_Tem()*1.21/100/30)
   dSaldo:= 0
   ddSaldo:= 0
   tarjetas->(cmpReturn(titu,,1,.f.))
   liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
   liquida->(ordSetFocus(2))
   liquida->(dbSkip(-1))
   liquida->(ordSetFocus(1))
   if liquida->titular==tarjetas->titular
      dMes:= liquida->mes
      dAno:= liquida->ano
      dTasa:= liquida->tasaint/100/30
      dSaldo:= liquida->Sald_Act
      ddSaldo:= liquida->DSald_Act
   else
      xPer:= GetCAct()
      if empty(xPer)
         Return Rta
      endif
      dano:= xPer[1]
      dmes:= xPer[2]
   endif
   if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      Return Rta
   endif
   dCierreAct:= cierres->fecCierre
   dCierreAct:= if(date()>dCierreAct,dCierreAct,date())
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif
endif
_puninue:= .f.
xSaldo:= dSaldo
xdSaldo:= ddSaldo
if dCierreAnt<ctod("20/10/2007")
   xUltPago:= dCierreAnt
   xDUltPago:= dCierreAnt
else
   _puninue:= .t.
   xUltPago:= dVencAnt
   xDUltPago:= dVencAnt
endif

_PagoMin:= max(xSaldo/2,0)

if dcierreAnt>ctod("20/10/2007")
    //ahora 100% del resumen
    _PagoMin:= 0
else
    //antes 50% del resumen
    _PagoMin:= max(xsaldo/2,0)
endif

xTIF:= ((_tem() * 1.21)  /100)/30 //tasa diaria  iva incluido
xTIP:= xTIF / 2
_pm:= .t.
_cpm:= .f.



totAnti:= 0
Cupones->(dbSetOrder(1))
cupones->(dbSeek(str(titu,8),.f.))
while cupones->(!eof() .and. titular==titu)
   if cupones->anticipo>0 .and. cupones->fecpres>=dCierreAnt+1 .and. cupones->fecpres<=dCierreAct
      totAnti+= cupones->anticipo
   endif
   cupones->(dbSkip())
enddo
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Titu .and. fecmov<=dCierreAct)
      do case
      Case cta_tarj->codint==2 .or. cta_tarj->codint==10
         ///////////////////
         if cta_tarj->moneda=="D"
            if Cta_Tarj->fecMov>dVencAnt .and. Round(xDSaldo,2)>0
               xDdias:= Cta_Tarj->fecmov-xDUltPago
               xDIntereses+= Round(xDSaldo*(dTasa*xDdias),2)
               xDSaldo+=Round(xDSaldo*(dTasa*xDDias),2)
               xDUltPago:= Cta_Tarj->FecMov
            else
               xDdias:= 0
            endif
            xDSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            xDPagos+= Round(Cta_Tarj->(Haber-Debe),2)
         else
            if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
               if _puninue
                  if _pm
                     if round(xSaldo,2)>round(_PagoMin,2)
                        _cpm:= .t.
                     endif
                     _pm:= .f.
                  endif
                  xdias:= Cta_Tarj->fecmov-xUltPago

                  if _cpm
                     //_ip:= Round(xSaldo*(xTIP*xdias),2)
                     _ip:= Round(max(xSaldo-_pagomin,0)*(xTIP*xdias),2)
                     xIp+= _ip
                  else
                     _ip:= 0
                  endif

                  _if:= Round(xSaldo*(xTIF*xdias),2)
                  xIF+= _if

                  xSaldo+= Round(_if+_ip,2)

                  xUltPago:= Cta_Tarj->FecMov
               else
                  xdias:= Cta_Tarj->fecmov-xUltPago
                  xIntereses+= Round(xSaldo*(dTasa*xdias),2)
                  xSaldo+=Round(xSaldo*(dTasa*xDias),2)
                  xUltPago:= Cta_Tarj->FecMov
               endif
            else
               xdias:= 0
            endif
            xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            xPagos+= Round(Cta_Tarj->(Haber-Debe),2)
         endif
      Case Cta_Tarj->CodInt==6 // punitorios
         if cta_tarj->moneda=="D"
            xDIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
         else
            if _puninue
               if alltrim(Cta_Tarj->USERID)=="PUNI"
                  xIntCobP+=Round(Cta_Tarj->(Debe-Haber),2)
               else
                  xIntCobF+=Round(Cta_Tarj->(Debe-Haber),2)
               endif
            else
               xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
            endif
         endif
      Case Cta_Tarj->CodInt==8 // otros gastos
         if cta_tarj->moneda=="D"
            xDOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
            xDSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         else
            xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
            xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         endif
      Case Cta_Tarj->CodInt==12 // descuentos
         if cta_tarj->moneda=="D"
            xDDescuTarj+=Round(Cta_Tarj->(Haber-Debe),2)
            xDSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         else
            xDescuTarj+=Round(Cta_Tarj->(Haber-Debe),2)
            xSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         endif
      Case Cta_Tarj->CodInt==13 // ajuste
         if cta_tarj->moneda=="D"
            xDAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xDSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         else
            xAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         endif
      EndCase
   Cta_Tarj->(dbSkip())
EndDo
xdias:= 0
if _puninue
   if Round(xSaldo,2)>0 .and. Date()>dVencAnt
      xdias:= Date()-xUltPago
      if _pm
         if round(xSaldo,2)>round(_PagoMin,2)
            _cpm:= .t.
         endif
         _pm:= .f.
      endif
      if _cpm
         //_ip:= Round(xSaldo*(xTIP*xdias),2)
         _ip:= Round(max(xSaldo-_pagomin,0)*(xTIP*xdias),2)
         xIp+= _ip
      else
         _ip:= 0
      endif

      _if:= Round(xSaldo*(xTIF*xdias),2)
      xIF+= _if

      xSaldo+= Round(_if+_ip,2)

   endif

   xIF-= xIntCobF
   if xIF<0
      xIF:= 0
   endif
   xIP-= xIntCobP
   if xIP<0
      xIP:= 0
   endif

else
   if Round(xSaldo,2)>0 .and. Date()>dVencAnt
      xdias:= dCierreAct-xUltPago
      xIntereses+= Round(xSaldo*(dTasa*xdias),2)
      xSaldo+=Round(xSaldo*(dTasa*xDias),2)
   endif
   xIntereses-= Round(xIntCob,2)
   if xIntereses<0
      xIntereses:= 0
   endif
endif
if Round(xdSaldo,2)>0 .and. date()>dVencAnt
   xddias:= dCierreAct-xdUltPago
   xdIntereses+= Round(xdSaldo*(dTasa*xddias),2)
   xdSaldo+=Round(xdSaldo*(dTasa*xdDias),2)
endif
xdIntereses-= Round(xdIntCob,2)
if xdIntereses<0
   xdIntereses:= 0
endif
Cta_Tarj->(ordSetFocus(po))
Cta_tarj->(dbGoto(rn))
//                 1              2                  3             4             5          6              7                        8                    9                10                11                 12              13               14                   15                16                       17
Rta:= {Round(xIntereses+xIF+xIP,2),Round(xIntCob+xIntCobF+xIntCobP,2),Round(xDias,0),Round(xPagos,2),xUltPago,Round(xSaldo,2),Round(xOtrosGastos,2),Round(xDescuTarj,2),Round(xAjuste,2),Round(xDIntereses,2),Round(xDIntCob,2),Round(xDPagos,2),Round(xDSaldo,2),Round(xDDescuTarj,2),Round(totAnti,2),Round(xDOtrosGastos,2),Round(xDAjuste,2)}
Return rta

***************
Function ComprasTar(titu,dmes,dano,tdolar)
Local rta:= 0
Local po:= Cup_Item->(IndexOrd())
Local btarj:= {|| !PROPIO$NOPROPIO}
tDolar:= 0
Cup_Item->(ordSetFocus(3))
Cup_Item->(cmpReturn(Str(Titu,8)+Str(dAno,4)+Str(dMes,2),,3,.f.))
While Cup_Item->(!Eof() .and. ano==dano .and. mes==dmes .and. titular==titu)
   Rta+= Val(Cupones->(cmpReturn(cup_item->nroCupon,{|| impCuota},2,.f.)))
   if cupones->moneda=="D"
      tdolar+= cupones->impcuota
   endif
   Cup_Item->(dbSkip())
EndDo
Cup_Item->(ordSetFocus(po))
Return Rta

Function fComprasTar(titu,dmes,dano)
Local rta:= 0
Local po:= Cup_Item->(IndexOrd())
Cup_Item->(ordSetFocus(3))
Cup_Item->(cmpReturn(Str(Titu,8)+Str(dAno,4)+Str(dMes,2),,3,.t.))
While Cup_Item->(!Eof() .and. titular==titu)
   Rta+= Val(Cupones->(cmpReturn(cup_item->nroCupon,{|| impCuota},2,.f.)))
   Cup_Item->(dbSkip())
EndDo
Cup_Item->(ordSetFocus(po))
Return Rta
