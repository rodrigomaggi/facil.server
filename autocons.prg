#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"

Public nPuertoPrint:=1
Public vLpt:= .f.
Seteo_Impresora(9600,"N",8,1)
Seg:= 10


NOPROPIO  := "NF"
btarj:= {|| !PROPIO$NOPROPIO}

Carred(.f.)

FinPuntos:= ctod('31/05/2004')

While .t.
   begin sequence
      SetKey(K_F10,{|| Reinicia()})
      SetKey(K_CTRL_F,{|| Fin()})
      SET SCORE OFF
      SET WRAP ON
      SET DATE FRENCH
      SET DELETE ON
      SET CONFIRM ON
      SET EXCLUSIVE OFF
      SET CURSOR ON
      Ini()
      recover using obj
         Loop
   endsequence
enddo
return

Function Reinicia()
break
return

Function Fin()
Close Data
Cls
Quit
Return

Procedure Ini()
local scr:= saveScreen()
local xdni,getlist:= {}
while .t.
close data
ProtScr()
@ 0,0 Say "            >>> PRESIONE LA TECLA VERDE PARA INICIAR DE CERO <<<" Color "W+*/N"
text
ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
³               ÛÛÛÛÛ ÛÛÛÛÛ ÛÛÛÛÛ Û Û      ÛÛÛÛÛ ÛÛÛÛÛ                      ³
³               Û     Û   Û Û     Û Û      Û     Û   Û                      ³²²
³               Û     Û   Û Û     Û Û      Û     Û   Û                      ³²²
³               ÛÜÜÜÜ ÛÜÜÜÛ Û     Û Û      ÛÛÛÛÛ ÛÛÛÛÛ                      ³²²
³               Û     Û   Û Û     Û Û          Û Û   Û                      ³²²
³               Û     Û   Û Û     Û Û          Û Û   Û                      ³²²
³               Û     Û   Û ÛÛÛÛÛ Û ÛÛÛÛÛ  ÛÛÛÛÛ Û   Û                      ³²²
³                                                                           ³²²
³               ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ                      ³²²
³                                                                           ³²²
³                                                                           ³²²
³   ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ    ³²²
³   Û                                                                  Û    ³²²
³   Û   INGRESE SU NUMERO DE DOCUMENTO:                                Û    ³²²
³   Û                                                                  Û    ³²²
³   ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ    ³²²
³                                                                           ³²²
³                                                                           ³²²
³                   PRESIONE LA TECLA ROJA PARA CONTINUAR                   ³²²
³                                                                           ³²²
³                                                                           ³²²
ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ²²
   ²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²
endtext
xdni:= 0
@ 15,50 Get xdni picture "99999999" valid xdni>0 .and. mae_cli->(cmpreturn(xdni,,1,.f.))
read
if lastkey()==K_ENTER
   menugral(xdni)
endif
endDo
Restore Screen From Scr
Return

function menuGral(xdni)
local scr:= saveScreen(),xopcion:= 0,getlist:= {}
while .t.
   @ 0,0 Say "            >>> PRESIONE LA TECLA VERDE PARA INICIAR DE CERO <<<" Color "W+*/N"
text
ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
³               ÛÛÛÛÛ ÛÛÛÛÛ ÛÛÛÛÛ Û Û      ÛÛÛÛÛ ÛÛÛÛÛ                      ³
³               Û     Û   Û Û     Û Û      Û     Û   Û                      ³²²
³               Û     Û   Û Û     Û Û      Û     Û   Û                      ³²²
³               ÛÜÜÜÜ ÛÜÜÜÛ Û     Û Û      ÛÛÛÛÛ ÛÛÛÛÛ                      ³²²
³               Û     Û   Û Û     Û Û          Û Û   Û                      ³²²
³               Û     Û   Û Û     Û Û          Û Û   Û                      ³²²
³               Û     Û   Û ÛÛÛÛÛ Û ÛÛÛÛÛ  ÛÛÛÛÛ Û   Û                      ³²²
³                                                                           ³²²
³               ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ                      ³²²
³                                                                           ³²²
³                                                                           ³²²
³   ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ    ³²²
³   Û                                                                  Û    ³²²
³   Û  TITULAR:                                                        Û    ³²²
³   Û                                                                  Û    ³²²
³   Û   1 - CONSULTA DE TARJETA DE CREDITO                             Û    ³²²
³   Û   2 - CONSULTA DE CREDITO PERSONAL               ÚÄÄÄÄÄÄÄÄÄÄÄÄÄ¿ Û    ³²²
³   Û   9 - VUELVE ATRAS                               ³OPCION N§    ³ Û    ³²²
³   Û                                                  ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÙ Û    ³²²
³   ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ    ³²²
³                                                                           ³²²
ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ²²
   ²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²
endtext
   @ 15,20 Say mae_cli->(cmpreturn(xdni,{|| nombre },1,.f.))
   While .t.
      xopcion:= 0
      SetPos(19,67)
      xopcion:= nInkey(Seg)
      do case
      case xopcion==asc("9")
         exit
      case xopcion==asc("1")
         //tarjeta
         menDesde()
         tconsulta(xdni)
         menHasta()
      case xopcion==asc("2")
         //credito
         menDesde()
         cconsulta(xdni)
         menHasta()
      case xopcion==0
         reinicia()
      endcase
   EndDo
   Exit
endDo
Restore Screen From Scr
Return

Function tconsulta(xdni)
local scr:= saveScreen(),xopcion:= 0,alineas:= {},xlinea1:= 1,xtotreng:= 9,xlinea2:= 5
local xtitu:= 0,getlist:= {}
if !tarjetas->(cmpreturn(xdni,,1,.f.))
   TError("Usted No Tiene Tarjeta de Cr‚dito","Verifique Cr‚ditos Personales","Consulte en mostrador",Seg)
   Restore Screen From Scr
   return
endif
xtitu:= tarjetas->titular
if !tarjetas->(cmpreturn(xtitu,,1,.f.))
   TError("Error en Tarjeta de Cr‚dito","Consulte en mostrador","",Seg)
   Restore Screen From Scr
   return
endif
if en_AJT(xtitu,,tarjetas->ntarj)
   TError("Tarjeta en Departamento Legales","Consulte en Mostrador","",Seg)
   Restore Screen From Scr
   return
endif
alineas:= datostarj(xdni)
if len(alineas) == 0
   TError("Tarjeta Sin Datos","Verifique Creditos Personales","Consulte en mostrador",Seg)
   Restore Screen From Scr
   return
endif
if vlpt
   startprn(,1)
endif
for xreng:= 1 to len(alineas)
   if valtype(aLineas[xreng]) == "C"
      if vlpt
         ? alineas[xreng]
      else
         nCom_Send(nPuertoPrint,alineas[xreng]+chr(10))
      endif
   else
      if vlpt
         ? alineas[xreng,1]+alineas[xreng,2]+alineas[xreng,3]
      else
         nCom_Send(nPuertoPrint,alineas[xreng,1]+alineas[xreng,2]+alineas[xreng,3]+chr(10))
      endif
   endif
endFor
if vlpt
   ?
   ?
   ?
   ?
   ? chr(12)
   ? chr(27)+"i"
   endprn()
else
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(12)+chr(10))
   nCom_Send(nPuertoPrint,chr(27)+"i"+chr(10))
   FinalImpresion()
endif
Restore Screen From Scr
Return

function datostarj(xdni)
local alin:= {}
liquida->(ordSetFocus(2))
liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
liquida->(dbSkip(-1))
liquida->(ordSetFocus(1))
if liquida->Titular==tarjetas->titular .and. liquida->feccierre<date()
   dano:= liquida->ano
   dmes:= liquida->mes
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   cierres->(dbSkip(-1))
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

   fcact:= dCierreAct
   fvant:= dVencAnt
   sant:= liquida->sald_ant
   sell:= liquida->sellados
   exce:= liquida->exceso
   gast:= liquida->gastos
   inte:= liquida->(intereses+interescob)
   desc:= liquida->descuentos
   ajus:= liquida->ajuste
   snue:= liquida->sald_act

   dsant:= liquida->dsald_ant
   dsell:= liquida->dsellados
   dexce:= 0 //liquida->dexceso
   dgast:= liquida->dgastos
   dinte:= liquida->(dintereses+dinterescob)
   ddesc:= liquida->ddescuentos
   dajus:= liquida->dajuste
   dsnue:= liquida->dsald_act

   sendolar:= .f.
   if dsant<>0 .or. dsell<>0 .or. dexce<>0 .or. dgast<>0 .or. dinte<>0 .or. ddesc<>0 .or. dajus<>0 .or. dsnue<>0
      sendolar:= .t.
   endif

   fvnue:= liquida->fecvenc

   aAdd(alin,{chr(27)+"!0","FACIL S.A.   "+dtoc(date()),chr(27)+"!"+chr(2)})
   aAdd(alin,"Av.Olmos 20 - Subsuelo (G.de las Am‚ricas)")
   aAdd(alin,"Te. 351-5551330 - 5000 Cba. Rep. Arg.")
   aAdd(alin,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
   aAdd(alin,"RESUMEN DE CUENTA FACIL CARD")
   aAdd(alin,"USUARIO:"+TARJETAS->NTARJ)
   aAdd(alin,mae_cli->(cmpreturn(tarjetas->titular,{|| nombre },1,.f.)))
   aAdd(alin,mae_cli->domicilio)
   aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
   aAdd(alin,"Saldo anterior   "+dtoc(FVAnt)+" "+str(SAnt,10,2))
   if Cup_Item->(cmpReturn(Str(liquida->titular)+Str(liquida->ano)+Str(liquida->mes),,3,.f.))
      aAdd(alin,"COMPRAS $")
      Cup_Item->(ordSetFocus(3))
      while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==liquida->mes .and. ano==liquida->ano)
          cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
          if cupones->moneda<>"D"
             aAdd(alin,{chr(27)+"!"+chr(1),comercio->(cmpReturn(cupones->comercio,{|| left(nombre,20) },1,.f.))+" "+StrTran(Str(cup_Item->cuota)+'/'+Str(cupones->cuotas),' ','0')+' '+dtoc(cupones->fecmov)+' '+str(cupones->impCuota)+if(Val(Right(AllTrim(Cupones->NTarj),2))>1,' Adic.'+Right(AllTrim(Cupones->NTarj),2),''),chr(27)+"!"+chr(2)})
          endif
          cup_Item->(dbSkip())
      endDo
      Cup_Item->(ordSetFocus(1))
   endif
   if Debitos->(cmpReturn(Dtos(aTod({01,liquida->mes,liquida->ano}))+Str(liquida->titular),,1,.t.))
      Debitos->(ordSetFocus(1))
      while Debitos->(!Eof() .and. titular==liquida->titular .and. fecha==aTod({01,liquida->mes,liquida->ano}))
          aAdd(alin,{chr(27)+"!"+chr(1),servicio->(cmpReturn(debitos->codigo,{|| left(descrip,20) },1,.f.))+"       "+dtoc(debitos->fechacarga)+' '+str(debitos->importe),chr(27)+"!"+chr(2)})
          Debitos->(dbSkip())
      endDo
   endif
   dano:= liquida->ano
   dmes:= liquida->mes
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   cierres->(dbSkip(-1))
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
   Cta_Tarj->(ordSetFocus(1))
   Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
   While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=dCierreAct)
       do case
       Case cta_tarj->codint==2 .or. cta_tarj->codint==10
          if cta_tarj->moneda<>"D"
             aAdd(alin,"Pagos            "+dtoc(cta_tarj->fecmov)+" "+str(Cta_Tarj->(Haber-Debe),10,2))
          endif
       EndCase
       Cta_Tarj->(dbSkip())
   EndDo
   if sell <> 0
      aAdd(alin,"Sellados                  "+str(sell,10,2))
   endif
   if exce <> 0
      aAdd(alin,"Exceso                    "+str(exce,10,2))
   endif
   if gast <> 0
      aAdd(alin,"Gastos                    "+str(gast,10,2))
   endif
   if inte <> 0
      aAdd(alin,"Interes                   "+str(inte,10,2))
   endif
   if desc <> 0
      aAdd(alin,"Descuentos                "+str(desc,10,2))
   endif
   if ajus <> 0
      aAdd(alin,"Ajustes                   "+str(ajus,10,2))
   endif
   aAdd(alin,"Saldo resumen    "+dtoc(FVNue)+" "+str(SNue,10,2))
   dano:= liquida->ano
   dmes:= liquida->mes
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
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
   aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
   xAjuste:= 0
   xUltPago:= dCierreAnt
   xSaldo:=liquida->sald_act
   xDescuAcu:= 0
   xInteres:= 0
   xIntCob:= 0
   xCobroGast:= 0
   xOtrosGastos:= 0
   dPagosAcu:= 0
   dTasa:= param->Tasa_Tar/30
   Cta_Tarj->(ordSetFocus(1))
   Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
   While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=Date())
       if cta_tarj->moneda<>"D"
          do case
          Case cta_tarj->codint==2 .or. cta_tarj->codint==10
             if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
                xdias:= Cta_Tarj->fecmov-xUltPago
                xInteres+= Round(xSaldo*(dTasa*xdias),2)
                xSaldo+=Round(xSaldo*(dTasa*xDias),2)
                xUltPago:= Cta_Tarj->FecMov
             else
                xdias:= 0
             endif
             aAdd(alin,"Pagos            "+dtoc(cta_tarj->fecmov)+" "+str(Cta_Tarj->(Haber-Debe),10,2))
             dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
             xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
             if Cta_Tarj->codint==10
                xCobroGast+= Round(Cta_Tarj->(Haber-Debe),2)
             endif
          case Cta_Tarj->CodInt==6 // int cobrados
             xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
          case Cta_Tarj->CodInt==8 // otros gastos
             xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
             xSaldo+= Round(Cta_Tarj->(Debe-Haber),2) //revisar 3/1/95
          case Cta_Tarj->CodInt==12 // descuentos
             xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
             xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
          case Cta_Tarj->CodInt==13 // ajuste
             xAjuste+= Round(Cta_tarj->(Debe-Haber),2)
             xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
          EndCase
       endif
       Cta_Tarj->(dbSkip())
   EndDo
   xDias:= 0
   if Round(xSaldo,2)>0 .and. date()>dVencAnt
      xdias:= Date()-xUltPago
      xInteres+= Round(xSaldo*(dTasa*xdias),2)
   endif
   dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
   if xInteres <> 0
      aAdd(alin,"Interes punitorio         "+str(xInteres,10,2))
   endif
   if xOtrosGastos <> 0
      aAdd(alin,"Otros gastos              "+str(xOtrosGastos,10,2))
   endif
   if xDescuAcu <> 0
      aAdd(alin,"Descuentos                "+str(xDescuAcu,10,2))
   endif
   if xAjuste <> 0
      aAdd(alin,"Ajuste                    "+str(xAjuste,10,2))
   endif
   aAdd(alin,"Saldo al dia     "+dtoc(date())+" "+str(dSaldoAlDia,10,2))
   aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
   dano:= liquida->ano
   dmes:= liquida->mes
   dmes++
   if dmes>12
      dmes:= 1
      dano++
   endif
   cup_item->(dbSetFilter({|| moneda<>"D"}))
   Cup_Item->(cmpReturn(Str(liquida->titular)+Str(dano,4)+Str(dmes,2),,3,.t.))
   if Cup_Item->titular==liquida->titular
      aAdd(alin,"*** PROYECCION DE COMPRAS ***")
      Cup_Item->(ordSetFocus(3))
      tcontCup:= ttotImp:= 0
      while Cup_Item->(!Eof() .and. titular==liquida->titular)
          xMes:= Cup_Item->mes
          xAno:= Cup_Item->Ano
          aAdd(alin,PadR(CMonth(aToD({01,xMes,xAno})),10)+' '+Str(xAno,4))
          contCup:= totImp:= 0
          while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==xMes .and. ano==xAno)
              cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
              contCup++
              totImp+= cupones->ImpCuota
              cup_Item->(dbSkip())
          endDo
          aLin[len(aLin)]+= '   $'+Str(totImp,10,2)
          tcontCup+=contcup
          ttotImp+=totImp
      endDo
      aAdd(alin,"Totales:          $"+Str(ttotImp,10,2))
      Cup_Item->(ordSetFocus(1))
   endif
   cup_item->(dbClearFil())

   //aca empieza dolar

   if sendolar
      aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
      aAdd(alin,"Saldo anterior   "+dtoc(FVAnt)+" "+str(DSAnt,10,2))
      if Cup_Item->(cmpReturn(Str(liquida->titular)+Str(liquida->ano)+Str(liquida->mes),,3,.f.))
         aAdd(alin,"COMPRAS U$S")
         Cup_Item->(ordSetFocus(3))
         while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==liquida->mes .and. ano==liquida->ano)
             cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
             if cupones->moneda=="D"
                aAdd(alin,{chr(27)+"!"+chr(1),comercio->(cmpReturn(cupones->comercio,{|| left(nombre,20) },1,.f.))+" "+StrTran(Str(cup_Item->cuota)+'/'+Str(cupones->cuotas),' ','0')+' '+dtoc(cupones->fecmov)+' '+str(cupones->impCuota)+if(Val(Right(AllTrim(Cupones->NTarj),2))>1,' Adic.'+Right(AllTrim(Cupones->NTarj),2),''),chr(27)+"!"+chr(2)})
             endif
             cup_Item->(dbSkip())
         endDo
         Cup_Item->(ordSetFocus(1))
      endif
      dano:= liquida->ano
      dmes:= liquida->mes
      cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      cierres->(dbSkip(-1))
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
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=dCierreAct)
          do case
          Case cta_tarj->codint==2 .or. cta_tarj->codint==10
             if cta_tarj->moneda=="D"
                aAdd(alin,"Pagos            "+dtoc(cta_tarj->fecmov)+" "+str(Cta_Tarj->(Haber-Debe),10,2))
             endif
          EndCase
          Cta_Tarj->(dbSkip())
      EndDo
      if dsell <> 0
         aAdd(alin,"Sellados                  "+str(dsell,10,2))
      endif
      if dexce <> 0
         aAdd(alin,"Exceso                    "+str(dexce,10,2))
      endif
      if dgast <> 0
         aAdd(alin,"Gastos                    "+str(dgast,10,2))
      endif
      if dinte <> 0
         aAdd(alin,"Interes                   "+str(dinte,10,2))
      endif
      if ddesc <> 0
         aAdd(alin,"Descuentos                "+str(ddesc,10,2))
      endif
      if dajus <> 0
         aAdd(alin,"Ajustes                   "+str(dajus,10,2))
      endif
      aAdd(alin,"Saldo resumen    "+dtoc(FVNue)+" "+str(dSNue,10,2))
      dano:= liquida->ano
      dmes:= liquida->mes
      cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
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
      aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
      xAjuste:= 0
      xUltPago:= dCierreAnt
      xSaldo:=liquida->dsald_act
      xDescuAcu:= 0
      xInteres:= 0
      xIntCob:= 0
      xCobroGast:= 0
      xOtrosGastos:= 0
      dPagosAcu:= 0
      dTasa:= param->Tasa_Tar/30
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=Date())
          if cta_tarj->moneda=="D"
             do case
             Case cta_tarj->codint==2 .or. cta_tarj->codint==10
                if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
                   xdias:= Cta_Tarj->fecmov-xUltPago
                   xInteres+= Round(xSaldo*(dTasa*xdias),2)
                   xSaldo+=Round(xSaldo*(dTasa*xDias),2)
                   xUltPago:= Cta_Tarj->FecMov
                else
                   xdias:= 0
                endif
                aAdd(alin,"Pagos            "+dtoc(cta_tarj->fecmov)+" "+str(Cta_Tarj->(Haber-Debe),10,2))
                dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
                xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
                if Cta_Tarj->codint==10
                   xCobroGast+= Round(Cta_Tarj->(Haber-Debe),2)
                endif
             case Cta_Tarj->CodInt==6 // int cobrados
                xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
             case Cta_Tarj->CodInt==8 // otros gastos
                xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                xSaldo+= Round(Cta_Tarj->(Debe-Haber),2) //revisar 3/1/95
             case Cta_Tarj->CodInt==12 // descuentos
                xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
             case Cta_Tarj->CodInt==13 // ajuste
                xAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
             EndCase
          endif
          Cta_Tarj->(dbSkip())
      EndDo
      xDias:= 0
      if Round(xSaldo,2)>0 .and. date()>dVencAnt
         xdias:= Date()-xUltPago
         xInteres+= Round(xSaldo*(dTasa*xdias),2)
      endif
      dSaldoAlDia:= Round(liquida->dsald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
      if xInteres <> 0
         aAdd(alin,"Interes punitorio         "+str(xInteres,10,2))
      endif
      if xOtrosGastos <> 0
         aAdd(alin,"Otros gastos              "+str(xOtrosGastos,10,2))
      endif
      if xDescuAcu <> 0
         aAdd(alin,"Descuentos                "+str(xDescuAcu,10,2))
      endif
      if xAjuste <> 0
         aAdd(alin,"Ajuste                    "+str(xAjuste,10,2))
      endif
      aAdd(alin,"Saldo al dia     "+dtoc(date())+" "+str(dSaldoAlDia,10,2))
      aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
      dano:= liquida->ano
      dmes:= liquida->mes
      dmes++
      if dmes>12
         dmes:= 1
         dano++
      endif
      cup_item->(dbSetFilter({|| moneda=="D"}))
      Cup_Item->(cmpReturn(Str(liquida->titular)+Str(dano,4)+Str(dmes,2),,3,.t.))
      if Cup_Item->titular==liquida->titular
         aAdd(alin,"*** PROYECCION DE COMPRAS ***")
         Cup_Item->(ordSetFocus(3))
         tcontCup:= ttotImp:= 0
         while Cup_Item->(!Eof() .and. titular==liquida->titular)
             xMes:= Cup_Item->mes
             xAno:= Cup_Item->Ano
             aAdd(alin,PadR(CMonth(aToD({01,xMes,xAno})),10)+' '+Str(xAno,4))
             contCup:= totImp:= 0
             while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==xMes .and. ano==xAno)
                 cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
                 contCup++
                 totImp+= cupones->ImpCuota
                 cup_Item->(dbSkip())
             endDo
             aLin[len(aLin)]+= ' U$D'+Str(totImp,10,2)
             tcontCup+=contcup
             ttotImp+=totImp
         endDo
         aAdd(alin,"Totales:        U$D"+Str(ttotImp,10,2))
         Cup_Item->(ordSetFocus(1))
      endif
      cup_item->(dbClearFil())
   endif
   tpuntos:= 0
   if date()<=FinPuntos
      puntos->(dbSetOrder(1))
      if puntos->(dbSeek(str(xdni,8),.f.))
         while puntos->(!Eof() .and. dni==xdni)
            if puntos->codint<>9
               tpuntos+= puntos->puntos
            endif
            puntos->(dbSkip())
            work()
         enddo
      endif
      aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
      aAdd(alin,"PUNTAJE ACUMULADO: "+Str(tpuntos,10,2))
      aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
   endif
endif
Return alin

function DatosCred(cod,cre,xdni)
local alin:= {},i,tp,ts,dp,up,punitaux,saldocuot,vc,cimp
mae_Cred->(dbSetOrder(3))
mae_cred->(dbSeek(cod+str(cre,10),.f.))
aAdd(alin,{chr(27)+"!0","FACIL S.A.   "+dtoc(date()),chr(27)+"!"+chr(2)})
aAdd(alin,"Av.Olmos 20 - Subsuelo (G.de las Am‚ricas)")
aAdd(alin,"Te. 351-5551330 - 5000 Cba. Rep. Arg.")
aAdd(alin,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
aAdd(alin,"CREDITO PERSONAL FACIL S.A.")
aAdd(alin,{chr(27)+"!0","CREDITO: "+allTrim(cod)+"/"+allTrim(str(cre,10)),chr(27)+"!"+chr(2)})
aAdd(alin,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre },1,.f.)))
aAdd(alin,mae_cli->domicilio)
aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
aAdd(alin,"Fecha de liquidaci¢n "+dtoc(mae_Cred->fecalta))
aAdd(alin,"Monto de cuota       "+str(mae_Cred->impcuota,10,2))
aAdd(alin,"Cantidad de cuotas   "+str(mae_Cred->cuotas,10,0))
aAdd(alin,"Total                "+str(mae_Cred->(cuotas*impcuota),10,2))
aAdd(alin,"Gastos               "+str(mae_Cred->(gastos),10,2))
aAdd(alin,"ÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÂÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄ")
aAdd(alin,"C.³ Vencim.³ Ultimo ³Dias³Interes³ Saldo  ")
aAdd(alin,"  ³ de Cta.³  Pago  ³Atr.³ Punit.³de Cuota")
aAdd(alin,"ÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÅÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄ")
mae_oper->(cmpreturn(cod,,1,.f.))
tp:= 0
ts:= 0
cimp:= 0
For I:= 1 To Mae_Cred->cuotas
   punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
   saldoCuot:= SaldoCuota(I)
   dp:= DiasPunit(I)
   up:= UltPago(I)
   vc:= VencimCuot(i)
   if empty(up) .and. fstday(vc) >= lstday(lstday(date())+1)+1
      cimp++
   else
      if i > mae_cred->(cuotas-cuotadeu)-3
         aAdd(alin,Str(i,2)+"³"+dtoc(vc)+"³"+dtoc(up)+"³"+Str(dp,4)+"³"+Str(SaldoCuot*PunitAux,7,2)+"³"+Str((SaldoCuot*PunitAux)+SaldoCuot,8,2))
      endif
   endif
   tp+= round(SaldoCuot*PunitAux,2)
   ts+= round((SaldoCuot*PunitAux)+SaldoCuot,2)
EndFor
if cimp>0
   aAdd(alin,"Restan "+Str(cimp,3)+" cuotas por            ³"+Str(cimp*mae_cred->impcuota,8,2))
endif
aAdd(alin,"ÄÄÁÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÁÄÄÄÄÅÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄ")
aAdd(alin,"                  Saldo  "+"³"+Str(tp,7,2)+"³"+Str(ts,8,2))
aAdd(alin,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄ")
tpuntos:= 0
if date()<=FinPuntos
   puntos->(dbSetOrder(1))
   if puntos->(dbSeek(str(xdni,8),.f.))
      while puntos->(!Eof() .and. dni==xdni)
         if puntos->codint<>9
            tpuntos+= puntos->puntos
         endif
         puntos->(dbSkip())
         work()
      enddo
   endif
   aAdd(alin,"PUNTAJE ACUMULADO: "+Str(tpuntos,10,2))
   aAdd(alin,"ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ")
endif
return alin

**************************************************
Function cconsulta(xdni)
local scr:= saveScreen(),xopcion:= 0,alineas:= {},xlinea1:= 1,xtotreng:= 9,xlinea2:= 5
local xtitu:= 0,cre:= 0,cod:= "",getlist:= {}

if !verCredito(xDni,@Cre,@Cod)
   TError("Usted No Tiene Creditos Personales","Verifique Tarjeta de Cr‚dito","Consulte En Mostrador",Seg)
   Restore Screen From Scr
   Return
endif

if empty(cre)
   Restore Screen From Scr
   return
endif

if en_AJC(cod,cre)
   TError("Credito en Departamento Legales","Consulte en Mostrador","",Seg)
   Restore Screen From Scr
   return
endif

alineas:= datoscred(cod,cre,xdni)
if len(alineas) == 0
   TError("Cr‚dito Personal Sin Datos","Consulte en mostrador","",Seg)
   Restore Screen From Scr
   return
endif
if vlpt
   startprn(,1)
endif
For xreng:= 1 to len(alineas)
   if valtype(aLineas[xreng]) == "C"
      if vlpt
         ? alineas[xreng]
      else
         nCom_Send(nPuertoPrint,alineas[xreng]+chr(10))
      endif
   else
      if vlpt
         ? alineas[xreng,1]+alineas[xreng,2]+alineas[xreng,3]
      else
         nCom_Send(nPuertoPrint,alineas[xreng,1]+alineas[xreng,2]+alineas[xreng,3]+chr(10))
      endif
   endif
EndFor
if vlpt
   ?
   ?
   ?
   ?
   ? chr(12)
   ? chr(27)+"i"
   endprn()
else
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(10))
   nCom_Send(nPuertoPrint,chr(12)+chr(10))
   nCom_Send(nPuertoPrint,chr(27)+"i"+chr(10))
   FinalImpresion()
endif
Restore Screen From Scr
Return

Function verCredito(xDni,Cre,Cod)
local lcred,crta:= .f.,crta1,crta2,aStr:= {},cc:= {},scr:= saveScreen()
if xDni>0
   //ver creditos
   lcred:= ""
   crta:= .f.
   crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.,,btarj))
   // me fijo por garante
   crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.,,btarj))
   if crta1 .or. crta2
      //existen credito personales
      aAdd(aStr,PadR(mae_cli->(str(codigo)+'Ä'+left(nombre,30)+' >> CREDITOS <<'),75))
      if crta1
         mae_Cred->(cmpReturn(xDni,,1,.f.,,btarj))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
            if mae_cred->(eval(btarj))
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  if empty(caj_cred->cancela)
                     aAdd(aStr,PadR("Leg.S->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               else
                  if mae_cred->cuotAdeu>0
                     aAdd(aStr,PadR("Sol. ->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta2
         mae_Cred->(cmpReturn(xDni,,2,.f.,,btarj))
         mae_cred->(ordSetFocus(2))
         While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
            if mae_cred->(eval(btarj))
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  if empty(caj_cred->cancela)
                     aAdd(aStr,PadR("Leg.G->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               else
                  if mae_cred->cuotAdeu>0
                     aAdd(aStr,PadR("Gar. ->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta
         nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
         Say("CREDITOS .....",5,7)
         if len(aStr)>2
            op:= nChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr,,1,,,2,,Seg)
         else
            op:= 2
         endif
         if op>1
            Cod:= cc[op-1,1]
            Cre:= cc[op-1,2]
         endif
      endif
   endif
endif
restore Screen From Scr
Return crta

Function VencimCuot(x)
//local rta:= incmonth(fstday(Mae_Cred->fecvto)+9,x-1) //siempre se saca sobre el dia 10
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if vtocred->(cmpreturn(date(),,2,.f.))
   if rta==vtocred->vtocred
      rta:= vtocred->nuevto
   endif
endif
Return rta

/*
***************************
****************
Function VencimCuot(x)
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if rta==ctod('10/06/95') .and. date()==ctod('12/06/95')
   rta:=ctod('13/06/95')
endif
if rta==ctod('10/08/95') .and. date()==ctod('11/08/95')
   rta:=ctod('12/08/95')
endif
if rta==ctod('10/09/95') .and. date()==ctod('11/09/95')
   rta:=ctod('12/09/95')
endif
if rta==ctod('10/12/95') .and. date()==ctod('11/12/95')
   rta:=ctod('12/12/95')
endif
if rta==ctod('10/03/96') .and. date()==ctod('11/03/96')
   rta:=ctod('12/03/96')
endif
if rta==ctod('10/06/96') .and. date()==ctod('11/06/96')
   rta:=ctod('12/06/96')
endif
if rta==ctod('10/11/96') .and. date()==ctod('11/11/96')
   rta:=ctod('12/11/96')
endif
Return rta
*/

****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

*****************
Function en_AJC(cod,cre)
Return CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))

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
      if cta_cte->recibo==r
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
Function DiasPunit(x)
// nota esta forma de calcular los dias de atrazo es una politica de la empresa
local fecUlt,fecven
_codop:= mae_oper->CODOP
if CuotaAdeu(x) .and. VencimCuot(x)<date()
   fecult:=UltPago(x)
   fecven:= VencimCuot(x)
   if fecult<fecven
      fecult:= fstDay(fecven)
      if fecult==fstDay(date()) .or. alltrim(_codop)$'^J^K^' .or. mae_oper->diavenc2==17
         fecult:= fecult+mae_oper->diavenc2 // el dia 7 del mes en curso
      endif
      Return Date()-fecult+1
   else
      Return Date()-fecult
   endif
else
   Return 0
endif

******************
Function UltPago(x)
local fecult:=ctod('')
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if fecult<cta_cte->fecmov
      fecult:= cta_Cte->fecmov
   endif
   cta_cte->(dbSkip())
EndDo
Return fecult

****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

Function en_AJT(titu,fec,xtarj)
local rta:= .f.
ifnil(@fec,date())
CAJ_Tarj->(ordSetFocus(1))
CAJ_Tarj->(cmpReturn(titu+1,,1,.t.))
CAJ_Tarj->(dbSkip(-1))
if CAJ_Tarj->titular==titu
   ifnil(@xTarj,caj_tarj->ntarj)
   rta:= .t.
   if !empty(caj_Tarj->cancela)
      rta:= .f.
      if caj_tarj->ntarj==xTarj
         rta:=.t.
      endif
   endif
else
   //mando al eof()
   caj_tarj->(dbGoto(lastrec()+1))
endif
Return rta

Function TError(Tex1,Tex2,Tex3,Seconds)
Local scr:= saveScreen(8,19,13,61),Text1:=Iif(Tex1==Nil,"",Tex1),Text2:=Iif(Tex2==Nil,"",Tex2),Text3:=Iif(Tex3==Nil,"",Tex3)
ifnil(@Seconds,3)
cajas(8,19,12,60)
xSay(PadC(Text1,39),09,20,15,1)
xSay(PadC(Text2,39),10,20,15,1)
xSay(PadC(Text3,39),11,20,15,1)
nInkey(Seconds)
restScreen(8,19,13,61,scr)
Return

Function ProtScr()
Local I1,I2,J,ok
Cls
While .t.
   Cls
   While .t.
      I1:= val(Right(AllTrim(str(Random())),2))
      If I1 >=0 .and. I1 <= 25
         exit
      endif
   enddo
   While .t.
      I2:= val(Right(AllTrim(str(Random())),2))
      If I2 >=0 .and. I2 <= 25
         exit
      endif
   enddo
   For J:= 0 To MaxCol()
      @ I1,J Say " Facil S.A." Color "W+/N"
      @ I2,MaxCol()-J Say "Facil S.A. " Color "W+/N"
      @ MaxRow()/2,27 Say "[ PRESIONE LA TECLA ROJA ]" Color "W+*/N"
      ok:= nInkey(.1)
      if ok==K_ENTER
         Return
      endif
   EndFor
EndDo
Return



//Function ProtScr()
//Local I,J,ok
//Cls
//While .t.
//   For I:= 0 To MaxCol()
//      For J:= 0 To MaxRow()
//         @ J,I Say "*" Color "W+/N"
//         @ MaxRow()-J,MaxCol()-I Say " " Color "W+/N"
//         @ MaxRow()/2,27 Say "[ PRESIONE LA TECLA ROJA ]" Color "W+*/N"
//         ok:= nInkey()
//         if ok==K_ENTER
//            Return
//         endif
//      EndFor
//   EndFor
//EndDo
//Return
