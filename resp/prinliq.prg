#include "print.ch"
#include "inkey.ch"
#define ctx color ngetcolor(6)

Function Print_Liq(xdni,dCierreAnt,dCierreAct,dVencAct,aj,impres,dVencProx,dCierreProx,incluyeCF,paraAbo,xcopi,dVencAnt)
Local reng:= {},ci,I,reng2:= {},rn,xPagos:= 0,reng3:= {}
Local dmes:= liquida->mes,dano:= liquida->ano
local btarj:= {|| !PROPIO$NOPROPIO}
local tp,ts,dp,up,punitaux,saldocuot,vc,cimp
local xok
local xcartarenov:= .f.
local aCredRenov:= {}
local cfp:= 0
local cfd:= 0
local xultpago:= nil
local lPDF:= .f.
 
ifnil(@aj,.f.)
ifnil(@impres,.f.)
ifnil(@incluyeCF,.f.)
ifnil(@paraAbo,.f.)
ifnil(@xcopi,1)

if valtype(impres)=="C"
   if impres$"PM"
      lPDF:= impres=="M"
      impres:= .t.
   else
      impres:= .f.
   endif
endif

no:= 1

promo:= memoread("promo.txt")
robs:= {}

for i:= 1 to mlcount(promo,25)
   aAdd(robs,memoline(promo,25,i))
endfor
//agregar las cartas que ha adquirido...
/*
aAdd(robs,"")
aAdd(robs,"Naipes obtenidos.")
aAdd(robs,"los valores entre  paren-")
aAdd(robs,"tesis corresponden  a  la")
aAdd(robs,"cantidad  que  obtuvo  de")
aAdd(robs,"ese mismo naipe.         ")
aNaipes:= getnaipeDNI(liquida->titular)
xcj:= 0
proxmazo:= "B"
for i:= 1 to len(aNaipes)
    if aNaipes[i,1]>=proxmazo
       do case
       case aNaipes[i,1]=="B"
          aAdd(robs,"Basto:")
	  proxmazo:= "C"
       case aNaipes[i,1]=="C"
          aAdd(robs,"Copa:")
	  proxmazo:= "E"
       case aNaipes[i,1]=="E"
          aAdd(robs,"Espada:")
	  proxmazo:= "J"
       case aNaipes[i,1]=="J"
          //los guardo para el final
	  xcj+= aNaipes[i,3]
	  proxmazo:= "O"
       case aNaipes[i,1]=="O"
          aAdd(robs,"Oro:")
	  proxmazo:= "Z"
       endcase       
   endif  
   rpos:= len(robs)
   rstr:= ""
   if aNaipes[i,3]>1
      rstr:= alltrim(str(aNaipes[i,2]))+"("+alltrim(str(aNaipes[i,3]))+")"
   else      
      rstr:= alltrim(str(aNaipes[i,2]))
   endif
   if i<len(aNaipes)
      if aNaipes[i+1,1]>=proxmazo
         rstr+= "."
      else
         rstr+= ","
      endif	 
   else
      rstr+= "."
   endif
   if len(robs[rpos])+len(rstr)<=25
      robs[rpos]+= rstr         
   else      
      aAdd(robs,rstr)
   endif
endfor
if xcj>0
   aAdd(robs,"Comodin: "+alltrim(str(xcj,2)))
endif
*/

dmes++
if dmes>12
   dmes:= 1
   dano++
endif

xpagos2:= 0
xgastosv:= 0
xgastores:= 0
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Liquida->Titular,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Liquida->Titular .and. fecmov<=dCierreAct)
   if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
      aAdd(Reng2,{cta_Tarj->fecmov,Cta_tarj->(Haber-Debe)})
      xpagos2+= Cta_tarj->(Haber-Debe)
      if Cta_tarj->(Haber-Debe) > 0
         xultpago:= cta_tarj->fecmov
      endif
   endif
   if alltrim(Cta_tarj->userid)=="RES" .and. cta_tarj->codint==8
      xgastores+= cta_tarj->(debe-haber)
   endif
   if alltrim(Cta_tarj->userid)=="SGV" .and. cta_tarj->codint==8
      xgastosv+= cta_tarj->(debe-haber)
   endif
   Cta_Tarj->(dbSkip())
EndDo

// aca va la impresion de las liquidaciones
if lPDF
   StartPrn(.f.,1)
else
   StartPrn(impres,1)
endif
if !paraabo
   /*
   if plaser=="xerox3420"
      setduplex(1)
   endif      
   */
endif   
if !aj
   if incluyeCF
      Cup_Item->(cmpReturn(Str(liquida->titular)+Str(dano,4)+Str(dmes,2),,3,.t.))
      if Cup_Item->titular==liquida->titular
         Cup_Item->(ordSetFocus(3))
         tcontCup:= ttotImp:= tTotDolar:= 0
         while Cup_Item->(!Eof() .and. titular==liquida->titular)
             xMes:= Cup_Item->mes
             xAno:= Cup_Item->Ano
             contCup:= totImp:= totDolar:= 0
             while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==xMes .and. ano==xAno)
                 cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
		 
		 if cupones->fecalt<=liquida->feccierre
                    if cupones->MONEDA=="D"
                       totDolar+= cupones->ImpCuota
                    else
                       totImp+= cupones->ImpCuota
                    endif
		 endif    
                 cup_Item->(dbSkip())
             endDo
             ttotImp+=totImp
             ttotDolar+=totDolar
         endDo
         cfp+= ttotImp
         cfd+= ttotDolar
         Cup_Item->(ordSetFocus(1))
      endif
      totimp:= 0
      totdolar:= 0
      ttotimp:= 0
      ttotdolar:= 0
   endif
   if paraabo .or. lPDF
      ? nExpande(EMPRESA)
      ? PadR(Direcc,45),nExpande('LIQUIDACION N§ '+Liquida->nroLiq)
      ? nComprime("Te."+Telef+" Email:"+mEmail)
   else      
      ?
      ?
      ?
      ? space(45),nExpande('LIQUIDACION N§ '+Liquida->nroLiq)
   endif      
   ?
   ? nNegrita('     RESUMEN DE CTA FACIL CARD '+dtoc(liquida->feccierre)+"          USUARIO N§ "+tarjetas->ntarj)
   ?
   ? nNegrita('     Se¤ores:  '+mae_Cli->(cmpReturn(liquida->titular,{|| nombre},1,.f.)))
   if !impres .and. !paraAbo
      param->(nrlock())
      ncarta:= param->numcarta+1
      param->numcarta:= ncarta
      param->(dbunlock())
      param->(dbcommit())
      liquida->(nrlock())
      liquida->cartanum:= ncarta
      liquida->(dbunlock())
      liquida->(dbcommit())
   endif
   if tarjetas->endomi
      ? nNegrita('     Domicilio:'+mae_cli->domicilio)
      ? nNegrita('               Barrio '+Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip})))
      ? nNegrita('               '+Str(mae_cli->CodPost,4)+"-"+mae_cli->Localidad)
      if !impres .and. !paraAbo
         AddCarta(ncarta,mae_cli->codigo,"RESUTARJ","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"ATENCION A CLIENTES","RESUMEN DE TARJETA")
      endif
   else
      ? nNegrita('     Domicilio:'+tarjetas->domicilio)
      ? nNegrita('               Barrio '+Barrios->(CmpReturn(tarjetas->Barrio,{||Descrip})))
      ? nNegrita('               '+Str(tarjetas->CodPost,4)+"-"+tarjetas->Localidad)
      if !impres .and. !paraAbo
         AddCarta(ncarta,mae_cli->codigo,"RESUTARJ","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"ATENCION A CLIENTES","RESUMEN DE TARJETA")
      endif
   endif
   if !impres .and. !paraAbo
      ? nNegrita('        N§ Carta:'+AllTrim(Str(ncarta)))
   else
      if liquida->cartanum>0
         ? nNegrita('        N§ Carta:'+AllTrim(Str(liquida->cartanum)))
      endif	 
   endif
   /*
   if Liquida->FecCierre>=ctod("21/11/2007")
      dpm:= 1
   else
      dpm:= 2
   endif
   */
   dpm:= 100/liquida->pagomin
   ? 'ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ'
   ? 'CIERRE ANTERIOR:',nExpande(dtoc(dcierreant)),'VENCIMIENTO ANTERIOR:',nExpande(dtoc(dVencAnt))," LIMITES"
   ? '  CIERRE ACTUAL:',nExpande(dtoc(Liquida->FecCierre)),'  VENCIMIENTO ACTUAL:',nExpande(dtoc(Liquida->FecVenc)),'CREDITO:',alltrim(str(tarjetas->LimCre))
   ? ' PROXIMO CIERRE:',nExpande(dtoc(dCierreProx))    ,'    PROX.VENCIMIENTO:',nExpande(dtoc(dVencProx)),' COMPRA:',alltrim(str(liquida->LimCom))
   ? 'SALDO ACTUAL $:',nNegrita(Str(liquida->Sald_Act+cfp,10,2)),'   PAGO MINIMO $:',nNegrita(Str(max(liquida->Sald_Act+cfp,0)/dpm,10,2))
   //'       EXCESO DE COMPRA:',Liquida->Exceso
   setlpi(12)
   SetCourier(.t.,15)
   ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
   ? ' FECHA Y DETALLE DE TRANSACCION                  ³    COMPRA³COMPROBANTE        ³     PESOS³'
    //1234567890123456789012345678901234567890123456789 1234567890123456789 1234567890 1234567890 1234567890123456789012345
    //123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890
    //         1         2         3         4         5         6         7         8         9         0         1         2
   ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
   PrintReng(,"Saldo Anterior","",liquida->sald_ant,liquida->dsald_ant,,.t.)
   PrintReng(xultpago,"SU PAGO","",-liquida->Pagos ,-liquida->dPagos,,.t.)
   if liquida->descuentos<>0 .or. liquida->ddescuento<>0
      PrintReng(,"DESCUENTOS","",-liquida->Descuentos ,-liquida->dDescuento,,.t.)
   endif
   if round(liquida->sald_ant-liquida->Pagos-liquida->descuentos,2) <> 0 .or. round(liquida->dsald_ant-liquida->dPagos-liquida->ddescuento,2) <> 0
      PrintReng(,"Saldo pendiente","",liquida->sald_ant-liquida->Pagos-liquida->descuentos ,liquida->dsald_ant-liquida->dPagos-liquida->ddescuento,,.t.)
   endif
   if Cup_Item->(cmpReturn(Str(liquida->titular)+Str(liquida->ano)+Str(liquida->mes),,3,.f.))
      Cup_Item->(ordSetFocus(3))
      while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==liquida->mes .and. ano==liquida->ano)
        cupones->(cmpReturn(cup_item->nroCupon,,2,.f.))
        aAdd(Reng,{cupones->fecmov,cup_item->nroCupon,cupones->ntarj,cupones->comercio,cup_item->cuota,cupones->cuotas,cupones->impcuota,cupones->dni,cupones->plan})
        cup_Item->(dbSkip())
      endDo
      Cup_Item->(ordSetFocus(1))
   endif
   if debitos->( cmpReturn( dtos(atod({01,liquida->mes,liquida->ano}))+Str(liquida->titular),,1,.t. ) )
      While debitos->(!Eof() .and. fecha==atod({01,liquida->mes,liquida->ano}) .and. titular==liquida->titular)
         aAdd(Reng3,{debitos->fechacarga,debitos->codigo,debitos->importe})
         debitos->(dbSkip())
      EndDo
   endif
else
   ? space(30),nExpande('LIQUIDACION FINAL PASE EXTRAJUDICIAL')
   ?
   ?
   ?
   ? nNegrita('     RESUMEN DE CTA FACIL CARD '+dtoc(myDate())+"          USUARIO N§ "+tarjetas->ntarj)
   ?
   ? nNegrita('     Se¤ores: '+mae_Cli->(cmpReturn(xdni,{|| nombre},1,.f.)))
   ?
   ? nNegrita('     Domicilio:'+mae_cli->domicilio)
   ?
   SetCourier(.t.,12)
   ? 'ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ'
   ? 'FECHA DE CIERRE:',myDate()
   SetCourier(.t.,15)
   ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
   ? ' FECHA    CUPON  AD DETALLE              CUOTA  IMPORTE      FECHA    CUPON  AD DETALLE              CUOTA  IMPORTE'
   ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
   xCompras2:= 0
   if Cup_Item->(cmpReturn(Str(xdni,8),,3,.f.))
      Cup_Item->(ordSetFocus(3))
      while Cup_Item->(!Eof() .and. titular==liquida->titular)
        if allTrim(cup_item->nroliq)==allTrim("TJ"+DToC(myDate()))
           cupones->(cmpReturn(cup_item->nroCupon,,2,.f.))
           aAdd(Reng,{cupones->fecmov,cup_item->nroCupon,cupones->ntarj,cupones->comercio,cup_item->cuota,cupones->cuotas,cupones->impcuota,cupones->dni,cupones->plan})
           xCompras2+= cupones->impcuota
        endif
        cup_Item->(dbSkip())
      endDo
      Cup_Item->(ordSetFocus(1))
   endif
   //busco la ultima liquidacion
   liquida->(dbSetOrder(2))
   liquida->(dbSeek(str(caj_tarj->titular+1,8),.t.))
   liquida->(dbSkip(-1))
   if liquida->titular!=caj_tarj->titular
      liquida->(dbGoto(lastrec()+1))
   endif
   liquida->(dbSetOrder(1))
endif
/*
xpagos2:= 0
xgastosv:= 0
xgastores:= 0
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Liquida->Titular,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Liquida->Titular .and. fecmov<=dCierreAct)
   if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
      aAdd(Reng2,{cta_Tarj->fecmov,Cta_tarj->(Haber-Debe)})
      xpagos2+= Cta_tarj->(Haber-Debe)
   endif
   if alltrim(Cta_tarj->userid)=="RES" .and. cta_tarj->codint==8
      xgastores+= cta_tarj->(debe-haber)
   endif
   if alltrim(Cta_tarj->userid)=="SGV" .and. cta_tarj->codint==8
      xgastosv+= cta_tarj->(debe-haber)
   endif
   Cta_Tarj->(dbSkip())
EndDo
*/
sen:= .f.
Reng:= aSort(Reng,,,{|x,y| x[8] < y[8] })
if len(Reng)>0
   taux:= 0
   For I:= 1 to Len(Reng)
       if tAux<>Reng[i,8]
          if !empty(taux)
             PrintReng(,"Total de Consumos de "+xnombre,"",stp,std,,.t.)
          endif
          taux:= Reng[i,8]
          xnombre:= mae_cli->(cmpreturn(taux,{|| nombre},1,.f.,.t.))
          PrintLinea()
          PrintReng(,"Consumos de "+xnombre,"",0,0,,.t.)
          PrintBlank()
          stp:= 0
          std:= 0
       endif
       //asumo que son pesos
       //if liquida->compds3>0 .and. Reng[i,9]=="J  " .and. Reng[I,5] == Reng[I,6]
       //   //plan con descuento
       //   PrintReng(Reng[I,1],comercio->(cmpReturn(Reng[I,4],{|| nombre},1,.f.)),Str(Reng[I,2],7)+" Cta:*"+StrTran(Str(Reng[I,5],2)+'/'+Str(Reng[I,6],2),' ','0'),Reng[I,7],0)
       //else
          PrintReng(Reng[I,1],comercio->(cmpReturn(Reng[I,4],{|| nombre},1,.f.)),Str(Reng[I,2],7)+" Cta: "+StrTran(Str(Reng[I,5],2)+'/'+Str(Reng[I,6],2),' ','0'),Reng[I,7],0,,,Reng[I,6]*Reng[I,7])
       //endif
       stp+= Reng[I,7]
   EndFor
   PrintReng(,"Total de Consumos de "+xnombre,"",stp,std,,.t.)
endif
if liquida->compds3>0
   PrintReng(,"Pagando en termino este resumen obtiene","",0,0,,.t.)
   PrintReng(,"un descuento de $"+alltrim(str(liquida->compds3,10,2)),"",0,0,,.t.)
endif
if len(Reng3)>0
   PrintLinea()
   PrintReng(,"Debitos Automaticos","",0,0,,.t.)
   PrintBlank()
   stdeb:= 0
   For I:= 1 to Len(Reng3)
      PrintReng(Reng3[I,1],servicio->(cmpReturn(Reng3[I,2],{|| descrip },1,.f.)),"",Reng3[I,3],0,,,Reng3[i,3])
      stdeb+= Reng3[I,3]
   EndFor
   PrintReng(,"Total de Debitos Automaticos","",stdeb,0,,.t.)
endif
PrintLinea()
// PROYECCION
if !aj
   Cup_Item->(cmpReturn(Str(liquida->titular)+Str(dano,4)+Str(dmes,2),,3,.t.))
   if Cup_Item->titular==liquida->titular
      if incluyeCF
         PrintLinea()
         PrintReng(,"CUOTAS VENCIDAS POR APLICAR CLAUSULA NUMERO DECIMOTERCERA","",0,0,,.t.)
         PrintBlank()
         Cup_Item->(ordSetFocus(3))
         tcontCup:= ttotImp:= tTotDolar:= 0
         while Cup_Item->(!Eof() .and. titular==liquida->titular)
             xMes:= Cup_Item->mes
             xAno:= Cup_Item->Ano
             contCup:= totImp:= totDolar:= 0

             while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==xMes .and. ano==xAno)
                 cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
		 
		 if cupones->fecalt<=liquida->feccierre

                    if cupones->MONEDA=="D"
                       tp:= 0
                       td:= cupones->ImpCuota
                    else
                       tp:= cupones->ImpCuota
                       td:= 0
                    endif

                    PrintReng(cupones->fecmov,comercio->(cmpReturn(cupones->comercio,{|| nombre},1,.f.)),Str(cup_item->nroCupon,7)+" Cta: "+StrTran(Str(cup_item->cuota,2)+'/'+Str(cupones->cuotas,2),' ','0'),tp,td)

                    contCup++
                    if cupones->MONEDA=="D"
                       totDolar+= cupones->ImpCuota
                    else
                       totImp+= cupones->ImpCuota
                    endif
		 endif    
                 cup_Item->(dbSkip())
             endDo
             tcontCup+=contcup
             ttotImp+=totImp
             ttotDolar+=totDolar
         endDo
         Cup_Item->(ordSetFocus(1))
         if cfp<>0 .or. cfd<>0
            PrintReng(,"Total Compras Vencidas por Clausula Decimotercera","",cfp,cfd,,.t.)
         endif
         PrintReng(,"IMPUESTO DE SELLOS"      ,"",liquida->Sellados,liquida->dSellados,.f.)
         PrintReng(,"GASTOS"                  ,"",liquida->Gastos-(xgastores+xgastosv),liquida->dGastos,.f.)
         PrintReng(,"GASTOS DE ADMINISTRACION","",xgastores,0,.f.)
         PrintReng(,"SEGURO DE VIDA"          ,"",xgastoSV,0,.f.)
         PrintReng(,"INTERESES FINANCIEROS Y PUNITORIOS IVA INCLUIDO" ,"",liquida->(Intereses+InteresCob),liquida->(dIntereses+dInteresCo),.f.)
         if liquida->Exceso<>0
            PrintReng(,"EXCESO DE COMPRAS"       ,"",liquida->Exceso,0,.f.)
	 endif
         PrintReng(,"SALDO AL "+dtoc(Liquida->FecVenc),"",liquida->Sald_Act+cfp,liquida->dSald_Act+cfd,.f.,.t.)
         PrintLinea()
      else
         PrintReng(,"IMPUESTO DE SELLOS"      ,"",liquida->Sellados,liquida->dSellados,.f.)
         PrintReng(,"GASTOS"                  ,"",liquida->Gastos-(xgastores+xgastosv),liquida->dGastos,.f.)
         PrintReng(,"GASTOS DE ADMINISTRACION","",xgastores,0,.f.)
         PrintReng(,"SEGURO DE VIDA"          ,"",xgastoSV,0,.f.)
         PrintReng(,"INTERESES FINANCIEROS Y PUNITORIOS IVA INCLUIDO"               ,"",liquida->(Intereses+InteresCob),liquida->(dIntereses+dInteresCo),.f.)
         if liquida->Exceso<>0
            PrintReng(,"EXCESO DE COMPRAS"       ,"",liquida->Exceso,0,.f.)
	 endif
         PrintReng(,"SALDO AL "+dtoc(Liquida->FecVenc),"",liquida->Sald_Act+cfp,liquida->dSald_Act+cfd,.f.,.t.)
         PrintLinea()
         PrintReng(,"PROYECCION DE COMPRAS","",0,0,.f.,.t.)
         PrintBlank()
         Cup_Item->(ordSetFocus(3))
         tcontCup:= ttotImp:= tTotDolar:= 0
         while Cup_Item->(!Eof() .and. titular==liquida->titular)
             xMes:= Cup_Item->mes
             xAno:= Cup_Item->Ano
             contCup:= totImp:= totDolar:= 0

             while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==xMes .and. ano==xAno)
                 cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
        	 if cupones->fecalt<=liquida->feccierre
                    contCup++
                    if cupones->MONEDA=="D"
                       totDolar+= cupones->ImpCuota
                    else
                       totImp+= cupones->ImpCuota
                    endif
		 endif    
                 cup_Item->(dbSkip())
             endDo
             PrintReng(,PadR(TMes(aToD({01,xMes,xAno})),10)+' '+Str(xAno,4)+": $"+Str(totImp,10,2)+" U$S"+Str(totDolar,10,2),"",0,0,.f.)
             tcontCup+=contcup
             ttotImp+=totImp
             ttotDolar+=totDolar
         endDo
         PrintReng(,"Total Proyeccion $"+Str(ttotImp,10,2)+" U$S"+Str(ttotDolar,10,2),"",0,0,.f.,.t.)
         Cup_Item->(ordSetFocus(1))
      endif
   else
      PrintReng(,"IMPUESTO DE SELLOS"      ,"",liquida->Sellados,liquida->dSellados,.f.)
      PrintReng(,"GASTOS"                  ,"",liquida->Gastos-(xgastores+xgastosv),liquida->dGastos,.f.)
      PrintReng(,"GASTOS DE ADMINISTRACION","",xgastores,0,.f.)
      PrintReng(,"SEGURO DE VIDA"          ,"",xgastoSV,0,.f.)
      PrintReng(,"INTERESES"               ,"",liquida->(Intereses+InteresCob),liquida->(dIntereses+dInteresCo),.f.)
      if liquida->Exceso<>0
         PrintReng(,"EXCESO DE COMPRAS"       ,"",liquida->Exceso,0,.f.)
      endif	
      PrintReng(,"SALDO AL "+dtoc(Liquida->FecVenc),"",liquida->Sald_Act+cfp,liquida->dSald_Act+cfd,.f.,.t.)
   endif
   //puntaje acumulado
   tpuntos:= 0
   if myDate()<FinPuntos
      puntos->(dbSetOrder(1))
      if puntos->(dbSeek(str(liquida->titular,8),.f.))
         while puntos->(!Eof() .and. dni==liquida->titular)
            if puntos->codint<>9
               tpuntos+= puntos->puntos
            endif
            puntos->(dbSkip())
            work()
         enddo
      endif
      PrintLinea()
      PrintReng(,"Puntaje acumulado: "+Str(tPuntos,10,2),"",0,0,,.t.)
   endif
   if !paraAbo
      // informar si tiene creditos.
      mae_cred->(dbSetOrder(1))
      mae_cred->(dbSeek(liquida->titular,.f.))
      while mae_cred->(!Eof() .and. codsolic==liquida->titular)
         if mae_Cred->propio$"S "
            xversaldo:= 0
            tDias := 0
            tPunit:= 0
            tSaldo:= 0
            aDatos:= {}
            aStr:= {}
            aColor:= {}
            aMSG:= {}
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_Cred->cancela)
                  if str(caj_cred->abogado,1)$"045"
                     PrintLinea()
                     PrintReng(,"CREDITO: "+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))+" EN DEPARTAMENTO LEGALES.","",0,0)
                  else
                     PrintLinea()
                     PrintReng(,"CREDITO: "+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))+" EN ABOGADO.","",0,0)
                  endif
               endif
            else
               if mae_cred->cuotadeu>0
                  PrintLinea()
                  PrintReng(,"CREDITO: "+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred)),"",0,0,.f.)
                  xversaldo:= 0 //1
                  mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
                  pvto:= ctod("")
                  upag:= ctod("")
                  pcuo:= 0
                  ucuo:= 0
                  tp:= 0
                  ts:= 0
                  cimp:= 0
                  For I:= 1 To Mae_Cred->cuotas
                     saldoCuot:= SaldoCuota(I)
                     up:= UltPago(I)
                     vc:= VencimCuot(i)
                                      //el dia primero del mes subsiguiente
                     if fstday(vc) <= lstday(myDate())+1
                        if i > mae_cred->(cuotas-cuotadeu)
                           if empty(pvto)
                              pvto:= vc
                           endif
                           if empty(upag)
                              upag:= up
                           endif
                           if empty(pcuo)
                              pcuo:= i
                           endif
                           ucuo:= i
                           ts+= round(SaldoCuot,2)
                        endif
                     endif
                  EndFor
                  //antes se ponia ts como saldo de cuotas
                  //ahora sale el importe de cada cuota
                  if ucuo>0
                     if ucuo<>pcuo
                        PrintReng(,"Cuotas "+Str(pcuo,2)+" a "+Str(ucuo,2)+" Vto:"+dtoc(pvto)+" Valor Cta.:"+Str(mae_cred->impcuota,8,2),"",0,0,.f.)
                     else
                        PrintReng(,"Cuota "+Str(pcuo,2)+" Vto:"+dtoc(pvto)+" Valor Cta.:"+Str(mae_cred->impcuota,8,2),"",0,0,.f.)
                     endif
                  endif
               endif
            endif
            if xversaldo==1
               PrintReng(,"ÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄ","",0,0,.f.)
               PrintReng(,"C.³Vto Cta.³Ult.Pago³  Saldo ","",0,0,.f.)
               PrintReng(,"ÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄ","",0,0,.f.)
               mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
               tp:= 0
               ts:= 0
               cimp:= 0
               For I:= 1 To Mae_Cred->cuotas
                  saldoCuot:= SaldoCuota(I)
                  dp:= DiasPunit(I)
                  up:= UltPago(I)
                  vc:= VencimCuot(i)
                  if empty(up) .and. fstday(vc) >= lstday(lstday(myDate())+1)+1
                     cimp++
                  else
                     if i > mae_cred->(cuotas-cuotadeu)
                        PrintReng(,Str(i,2)+"³"+dtoc(vc)+"³"+dtoc(up)+"³"+Str(SaldoCuot,8,2),"",0,0,.f.)
                     endif
                  endif
                  ts+= round(SaldoCuot,2)
               EndFor
               if cimp>0
                  PrintReng(,"Mas "+Str(cimp,2)+" ctas."+Str(mae_cred->impcuota,8,2)+"³"+Str(mae_cred->impcuota*cimp,8,2),"",0,0,.f.)
               endif
               PrintReng(,"               Saldo³"+Str(ts,8,2)+"  *** No se incluyen punitorios ni gastos ***","",0,0,.f.)
            endif
            // fin de ver si mando carta de renov
         endif
         mae_cred->(dbSkip())
      enddo
      //garante
      mae_cred->(dbSetOrder(2))
      mae_cred->(dbSeek(liquida->titular,.f.))
      while mae_cred->(!Eof() .and. codgara==liquida->titular)
         if mae_Cred->propio$"S "
            xversaldo:= 0
            tDias := 0
            tPunit:= 0
            tSaldo:= 0
            aDatos:= {}
            aStr:= {}
            aColor:= {}
            aMSG:= {}
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_Cred->cancela)
                  if str(caj_cred->abogado,1)$"045"
                     PrintLinea()
                     PrintReng(,"GARANTE CREDITO: "+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))+" EN DEPARTAMENTO LEGALES.","",0,0)
                  else
                     PrintLinea()
                     PrintReng(,"GARANTE CREDITO: "+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))+" EN ABOGADO.","",0,0)
                  endif
               endif
            else
               if mae_cred->cuotadeu>0
                  PrintLinea()
                  PrintReng(,"GARANTE CREDITO: "+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred)),"",0,0,.f.)
                  xversaldo:= 0 //1
                  mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
                  pvto:= ctod("")
                  upag:= ctod("")
                  pcuo:= 0
                  ucuo:= 0
                  tp:= 0
                  ts:= 0
                  cimp:= 0
                  For I:= 1 To Mae_Cred->cuotas
                     saldoCuot:= SaldoCuota(I)
                     up:= UltPago(I)
                     vc:= VencimCuot(i)
                                      //el dia primero del mes subsiguiente
                     if fstday(vc) <= lstday(myDate())+1
                        if i > mae_cred->(cuotas-cuotadeu)
                           if empty(pvto)
                              pvto:= vc
                           endif
                           if empty(upag)
                              upag:= up
                           endif
                           if empty(pcuo)
                              pcuo:= i
                           endif
                           ucuo:= i
                           ts+= round(SaldoCuot,2)
                        endif
                     endif
                  EndFor
                  if ucuo>0
                     if ucuo<>pcuo
                        PrintReng(,"Cuotas "+Str(pcuo,2)+" a "+Str(ucuo,2)+" Vto:"+dtoc(pvto)+" Valor Cta.:"+Str(mae_cred->impcuota,8,2),"",0,0,.f.)
                     else
                        PrintReng(,"Cuota "+Str(pcuo,2)+" Vto:"+dtoc(pvto)+" Valor Cta.:"+Str(mae_cred->impcuota,8,2),"",0,0,.f.)
                     endif
                  endif
               endif
            endif
            if xversaldo==1
               PrintReng(,"ÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄ","",0,0,.f.)
               PrintReng(,"C.³Vto Cta.³Ult.Pago³  Saldo ","",0,0,.f.)
               PrintReng(,"ÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄ","",0,0,.f.)
               mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
               tp:= 0
               ts:= 0
               cimp:= 0
               For I:= 1 To Mae_Cred->cuotas
                  saldoCuot:= SaldoCuota(I)
                  dp:= DiasPunit(I)
                  up:= UltPago(I)
                  vc:= VencimCuot(i)
                  if empty(up) .and. fstday(vc) >= lstday(lstday(myDate())+1)+1
                     cimp++
                  else
                     if i > mae_cred->(cuotas-cuotadeu)
                        PrintReng(,Str(i,2)+"³"+dtoc(vc)+"³"+dtoc(up)+"³"+Str(SaldoCuot,8,2),"",0,0,.f.)
                     endif
                  endif
                  ts+= round(SaldoCuot,2)
               EndFor
               if cimp>0
                  PrintReng(,"Mas "+Str(cimp,2)+" ctas."+Str(mae_cred->impcuota,8,2)+"³"+Str(mae_cred->impcuota*cimp,8,2),"",0,0,.f.)
               endif
               PrintReng(,"               Saldo³"+Str(ts,8,2)+"  *** No se incluyen punitorios ni gastos ***","",0,0,.f.)
            endif
            // fin de ver si mando carta de renov
         endif
         mae_cred->(dbSkip())
      enddo
      // fin de informar creditos
   endif
   //agregar aca lo de los equipos
   eqxdni->(dbsetorder(3))
   if eqxdni->(dbseek(Liquida->nroLiq,.f.))
      PrintLinea()
      sss:= "Equipos obtenidos: "
      while eqxdni->(!eof() .and. resumen==Liquida->nroLiq)
         equipos->(dbseek(eqxdni->equipo_id,.f.))
	 do case 
	 case eqxdni->posicion==1
	    sx:= "1ero "+alltrim(equipos->equipo)+", "
	 case eqxdni->posicion==2
	    sx:= "2do "+alltrim(equipos->equipo)+", "
	 case eqxdni->posicion==3
	    sx:= "3ro "+alltrim(equipos->equipo)+", "
	 case eqxdni->posicion==4
	    sx:= "4to "+alltrim(equipos->equipo)+", "
	 endcase
	 if len(sss)+len(sx)<=49
	    sss+= sx
	 else
            PrintReng(,sss,"",0,0,.f.)
	    sss:= sx
	 endif
         eqxdni->(dbskip())
      enddo
      sss:= left(sss,len(sss)-2)+"."
      PrintReng(,sss,"",0,0,.f.)
   endif
   
   While Prow()<98 //(ObtUltLin()-20)
      PrintBlank()
   EndDo
   PrintCierre()
endif
? nNegrita('IMPORTANTE: la presente liquidaci¢n no es valida como comprobante de pago, la falta de pago lo hara incurrir en mora,')
? nNegrita('            ingresando sus datos al servicio informativo SEVEN S.R.L..-  ')
?
? nNegrita('Ley 25065: Plazo para cuestionar este resumen 30 d¡as desde su recepci¢n.-')
? nNegrita('Tasa de Interes sobre los Saldos Financiados '+alltrim(str(liquida->tasaint/1.21,10,2))+'% TIFM. aplicados desde la fecha de vencimiento hasta el proximo ven-')
? nNegrita('cimiento o efectivo pago.-')
? nNegrita('Tasa de Interes Punitorio sobre los Saldos en Mora '+alltrim(str((liquida->tasaint/1.21)/2,10,2))+'% TIPM. aplicados desde la fecha de vencimiento hasta efectivo')
? nNegrita('pago, por los saldos que superen el minimo estipulado.-')
setlpi()
SetCourier(.f.,10)
Eject()
if !paraabo
   /*
   if plaser=="xerox3420"
      PrnPlantilla()
   endif          
   */
   xgestion:= 0
   segvida->(dbsetorder(2))
   if !segvida->(dbseek(tarjetas->titular,.f.))
      segvida->(dbsetorder(1))   
      segvida->(dbgobottom())
      xgestion:= segvida->id+1
      segvida->(ndbappend())
      segvida->dni:= tarjetas->titular
      segvida->titular:= tarjetas->titular
      segvida->id:= xgestion
      segvida->fecha:= mydate()
      segvida->(dbunlock())
      segvida->(dbcommit())
      ?
      ?
      ?
      ?
      ?
      ? nNegrita('                                                              CORDOBA, '+strfec)
      ?
      ? nNegrita('          Estimado Cliente de Tarjeta Facil Card.             Nro de Gestion:'+str(xgestion,8,0))
      ?
      ? nNegrita('          Se¤or/a: '+mae_Cli->nombre+"   USUARIO N§ "+tarjetas->ntarj)
      ?
      ?   
      PrnPlantilla('seguro.txt')
   endif
endif   
if lPDF
   EndPrn(xcopi,.f.,,,,"/datos/pdfs/"+alltrim(str(liquida->titular))+left(dtos(Liquida->FecCierre),6)+".pcl",.f.)
else
   EndPrn(xcopi,.f.,,,,pLaser,.f.)
endif
Return nil

Procedure PrintReng(fec,deta,comp,tp,td,salto,resalta,tc)
local obs:= ""
if salto==nil
   salto:= .t.
endif
if resalta==nil
   resalta:= .f.
endif
if tc==nil
   tc:= 0
endif
if no <= len(robs)
   obs:= robs[no]
endif
no++
?
if resalta
   setNegrita(.t.)
endif
if fec<>nil
   ?? padr(dtoc(fec)+" "+deta,49)+"³"
else
   ?? padr(deta,49)+"³"
endif
if tc<>0
   ?? str(tc,10,2)
else
   ?? space(10)
endif
?? "³"
?? padr(comp,19)+"³"
if tp<>0
   ?? str(tp,10,2)
else
   ?? space(10)
endif
/*
?? "³"
if td<>0
   ?? str(td,10,2)
else
   ?? space(10)
endif
*/
?? "³"
if !resalta
   setNegrita(.t.)
endif
?? obs
setNegrita(.f.)
if salto
   PrintBlank()
endif
return

Procedure PrintLinea()
local obs:= ""
if no <= len(robs)
   obs:= robs[no]
endif
no++
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄ´"
setNegrita(.t.)
?? obs
setNegrita(.f.)
return

Procedure PrintCierre()
local obs:= ""
if no <= len(robs)
   obs:= robs[no]
endif
no++
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÙ"
setNegrita(.t.)
?? obs
setNegrita(.f.)
return

Procedure PrintBlank()
local obs:= ""
if no <= len(robs)
   obs:= robs[no]
endif
no++
? "                                                 ³          ³                   ³          ³"
setNegrita(.t.)
?? obs
setNegrita(.f.)
return


