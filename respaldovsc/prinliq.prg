#include "print.ch"
#include "inkey.ch"
#define ctx color ngetcolor(6)

Function Print_Liq(xdni,dCierreAnt,dCierreAct,dVencAct,aj,impres,dVencProx,dCierreProx,incluyeCF,paraAbo,xcopi,dVencAnt,especial,sinliq)
Local reng:= {},ci,I,reng2:= {},rn,xPagos:= 0,reng3:= {}
local btarj:= {|| !PROPIO$NOPROPIO}
local tp,ts,dp,up,punitaux,saldocuot,vc,cimp
local xok
local xcartarenov:= .f.
local aCredRenov:= {}
local cfp:= 0
local cfd:= 0
local xultpago:= nil
local lPDF:= .f.
Local dmes:= 0,dano:= 0
Local xtitular:= 0
local lfeccierre:= ctod("")
local lnroliq:= ""
local lcartanum:= 0
local lpagomin:= 0
local lfecvenc:= ctod("")
local llimcom:= 0
local lSald_Act:= 0
local ldSald_Act:= 0
local ltasaint:= 0
local lsald_ant   := 0
local ldsald_ant  := 0
local lPagos      := 0
local ldPagos     := 0
local ldescuentos := 0
local lddescuento := 0
local lcompds3	:= 0
local lSellados	:= 0
local ldSellados:= 0
local lgastos	:= 0
local ldgastos	:= 0
local lIntF  	:= 0
local lIntFD 	:= 0 
local lIntP  	:= 0
local lIntPD 	:= 0 
local lExceso	:= 0

if sinliq==nil
    dmes:= liquida->mes
    dano:= liquida->ano
    lmes:= liquida->mes
    lano:= liquida->ano
    xtitular:= liquida->titular
    ltitular:= liquida->titular
    lfeccierre:= liquida->feccierre
    lnroliq:= liquida->nroliq
    lcartanum:= liquida->cartanum
    lpagomin:= liquida->pagomin
    lfecvenc:= liquida->fecvenc
    llimcom:= liquida->limcom
    lSald_Act:= liquida->Sald_Act
    ldSald_Act:= liquida->DSald_Act
    ltasaint:= liquida->tasaint
    lsald_ant   := liquida->sald_ant  
    ldsald_ant  := liquida->dsald_ant
    lPagos      := liquida->Pagos
    ldPagos     := liquida->dPagos
    ldescuentos := liquida->descuentos
    lddescuento := liquida->ddescuento
    lcompds3	:= liquida->compds3
    lSellados	:= liquida->sellados
    ldSellados	:= liquida->dsellados
    lGastos	:= liquida->gastos
    ldGastos	:= liquida->dgastos
    lIntF  	:= liquida->IntF
    lIntFD 	:= liquida->IntFD 
    lIntP  	:= liquida->IntP
    lIntPD 	:= liquida->IntPD 
    lExceso	:= liquida->Exceso
else
    dmes:= sinliq[1]
    dano:= sinliq[2]
    lmes:= sinliq[1]
    lano:= sinliq[2]
    xtitular:= sinliq[3]
    ltitular:= sinliq[3]
    lfeccierre:= sinliq[4]
    lnroliq:= sinliq[5]
    lcartanum:= 0
    lpagomin:= sinliq[6]
    lfecvenc:= sinliq[7]
    llimcom:= sinliq[8]
    ltasaint:= sinliq[9]
    lsald_act:= 0
    ldsald_act:= 0
    lsald_ant   := 0
    ldsald_ant  := 0
    lPagos      := 0
    ldPagos     := 0
    ldescuentos := 0
    lddescuento := 0
    lcompds3	:= 0
    lSellados	:= 0
    ldSellados	:= 0
    lgastos	:= 0
    ldgastos	:= 0
    lIntF  	:= 0
    lIntFD 	:= 0 
    lIntP  	:= 0
    lIntPD 	:= 0 
    lExceso	:= 0
endif

ifnil(@especial,.f.) 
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

dmes++
if dmes>12
   dmes:= 1
   dano++
endif

xIFCOB:= 0
xIPCOB:= 0

xdIFCOB:= 0
xdIPCOB:= 0


xpagos2:= 0
xgastosv:= 0
xgastores:= 0
xajusello:= 0
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(xTitular,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==xTitular .and. fecmov<=dCierreAct)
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
    if alltrim(Cta_tarj->userid)=="AJUSELLO" .and. cta_tarj->codint==13
        xajusello+= cta_tarj->(debe-haber)
    endif
    //aca sumar el codint==6 punitorios cobrados
    if alltrim(Cta_tarj->userid)=="FINAN" .and. cta_tarj->codint==6
	if cta_tarj->moneda=="D"
    	    xdIFCOB+= cta_tarj->(debe-haber)
	else
    	    xIFCOB+= cta_tarj->(debe-haber)
	endif
    endif
    if alltrim(Cta_tarj->userid)=="PUNI" .and. cta_tarj->codint==6
	if cta_tarj->moneda=="D"
    	    xdIPCOB+= cta_tarj->(debe-haber)
	else
    	    xIPCOB+= cta_tarj->(debe-haber)
	endif
    endif

    Cta_Tarj->(dbSkip())
EndDo

if lPDF
    StartPrn(.f.,1)
else
    StartPrn(impres,1)
endif
if !aj
    if incluyeCF
        Cup_Item->(cmpReturn(Str(xtitular,8)+Str(dano,4)+Str(dmes,2),,3,.t.))
        if Cup_Item->titular==xtitular
            Cup_Item->(ordSetFocus(3))
    	    tcontCup:= ttotImp:= tTotDolar:= 0
            while Cup_Item->(!Eof() .and. titular==xtitular)
        	xMes:= Cup_Item->mes
                xAno:= Cup_Item->Ano
                contCup:= totImp:= totDolar:= 0
                while Cup_Item->(!Eof() .and. titular==xtitular .and. mes==xMes .and. ano==xAno)
            	    cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
		    if cupones->fecalt<=lfeccierre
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
    endif //fin de incluir cuotas futuras
    if paraabo .or. lPDF
	? nExpande(EMPRESA)
        ? PadR(Direcc,45),nExpande('LIQUIDACION N§ '+lnroLiq)
        ? nComprime("Te."+Telef+" Email:"+mEmail)
    else
        ?
        ?
        ?
        ? space(45),nExpande('LIQUIDACION N§ '+lnroLiq)
    endif
    ?
    ? nNegrita('     RESUMEN DE CTA FACIL CARD '+dtoc(lfeccierre)+"          USUARIO N§ "+tarjetas->ntarj)
    ?
    ? nNegrita('     Se¤ores:  '+mae_Cli->(cmpReturn(ltitular,{|| nombre},1,.f.)))
    if !impres .and. !paraAbo
	if sinliq==nil
    	    param->(nrlock())
    	    ncarta:= param->numcarta+1
    	    param->numcarta:= ncarta
    	    param->(dbunlock())
    	    param->(dbcommit())
    	    liquida->(nrlock())
    	    liquida->cartanum:= ncarta
    	    liquida->(dbunlock())
    	    liquida->(dbcommit())
	else
	    ncarta:= 0
	endif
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
        if lcartanum>0
            ? nNegrita('        N§ Carta:'+AllTrim(Str(lcartanum)))
        endif
    endif
    dpm:= 100/lpagomin
    ? 'ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ'
    ? 'CIERRE ANTERIOR:',nExpande(dtoc(dcierreant)),'VENCIMIENTO ANTERIOR:',nExpande(dtoc(dVencAnt))," LIMITES"
    ? '  CIERRE ACTUAL:',nExpande(dtoc(lfeccierre)),'  VENCIMIENTO ACTUAL:',nExpande(dtoc(lFecVenc)),'CREDITO:',alltrim(str(tarjetas->LimCre))
    ? ' PROXIMO CIERRE:',nExpande(dtoc(dCierreProx))    ,'    PROX.VENCIMIENTO:',nExpande(dtoc(dVencProx)),' COMPRA:',alltrim(str(lLimCom))
    ? 'SALDO ACTUAL $:',nNegrita(Str(lSald_Act+cfp,10,2)),'   PAGO MINIMO $:',nNegrita(Str(max(lSald_Act+cfp,0)/dpm,10,2))

    crn:= cierres->(recno())
    cierres->(cmpreturn(lfeccierre,,2,.f.))

    ? 'INTERESES FINANCIEROS ACTUAL: T.E.M. %'+alltrim(str(ltasaint/1.21,10,2))
    if cierres->tna<>0
	?? ' T.N.A. %'+alltrim(str(cierres->tna))
	_CFT:= cierres->tna*1.222
    else
	?? ' T.N.A. %'+alltrim(str(round(ltasaint/1.21,2)*12,10,2))
	_CFT:= round(ltasaint/1.21,2)*12*1.222
    endif
    ?? ' C.F.T. %'+alltrim(str(_CFT,12,2))

    ? 'INTERESES PUNITORIOS ACTUAL:  T.E.M. %'+alltrim(str((ltasaint/1.21)/2,10,2))
    if cierres->tna<>0
	?? ' T.N.A. %'+alltrim(str(cierres->tna/2))
    else
	?? ' T.N.A. %'+alltrim(str(round(ltasaint/1.21,2)*6,10,2))
    endif

    cierres->(dbgoto(crn))
    setlpi(12)
    SetCourier(.t.,15)
    ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
    ? ' FECHA Y DETALLE DE TRANSACCION                  ³    COMPRA³COMPROBANTE        ³     PESOS³'
     //1234567890123456789012345678901234567890123456789 1234567890123456789 1234567890 1234567890 1234567890123456789012345
     //123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890
     //         1         2         3         4         5         6         7         8         9         0         1         2
    ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
    PrintReng(,"Saldo Anterior","",lsald_ant,ldsald_ant,,.t.)
    PrintReng(xultpago,"SU PAGO","",-lPagos ,-ldPagos,,.t.)
    if ldescuentos<>0 .or. lddescuento<>0
    	PrintReng(,"REINTEGRO SEGURO DE VIDA","",neto(-lDescuentos),neto(-ldDescuento),,.t.)
    	PrintReng(,"IVA"                     ,"",iva(-lDescuentos),iva(-ldDescuento),,.t.)
    endif
    if round(lsald_ant-lPagos-ldescuentos,2) <> 0 .or. round(ldsald_ant-ldPagos-lddescuento,2) <> 0
        PrintReng(,"Saldo pendiente","",lsald_ant-lPagos-ldescuentos ,ldsald_ant-ldPagos-lddescuento,,.t.)
    endif
    if Cup_Item->(cmpReturn(Str(ltitular,8)+Str(lano,4)+Str(lmes,2),,3,.f.))
        Cup_Item->(ordSetFocus(3))
        while Cup_Item->(!Eof() .and. titular==ltitular .and. mes==lmes .and. ano==lano)
    	    cupones->(cmpReturn(cup_item->nroCupon,,2,.f.))
    	    aAdd(Reng,{cupones->fecmov,cup_item->nroCupon,cupones->ntarj,cupones->comercio,cup_item->cuota,cupones->cuotas,cupones->impcuota,cupones->dni,cupones->plan})
    	    cup_Item->(dbSkip())
        endDo
        Cup_Item->(ordSetFocus(1))
    endif
    if debitos->( cmpReturn( dtos(atod({01,lmes,lano}))+Str(ltitular,8),,1,.t. ) )
        While debitos->(!Eof() .and. fecha==atod({01,lmes,lano}) .and. titular==ltitular)
            aAdd(Reng3,{debitos->fechacarga,debitos->codigo,debitos->importe})
            debitos->(dbSkip())
        EndDo
    endif
else
    //es en extrajudicial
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
        while Cup_Item->(!Eof() .and. titular==ltitular)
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
        PrintReng(Reng[I,1],comercio->(cmpReturn(Reng[I,4],{|| nombre},1,.f.)),Str(Reng[I,2],7)+" Cta: "+StrTran(Str(Reng[I,5],2)+'/'+Str(Reng[I,6],2),' ','0'),Reng[I,7],0,,,Reng[I,6]*Reng[I,7])
        stp+= Reng[I,7]
    EndFor
    PrintReng(,"Total de Consumos de "+xnombre,"",stp,std,,.t.)
endif
if lcompds3>0
    PrintReng(,"Pagando en termino este resumen obtiene","",0,0,,.t.)
    PrintReng(,"un descuento de $"+alltrim(str(lcompds3,10,2)),"",0,0,,.t.)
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
    // va la proyeccion si es cartera activa
    Cup_Item->(cmpReturn(Str(ltitular,8)+Str(dano,4)+Str(dmes,2),,3,.t.))
    if Cup_Item->titular==ltitular
        if incluyeCF
            PrintLinea()
            PrintReng(,"CUOTAS VENCIDAS POR APLICAR CLAUSULA NUMERO DECIMOTERCERA","",0,0,,.t.)
            PrintBlank()
            Cup_Item->(ordSetFocus(3))
            tcontCup:= ttotImp:= tTotDolar:= 0
            while Cup_Item->(!Eof() .and. titular==ltitular)
                xMes:= Cup_Item->mes
                xAno:= Cup_Item->Ano
                contCup:= totImp:= totDolar:= 0

                while Cup_Item->(!Eof() .and. titular==ltitular .and. mes==xMes .and. ano==xAno)
                    cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
		 
		    if cupones->fecalt<=lfeccierre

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
            PrintReng(,"IMPUESTO DE SELLOS"      ,"",lSellados,ldSellados,.f.)
	    if xajusello<>0
        	PrintReng(,"AJUSTE DE SELLADOS"      ,"",xajusello,0,.f.)
	    endif
            if round(lGastos-(xgastores+xgastosv)+ldGastos,2)<>0
        	PrintReng(,"GASTOS POR GESTION DE MORA","",neto(lGastos-(xgastores+xgastosv)),neto(ldGastos),.f.)
        	PrintReng(,"IVA"                       ,"",iva(lGastos-(xgastores+xgastosv)),iva(ldGastos),.f.)
	    endif
            if round(xgastores,2)<>0
        	PrintReng(,"GASTOS MANTENIMIENTO DE CUENTA","",neto(xgastores),0,.f.)
        	PrintReng(,"IVA"                     ,"",iva(xgastores),0,.f.)
	    endif
	    if round(xgastoSV,2)<>0
        	PrintReng(,"CARGO POR PRIMA POR SEGURO DE VIDA SALDO DEUDOR"          ,"",neto(xgastoSV),0,.f.)
        	PrintReng(,"IVA"                                                      ,"",iva(xgastoSV),0,.f.)
	    endif
	    if round(lIntF+xIFCob+lIntFD+xdIFCOB,2)<>0
        	PrintReng(,"INTERESES FINANCIEROS" ,"",neto(lIntF+xIFCob),neto(lIntFD+xdIFCOB),.f.)
        	PrintReng(,"IVA" ,"",iva(lIntF+xIFCob),iva(lIntFD+xdIFCOB),.f.)
	    endif
    	    if round(lIntP+xIPCob+lIntPD+xdIPCOB,2)<>0
        	PrintReng(,"INTERESES PUNITORIOS" ,"",neto(lIntP+xIPCob),neto(lIntPD+xdIPCOB),.f.)
        	PrintReng(,"IVA" ,"",iva(lIntP+xIPCob),iva(lIntPD+xdIPCOB),.f.)
	    endif
            if lExceso<>0
        	PrintReng(,"COMISION POR EXCESO DE LIMITE DE COMPRAS"       ,"",neto(lExceso),0,.f.)
        	PrintReng(,"IVA"                                            ,"",iva(lExceso),0,.f.)
	    endif
            PrintReng(,"SALDO AL "+dtoc(lFecVenc),"",lSald_Act+cfp,ldSald_Act+cfd,.f.,.t.)
            PrintLinea()
	    aproyecred:= {}
	    creditoespecial(especial,lfeccierre)

        else //fin de incluir clausula 13
            PrintReng(,"IMPUESTO DE SELLOS"      ,"",lSellados,ldSellados,.f.)
	    if xajusello<>0
        	PrintReng(,"AJUSTE DE SELLADOS"      ,"",xajusello,0,.f.)
	    endif
            if round(lGastos-(xgastores+xgastosv)+ldGastos,2)<>0
        	PrintReng(,"GASTOS POR GESTION DE MORA","",neto(lGastos-(xgastores+xgastosv)),neto(ldGastos),.f.)
        	PrintReng(,"IVA"                       ,"",iva(lGastos-(xgastores+xgastosv)),iva(ldGastos),.f.)
	    endif
            if round(xgastores,2)<>0
        	PrintReng(,"GASTOS MANTENIMIENTO DE CUENTA","",neto(xgastores),0,.f.)
        	PrintReng(,"IVA"                     ,"",iva(xgastores),0,.f.)
	    endif
	    if xgastoSV<>0
        	PrintReng(,"CARGO POR PRIMA POR SEGURO DE VIDA SALDO DEUDOR"          ,"",neto(xgastoSV),0,.f.)
        	PrintReng(,"IVA"                                                      ,"",iva(xgastoSV),0,.f.)
	    endif
	    if round(lIntF+xIFCob+lIntFD+xdIFCOB,2)<>0
        	PrintReng(,"INTERESES FINANCIEROS" ,"",neto(lIntF+xIFCob),neto(lIntFD+xdIFCOB),.f.)
        	PrintReng(,"IVA" ,"",iva(lIntF+xIFCob),iva(lIntFD+xdIFCOB),.f.)
	    endif
    	    if round(lIntP+xIPCob+lIntPD+xdIPCOB,2)<>0
        	PrintReng(,"INTERESES PUNITORIOS" ,"",neto(lIntP+xIPCob),neto(lIntPD+xdIPCOB),.f.)
        	PrintReng(,"IVA" ,"",iva(lIntP+xIPCob),iva(lIntPD+xdIPCOB),.f.)
	    endif
            if lExceso<>0
        	PrintReng(,"COMISION POR EXCESO DE LIMITE DE COMPRAS"       ,"",neto(lExceso),0,.f.)
        	PrintReng(,"IVA"                                            ,"",iva(lExceso),0,.f.)
	    endif
            PrintReng(,"SALDO AL "+dtoc(LFecVenc),"",lSald_Act+cfp,ldSald_Act+cfd,.f.,.t.)
            PrintLinea()
	    //ACA AGREGAR EL CREDITO

	    aproyecred:= {}
	    creditoespecial(especial,lfeccierre)

            PrintReng(,"PROYECCION DE VENCIMIENTOS","",0,0,.f.,.t.)
            PrintBlank()

            Cup_Item->(ordSetFocus(3))
            tcontCup:= ttotImp:= tTotDolar:= 0
            while Cup_Item->(!Eof() .and. titular==ltitular)
                xMes:= Cup_Item->mes
                xAno:= Cup_Item->Ano
                contCup:= totImp:= totDolar:= 0
		
		vp:= ascan(aproyecred,{|x| x[1]==aToD({01,xMes,xAno})})
		if vp>0
		    totimp:= aproyecred[vp,2]
		    aproyecred[vp,2]:= 0
		endif

                while Cup_Item->(!Eof() .and. titular==ltitular .and. mes==xMes .and. ano==xAno)
                    cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
        	    if cupones->fecalt<=lfeccierre
                	contCup++
                	if cupones->MONEDA=="D"
                    	    totDolar+= cupones->ImpCuota
                	else
                    	    totImp+= cupones->ImpCuota
                	endif
		    endif    
                    cup_Item->(dbSkip())
                endDo
		if totimp+totdolar<>0
            	    PrintReng(,PadR(TMes(aToD({01,xMes,xAno})),10)+' '+Str(xAno,4)+": $"+Str(totImp,10,2)+" U$S"+Str(totDolar,10,2),"",0,0,.f.)
		endif
                tcontCup+=contcup
                ttotImp+=totImp
                ttotDolar+=totDolar
            endDo
	    for vp:= 1 to len(aproyecred)
		if aproyecred[vp,2]<>0
		    ttotimp+= aproyecred[vp,2]
            	    PrintReng(,PadR(TMes(aproyecred[vp,1]),10)+' '+Str(year(aproyecred[vp,1]),4)+": $"+Str(aproyecred[vp,2],10,2)+" U$S"+Str(0,10,2),"",0,0,.f.)
		endif
	    endfor
            PrintReng(,"Total Proyeccion $"+Str(ttotImp,10,2)+" U$S"+Str(ttotDolar,10,2),"",0,0,.f.,.t.)
            Cup_Item->(ordSetFocus(1))
        endif
    else
	//sin compras futuras
        PrintReng(,"IMPUESTO DE SELLOS"      ,"",lSellados,ldSellados,.f.)
        if xajusello<>0
    	    PrintReng(,"AJUSTE DE SELLADOS"      ,"",xajusello,0,.f.)
        endif
        if round(lGastos-(xgastores+xgastosv)+ldGastos,2)<>0
    	    PrintReng(,"GASTOS POR GESTION DE MORA","",neto(lGastos-(xgastores+xgastosv)),neto(ldGastos),.f.)
    	    PrintReng(,"IVA"                       ,"",iva(lGastos-(xgastores+xgastosv)),iva(ldGastos),.f.)
	endif
        if round(xgastores,2)<>0
    	    PrintReng(,"GASTOS MANTENIMIENTO DE CUENTA","",neto(xgastores),0,.f.)
    	    PrintReng(,"IVA"                     ,"",iva(xgastores),0,.f.)
	endif
        if xgastoSV<>0
    	    PrintReng(,"CARGO POR PRIMA POR SEGURO DE VIDA SALDO DEUDOR"          ,"",neto(xgastoSV),0,.f.)
    	    PrintReng(,"IVA"                                                      ,"",iva(xgastoSV),0,.f.)
        endif
	if round(lIntF+xIFCob+lIntFD+xdIFCOB,2)<>0
    	    PrintReng(,"INTERESES FINANCIEROS" ,"",neto(lIntF+xIFCob),neto(lIntFD+xdIFCOB),.f.)
    	    PrintReng(,"IVA" ,"",iva(lIntF+xIFCob),iva(lIntFD+xdIFCOB),.f.)
	endif
    	if round(lIntP+xIPCob+lIntPD+xdIPCOB,2)<>0
    	    PrintReng(,"INTERESES PUNITORIOS" ,"",neto(lIntP+xIPCob),neto(lIntPD+xdIPCOB),.f.)
    	    PrintReng(,"IVA" ,"",iva(lIntP+xIPCob),iva(lIntPD+xdIPCOB),.f.)
	endif
        if lExceso<>0
            PrintReng(,"COMISION POR EXCESO DE LIMITE DE COMPRAS"    ,"",neto(lExceso),0,.f.)
            PrintReng(,"IVA"                                         ,"",iva(lExceso),0,.f.)
        endif	
        PrintReng(,"SALDO AL "+dtoc(LFecVenc),"",lSald_Act+cfp,ldSald_Act+cfd,.f.,.t.)
        PrintLinea()
	aproyecred:= {}
	creditoespecial(especial,lfeccierre)
	if len(aproyecred)>0
    	    PrintReng(,"PROYECCION DE VENCIMIENTOS","",0,0,.f.,.t.)
            PrintBlank()
	    ttotimp:= 0
	    ttotdolar:= 0
	    for vp:= 1 to len(aproyecred)
		if aproyecred[vp,2]<>0
		    ttotimp+= aproyecred[vp,2]
            	    PrintReng(,PadR(TMes(aproyecred[vp,1]),10)+' '+Str(year(aproyecred[vp,1]),4)+": $"+Str(aproyecred[vp,2],10,2)+" U$S"+Str(0,10,2),"",0,0,.f.)
		endif
	    endfor
            PrintReng(,"Total Proyeccion $"+Str(ttotImp,10,2)+" U$S"+Str(ttotDolar,10,2),"",0,0,.f.,.t.)
	endif
    endif
    //puntaje acumulado
    tpuntos:= 0
    if myDate()<FinPuntos
        puntos->(dbSetOrder(1))
        if puntos->(dbSeek(str(ltitular,8),.f.))
            while puntos->(!Eof() .and. dni==ltitular)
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
	if !especial
        mae_cred->(dbSetOrder(1))
        mae_cred->(dbSeek(ltitular,.f.))
        while mae_cred->(!Eof() .and. codsolic==ltitular)
            if mae_Cred->propio$"S " .and. mae_cred->fecalta<=lfeccierre
        	xversaldo:= 0
        	tDias := 0
        	tPunit:= 0
        	tSaldo:= 0
        	aDatos:= {}
        	aStr:= {}
        	aColor:= {}
        	aMSG:= {}
        	if en_ajc(mae_cred->codop,mae_cred->nrocred,lfeccierre)
            	    if empty(caj_Cred->cancela) .or. caj_cred->cancela>lfeccierre
                	if str(caj_cred->abogado,1)$"045"
                    	    PrintLinea()
                    	    PrintReng(,""+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))+" EN DEPARTAMENTO LEGALES.","",0,0)
                	else
                    	    PrintLinea()
                    	    PrintReng(,""+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred))+" EN ABOGADO.","",0,0)
                	endif
            	    endif
        	else
                	xversaldo:= 0 
                	mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
                	pvto:= ctod("")
                	upag:= ctod("")
                	pcuo:= 0
                	ucuo:= 0
                	tp:= 0
                	ts:= 0
                	cimp:= 0
                	For I:= 1 To Mae_Cred->cuotas
                    	    saldoCuot:= SaldoCuota(I,lfeccierre)
			    if saldocuot>0
                    		up:= UltPago(I,lfeccierre)
                    		vc:= VencimCuot(i)
                    		//el dia primero del mes subsiguiente
                    		if fstday(vc) <= lstday(lfeccierre)+1
                    		    if saldocuot>0 //i > mae_cred->(cuotas-cuotadeu)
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
			    endif
                	EndFor
                	//antes se ponia ts como saldo de cuotas
                	//ahora sale el importe de cada cuota
                	if ucuo>0
                	    PrintLinea()
                	    PrintReng(,""+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred)),"",0,0,.f.)
                    	    if ucuo<>pcuo
                    		PrintReng(,"Cuotas "+Str(pcuo,2)+" a "+Str(ucuo,2)+" Vto:"+dtoc(pvto)+" Valor Cta.:"+Str(mae_cred->impcuota,8,2),"",0,0,.f.)
                    	    else
                    		PrintReng(,"Cuota "+Str(pcuo,2)+" Vto:"+dtoc(pvto)+" Valor Cta.:"+Str(mae_cred->impcuota,8,2),"",0,0,.f.)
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
	endif

        //garante
        mae_cred->(dbSetOrder(2))
        mae_cred->(dbSeek(ltitular,.f.))
        while mae_cred->(!Eof() .and. codgara==ltitular)
            if mae_Cred->propio$"S " .and. mae_cred->fecalta<=lfeccierre
        	xversaldo:= 0
        	tDias := 0
        	tPunit:= 0
        	tSaldo:= 0
        	aDatos:= {}
        	aStr:= {}
                aColor:= {}
	        aMSG:= {}
    	        if en_ajc(mae_cred->codop,mae_cred->nrocred,lfeccierre)
        	    if empty(caj_Cred->cancela) .or. caj_cred->cancela>lfeccierre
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
    if eqxdni->(dbseek(LnroLiq,.f.))
        PrintLinea()
        sss:= "Equipos obtenidos: "
        while eqxdni->(!eof() .and. resumen==LnroLiq)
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
   
    While Prow()<96 //(ObtUltLin()-20)
        PrintBlank()
    EndDo
    PrintCierre()
endif
? nNegrita('IMPORTANTE: la presente liquidaci¢n no es valida como comprobante de pago, la falta de pago lo hara incurrir en mora,')
? nNegrita('            ingresando sus datos al servicio informativo SEVEN S.R.L..-  ')
? nNegrita('Ley 25065: Plazo para cuestionar este resumen 30 d¡as desde su recepci¢n.-')
? nNegrita('Tasa de Interes sobre los Saldos Financiados '+alltrim(str(ltasaint/1.21,10,2))+'% T.E.M.aplicados desde la fecha de vencimiento ('+dtoc(lFecVenc)+'), hasta el')
? nNegrita('proximo vencimiento ('+dtoc(dVencProx)+'), o efectivo pago. Los Intereses Financieros no son capitalizables.-')
? nNegrita('Tasa de Interes Punitorio sobre los Saldos en Mora '+alltrim(str((ltasaint/1.21)/2,10,2))+'% T.E.M.aplicados desde fecha de vencimiento ('+dtoc(lFecVenc)+'), hasta')
? nNegrita('efectivo pago, por los saldos que superen el minimo estipulado. Los Intereses Punitorios no son capitalizables.-')
? nNegrita('Usted, puede consultar el REGIMEN DE TRANSPARENCIA elaborado por el Banco Central sobre la base de la informacion')
? nNegrita('proporcionada por los sujetos obligados a fin de comparar costos y caracteristicas de los servicios financieros')
? nNegrita('ingresando en http://www.bcra.gob.ar/BCRAyVos/Regimen_de_transparencia.asp')
setlpi()
SetCourier(.f.,10)
Eject()
_tit:= "Resumen:"+alltrim(lnroliq)+" "+alltrim(str(ltitular))+" "+left(dtos(LFecCierre),6)
if lPDF
   EndPrn(xcopi,.f., , , ,"/datos/pdfs/"+alltrim(str(ltitular))+left(dtos(LFecCierre),6)+".pcl",.f.,_tit)
else
   EndPrn(xcopi,.f., , , ,pResumen,.f.,_tit)
endif
Return nil

Function creditoespecial(especial,lfeccierre)
    aproyecred:= {}
    if especial
    	mae_cred->(dbSetOrder(1))
        mae_cred->(dbSeek(ltitular,.f.))
        while mae_cred->(!Eof() .and. codsolic==ltitular)
            if mae_Cred->propio$"S " .and. mae_cred->fecalta<=lfeccierre
        	xversaldo:= 0
        	tDias := 0
        	tPunit:= 0
        	tSaldo:= 0
        	aDatos:= {}
        	aStr:= {}
        	aColor:= {}
        	aMSG:= {}
        	if !en_ajc(mae_cred->codop,mae_cred->nrocred,lfeccierre)
                	xversaldo:= 0 
                	mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
                	pvto:= ctod("")
                	upag:= ctod("")
                	pcuo:= 0
                	ucuo:= 0
                	tp:= 0
                	ts:= 0
                	cimp:= 0
                	For I:= 1 To Mae_Cred->cuotas
                    	    saldoCuot:= SaldoCuota(I,lfeccierre)
			    if saldocuot>0
                    		up:= UltPago(I,lfeccierre)
                    		vc:= VencimCuot(i)
                    		//el dia primero del mes subsiguiente
                    		if fstday(vc) <= lstday(lfeccierre)+1
                    		    if saldocuot>0 //i > mae_cred->(cuotas-cuotadeu)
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
				else
				    //para la proyeccion
				    vp:= ascan(aproyecred,{|x| x[1]==fstday(vc)})
				    if vp==0
					aAdd(aproyecred,{fstday(vc),saldocuot})
				    else
					aproyecred[vp,2]+= saldocuot
				    endif
				endif
			    endif
                	EndFor
                	//antes se ponia ts como saldo de cuotas
                	//ahora sale el importe de cada cuota
                	if ucuo>0
                	    PrintReng(,""+alltrim(mae_Cred->codop)+"/"+alltrim(str(mae_Cred->nrocred)),"",0,0,.f.)
                    	    if ucuo<>pcuo
                    		PrintReng(,"Cuotas "+Str(pcuo,2)+" a "+Str(ucuo,2)+" Vto:"+dtoc(pvto)+" Saldo cuotas:"+Str(ts,8,2),"",0,0,.f.)
                    	    else
                    		PrintReng(,"Cuota "+Str(pcuo,2)+" Vto:"+dtoc(pvto)+" Saldo cuota:"+Str(ts,8,2),"",0,0,.f.)
                    	    endif
        		    PrintLinea()
                	endif
        	endif
            endif
            mae_cred->(dbSkip())
        enddo
    endif
return

function neto(x)
return round(x/1.21,2)

function iva(x)
return x-neto(x)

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


