#include "inkey.ch"
#include "print.ch"

Procedure CuadroGastos()
local xfec1:= xfec2:= date()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xgto:= -1
While .t.
    nRecu(5,5,10,70)
    @ 6,6 Say "Fecha desde:" Get xfec1
    @ 7,6 Say "      hasta:" Get xfec2 valid xfec1<=xfec2
    @ 8,6 Say "Gasto: (-1 Todos)" Get xgto Picture "999" valid xgto==-1 .or. ayugastos(@xgto)
    read
    if lastkey()==27
	exit
    endif
    aGastos:= {}
    opago->(dbsetorder(2))
    opago->(dbseek(dtos(xfec1),.t.))
    while opago->(!eof() .and. fecha<=xfec2)
	if opago->tipogas<>0 .and. !opago->anulada .and. if(xgto==-1,.t.,opago->tipogas==xgto)
    	    _total:= opago->(efectivo+recgas+anticipo+descuento+chprop+chterc)
	    xpos:= ascan(aGastos,{|x| x[1]==opago->tipogas})
	    if xpos==0
		tipogas->(cmpreturn(opago->tipogas,,1,.f.))
		aAdd(aGastos,{opago->tipogas,tipogas->descrip,_total,{opago->(recno())}})
	    else
		aGastos[xpos,3]+= _total
		aAdd(aGastos[xpos,4],opago->(recno()))
	    endif
	endif
	opago->(dbskip())
    enddo
    if xgto==-1
	aGastos:= aSort(aGastos,,,{|x,y| x[2]<y[2]})
	startprn(,1)
	? 'Presione F10 - para ver el detalle de algun codigo'
	? 'Resumen de gastos:',xfec1,xfec2
	for i:= 1 to len(aGastos)
	    ? aGastos[i,1],aGastos[i,2],aGastos[i,3]
	    for ii:= 1 to len(aGastos[i,4])
		opago->(dbgoto(aGastos[i,4,ii]))
		?? "|"+alltrim(str(opago->id))
	    endfor
	endfor
	ok10:= setkey(K_F10,{|| verdetalle()})
	endprn()
	setkey(K_F10,ok10)
    else
	verdetalle(xgto)
    endif
enddo
Return

Function verDetalle(xgto)
local getlist:= {}
local scr:= savescreen()
local xc:= col()
local xr:= row()
local xcod:= 0
local i
while .t.
    aOP:= {}
    restore screen from scr
    if xgto==nil
	nRecu(1,1,3,20)
	@ 2,2 Say "Codigo:" Get xcod Picture "999" valid xcod>0 .and. ascan(aGastos,{|x| x[1]==xcod})>0
	read
	if lastkey()==27
	    exit
	endif
    else
	xcod:= xgto
    endif
    xpos:= ascan(aGastos,{|x| x[1]==xcod})
    if xpos>0
	for i:= 1 to len(aGastos[xpos,4])
	    opago->(dbgoto(aGastos[xpos,4,i]))
    	    _total:= opago->(efectivo+recgas+anticipo+descuento+chprop+chterc)
	    aAdd(aOP,opago->(str(id)+"|"+dtoc(fecha)+"|"+firma+"|"+compr+"|"+str(_total,12,2)))
	endfor
	auxpos:= 1
	while .t.
	    auxpos:= confirm("Ver OP",aOP,4,1,"M",,auxpos)
	    if auxpos>0
		opago->(dbgoto(aGastos[xpos,4,auxpos]))
		impop(opago->id)
	    else
		exit
	    endif
	enddo
	if xgto<>nil
	    exit
	endif
    endif
enddo
restore screen from scr
setpos(xr,xc)
return

Procedure PrintReten(tr,reimpresion)
ifnil(@reimpresion,.f.)
if opago->reten>0
    if !reimpresion
	eject
    endif
   ? 
   ? nExpande("AFIP   SI.CO.RE - SISTEMA DE CONTROL DE RETENCIONES")
   ?
   ? nExpande("                 ORDEN DE PAGO: "+alltrim(str(opago->id)))
   ?
   ? nExpande("                  FECHA:"+dtoc(mydate()))
   ?
   ? nNegrita("    A.- Datos del Agente de Retencion")
   ? nNegrita("        Apellido y Nombre o Denominacion: FACIL S.A.")
   ? nNegrita("        C.U.I.T. N: 30-69429167-4")
   ? nNegrita("        Domicilio: AV. OLMOS 20 - SS LOCAL E - CORDOBA - CORDOBA - 5000.")
   ?
   ? nNegrita("    B.- Datos del Sujeto Retenido")
   ? nNegrita("        Apellido y Nombre o Denominacion: "+proveed->nombre)
   ? nNegrita("        C.U.I.T. N: "+proveed->cuit)
   ? nNegrita("        Domicilio: "+alltrim(proveed->domicilio)+" - "+alltrim(proveed->localidad)+" - "+alltrim(proveed->provincia))
   ? 
   ? nNegrita("    C.- Datos de la Retencion Practicada")
   ? nNegrita("        Impuesto   : Impuesto a las Ganancias")
   if tr=="S"
      ? nNegrita("        POR SERVICIOS Y LOCACIONES DE OBRA.")
   else
      ? nNegrita("        ENAJENACION DE BIENES MUEBLES Y/O CAMBIO.")
   endif
   ? nNegrita("        Comprobante: OP."+str(opago->id))
   if tr=="S"
      ? nNegrita("        Monto del Comprobante: "+alltrim(str((opago->reten/paramret->porrg_serv)+paramret->basrg_serv,12,2))) //5000 ahora 30000 0.02
   else
      ? nNegrita("        Monto del Comprobante: "+alltrim(str((opago->reten/paramret->porrg_comp)+paramret->basrg_comp,12,2))) //12000 ahora 100000 0.02
   endif
   ? nNegrita("        Monto de la Retencion: $"+alltrim(str(opago->reten)))
   ?
   ?
   ?
   ?
   ? nNegrita("        Firma del Agente de Retencion")
   ?
   ?
   ? nNegrita("        Aclaracion: _______________________")
   ?
   ?
   ? nNegrita("        Cargo: ____________________________")
    if reimpresion
	eject
    endif
endif
if opago->retIIBB>0
    if !reimpresion
		eject
    endif
   ? 
   ? nExpande("DGR CORDOBA - RETENCION DE INGRESOS BRUTOS")
   ?
   ? nExpande("                 RETENCION NRO: "+str(year(mydate()),4)+strzero(opago->numret,10))
   ?
   ? nExpande("                 ORDEN DE PAGO: "+alltrim(str(opago->id)))
   ?
   ? nExpande("                  FECHA:"+dtoc(mydate()))
   ?
   ? nNegrita("    A.- Datos del Agente de Retencion")
   ? nNegrita("        Apellido y Nombre o Denominacion: FACIL S.A.")
   ? nNegrita("        C.U.I.T. N: 30-69429167-4")
   ? nNegrita("        II.BB. AGENTE DE RETENCION N: 40000379")
   ? nNegrita("        Domicilio: AV. OLMOS 20 - SS LOCAL E - CORDOBA - CORDOBA - 5000.")
   ?
   ? nNegrita("    B.- Datos del Sujeto Retenido")
   ? nNegrita("        Apellido y Nombre o Denominacion: "+proveed->nombre)
   ? nNegrita("        C.U.I.T. N: "+proveed->cuit)
   ? nNegrita("          II.BB. N: "+proveed->ingbru)
   ? nNegrita("        Domicilio: "+alltrim(proveed->domicilio)+" - "+alltrim(proveed->localidad)+" - "+alltrim(proveed->provincia))
   ? 
   ? nNegrita("    C.- Datos de la Retencion Practicada")
   ? nNegrita("        Impuesto   : Impuesto Ingresos Brutos")
   ? nNegrita("        Comprobante: OP."+str(opago->id))
   if opago->fecha<=ctod("05/06/2019")
   		? nNegrita("        Monto del Comprobante: "+alltrim(str((opago->retiibb/0.035)+1000,12,2)))
   else
		_alic:= 0
		iibbexento(@_alic,proveed->cuit)
   		? nNegrita("        Monto del Comprobante: "+alltrim(str((opago->retiibb/_alic)+3000,12,2)))
   endif
   ? nNegrita("        Monto de la Retencion: $"+alltrim(str(opago->retIIBB)))
   ?
   ?
   ?
   ?
   ? nNegrita("        Firma del Agente de Retencion")
   ?
   ?
   ? nNegrita("        Aclaracion: _______________________")
   ?
   ?
   ? nNegrita("        Cargo: ____________________________")
    if reimpresion
	eject
    endif
endif
Return

Procedure PagosCtaCte()
local scr:= saveScreen()
local xscr
local aChProp:= {}
local aChTerc:= {}
local aStru:= {}
local aDatos:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
aStru:= {}
aAdd(aStru,{"COMP" ,"C",16,0})
aAdd(aStru,{"VTO"  ,"D", 8,0})
aAdd(aStru,{"FEC"  ,"D", 8,0})
aAdd(aStru,{"TOTAL","N",10,2})
aAdd(aStru,{"ABONA","N",10,2})
aAdd(aStru,{"CTA"  ,"N", 5,0})
aAdd(aStru,{"DCTA" ,"C",30,0})
aAdd(aStru,{"TPROV","N", 5,0})
aAdd(aStru,{"DTP"  ,"C",30,0})
aAdd(aStru,{"SERVPERS","C",15,0})
aAdd(aStru,{"IVA","N",10,2})
aAdd(aStru,{"PAGOINI","N",10,2})

tmpdbf:= getnomdbfaux("FP",".DBF")
dbCreate(tmpdbf,astru)
nuse(tmpdbf,{},.f.,.t.,,"TEMPO")
xprov:= 0
While .t.
   xletra:= "A"
   xsuc:= 0
   xnro:= 0
   xfecha:= ctod('')
   xtc:= 0
   xtotal:= 0
   xCta:= 0
   xCta2:= 0
   xconc:= space(25)
   nChProp:= 0
   nChTerc:= 0
   aResult:= {}
   nAnti:= 0
   nDesc:= 0
   nEfec:= 0
   nSaldo:= 0
   aChProp:= {}
   aChTerc:= {}
   cCta:= space(10)
   cCH:= space(10)
   nRecu(5,5,22,75)
   @ 6,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),say(proveed->nombre,7,15),x}
   @ 7,6 Say "Nombre:" color "W+/B"
   Read
   if lastkey()==27
      exit
   endif

   
   //armo grilla de facturas
   select tempo
   zap
   xtp:= 0
   select ctaprov
   dbSetOrder(1)
   if dbSeek(str(xprov,10),.f.)
      while !Eof() .and. prov_id==xprov
		   _xiva:= 0 
		   _xpagoini:= 0
         xcomp:= nrocomp
         xsaldo:= 0
         xvto:= ctod('')
         xfec:= ctod('')
         xtotal:= 0
		   xservpers:= ""
         xCta:= 0
         xCta2:= 0
         xletra:= left(xcomp,1)
         xsuc:= val(substr(xcomp,3,5)) //3,4
         xnro:= val(substr(xcomp,9,8)) //8,8
         if codint==4
            xok:= .f.
            dbSkip()
         else
            xok:= .f.
            while !Eof() .and. prov_id==xprov .and. nrocomp==xcomp
               if codint==1
                  xvto:= vto
                  xfec:= fecha
                  xcta2:= ctadev
                  if existefac(xprov,xletra,xsuc,xnro)
                     xok:= .t.
                     xCta:= compras->tipogas
				     xServPers:= compras->servpers
				     _xiva:= compras->(iva+iva_adi)
				     _xpagoini:= compras->total-compras->saldo
                  endif
               endif
               xsaldo+= debe-haber
               dbSkip()
               work()
            enddo
         endif
         xsaldo:= round(xsaldo,2)
         if xok .and. xsaldo<>0
            tempo->(ndbappend())
            tempo->COMP := xcomp
            tempo->VTO  := xvto
            tempo->FEC  := xfec
            tempo->TOTAL:= xsaldo
            tempo->CTA  := xcta
            tempo->DCTA := tipogas->(cmpreturn(xCta,{|| descrip},1,.f.))
            tempo->TPROV:= xcta2
            tempo->DTP  := tipogas->(cmpreturn(xCta2,{|| descrip},1,.f.))
		      tempo->SERVPERS:= xServPers
		      tempo->IVA:= _xiva
		      tempo->PAGOINI:= _xpagoini
         endif
      EndDo
   endif
   select tempo
   dbgotop()
   if eof()
      Error("Proveedor sin facturas pendientes")
      Loop
   endif

   aDatos:= {}

   aAdd(aDatos,{"FECHA"    ,"M","FEC"     ,""          ,".F.",".T.",Nil   })
   aAdd(aDatos,{"COMPROB." ,"M","COMP"    ,"@!"        ,".F.",".T.",Nil   })
   aAdd(aDatos,{"ID"       ,"M","SERVPERS","@!"        ,".F.",".T.",Nil   })
   aAdd(aDatos,{"VTO."     ,"M","VTO"     ,""          ,".F.",".T.",Nil   })
   aAdd(aDatos,{"SALDO"    ,"M","TOTAL"   ,"9999999.99"  ,".F.",".T.",Nil   })
   aAdd(aDatos,{"ABONA"    ,"M","ABONA"   ,"9999999.99"  ,"xtp==0 .or. xtp==tprov","valiabona()",Nil   })
   aAdd(aDatos,{"TIPO PROV","M","DTP"     ,"@!"        ,".F.",".T.",Nil   })
   aAdd(aDatos,{"TIPO GAST","M","DCTA"    ,"@!"        ,".F.",".T.",Nil   })

   bBl:= {|| totPag()}

   xscr:= saveScreen()

   tempo->(abmTabla(5,,23,,aDatos,2,{|| .F.},,{|| .F.},,bBl))

   restore Screen From xscr

   xsen:= .f.
   _auxiva:= 0
   xtotal:= 0
   select tempo
   go top
   while !Eof()
      if abona<>0
	      if tempo->PAGOINI<=0
	         //quiere decir que tengo que restar el iva
	         _auxiva+= tempo->IVA
	      endif
         xsen:= .t.
         xtotal+= abona
      endif
      dbskip()
   enddo
   if !xsen
      Loop
   endif
   xtotal:= round(xtotal,2)
   if xtotal<0
      Loop
   endif
   if xtotal>0
      aRete:= CalcRete(xprov)
   
      //{xpagos,_xiva,_xrete}
      xpagos:= aRete[1]
      _xiva:= aRete[2]
      _xrete:= aRete[3]
      
      spagos:= aRete[4]
      _siva:= aRete[5]
      _srete:= aRete[6]

      nRete:= 0
      tipoRete:= " "
      nRetIIBB:= 0

	   _alic:= 0
	   iibbexento(@_alic,proveed->cuit)
	   @12,30 Say "Ret.IIBB:" get nRetIIBB  Picture "9999999.99" when {|| nRetIIBB:= round(max(xtotal-_auxiva-3000,0)*_alic,2),.t.}
      //@12,30 Say "Ret.IIBB:" get nRetIIBB  Picture "9999999.99" when {|| nRetIIBB:= round(max(xtotal-_auxiva-1000,0)*0.035,2),.t.}
      @13,30 Say "Tipo Ret: ([B]ienes/[S]ervicios)" get tipoRete Picture "!" valid tiporete$"BS"
      @14,30 Say "Retenc..:" get nRete   Picture "9999999.99" when {|| nRete:= (max(if(tiporete=="B",xPagos+xtotal-_auxiva-paramret->basrg_comp,sPagos+xtotal-_auxiva-paramret->basrg_serv),0)*paramret->porrg_comp)-if(tiporete=="B",_xrete,_srete),nRete:= if(tiporete=="B",if(nRete<paramret->minrg_comp,0,nRete),if(nRete<paramret->minrg_serv,0,nRete)),nRete:= round(nRete,2),.t.} //19/02/2019 redonear a 2 digitos //antes 12000 y 5000 ahora 100000 y 30000 0.02 y sin minimo ahora minimo 90
      @15,30 Say "Chq.Prop:" get nCHProp Picture "9999999.99"  when {|| nChProp:= xTotal-(nEfec+nChTerc+nAnti+nDesc+nRete+nRetIIBB),.t.} valid nChProp>=0
      @15,55 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh,@cCta)
      @16,55 Say "  Cta:" get cCta Picture "@!" valid ayuBancos(@cCta) when nchprop>0 .and. !empty(cCh)
      @16,30 Say "Chq.Ter.:" get nCHTerc Picture "9999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,xTotal-(nEfec+nChProp+nAnti+nDesc+nRete+nRetIIBB),@aChTerc) when {|| nChTerc:= xTotal-(nEfec+nChProp+nAnti+nDesc+nRete+nRetIIBB),.t.}
      @17,30 Say "Anticipo:" get nAnti   Picture "9999999.99" when {|| nAnti:= xTotal-(nChTerc+nChProp+nEfec+nDesc+nRete),.t.} valid TomaAnti(xProv,@nAnti,xTotal-(nChTerc+nChProp+nEfec+nDesc+nRete+nRetIIBB),@aResult)
      @18,30 Say "Efectivo:" get nEfec   Picture "9999999.99" when {|| nEfec:= xTotal-(nChTerc+nChProp+nAnti+nDesc+nRete+nRetIIBB),.t.}
      @19,30 Say "Descuen.:" get nDesc   Picture "9999999.99" when {|| nDesc:= xTotal-(nChTerc+nChProp+nAnti+nEfec+nRete+nRetIIBB),.t.}
      read
      if lastkey()==27
         Loop
      endif
      if abs(nChProp+nChTerc+nEfec+nAnti+nDesc+nRete+nRetIIBB-xtotal)>0.001
         Error("Error en montos","verifique!!!")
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
   else
      nCHProp:= 0
      nChTerc:= 0
      nAnti:= 0
      nEfec:= 0
      nDesc:= 0
      nRete:= 0
      nRetIIBB:= 0
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      //hago orden de pago
      xid:= ActRecurso(45)
      xfirma:= proveed->nombre
      xsigno:= 1
      //grabo e imprimo la op de un gasto varios
      opago->(ndbAppend())
      opago->tret:= tipoRete
      opago->supervisor:= n_userid()
      opago->codint:= 8 //orden de pago por gastos varios con factura (saldos)
      opago->id:= xid
      opago->compr:= ""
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
      opago->anticipo:= nAnti
      opago->descuento:= nDesc
      opago->chprop:= nchprop
      opago->chterc:= nChTerc
      opago->saldocta:= 0
      opago->reten:= nRete
      opago->retiibb:= nRetIIBB
      opago->numret:= getlastret()+1
      if nAnti<>0
         for nA:= 1 to len(aResult)
            provanti->(ndbAppend())
            provanti->id:= aResult[na,1]
            provanti->codint:= 2
            provanti->prov_id:= xprov
            provanti->opago:= xid
            provanti->fecop:= myDate()
            provanti->pago:= aResult[na,2]
         endfor
      endif
      if nDesc<>0
         ctaprov->(ndbAppend())
         ctaprov->codint  := 4 //pago
         ctaprov->prov_id := xprov
         ctaprov->nroop   := xid
         ctaprov->fecha   := myDate()
         ctaprov->date    := myDate()
         ctaprov->ctadev  := xtp
         ctaprov->debe    := nDesc
         ctaprov->haber   := nDesc
      endif
      xcta2:= 0
      xcta:= 0
      tempo->(dbGoTop())
      While tempo->(!Eof())
         //grabo la cuenta corriente
         if tempo->abona<>0
            ctaprov->(ndbAppend())
            ctaprov->codint  := 2 //pago
            ctaprov->prov_id := xprov
            ctaprov->nrocomp := tempo->comp
            ctaprov->nroop   := xid
            ctaprov->fecha   := myDate()
            ctaprov->date    := myDate()
            ctaprov->ctadev  := tempo->tprov
            ctaprov->haber    := tempo->abona
            xcta2:= tempo->tprov
            xcta:= tempo->cta
         endif
         tempo->(dbSkip())
      enddo
      opago->tipogas:= xcta
      opago->ctadev:= xcta2
      if nchprop>0
         if !empty(cCh)
            aChProp:= {}
            aAdd(aChProp,{cCh,cCta,nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := xfirma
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
            //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE)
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
            if abs(aChTerc[i,2]-aChTerc[i,8])<=0.01
  	       aChTerc[i,8]:= 0
	    endif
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
            cheq_Ter->(dbGoto(aChTerc[i,3]))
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
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Paguese a:",xfirma
      ?
      ? "En concepto de pago de Factura/s:"
      Setcomp(.t.)
      ? "------------------------------------------------------------------------------------------------"
      ? "COMPROBANTE     CONCEPTO             C.PR. DETALLE              IMP.ABONA.      SALDO         ID"
      ? "------------------------------------------------------------------------------------------------"
      tempo->(dbGoTop())
      While tempo->(!Eof())
         //grabo la cuenta corriente
         if tempo->abona<>0
            ? tempo->comp,tempo->dcta,tempo->tprov,tempo->dtp,tempo->abona,str(tempo->(total-abona),10,2),tempo->servpers
         endif
         tempo->(dbSkip())
      enddo
      Setcomp(.f.)
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec*xsigno,14,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,14,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,14,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,14,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,14,2)
      endif
      ? "                 Anticipo:",str(nAnti*xsigno,14,2)
      ? "                Descuento:",str(nDesc*xsigno,14,2)
      ? "          Cheques Propios:",str(nchprop,14,2)
      ? "      Cheques de Terceros:",str(nchterc,14,2)
      if nRete<>0
         ? "                Retencion:",str(nRete,14,2)
         if tiporete=="S"
            ?? " (Servicios)"
         else
	    ?? " (Bienes)"
  	 endif
      endif
      if nRetIIBB<>0
         ? "                Retencion:",str(nRetIIBB,14,2)
      endif
      ? "                    Total:",str((nEfec*xsigno)+(nAnti*xsigno)+(nDesc*xsigno)+nchprop+nchterc+nRete+nRetIIBB,14,2)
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
            xpac:= 0
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_Ter->importe_ch,14,2),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(cheq_ter->nrofactura)
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",Str(cheq_Ter->importe_ch,14,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,14,2)
               ? "     Pago a Cuenta:",Str(xPAC,14,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),14,2)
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
      PrintReten(tipoRete)
      eject
      EndPrn(1,.f.)
      dbunlockall()
      dbcommitall()
   endif
enddo
tempo->(nuse())
ferase(tmpdbf)
restore Screen From Scr
return

Procedure ConsuFactProv()
local scr:= saveScreen()
local xscr
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP") .or. alltrim(n_WhoAmi())=="MARIANA")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xprov:= 0
xLetra:= " "
xPref:= 0
xNro:= 0
nRecu(5,5,22,maxcol())
While .t.
   //@ 6,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),say(proveed->nombre,7,15),x} when xprov==0
   //@ 7,6 Say "Nombre:" color "W+/B"
   @ 6,6 Say "Compr.Letra:" color "W+/B" Get xLetra Picture "!" 
   @ 6,21 Get xPref Picture "99999" 
   @ 6,27 Get xNro Picture "99999999" valid xnro>0 
   Read
   if lastkey()==27
      exit
   endif

   h:= 1

   startprn(,1)
   xcomp:= xletra+"-"+strzero(xPref,5)+"-"+strzero(xNro,8)
   ? "---------------------------------------------------------------------------------------"
   ? "CUIT          RAZON SOCIAL                        FECHA  PERIODO      TOTAL COMPROBANTE"
   ? "         >>> IMPUESTOS"
   ? "---------------------------------------------------------------------------------------"
   // 30-12345678-1 123456789012345 12/1234 123456789012

   select compras
   set order to 1
   set filter to if(xletra==" ",.t.,letra==xletra) .and. if(xpref==0,.t.,prefijo==xpref) .and. nrocomp==xnro
   dbgotop()
   while !eof()
      ? compras->cuit,compras->razonsoc,compras->fecha,substr(dtoc(compras->periodo),4),compras->total,compras->(letra+"-"+strzero(prefijo,4)+"-"+strzero(nrocomp,8))
      ximp:= ""
      if compras->neto<>0
         ximp+= "(21% "+alltrim(str(compras->neto))+" "+alltrim(str(compras->iva))+") "
      endif
      if compras->neto105<>0
         ximp+= "(10.5% "+alltrim(str(compras->neto105))+" "+alltrim(str(compras->iva105))+") "
      endif
      if compras->neto27<>0
         ximp+= "(27% "+alltrim(str(compras->neto27))+" "+alltrim(str(compras->iva27))+") "
      endif
      if compras->iva_adi<>0
         ximp+= "(IVA ADI "+alltrim(str(compras->iva_adi))+") "
      endif
      if compras->perc_ret<>0
         ximp+= "(PERC_RET "+alltrim(str(compras->perc_ret))+") "
      endif
      if compras->perc_ib<>0
         ximp+= "(PERC_IB "+alltrim(str(compras->perc_ib))+") "
      endif
      if compras->imp_int<>0
         ximp+= "(IMP INT "+alltrim(str(compras->imp_int))+") "
      endif
      if compras->exento<>0
         ximp+= "(EXE "+alltrim(str(compras->exento))+") "
      endif
      if compras->ibmuni<>0
         ximp+= "(IB MUNI "+alltrim(str(compras->ibmuni))+") "
      endif
      ? "         >>>",alltrim(ximp)
      compras->(dbskip())
   enddo  
   endprn()
enddo
restore Screen From Scr
return

Procedure InfCtaCte()
local scr:= saveScreen()
local xscr
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP") .or. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xprov:= 0
While .t.
   nRecu(5,5,22,75)
   @ 6,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),say(proveed->nombre,7,15),x}
   @ 7,6 Say "Nombre:" color "W+/B"
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   tsaldprov:= 0
   select ctaprov
   dbSeek(str(xprov,10),.f.)
   ? "Saldo de Cuenta Corriente         Fecha:",myDate()
   ? "Proveedor:",xprov,verprov(xprov)
   SetComp(.t.)
   ? "---------------------------------------------------------------------------------------------"
   ? "Fecha    Comprobante       Vto       Importe  Ord.Pago     Importe      Saldo ID             "
   ? "---------------------------------------------------------------------------------------------"
   // 12345678 123456789012345 12345678 1234567890 1234567890 1234567890 1234567890 123456789012345
   aCompras:= {}
   xsaldprov:= 0
   while !Eof() .and. prov_id==xprov
      xcomp:= nrocomp
      xsaldo:= 0
      while !Eof() .and. prov_id==xprov .and. nrocomp==xcomp
         xsaldo+= debe-haber
         tsaldprov+= debe-haber
         if codint==1
            xletra:= left(nrocomp,1)
            xpref:= val(substr(nrocomp,3,5)) //3,5
            xnro:= val(substr(nrocomp,9,8)) //8,8
            xfec:= fecha
            if compras->(dbSeek(STR(xprov,10)+xLETRA+STR(xPREF,5)+STR(xNRO,8)+DTOS(xFEC),.f.))
               if compras->saldo > compras->total
                  aAdd(aCompras,{fecha,nrocomp,vto,compras->total,compras->opago,compras->(total-saldo),compras->saldo,recno(),compras->servpers})
               else
                  aAdd(aCompras,{fecha,nrocomp,vto,debe,nroop,haber,xsaldo,recno(),compras->servpers})
               endif
            else
               aAdd(aCompras,{fecha,nrocomp,vto,debe,nroop,haber,xsaldo,recno(),space(15)})
            endif
         else
            aAdd(aCompras,{fecha,nrocomp,vto,debe,nroop,haber,xsaldo,recno(),compras->servpers})
         endif
         dbSkip()
      enddo
   EndDo
   select compras
   dbsetorder(1) //  STR(PROV_ID)+LETRA+STR(PREFIJO)+STR(NROCOMP)+DTOS(FECHA)
   dbSeek(str(xprov,10),.f.)
   while !Eof() .and. prov_id==xprov
      if saldo==0
         xcomp:= strtran(LETRA+"-"+STR(PREFIJO)+"-"+STR(NROCOMP)," ","0")
         aAdd(aCompras,{fecha,xcomp,fecha,total,opago,total,0,recno(),compras->servpers})
      endif
      dbSkip()
   EndDo
   //aCompras:= aSort(aCompras,,,{|x,y| x[2]+str(x[8],10) < y[2]+str(y[8],10) })
   For i:= 1 to len(aCompras)
      ? aCompras[i,1],aCompras[i,2],aCompras[i,3],str(aCompras[i,4],10,2),aCompras[i,5],str(aCompras[i,6],10,2),str(aCompras[i,7],10,2),aCompras[i,9]
   EndFor
   SetComp(.f.)
   ? "Saldo Total:",str(tSaldProv,10,2)
   eject
   endprn()
enddo
restore Screen From Scr
return

Procedure ResCtaCte()
local scr:= saveScreen()
local xscr
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP") .or. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xprov:= 0
xVto1:= fstday(myDate()) 
xVto2:= lstDay(myDate())
While .t.
   nRecu(5,5,22,75)
   @ 6,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),say(proveed->nombre,7,15),x}
   @ 7,6 Say "Nombre:" color "W+/B"
   Read
   if lastkey()==27
      exit
   endif
   servpers->(dbsetorder(2))
   if servpers->(dbseek(str(xprov,10),.f.))
      @ 8,6 Say "Periodo Desde:" Get xVto1
      @ 9,6 Say "        Hasta:" Get xVto2 valid xVto2 >= xVto1
      xvp:= "P"
   else
      @ 8,6 Say "Vencimiento Desde:" Get xVto1
      @ 9,6 Say "            Hasta:" Get xVto2 valid xVto2 >= xVto1
      xvp:= "V"
   endif   
   Read
   if lastkey()==27
      loop
   endif
   startprn(,1)
   h:= 1
   tsaldprov:= 0
   select ctaprov
   dbSeek(str(xprov,10),.f.)
   ? "Saldo de Cuenta Corriente         Fecha:",myDate()
   ? "Proveedor:",xprov,verprov(xprov)
   if xvp=="V"
      ? "Vencimiento:",xVto1,xVto2
      SetComp(.t.)
      ? "-------------------------------------------------------------------------------------------"
      ? "Fecha    Comprobante     ID                Vto       Importe      Saldo   Ord.Pago   Fecha "
      ? "-------------------------------------------------------------------------------------------"
      // 12345678 123456789012345 123456789012345 12345678 1234567890 1234567890 1234567890 12345678
   else      
      ? "Periodo:",xVto1,xVto2
      SetComp(.t.)
      ? "----------------------------------------------------------------------------------------------------"
      ? "Fecha    Comprobante     ID              Per.Desde   Hasta    Importe      Saldo   Ord.Pago   Fecha "
      ? "----------------------------------------------------------------------------------------------------"
      // 12345678 123456789012345 123456789012345 12345678 12345678 1234567890 1234567890 1234567890 12345678
   endif     
   aCompras:= {}
   xsaldprov:= 0
   while !Eof() .and. prov_id==xprov
      xcomp:= nrocomp
      xsaldo:= 0
      xfeccomp:= ctod("")
      ximporte:= 0
      xservpers:= 0
      xpfd:= ctod('')
      xpfh:= ctod('')
      xvto:= ctod('')
      xhaycompra:= .f.
      xultnropago:= 0
      xultpago:= ctod('')
      while !Eof() .and. prov_id==xprov .and. nrocomp==xcomp
         xsaldo+= debe-haber
         tsaldprov+= debe-haber
         if codint==1
            xletra:= left(nrocomp,1)
            xpref:= val(substr(nrocomp,3,5)) //3,4
            xnro:= val(substr(nrocomp,9,8)) //8,8
            xfec:= fecha
            if compras->(dbSeek(STR(xprov,10)+xLETRA+STR(xPREF,5)+STR(xNRO,8)+DTOS(xFEC),.f.))
               xfeccomp:= compras->fecha
	       ximporte:= compras->total
	       xvto    := compras->vto
	       xservpers:= compras->servpers
	       xpfd:= compras->pfd
	       xpfh:= compras->pfh
	       xhaycompra:= .t.
	       if compras->opago>xultnropago
                  xultnropago:= compras->opago
	          xultpago:= compras->date
	       endif	  
            endif
         endif
	 if nroop>xultnropago
	    xultnropago:= nroop
	    xultpago:= fecha
	 endif
         dbSkip()
      enddo
      
      if xhaycompra
         aAdd(aCompras,{xFecComp,xcomp,xvto,xservpers,ximporte,xsaldo,xultnropago,xultpago,xpfd,xpfh})
      endif	 
      
   EndDo
   select compras
   dbsetorder(1) //  STR(PROV_ID)+LETRA+STR(PREFIJO)+STR(NROCOMP)+DTOS(FECHA)
   dbSeek(str(xprov,10),.f.)
   while !Eof() .and. prov_id==xprov
      if saldo==0
         xcomp:= strtran(LETRA+"-"+STR(PREFIJO)+"-"+STR(NROCOMP)," ","0")
         aAdd(aCompras,{fecha,xcomp,date,servpers,total,0,opago,date,pfd,pfh})
      endif
      dbSkip()
   EndDo
   xxsaldo:= 0
   if xvp=="V"
      aCompras:= aSort(aCompras,,,{|x,y| x[3] < y[3] })
      For i:= 1 to len(aCompras)
         if (aCompras[i,3]<xVto1 .and. aCompras[i,6]>0.001) .or. (aCompras[i,3]>=xVto1 .and. aCompras[i,3]<=xVto2)
            ? aCompras[i,1],aCompras[i,2],aCompras[i,4],aCompras[i,3],Str(aCompras[i,5],10,2),str(aCompras[i,6],10,2),str(aCompras[i,7],10),aCompras[i,8]
	    xxsaldo+= aCompras[i,6]
         endif	 
      EndFor
   else
      aCompras:= aSort(aCompras,,,{|x,y| x[9] < y[9] })
      For i:= 1 to len(aCompras)
         if (aCompras[i,10]<xVto1 .and. aCompras[i,6]>0.001) .or. !(xVto1>aCompras[i,10] .or. xVto2<aCompras[i,9])
            ? aCompras[i,1],aCompras[i,2],aCompras[i,4],aCompras[i,9],aCompras[i,10],Str(aCompras[i,5],10,2),str(aCompras[i,6],10,2),str(aCompras[i,7],10),aCompras[i,8]
	    xxsaldo+= aCompras[i,6]
         endif	 
      EndFor
   endif      
   //controlar si falta algun id
   servpers->(dbsetorder(2))
   if servpers->(dbseek(str(xprov,10),.f.))
      While servpers->(!eof() .and. prov_id==xprov)
          auxvto:= fstday(xvto1)
	  while auxvto<=fstday(xvto2)
	     if auxvto>=fstday(servpers->fecha)
                //buscar en resumen a ver si falta alguna factura
	        if aScan(aCompras,{|x| x[4]==servpers->id .and. fstday(x[9])<=auxvto .and. auxvto<=lstday(x[10])})==0
	           ? "Falta ID:",servpers->ID,servpers->PERSONA,auxvto	     
	        endif
	     endif
	     auxvto:= fstday(incmonth(auxvto,1))
	  enddo
	  servpers->(dbskip())
      EndDo
   endif
   servpers->(dbsetorder(1))
   SetComp(.f.)
   ? "Saldo Total:",str(xxsaldo,10,2)
   eject
   endprn()
enddo
restore Screen From Scr
return

Function getlastret()
local or:= opago->(indexord())
local rn:= opago->(recno())
local rta:= 0
opago->(dbsetorder(2))
opago->(dbgobottom())
while opago->(!bof() .and. year(fecha)>=year(mydate()))
    if opago->numret>0
	rta:= opago->numret
	exit
    endif
    opago->(dbskip(-1))
enddo
opago->(dbsetorder(or))
opago->(dbgoto(rn))
return rta


Function TomaAnti(xProv,nAnti,xST,aResult)
Local scr:= saveScreen()
Local tmpdbf
Local xrn,xrn1
Local aDatos:= {}
Local xSaldo:= 0
Local aStru:= {}
Local tSaldo:= 0
Local rta:= .f.
Local bBl
Local ca:= select()
Local tAbona:= 0
aResult:= {}
ProvAnti->(dbSetOrder(1))
if ProvAnti->(dbSeek(str(xProv,10),.f.))
   aAdd(aStru,{"NROANTI","N",10,0})
   aAdd(aStru,{"FECHA"  ,"D", 8,0})
   aAdd(aStru,{"IMPORTE","N",10,2})
   aAdd(aStru,{"OPAGO"  ,"N",10,0})
   aAdd(aStru,{"FECOP"  ,"D", 8,0})
   aAdd(aStru,{"PAGO"   ,"N",10,2})
   aAdd(aStru,{"SALDO"  ,"N",10,2})
   aAdd(aStru,{"ABONA"  ,"N",10,2})
   tmpdbf:= getnomdbfaux("ANTI",".DBF")
   dbCreate(tmpdbf,aStru)
   nUse(tmpdbf,{},.f.,.t.,,"TMPANTI")
   While ProvAnti->(!Eof() .and. Prov_id==xProv)
      if ProvAnti->CodInt==1
         tmpanti->(ndbAppend())
         tmpanti->nroanti:= ProvAnti->id
         tmpanti->FECHA  := ProvAnti->fecha
         tmpanti->IMPORTE:= ProvAnti->importe
         tmpanti->SALDO  := ProvAnti->importe
         xsaldo:= ProvAnti->importe
         tSaldo+= ProvAnti->importe
         xrn:= tmpanti->(recno())
      else
         tmpanti->(ndbAppend())
         tmpanti->nroanti:= ProvAnti->id
         tmpanti->FECHA  := ProvAnti->fecha
         tmpanti->IMPORTE:= ProvAnti->importe
         tmpanti->OPAGO  := ProvAnti->opago
         tmpanti->FECOP  := ProvAnti->FecOp
         tmpanti->PAGO   := ProvAnti->Pago
         xsaldo-= ProvAnti->Pago
         tsaldo-= ProvAnti->Pago
         tmpanti->(dbGoto(xrn))
         tmpanti->SALDO  := xsaldo
      endif
      ProvAnti->(dbSkip())
   Enddo
   aDatos:= {}

   aAdd(aDatos,{"N§ANT."   ,"M","NROANTI","9999999999",".F.",".T.",Nil   })
   aAdd(aDatos,{"FECHA"    ,"M","FECHA"  ,""          ,".F.",".T.",Nil   })
   aAdd(aDatos,{"MONTO"    ,"M","IMPORTE","9999999.99",".F.",".T.",Nil   })
   aAdd(aDatos,{"O.PAGO"   ,"M","OPAGO"  ,"9999999999",".F.",".T.",Nil   })
   aAdd(aDatos,{"FECHA"    ,"M","FECOP"  ,""          ,".F.",".T.",Nil   })
   aAdd(aDatos,{"MONTO"    ,"M","PAGO"   ,"9999999.99",".F.",".T.",Nil   })
   aAdd(aDatos,{"SALDO"    ,"M","SALDO"  ,"9999999.99",".F.",".T.",Nil   })
   aAdd(aDatos,{"ABONA"    ,"M","ABONA"  ,"9999999.99","SALDO>0","ABONA>=0 .AND. ABONA<=SALDO",Nil })

   bBl:= {|| .T.}

   tmpanti->(dbGoTop())
   if tmpanti->(!Eof()) .and. tSaldo>0
      tmpanti->(abmTabla(5,,23,,aDatos,2,{|| .F.},,{|| .F.},,bBl))
      tmpanti->(DBEval({|| tAbona+= abona,if(abona>0,aAdd(aResult,{nroanti,abona}),nil)}))
      if Round(tAbona,2)>xST
         error("Error en Total de Anticipos")
         nAnti:= 0
         aResult:= {}
         rta:= .f.
      else
         nAnti:= tAbona
         rta:= .t.
      endif
   else
      nAnti:= 0
      aResult:= {}
      rta:= .t.
   endif
   tmpanti->(nuse())
   fErase(tmpdbf)
else
   nAnti:= 0
   aResult:= {}
   rta:= .t.
endif
select (ca)
restore Screen From Scr
Return rta

Function valiabona()
local rta:= .t.
local rn:= recno()
if total>0
   if !(abona<=total .and. abona>=0)
      rta:= .f.
   endif
endif
if total<0
   if !(abona>=total .and. abona<=0)
      rta:= .f.
   endif
endif
if rta
   rta:= .f.
   if xtp==0
      if abona>0
         xtp:= tprov
         rta:= .t.
      else
         rta:= .t.
      endif
   else
      if tprov==xtp
         if abona==0
            //ver si no hay otro que se pague
            //si es asi poner xtp en 0
            dbGoTop()
            locate for abona<>0
            if !found()
               xtp:= 0
            endif
            dbgoto(rn)
         endif
         rta:= .t.
      else
         if abona==0
            rta:= .t.
         else
            rta:= .f.
         endif
      endif
   endif
endif
return rta

Procedure totPag()
local xr:= row()
local xc:= col()
local rn:= recno()
local tabo:= 0
sum all abona to tabo
dbgoto(rn)
nRecu(0,1,4,70)
say("PROVEEDOR.:"+STR(proveed->id)+"-"+proveed->nombre,1,2)
say("TIPO GASTO:"+STR(CTA)+"-"+DCTA,2,2)
say("TIPO PROV.:"+STR(TPROV)+"-"+DTP,3,2)
nRecu(22,40,24,70)
say("Total: $"+str(tabo,10,2),23,43)
setpos(xr,xc)
Return

Function salCompra(xprov,xletra,xsuc,xnro)
local rta:= 0
local cFact:= xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8)
ctaprov->(dbSetOrder(1))
ctaprov->(dbSeek(str(xprov,10)+cfact,.f.))
while ctaprov->(!Eof() .and. prov_id==xprov .and. nrocomp==cfact)
   rta+= ctaprov->(debe-haber)
   ctaprov->(dbSkip())
   work()
enddo
Return rta

Function CalcRete(xprov)
local xpagos:= 0
local _xrec:= {}
local _xiva:= 0
local _xrete:= 0

local spagos:= 0
local _siva:= 0
local _srete:= 0

return {0,0,0,0,0,0}

/*
//anulado por pedido del contador mawas. casi que ni se uso.
//esto sirve para calcular las retenciones acumuladas por los pagos en el mes


   //estos son los pagos de cuenta corriente sobre las facturas
   compras->(dbsetorder(1))   
   opago->(dbsetorder(1))
   ctaprov->(dbsetorder(1))
   ctaprov->(dbseek(str(xprov,10),.f.))
   while ctaprov->(!eof() .and. prov_id==xprov)
      if ctaprov->nroop<>0 
         if opago->(dbseek(ctaprov->nroop,.f.))
	    if !opago->anulada .and. opago->fecha>=fstday(mydate()) .and. opago->fecha<=lstday(mydate())
	       if opago->tret=="S"
	          //servicios
   	          spagos+= ctaprov->(haber-debe)
	       else
   	          xpagos+= ctaprov->(haber-debe)
	       endif
	       //fijarse que no lo reste mas de una ves
	       if opago->reten>0
	          if ascan(_xrec,{|x| x==opago->(recno())})==0
   	             aAdd(_xrec,opago->(recno()))
   	             if opago->tret=="S"
 	                _srete+= opago->reten
		     else
 	                _xrete+= opago->reten
		     endif
		  endif
	       endif	
	       _comp:= left(ctaprov->nrocomp,1)+str(val(substr(ctaprov->nrocomp,3,4)),4)+str(val(substr(ctaprov->nrocomp,8,8)),8)
	       if compras->(dbseek(str(xprov,10)+_comp,.f.))
  	          if compras->(total-saldo)==0
   	             if opago->tret=="S"
  	                spagos-= compras->(iva+iva_adi)
	   	        _siva+= compras->(iva+iva_adi)
		     else
	                xpagos-= compras->(iva+iva_adi)
		        _xiva+= compras->(iva+iva_adi)
		     endif
		  endif
	       endif	       
	    endif
	 endif
      endif
      ctaprov->(dbskip())
   enddo

   
  // Error("Retencion Acumulada: "+str(_xrete,10,2),"Neto: "+str(xpagos,10,2),"IVA: "+str(_xiva,10,2))
return {xpagos,_xiva,_xrete,spagos,_siva,_srete}
*/

function valicuit(c,valiempty)
local rta:= .f.
local s:= ""
local v1:= 0
local v2
local v3
local i
local m:= {5,4,3,2,7,6,5,4,3,2}

ifnil(@valiempty,.t.)

s:= strtran(c,"-","")
s:= strtran(s,".","")
s:= strtran(s," ","")

if len(s)==0
    if valiempty
        return .t.
    else
		return .f.
    endif
endif

if len(alltrim(s))==11
   for i:= 1 to 10
      v1+= val(substr(s,i,1))*m[i]
   endfor
   v2:= mod(v1,11)
   v3:= 11-v2
   do case
   case v3==11
      v3:= 0
   case v3==10
      v3:= 9
   endcase
   if v3==val(substr(s,11,1))
      rta:= .t.
   else
      rta:= .f.
      Error("Error en CUIT")
   endif
endif
return rta

																														            break 

Function ayucuit(x,xprov,xfirma)
local rta:= .f.
local r:= .f.
if len(alltrim(x))==13
   rta:= .t.
   r:= proveed->(cmpreturn(x,,3,.f.))
   if !r
      xprov:= -1
      xfirma:= space(35)
   else
      xprov:= proveed->id
      xfirma:= proveed->nombre
   endif
endif
return rta

Function _pAyuIva(lCondIva,lCondicionIva)
if lCondIva>=1 .and. lCondIva<=len(lCondicionIva)
   Return .t.
else
   lCondIva:= Confirm("Seleccione",lCondicionIva,5,50,"M")
   Return .f.
endif

Function veropsinprocesar()
rr:= 6
aOp:= {}
opago->(dbsetorder(2))
if opago->(dbseek(dtos(mydate()),.f.,.t.))
    while opago->(!bof() .and. fecha==mydate())
	if opago->codint==7 .and. !opago->anulada .and. empty(opago->fecegr)
	    aAdd(aOp,opago->(recno()))
    	    _total:= opago->(efectivo+recgas+anticipo+descuento+chprop+chterc)
	    srendi:= " "
	    if rendi->(cmpreturn(opago->id,,2,.f.))
		srendi:= rendi->status
	    endif
    	    @ rr,6 Say srendi+" "+opago->(str(id,6)+" "+firma+" "+compr+" "+detalle+" "+str(_total,10,2)+" "+n_whoami(supervisor)) color "W+/B"
    	    rr++
	    if rr==maxrow()
	       exit
	    endif
	endif
	opago->(dbskip(-1))
    enddo
endif
return aOp

Function borraop(aOP,_bs)
local aStr:= {}
local i
local xop
local xid

if empty(aOP)
   Error("No hay ordenes para anular")
   return
endif

restscreen(6,6,maxrow()-1,maxcol()-1,_bs)

for i:= 1 to len(aOP)
    opago->(dbgoto(aOP[i]))
    _total:= opago->(efectivo+recgas+anticipo+descuento+chprop+chterc)
    aAdd(aStr,opago->(str(id)+" "+firma+" "+compr+" "+detalle+" "+str(_total,10,2)))
endfor

xop:= confirm("Anular:",aStr,5,5,"M")

if xop==0
   return
endif
opago->(dbgoto(aOP[xop]))

////////////////////
//bloque copiado del procedure anulaop()
////////////////////
   xtotefe:= 0
   xtotefe:= opago->efectivo
   @ 9,6 Say "Efectivo: "+str(xtotefe,10,2)
   @10,6 Say "Ch.Prop.: "+str(opago->chprop,10,2)
   @11,6 Say "Ch.Terc.: "+str(opago->chterc,10,2)
   xxrecno:= 0
   xrcompra:= 0
   xxcant:= 0
   xid:= opago->id
   auxerror:= .f.
   if compras->(cmpreturn(str(xid,10),,4,.f.))
      //es la entrega de una factura de compras
      //anulo la factura y los saldos en cta.cte. si es que no hay otros pagos
      //
      xxcant:= 0
      xxok:= .f.
      compras->(dbsetorder(4))
      while compras->(!eof() .and. opago==xid)
         xxFact:= compras->(str(prov_id)+letra+'-'+strzero(prefijo,4)+'-'+strzero(nrocomp,8))
         if xxfact==opago->(str(prov_id)+compr) .and. abs(compras->total-opago->(chprop+chterc+efectivo+anticipo+reten))<=0.01
	    xxok:= .t.
	    xrcompra:= compras->(recno())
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
	    auxxerror:= .t.
         endcase
      endif
   endif
   if !auxerror .and. confirm("Confirma anulacion:",{"Si","No"})==1
      opago->(nrlock())
      opago->anulada:= .t.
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
      if xrcompra>0
         compras->(dbgoto(xrcompra))
         compras->(nrlock())
         compras->(dbDelete())
         if xxrecno>0
            ctaprov->(dbGoto(xxrecno))
            ctaprov->(nrlock())
            ctaprov->(dbDelete())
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
////////////////////
restscreen(6,6,maxrow()-1,maxcol()-1,_bs)
return

function iibbexento(_alic,xcuit)
local _cuit:= val(strtran(xcuit,"-",""))
_alic:= 0
if alic->(dbseek(str(_cuit,11)+"R"+dtos(fstday(mydate())),.f.))
	_alic:= alic->alicuota/100
else
	_alic:= 0.035
endif
return _alic==0


Function CargaCompras()
local scr:= saveScreen()
local aChProp:= {}
local aChTerc:= {}
local xcta2:= 0
local xprovrn
local xord
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
select rendi
set filter to userid==n_userid() //este filtro es para que las rendiciones sean por usuario
if rendi->(dbseek(dtos(myDate())+"A",.f.,.t.))
   if rendi->tipo=="E"
      _op:= 2
      Error("Continua cargando con una rendicion en Efectivo")
   else
      _op:= 3
      Error("Continua cargando con una rendicion por Debitos")
   endif
else
   _op:= Confirm("Seleccione",{"Carga Normal","Rendicion","Debito"})
endif
select rendi
set filter to
esrendi:= _op==2
esbanco:= _op==3
esnormal:= _op==1
if _op==0
   return
endif
xprov:= 0
xfirma:= space(35)
xcuit:= space(13)
xperi:= strtran(str(month(fstday(myDate())-1),2)+"/"+str(year(fstday(myDate())-1),4)," ","0")
select proveed
set filter to default<>"N"
While .t.   
   nRecu(2,5,maxrow(),maxcol())
   _bs:= savescreen(6,6,maxrow()-1,maxcol()-1)
   aOP:= veropsinprocesar()
   do case
   case esrendi
      @ 2,30 Say "RENDICION EN EFECTIVO"
   case esbanco    
      @ 2,30 Say "RENDICION DE DEBITOS-"
   otherwise
      @ 2,30 Say "----ORDEN DE PAGO----"
   endcase
   /* 9/8/2022
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= xprov==-1 .or. ayuprov(@xprov),xfirma:=if(xprov==-1,Space(35),proveed->nombre),xcuit:=if(xprov==-1,space(13),proveed->cuit) ,say(xfirma,4,14),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when xprov==-1 valid !empty(xfirma)
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when xprov==-1 valid valicuit(xcuit)
   */
   xcuit:= space(13)
   xfirma:= space(35)
   xprov:= -1
   @ 3,6 Say "Proveedor:" color "W+/B"
   @ 4,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" valid valicuit(xcuit) .or. empty(alltrim(strtran(xcuit,"-","")))
   @ 5,6 Say "Nombre:" color "W+/B" 
   if len(aOP)>0
      @ 3,50 Say "ALT+B - borra compra mal registrada" color "W+/B"
      ok_alt_b:= setkey(K_ALT_B,{|| borraop(aOP,_bs)})
   else
      @ 3,50 Say "                                   " color "W+/B"
   endif
   read
   @ 3,50 Say "                                   " color "W+/B"
   if len(aOP)>0
      setkey(K_ALT_B,ok_alt_b)
   endif
   restscreen(6,6,maxrow()-1,maxcol()-1,_bs)
   if lastkey()==27
      exit
   endif
   if empty(alltrim(strtran(xcuit,"-","")))
      xprov:= 0
      if ayuprov(@xprov)
         //si no cargo ningun cuit ... voy a la ayuda
         xfirma:= proveed->nombre
         xcuit:= proveed->cuit
         say(str(xprov,10),3,17)
         say(xcuit,4,12)
         say(xfirma,5,14)
      else
         xprov:= -1
         //esc es un nuevo proveedor
      endif
   else
      //cargo con cuit //ya viene validado
      if proveed->(cmpreturn(xcuit,,3,.f.))
         xfirma := proveed->nombre
         xcuit:= proveed->cuit
         xprov:= proveed->id
         say(str(xprov,10),3,17)
         say(xcuit,4,12)
         say(xfirma,5,14)
      else
         //si no existe es un proveedor nuevo
         xprov:= -1
      endif
   endif
   //ver si el cuit es valido
   if xprov>0
      if !valicuit(xcuit) //para prevenir del archivo de proveedores si el cuit esta ok
         @ 4,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" valid valicuit(xcuit)
         read
         if lastkey()==27
            loop
         endif
         proveed->(nrlock())
         proveed->cuit:= xcuit
         proveed->(dbunlock())
         proveed->(dbcommit())
      endif
   endif
   if !empty(strtran(xcuit,"-",""))
      //si el cuit no esta vacio...
      //controlar si hay otros proveedores con este cuit
      aID:= {}
      aProve:= {}
      aRec:= {}
      xdef:= 0
      xxdef:= 0
      xprovrn:= proveed->(recno())      
      xord:= proveed->(indexord())
      proveed->(dbsetorder(3)) //por cuit
      proveed->(dbseek(xcuit,.f.))
      while proveed->(!eof() .and. cuit==xcuit) 
         aAdd(aID,proveed->id)
         aAdd(aRec,proveed->(recno()))
         aAdd(aProve,if(proveed->default=="S","*** ","    ")+proveed->(str(id)+" "+nombre+" "+cuit))
         if proveed->default=="S"
            xxdef:= len(aProve)
         endif
         if xprov==proveed->id
            xdef:= len(aProve)
         endif
         proveed->(dbskip())
      enddo   
      if xxdef<>0
         xdef:= xxdef
      endif
      proveed->(dbsetorder(xord))
      proveed->(dbgoto(xprovrn))
      if xprov>0
         if len(aProve)>1
            //elegir cual es el correcto
            error("HAY OTROS PROVEEDORES CON ESTE CUIT","ELIJA CUAL ES EL CORRECTO")
            xop:= confirm("Elija proveedor correcto:",aProve,5,5,"M",,xdef)
            if xop>0
               if alltrim(n_WhoAmi())<>"ISAAC"
                  for i:= 1 to len(aRec)
                     proveed->(dbgoto(aRec[i]))
                     proveed->(nrlock())
                     if i==xop 
                        proveed->default := "S"
                     else
                        proveed->default := "N"
                     endif
                     proveed->(dbunlock())
                     proveed->(dbcommit())
                     //acaaaaaaaaaaaaaaaa
                     if i<>xop
                        //pasar todo a la cuenta del default
                        //compras->prov_id //ordenado por str(prov_id)+....
                        //ctaprov->prov_id //ordenado por str(prov_id)
                        //provanti->prov_id //ordenado por str(prov_id)
                        //opago->prov_id .... 
                        vieid:= aID[i]
                        newid:= aID[xop]
                        auxrec:= {}
                        compras->(dbsetorder(1))
                        compras->(dbseek(str(vieid,10),.f.))
                        while compras->(!eof() .and. prov_id==vieid)
                           aAdd(auxrec,compras->(recno()))
                           compras->(dbskip())
                        enddo
                        for x:= 1 to len(auxrec)
                           compras->(dbgoto(auxrec[x]))
                           compras->(nrlock())
                           compras->prov_id:= newid
                        end for
                        auxrec:= {}
                        ctaprov->(dbsetorder(1))
                        ctaprov->(dbseek(str(vieid,10),.f.))
                        while ctaprov->(!eof() .and. prov_id==vieid)
                           aAdd(auxrec,ctaprov->(recno()))
                           ctaprov->(dbskip())
                        enddo
                        for x:= 1 to len(auxrec)
                           ctaprov->(dbgoto(auxrec[x]))
                           ctaprov->(nrlock())
                           ctaprov->prov_id:= newid
                        endfor
                        auxrec:= {}
                        provanti->(dbsetorder(1))
                        provanti->(dbseek(str(vieid,10),.f.))
                        while provanti->(!eof() .and. prov_id==vieid)
                           aAdd(auxrec,provanti->(recno()))
                           provanti->(dbskip())
                        enddo
                        for x:= 1 to len(auxrec)
                           provanti->(dbgoto(auxrec[x]))
                           provanti->(nrlock())
                           provanti->prov_id:= newid
                        end for
                        auxrec:= {}
                        select opago
                        set filter to prov_id==vieid
                        dbgotop()
                        while !eof()
                           aAdd(auxrec,opago->(recno()))
                           opago->(dbskip())
                        enddo
                        set filter to
                        for x:= 1 to len(auxrec)
                           opago->(dbgoto(auxrec[x]))
                           opago->(nrlock())
                           opago->prov_id:= newid
                        end for
                     endif
                  endfor
                  dbunlockall()
                  dbcommitall()
               endif
               proveed->(dbgoto(aRec[xop]))
               xprov:= proveed->id
               xfirma:= proveed->nombre
               say(str(xprov,10),3,17)
               say(xcuit,4,12)
               say(xfirma,5,14)     
            endif    
         endif
      else
         if len(aProve)>0
            //elegir cual es el correcto
            if len(aProve)==1
               xop:= 1
            else
               error("HAY OTROS PROVEEDORES CON ESTE CUIT","ELIJA CUAL ES EL CORRECTO")
               xop:= confirm("Elija proveedor correcto:",aProve,5,5,"M",,xdef)
            endif
            if xop>0
               if alltrim(n_WhoAmi())<>"ISAAC"
                  for i:= 1 to len(aRec)
                     proveed->(dbgoto(aRec[i]))
                     proveed->(nrlock())
                     if i==xop 
                        proveed->default := "S"
                     else
                        proveed->default := "N"
                     endif
                     proveed->(dbunlock())
                     proveed->(dbcommit())
                     //acaaaaaaaaaaaaaaaa
                     if i<>xop
                        //pasar todo a la cuenta del default
                        //compras->prov_id //ordenado por str(prov_id)+....
                        //ctaprov->prov_id //ordenado por str(prov_id)
                        //provanti->prov_id //ordenado por str(prov_id)
                        //opago->prov_id .... 
                        vieid:= aID[i]
                        newid:= aID[xop]
                        auxrec:= {}
                        compras->(dbsetorder(1))
                        compras->(dbseek(str(vieid,10),.f.))
                        while compras->(!eof() .and. prov_id==vieid)
                           aAdd(auxrec,compras->(recno()))
                           compras->(dbskip())
                        enddo
                        for x:= 1 to len(auxrec)
                           compras->(dbgoto(auxrec[x]))
                           compras->(nrlock())
                           compras->prov_id:= newid
                        end for
                        auxrec:= {}
                        ctaprov->(dbsetorder(1))
                        ctaprov->(dbseek(str(vieid,10),.f.))
                        while ctaprov->(!eof() .and. prov_id==vieid)
                           aAdd(auxrec,ctaprov->(recno()))
                           ctaprov->(dbskip())
                        enddo
                        for x:= 1 to len(auxrec)
                           ctaprov->(dbgoto(auxrec[x]))
                           ctaprov->(nrlock())
                           ctaprov->prov_id:= newid
                        end for
                        auxrec:= {}
                        provanti->(dbsetorder(1))
                        provanti->(dbseek(str(vieid,10),.f.))
                        while provanti->(!eof() .and. prov_id==vieid)
                           aAdd(auxrec,provanti->(recno()))
                           provanti->(dbskip())
                        enddo
                        for x:= 1 to len(auxrec)
                           provanti->(dbgoto(auxrec[x]))
                           provanti->(nrlock())
                           provanti->prov_id:= newid
                        end for
                        auxrec:= {}
                        select opago
                        set filter to prov_id==vieid
                        dbgotop()
                        while !eof()
                           aAdd(auxrec,opago->(recno()))
                           opago->(dbskip())
                        enddo
                        set filter to
                        for x:= 1 to len(auxrec)
                           opago->(dbgoto(auxrec[x]))
                           opago->(nrlock())
                           opago->prov_id:= newid
                        end for
                     endif
                  endfor
                  dbunlockall()
                  dbcommitall()
               endif
               proveed->(dbgoto(aRec[xop]))
               xfirma:= proveed->nombre
               xprov:= proveed->id
               say(str(xprov,10),3,17)
               say(xcuit,4,12)
               say(xfirma,5,14)     
            else
               error("NO PUEDO CARGAR CON -1","SI EL PROVEEDOR YA ESTA CARGADO")
               loop
            endif    
         else
            //este proveedor no existe cargarlo
            if confirm("Este proveedor no existe. Carga?",{"Si","No"})==1
               auxscr:= savescreen()
               xingbru:= space(13)
               xdomicilio:= space(35)
               xlocalidad:= space(20)
               xprovincia:= space(20)
               xtelefono:= space(20)
               xemail:= space(50)
               xtiporesp:= 0
               nrecu(5,5,15,70)
               @ 6,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" valid !empty(xfirma)
               @ 7,6 Say "Cuit: "+xcuit
               @ 8,6 Say "ING.BRUTOS:" get xingbru 
               @ 9,6 Say "DOMICILIO:" get xdomicilio Picture "@!"
               @10,6 Say "LOCALIDAD:" get xlocalidad Picture "@!"
               @11,6 Say "PROVINCIA:" get xprovincia Picture "@!"
               @12,6 Say "TELEFONO:" get xtelefono Picture "@!"
               @13,6 Say "EMAIL:" get xemail 
               @14,6 Say "TIPO CONTRIBUYENTE:" get xtiporesp Picture "9" valid _pAyuIva(@xTipoResp,CondicionIva)
               read
               restore screen from auxscr
               if lastkey()==13
                  xprov:= proveed->(nuevoid())
                  proveed->(ndbappend())
                  proveed->id:= xprov
                  proveed->nombre:= xfirma
                  proveed->cuit:= xcuit
                  proveed->ingbru:= xingbru
                  proveed->escliente:= .f.
                  proveed->domicilio:= xdomicilio
                  proveed->localidad:= xlocalidad
                  proveed->provincia:= xprovincia
                  proveed->tiporesp:= xtiporesp
                  proveed->telefono:= xtelefono
                  proveed->email:= xemail
                  say(str(xprov,10),3,17)
                  say(xcuit,4,12)
                  say(xfirma,5,14)     
               else
                  loop
               endif
            else
               loop
            endif	    
         endif
      endif
   endif

   if xprov==-1
      @ 5,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" valid !empty(xfirma)
      read
      if lastkey()==27
         Loop
      endif
   endif
   
   //sumar todos los pagos de este mes a este proveedor.
   aRete:= CalcRete(xprov)
   
   //{xpagos,_xiva,_xrete}
   xpagos:= aRete[1]
   _xiva:= aRete[2]
   _xrete:= aRete[3]

   spagos:= aRete[4]
   _siva:= aRete[5]
   _srete:= aRete[6]
   
   xletra:= "A"
   xsuc:= 0
   xnro:= 0
   xfecha:= myDate()
   xtc:= 1
   xtotalb:= 0
   xneto:= 0
   xiva:= 0
   xneto27:= 0
   xiva27:= 0
   xneto105:= 0
   xiva105:= 0
   xivaadi:= 0
   xperc:= 0
   xpib:= 0
   ximpint:= 0
   xexento:= 0
   xibmuni:= 0
   xtotal:= 0
   xCta:= 0
   xCta2:= 914
   xVto:= ctod('')
   xPFD:= ctod('')
   xPFH:= ctod('')
   while .t.
      aTipoGto:= {}
      sTipoGto:= {}
      xPFD:= ctod('')
      xPFH:= ctod('')
      xCuota:= 0
      xconc:= space(25)
      nChProp:= 0
      nChTerc:= 0
      nEfec:= 0
      nSaldo:= 0
      nRetIIBB:= 0
      nRete:= 0
      tiporete:= " "
      nAnti:= 0

      //agregado el 16/03/2021
      xtotalb:= 0
      xneto:= 0
      xiva:= 0
      xneto27:= 0
      xiva27:= 0
      xneto105:= 0
      xiva105:= 0
      xivaadi:= 0
      xperc:= 0
      xpib:= 0
      ximpint:= 0
      xexento:= 0
      xibmuni:= 0
      xtotal:= 0
      xCta:= 0
      xCta2:= 914
      xVto:= ctod('')
      xPFD:= ctod('')
      xPFH:= ctod('')
      //fin de agregado


      aChProp:= {}
      aChTerc:= {}
      cCta:= space(10)
      cCH:= space(10)
      if xprov==-1
         xletra:= "B"
      else
         compras->(dbsetorder(1)) //str(prov_id)
         if compras->(dbseek(str(xprov,10),.f.))
            _fechault:= compras->fecha
            _compult:= compras->(letra+strzero(prefijo,5)+"-"+strzero(nrocomp,8))
            _montoult:= compras->total
            _recno:= compras->(recno())
            xcta:= compras->tipogas
            if !empty(compras->ctadev)
               xcta2:= compras->ctadev
            endif
            aAdd(aTipoGto,{xcta,1})
            tipogas->(dbseek(xcta,.f.))
            aAdd(sTipoGto,tipogas->descrip)
            while compras->(!eof() .and. prov_id==xprov)
               if _fechault<=compras->fecha
                  _fechault:= compras->fecha
                  _compult:= compras->(letra+strzero(prefijo,5)+"-"+strzero(nrocomp,8))
                  _montoult:= compras->total
               endif
               if compras->(recno())>_recno
                  _recno:= compras->(recno())
                  xcta:= compras->tipogas
                  _pos:= ascan(atipogto,{|x| x[1]==xcta})
                  if _pos==0
                     aAdd(aTipoGto,{xcta,1})
                     tipogas->(dbseek(xcta,.f.))
                     aAdd(sTipoGto,tipogas->descrip)
                  else
                     aTipoGto[_pos,2]++
                  endif
                  if !empty(compras->ctadev)
                     xcta2:= compras->ctadev
                  endif
               endif
               compras->(dbskip())
            enddo
            xcta:= 0
            xmax:= 0
            for _pos:= 1 to len(atipogto)
               if atipogto[_pos,2]>xmax
                  xmax:= atipogto[_pos,2]
               endif
            end for
            @8,30 Say "Ult.Comp: "+dtoc(_fechault)+" "+_compult+" "+str(_montoult,12,2)
         endif
      endif
      xServPers:= space(15)
      servpers->(dbsetorder(2))
      if servpers->(dbseek(str(xprov,10),.f.))
         @10,30 Say "ID:" color "W+/B" get xServPers valid ayuSubCuentas(@xServPers,xprov)
      endif	 
      xdif:= 0
      xtot:= 0
      @10, 6 Say "Fecha:" color "W+/B" get xfecha valid !empty(xfecha) .and. xFecha<=myDate()
      @11, 6 Say "Tipo Comp.:" color "W+/B" get xtc Picture "99" valid {||x:= ayutc(@xtc),say(vertc(xtc),11,21),x}
      @12, 6 Say "Comprobante:" color "W+/B" get xletra Picture "!" valid xletra$"ABCML" when xprov>0
      @12,21 Get xsuc Picture "99999" valid xsuc>=0 when xprov>0 
      @12,27 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. valifac(xprov,xfecha,xletra,xsuc,xnro,xcuit)) when xprov>0 
      @12,40 Say "Total Comp.:" color "W+/B" get xtot Picture "9999999.99" valid valitotalcomp(xtot)
      @13, 6 Say "Neto 21%:" color "W+/B" get xneto   Picture "9999999.99" valid xneto>=0 when xtotalb==0
      @14, 6 Say "IVA  21%:" color "W+/B" get xiva    Picture "9999999.99" valid valiIva(@xneto,xiva,21,13,16) when wiva(21)
      @13,28 Say "27%:" color "W+/B" get xneto27   Picture "9999999.99" valid xneto27>=0 when xtotalb==0
      @14,28 Say "27%:" color "W+/B" get xiva27    Picture "9999999.99" valid valiIva(@xneto27,xiva27,27,13,33) when wiva(27)
      @13,44 Say "10,5%:" color "W+/B" get xneto105   Picture "9999999.99" valid xneto105>=0 when xtotalb==0
      @14,44 Say "10,5%:" color "W+/B" get xiva105    Picture "9999999.99" valid valiIva(@xneto105,xiva105,10.5,13,51) when wiva(10.5)
      @16, 6 Say "Ret./Perc.:" color "W+/B" get xperc   Picture "9999999.99" valid (xperc>=0 .and. calcdif()>=0) .or. lastkey()==K_UP   when wiva(0)
      @17, 6 Say "Per.In.Br.:" color "W+/B" get xpib    Picture "9999999.99" valid (xpib>=0 .and. calcdif()>=0) .or. lastkey()==K_UP    when wiva(0)
      @18, 6 Say "Imp.Int...:" color "W+/B" get ximpint Picture "9999999.99" valid (ximpint>=0 .and. calcdif()>=0) .or. lastkey()==K_UP when wiva(0)
      @19, 6 Say "IngBr.Muni:" color "W+/B" get xibmuni Picture "9999999.99" valid (xibmuni>=0 .and. calcdif()>=0) .or. lastkey()==K_UP when wiva(0)
      @20, 6 Say "Exento....:" color "W+/B" get xexento Picture "9999999.99" valid (xexento>=0 .and. calcdif()==0) .or. lastkey()==K_UP when {|| wiva(0),.f.}

      @21, 6 Say "Total.....:" color "W+/B"
      @22, 6 Say "Cuenta:" color "W+/B" get xCta Picture "99999" valid {|| xx:= ayugastos(xCta,"E",aTipoGto,sTipoGto), xconc:= padr(tipogas->descrip,25),xx}
      @23, 6 Say "Concepto:" color "W+/B" get xconc Picture "@!" valid !empty(xconc)

      if esnormal
         if xprov>0
            @15,30 Say "Saldo...:" get nSaldo  Picture "9999999.99" when {|| nSaldo:= Round(xTotal-(nChTerc+nChProp+nEfec),2),.t.}
            nRetIIBB:= 0
            _alic:= 0
            if !iibbexento(@_alic,proveed->cuit)
               @15,55 Say "Ret.IIBB:" get nRetIIBB  Picture "9999999.99" when {|| nRetIIBB:= (max(if(xTotal-nSaldo>0,(xtotal-nSaldo)-(xiva+xivaadi),0)-3000,0)*_alic),.t.}
            endif
            @16,30 Say "Ret(B/S):" get tipoRete   Picture "!" valid tipoRete$"BS"
            @16,55 Say "Retenc..:" get nRete   Picture "9999999.99" when {|| nRete:= if(tipoRete=="S",(max(sPagos+if(xTotal-nSaldo>0,(xtotal-nSaldo)-(xiva+xivaadi),0)-paramret->basrg_serv,0)*paramret->porrg_serv)-_srete,(max(xPagos+if(xTotal-nSaldo>0,(xtotal-nSaldo)-(xiva+xivaadi),0)-paramret->basrg_comp,0)*paramret->porrg_comp)-_xrete), nRete:= if(tiporete=="B",if(nRete<paramret->minrg_comp,0,nRete),if(nRete<paramret->minrg_serv,0,nRete)),.t.}
         else
            nSaldo:= 0
            nRetIIBB:= 0
            nRete:= 0
         endif
         @17,30 Say "Chq.Prop:" get nCHProp Picture "9999999.99"  when {|| nChProp:= if(aTComp[xtc,2]>0,xTotal-(nEfec+nChTerc+nSaldo+nAnti+nRete+nRetIIBB),0),aTComp[xtc,2]>0} valid nChProp>=0
         @17,55 Say "N§ Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh,@cCta)
         @18,55 Say "  Cta:" get cCta Picture "@!" valid ayuBancos(@cCta) when nchprop>0 .and. !empty(cCh)
         @18,30 Say "Chq.Ter.:" get nCHTerc Picture "9999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,xTotal-(nEfec+nChProp+nSaldo+nAnti+nRete+nRetIIBB),@aChTerc) when {|| nChTerc:= if(aTComp[xtc,2]>0,xTotal-(nEfec+nChProp+nSaldo+nAnti+nRete+nRetIIBB),0),aTComp[xtc,2]>0}
         @19,30 Say "Efectivo:" get nEfec   Picture "9999999.99" when {|| nEfec:= xTotal-(nChTerc+nChProp+nSaldo+nAnti+nRete+nRetIIBB),.t.}
         if xprov>0
            @20,30 Say "Anticipo:" get nAnti   Picture "9999999.99" when {|| nAnti:= xTotal-(nChTerc+nChProp+nEfec+nSaldo+nRete+nRetIIBB),.t.}
         else
            nAnti:= 0
         endif
      endif
      bancook:= .f.
      if esbanco                  
         @17,55 Say "N§ Ch:" get cCh Picture "@!" when {|| nchprop:= xtotal,.t.} valid {|| bancook:= chProp(nCHProp,@aChProp,@cCh,@cCta), bancook }
         @18,55 Say "  Cta:" get cCta Picture "@!" valid ayuBancos(@cCta) when !empty(cCh)
      endif

      @24,6 Say "Vencimiento:"  color "W+/B" get xvto valid !empty(xvto) .and. xvto >= xfecha when nsaldo<>0 .or. !empty(xservpers)
      @24,30 Say "Cuenta:" color "W+/B" get xCta2 Picture "99999" valid ayugastos(xCta2,"E") when nsaldo<>0
      if servpers->(dbseek(str(xprov,10),.f.)) .and. xprov>0
         @ 25,6 Say "Cuota:" Get xCUOTA Picture "9" valid ayuservcta(@xcuota)
      endif      
      xopcion:= 1
      xrecord:= 0
      __lista:= getlist
      read
      servpers->(dbsetorder(1))
      if esbanco
         if !bancook
            exit
         endif
      else
         if lastkey()<>13
            exit
         endif
      endif
      if !empty(xservpers)
         xpfd:= fstday(xvto)
         do case
         case xcuota==0
            //mensual
            xpfh:= lstday(xpfd)
         case xcuota==1
            //anual el periodo termina en diciembre
            xpfh:= ctod("31/12/"+str(year(xpfd),4))
         case xcuota==2
            //semestral el periodo termina en junio o diciembre
            if month(xpfd)>6
               xpfh:= ctod("31/12/"+str(year(xpfd),4))
            else   
               xpfh:= ctod("30/06/"+str(year(xpfd),4))
            endif   	 
         case xcuota==3
            //cuatrimestral el periodo termina en abril, agosto o diciembre
            do case
            case month(xpfd)<=4
               xpfh:= ctod("30/04/"+str(year(xpfd),4))
            case month(xpfd)>4 .and. month(xpfd)<=8
               xpfh:= ctod("31/08/"+str(year(xpfd),4))
            otherwise
               xpfh:= ctod("31/12/"+str(year(xpfd),4))
            endcase
         case xcuota==4
            //trimestral el periodo termina en marzo, junio, septiembre, o diciembre
            do case
            case month(xpfd)<=3
               xpfh:= ctod("31/03/"+str(year(xpfd),4))
            case month(xpfd)>3 .and. month(xpfd)<=6
               xpfh:= ctod("30/06/"+str(year(xpfd),4))
            case month(xpfd)>6 .and. month(xpfd)<=9
               xpfh:= ctod("30/09/"+str(year(xpfd),4))
            otherwise
               xpfh:= ctod("31/12/"+str(year(xpfd),4))
            endcase
         case xcuota==5
            //bimestral feb abr 
            do case
            case month(xpfd)<=2
               xpfh:= lstday(ctod("28/02/"+str(year(xpfd),4)))
            case month(xpfd)>2 .and. month(xpfd)<=4
               xpfh:= ctod("30/04/"+str(year(xpfd),4))
            case month(xpfd)>4 .and. month(xpfd)<=6
               xpfh:= ctod("30/06/"+str(year(xpfd),4))
            case month(xpfd)>6 .and. month(xpfd)<=8
               xpfh:= ctod("31/08/"+str(year(xpfd),4))
            case month(xpfd)>8 .and. month(xpfd)<=10
               xpfh:= ctod("31/10/"+str(year(xpfd),4))
            otherwise
               xpfh:= ctod("31/12/"+str(year(xpfd),4))
            endcase
         endcase      
      endif

      if esrendi
         nEfec:= xTotal
      endif

      xperi:= strtran(str(month(xFecha),2)+"/"+str(year(xFecha),4)," ","0")
      if fstday(xFecha) <= param->cierrecomp
         //si el libro esta cerrado
         //poner en el libro abierto
         xfecic:= lstday(param->cierrecomp)+1
         xperi:= strtran(str(month(xFecic),2)+"/"+str(year(xFecic),4)," ","0")
         Error("Cargando para libro IVA Compras "+xperi)
      endif
      if nEfec<>0
         if esnormal
            aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
         else
            if esrendi
               aFP:= {nEfec,0,nEfec,0,0,0,0,0,0,0,0,0,0,0,0}
            endif
            if esbanco
               aFP:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
            endif
         endif
         if empty(aFP)
            Loop
         endif
      else
         aFP:= {}
      endif
      if confirm("Confirma datos",{"Si","No"})==1
         nCHProp := round(nCHProp,2)
         nCHTerc := round(nCHTerc,2)
         nEfec   := round(nEfec,2)
         nAnti   := round(nAnti,2)
         if nCHProp<>0 .or. nCHTerc<>0 .or. nEfec<>0 .or. nAnti<>0
            //hago orden de pago
            do case
            case esrendi .or. esbanco
               select rendi	
               set filter to userid==n_userid() //este filtro es para que las rendiciones sean por usuario
               if rendi->(dbseek(dtos(myDate())+"A",.f.,.t.))
                  xid:= rendi->opago
               else
                  xid:= ActRecurso(45)
                  rendi->(ndbappend())
                  rendi->fecha:= myDate()
                  rendi->hora:= time()
                  rendi->opago:= xid
                  rendi->status:= "A"
                  if esrendi
                     rendi->tipo:= "E"
                  endif
                  if esbanco
                     rendi->tipo:= "B"
                  endif
                  rendi->userid:= n_userid()
					rendi->(dbunlock())
					rendi->(dbcommit())
               endif
               select rendi
               set filter to
            otherwise
               xid:= ActRecurso(45)
            endcase
         else
            xid:= 0
         endif
         cFact:= xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8)
         xsigno:= aTComp[xtc,2]
         compras->(ndbAppend())
         compras->prov_id:=xprov
         compras->razonsoc:= xfirma
         compras->cuit:= xcuit
         compras->tipogas:= xcta
         if round(nSaldo,2)<>0
            compras->ctadev:= xcta2
            compras->VTO:= xvto
         endif
         compras->deta:= xconc
         compras->PERIODO:= ctod("01/"+xperi)
         compras->FECHA:= xfecha
         compras->TIPOCOM_ID:= xtc
         compras->LETRA:= xletra
         compras->PREFIJO:= xsuc
         compras->NROCOMP:= xnro
         compras->NETO:= xneto*xsigno
         compras->IVA:= xiva*xsigno
         compras->NETO27:= xneto27*xsigno
         compras->IVA27:= xiva27*xsigno
         compras->NETO105:= xneto105*xsigno
         compras->IVA105:= xiva105*xsigno
         compras->IVA_ADI:= xivaadi*xsigno
         compras->PERC_RET:= xperc*xsigno
         compras->PERC_IB:= xpib*xsigno
         compras->IMP_INT:= ximpint*xsigno
         compras->EXENTO:= xexento*xsigno
         compras->IBMUNI:= xibmuni*xsigno
         compras->TOTAL:= xtotal*xsigno
         compras->SALDO:= nSaldo*xsigno
         compras->OPAGO:= xid
         compras->USERID:= n_userid()
         compras->SERVPERS:= xServPers
         compras->PFD:= xpfd
         compras->PFH:= xpfh
         compras->date:= myDate()
         compras->time:= time()
		   compras->(dbunlock())
		   compras->(dbcommit())
         if round(nSaldo,2)<>0
            //grabo la cuenta corriente
            ctaprov->(ndbAppend())
            ctaprov->codint  := 1
            ctaprov->prov_id := xprov
            ctaprov->nrocomp := cFact
            ctaprov->fecha   := xfecha
            ctaprov->VTO     := xvto
            ctaprov->date    := myDate()
            ctaprov->ctadev  := xcta2
            if xsigno>0
               ctaprov->debe    := nSaldo
            else
               ctaprov->haber   := nSaldo
            endif
			ctaprov->(dbunlock())
			ctaprov->(dbcommit())

         endif
         if xid<>0
            //grabo e imprimo la op de un gasto varios
            opago->(ndbAppend())
            opago->supervisor:= n_userid()
            opago->codint:= 7 //orden de pago por gastos varios con factura
            opago->tipogas:= xcta
            opago->id:= xid
            opago->compr:= xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8)
            opago->fecha:= myDate()
            opago->firma:= xfirma
            opago->detalle:= xconc
            if nEfec<>0
               opago->efectivo:= nEfec*xsigno
               opago->pesos := aFP[3]*xsigno
               opago->dolar := aFP[4]*xsigno
               opago->bonos := aFP[5]*xsigno
               opago->lecop := aFP[14]*xsigno
               //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
            endif
            opago->chprop:= nchprop
            opago->chterc:= nChTerc
            opago->tret:= tipoRete
            opago->reten:= nRete
            if nRetIIBB>0
               opago->retIIBB:= nRetIIBB
               opago->numret:= getlastret()+1
            endif
            opago->saldocta:= nSaldo*xsigno
            opago->anticipo := nAnti*xsigno
            opago->prov_id:= xprov
            opago->servpers:= xservpers
			   opago->(dbunlock())
			   opago->(dbcommit())
            if nchprop>0
               if !empty(cCh)
                  aChProp:= {}
                  aAdd(aChProp,{cCh,cCta,nchprop,myDate()})
               endif
               //grabo cheques propios
               for i:= 1 to len(aChProp)
                  mae_bank->(ndbAppend())
                  mae_bank->NROCTABAN       := aChProp[i,2]
                  mae_bank->NROCHEQUE       := aChProp[i,1]
                  mae_bank->VTOCHEQUE       := aChProp[i,4]
                  mae_bank->FECEMISION      := myDate()
                  mae_bank->IMPORTECHE      := aChProp[i,3]
                  mae_bank->NROOP           := xid
                  mae_bank->FIRMA           := xfirma
				      mae_bank->(dbunlock())
				      mae_bank->(dbcommit())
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
                  //nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE)
                  //CtaBan->NroInt := nInterno
                  //cambio a confirmacion de orden de pago
				      ctaban->(dbunlock())
				      ctaban->(dbcommit())
               end for
            endif
            if nchterc>0
               //grabo salida cheques terc
               for i:= 1 to len(aChTerc)
                  xpagoacta:= .f.
                  xPAC:= 0
                  cheq_Ter->(dbGoto(aChTerc[i,3]))
                  cheq_ter->(nrlock())
                  if abs(aChTerc[i,2]-aChTerc[i,8])<=0.01
                     aChTerc[i,8]:= 0
                  endif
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
                  if xPAC <> 0
                     //registrar el pago a cuenta
                     chtpac->(ndbAppend())
                     chtpac->nrocheque := cheq_ter->nrocheque
                     chtpac->nroop     := xid
                     chtpac->fecha     := myDate()
                     chtpac->importe   := xPAC
                     chtpac->pagosant  := cheq_ter->pagoacta
					      chtpac->(dbunlock())
					      chtpac->(dbcommit())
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
					cheq_ter->(dbunlock())
					cheq_ter->(dbcommit())
               end for
            endif
            if esnormal
               StartPrn(.f.,1)
               ? nExpande(empresa)
               ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
               ? nNegrita("                                      Fecha "+dtoc(myDate()))
               ?
               ? "Paguese a:",xfirma,if(!empty(xservpers)," ID:"+xservpers,"")
               ?
               ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
               ?
               ? "Forma de Pago:   Efectivo:",str(nEfec*xsigno,12,2)
               if !empty(opago->pesos)
                  ? "                         -> En Pesos:",str(opago->pesos,14,2)
               endif
               if !empty(opago->dolar)
                  ? "                         -> En Dolar:",str(opago->dolar,14,2)
               endif
               if !empty(opago->bonos)
                  ? "                         -> En LECOR:",str(opago->bonos,14,2)
               endif
               if !empty(opago->lecop)
                  ? "                         -> En LECOP:",str(opago->lecop,14,2)
               endif
               ? "          Cheques Propios:",str(nchprop,12,2)
               ? "      Cheques de Terceros:",str(nchterc,12,2)
               ? "         Saldo en Cta.Cte:",str(nSaldo*xsigno,12,2),"  Vto:",xvto
               if nAnti<>0
                  ? "                Anticipos:",str(nAnti*xsigno,12,2)
               endif
               if nRete<>0
                  ? "                Retencion:",str(nRete,12,2)
                  if tiporete=="S"
                     ?? " (Servicios)"
                  else
                     ?? " (Bienes)"
                  endif
               endif
               if nRetIIBB<>0
                  ? "         Retencion II.BB.:",str(nRetIIBB,12,2)
               endif
               ? "                    Total:",str((nEfec*xsigno)+nchprop+nchterc+nRete+nRetIIBB+(nSaldo*xsigno)+(nAnti*xsigno),12,2)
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
                     xpac:= 0
                     cheq_Ter->(dbGoto(aChTerc[i,3]))
                     if cheq_Ter->pagoacta<>0
                        xpac:= xImpo
                     endif
                     ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_Ter->importe_ch,10,2),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(cheq_ter->nrofactura)
                     if cheq_ter->dev_che
                        ?? " (Cheque Devuelto)"
                     endif
                     if xPAC<>0
                        ? "                     Pago a cuenta"
                        ? "    Importe Cheque:",Str(cheq_Ter->importe_ch,14,2)
                        ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,14,2)
                        ? "     Pago a Cuenta:",Str(xPAC,14,2)
                        ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),14,2)
                     endif
                  end for
               endif
               if nchprop<>0
                  ? "Detalle de Cheques Propios:"
                  for i:= 1 to len(aChProp)
                     ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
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
               PrintReten(tiporete)
               eject
               EndPrn(1,.f.)
            else
               if confirm("Cierra Rendicion",{"No","Si"})==2
                  if esrendi .or. esbanco
                     rendi->(nrlock())
                     rendi->status:= "C"
					      rendi->(dbunlock())
					      rendi->(dbcommit())
                  endif
                  StartPrn(.f.,1)
                  ? nExpande(empresa)
                  ? nNegrita("                                  O.Pago N§ "+alltrim(str(xid,10)))
                  ? nNegrita("                                      Fecha "+dtoc(myDate()))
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
                  opago->(dbSeek(xid,.f.))
                  while opago->(!Eof() .and. id==xid)
                     if opago->anulada
                        ? opago->compr,"ANULADO"
                     else
                        setcomp(.t.)
                        if esrendi
                           ? opago->compr,opago->firma,opago->tipogas,opago->detalle,opago->efectivo,if(!empty(opago->servpers)," ID:"+opago->servpers,"")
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
                           ? opago->compr,opago->firma,opago->tipogas,opago->detalle,opago->chprop,if(!empty(opago->servpers)," ID:"+opago->servpers,"")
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
                     //buscar en maebank el detalle de los debitos
                     mae_bank->(dbsetorder(4))
                     mae_bank->(dbseek(str(xid,5),.f.))
                     while mae_bank->(!eof() .and. nroop==xid)
                        ? "           ",mae_bank->nroctaban,mae_bank->nrocheque,mae_bank->importeche,mae_bank->vtocheque
                        mae_bank->(dbskip())
                     enddo
                     mae_bank->(dbsetorder(1))
                     ? "                            Total Banco:",str(xtotbanco,10,2)
                  endif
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
            endif
         endif
         dbunlockall()
         dbcommitall()
      endif
   enddo
enddo
select proveed
set filter to
restore Screen From Scr
return

function valitotalcomp(x)
local rta:= .f.
if x>0
	rta:= .t.
	if xletra$"BCL"
		xtotalb:= x
		xexento:= xtotalb
		xneto:= 0
		xiva:= 0
		xneto27:= 0
		xiva27:= 0
		xneto105:= 0
		xiva105:= 0
		xivaadi:= 0
		xpib:= 0
		ximpint:= 0
		xibmuni:= 0
	else
		xtotalb:= 0
      if abs(round(x,2)-round(xneto+xiva+xneto27+xiva27+xneto105+xiva105+xexento+xivaadi+xpib+ximpint+xibmuni,2))>0.001  
         xneto:= round(x/1.21,2)
         xiva:= x-xneto
         xneto27:= 0
         xiva27:= 0
         xneto105:= 0
         xiva105:= 0
         xexento:= 0
         xivaadi:= 0
         xpib:= 0
         ximpint:= 0
         xibmuni:= 0
      endif
	endif
endif
xtotal:= round(x,2)
say(str(xtotal,10,2),21,18)
return rta

Function ayuservcta(xcuota)
local rta:= .f.
local xop:= 0
xop:= confirm("Seleccione:",{"NORMAL",;
                             "CUOTA ANUAL",;
			     "CUOTA SEMESTRAL",;
			     "CUOTA CUATRIMESTRAL",;
			     "CUOTA TRIMESTRAL",;
			     "CUOTA BIMESTRAL"},5,5,"M")
if xop==0
   rta:= .f.
else
   rta:= .t.
   xcuota:= xop-1
endif	
Return rta

Function wpf(s,d,h)
compras->(dbsetorder(5))
if compras->(dbseek(s,.f.,.t.))
   d:= compras->pfh+1
   h:= d
endif 
compras->(dbsetorder(1))
Return .t.


Procedure ModiFact()
Local Scr:= SaveScreen()
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   xprov:= 0
   xfirma:= space(35)
   xcuit:= space(13)
   nRecu(1,5,24,95,"MODIFICACION DE COMPROBANTES")
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),xfirma:=proveed->nombre,xcuit:=proveed->cuit ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when .f.
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when .f.
   read
   if lastkey()==27
      exit
   endif
   xnewprov:= xprov
   @ 3,46 Say "Nuevo Prov:" color "W+/B" get xnewprov Picture "9999999999" valid {|| x:= ayuprov(@xnewprov),xfirma:=proveed->nombre,xcuit:=proveed->cuit ,say(xfirma,46,15),x}
   @ 4,46 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when .f.
   @ 5,46 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when .f.
   read
   if lastkey()==27
      loop
   endif
   xletra:= "A"
   xsuc:= 0
   xnro:= 0
   @ 6,6 Say "Comprobante:" color "W+/B" get xletra Picture "!" valid xletra$"ABCM"
   @ 6,21 Get xsuc Picture "99999" valid xsuc>=0
   @ 6,27 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,5)+str(xnro,8),,1,.f.)))
   xnletra:= "A"
   xnsuc:= 0
   xnnro:= 0
   @ 7,6 Say "Nuevo Comp.:" color "W+/B" get xnletra Picture "!" valid xnletra$"ABCM "
   @ 7,21 Get xnsuc Picture "99999" valid xnsuc>=0 when !empty(xnletra)
   @ 7,27 Get xnnro Picture "99999999" valid lastkey()==K_UP .or. (xnnro>0 .and. !compras->(cmpreturn(str(xnewprov,10)+xnletra+str(xnsuc,5)+str(xnnro,8),,1,.f.))) when !empty(xnletra)
   read
   if lastkey()==27
      Loop
   endif

   //si xnletra cambio es que estoy intentanto cambiar el numero de factura
   if xnletra<>" "
      //me fijo si el nuevo numero existe
      if compras->(cmpreturn(str(xnewprov,10)+xnletra+str(xnsuc,5)+str(xnnro,8),,1,.f.))
         Error("comprobante nuevo ya registrado")
         Loop
      endif
   else
      if xprov<>xnewprov
         xnletra:= xletra
         xnsuc:= xsuc
         xnnro:= xnro
         //no intento cambiar de numero pero si de proveedor 
         if compras->(cmpreturn(str(xnewprov,10)+xnletra+str(xnsuc,5)+str(xnnro,8),,1,.f.))
            Error("comprobante nuevo ya registrado")
            Loop
         endif
      endif
   endif      

   //me posiciono en el original
   if !compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,5)+str(xnro,8),,1,.f.))
      Error("comprobante no existe")
      Loop
   endif
   
   ///////////
   xtc:= compras->TIPOCOM_ID
   xsigno:= aTComp[xtc,2]
   xcta:= compras->tipogas
   xconc:= compras->deta
   xperi:= strtran(str(month(compras->PERIODO),2)+"/"+str(year(compras->PERIODO),4)," ","0")
   xfecha:= compras->FECHA
   xneto:= compras->NETO*xsigno
   xiva:= compras->IVA*xsigno
   xneto27:= compras->NETO27*xsigno
   xiva27:= compras->IVA27*xsigno
   xneto105:= compras->NETO105*xsigno
   xiva105:= compras->IVA105*xsigno
   xivaadi:= 0
   xperc:= compras->PERC_RET*xsigno
   xpib:= compras->PERC_IB*xsigno
 
   ximpint:= compras->IMP_INT*xsigno
   xexento:= compras->EXENTO*xsigno
   xibmuni:= compras->IBMUNI*xsigno
   xtotal:= compras->TOTAL*xsigno
   auxtotal:= xtotal
   xtotalb:= 0
   xtot:= xtotal

   auxop:= compras->opago

   ////////////////////////


   @10,6 Say "Fecha:" color "W+/B" get xfecha valid !empty(xfecha) .and. xFecha<=myDate()
   @11,6 Say "Tipo Comp.:" color "W+/B" get xtc Picture "99" valid {||x:= ayutc(@xtc),say(vertc(xtc),11,21),x}

   @12,40 Say "Total Comp.:" color "W+/B" get xtot Picture "9999999.99" when .f. //valid {|| valitotalcomp(xtot,aca),xtot==auxtotal}
   @13,6 Say "Neto 21%:" color "W+/B" get xneto   Picture "9999999.99" valid xneto>=0 when xtotalb==0
   @14,6 Say "IVA  21%:" color "W+/B" get xiva    Picture "9999999.99" valid valiIva(@xneto,xiva,21,13,16) when wiva(21)
   @13,28 Say "27%:" color "W+/B" get xneto27   Picture "9999999.99" valid xneto27>=0 when xtotalb==0
   @14,28 Say "27%:" color "W+/B" get xiva27    Picture "9999999.99" valid valiIva(@xneto27,xiva27,27,13,33) when wiva(27)
   @13,44 Say "10,5%:" color "W+/B" get xneto105   Picture "9999999.99" valid xneto105>=0 when xtotalb==0
   @14,44 Say "10,5%:" color "W+/B" get xiva105    Picture "9999999.99" valid valiIva(@xneto105,xiva105,10.5,13,51) when wiva(10.5)
   @16,6 Say "Ret./Perc.:" color "W+/B" get xperc   Picture "9999999.99" valid xperc>=0   when wiva(0)
   @17,6 Say "Per.In.Br.:" color "W+/B" get xpib    Picture "9999999.99" valid xpib>=0    when wiva(0)
   @18,6 Say "Imp.Int...:" color "W+/B" get ximpint Picture "9999999.99" valid ximpint>=0 when wiva(0)
   @19,6 Say "IngBr.Muni:" color "W+/B" get xibmuni Picture "9999999.99" valid xibmuni>=0 when wiva(0)
   @20,6 Say "Exento....:" color "W+/B" get xexento Picture "9999999.99" valid .t. when {|| wiva(0),.f.}

   @21,6 Say "Total.....:" color "W+/B"
   @22,6 Say "Cuenta:" color "W+/B" get xCta Picture "99999" valid {|| xx:= ayugastos(xCta,"E"), xconc:= padr(tipogas->descrip,25),xx}
   @23,6 Say "Concepto:" color "W+/B" get xconc Picture "@!" valid !empty(xconc)
   Read
   if lastkey()==27
      loop
   endif

   auxtotal:= round(xneto+xiva+xneto27+xiva27+xneto105+xiva105+xperc+xpib+ximpint+xibmuni+xexento,2)

   if round(xtotal,2)<>round(auxtotal,2)
      error("no se puede cambiar el monto total")
      Loop
   endif
   if aTComp[xtc,2] <> xsigno
      error("no se puede cambiar de signo")
      Loop
   endif

   xperi:= substr(dtoc(compras->PERIODO),4)
   if compras->PERIODO<param->cierrecomp
      Error("Libro cerrado")
      Loop
   endif

   xcm:= 0
   cFact:= xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8)
   if empty(xnletra)
      ModiNro:= .f.
      cNFact:= cFact
      xnletra:= xletra
      xnsuc:= xsuc
      xnnro:= xnro
   else
      ModiNro:= .t.
      cNFact:= xnletra+'-'+strzero(xnsuc,5)+'-'+strzero(xnnro,8)
   endif
   arec:= {}
   arecOp:= {}
   if ModiNro
      ctaprov->(dbSetOrder(1))
      ctaprov->(dbSeek(str(xprov,10)+cfact,.f.))
      while ctaprov->(!Eof() .and. prov_id==xprov .and. nrocomp==cfact)
         aadd(arec,ctaprov->(recno()))
         ctaprov->(dbSkip())
      enddo

      if auxop>0
         opago->(dbsetorder(1))
         if opago->(dbseek(auxop,.f.))
            while opago->(!eof() .and. id==auxop)
               if opago->compr==cfact
                  aAdd(arecOp,opago->(recno()))
               endif
               opago->(dbskip())
            enddo
         endif
      endif
   endif
   if confirm("Confirma Modificacion de Comprobante",{"Si","No"})==1
      compras->(nrlock())
      compras->prov_id:= xnewprov
      compras->razonsoc:= xfirma
      compras->cuit:= xcuit
      compras->LETRA:= xnletra
      compras->PREFIJO:= xnsuc
      compras->NROCOMP:= xnnro
      /////////////
      compras->tipogas:= xcta
      compras->deta:= xconc
      compras->FECHA:= xfecha
      compras->TIPOCOM_ID:= xtc
      compras->NETO:= xneto*xsigno
      compras->IVA:= xiva*xsigno
      compras->NETO27:= xneto27*xsigno
      compras->IVA27:= xiva27*xsigno
      compras->NETO105:= xneto105*xsigno
      compras->IVA105:= xiva105*xsigno
      compras->IVA_ADI:= 0
      compras->PERC_RET:= xperc*xsigno
      compras->PERC_IB:= xpib*xsigno
      compras->IMP_INT:= ximpint*xsigno
      compras->EXENTO:= xexento*xsigno
      compras->IBMUNI:= xibmuni*xsigno
      compras->TOTAL:= xtotal*xsigno
      compras->USERID:= n_userid()
      /////////////
      ctaprov->(dbSetOrder(1))
      for x:= 1 to len(arec)
         ctaprov->(dbgoto(arec[x]))
         ctaprov->(nrlock())
         ctaprov->prov_id:= xnewprov
         ctaprov->nrocomp:= cnfact
      endfor
      for x:= 1 to len(aRecOp)
         opago->(dbgoto(arecop[x]))
         opago->(nrlock())
         opago->prov_id:= xnewprov
         opago->compr:= cnfact
      endfor
      if compras->interno<>0
         //primero hago un contraasiento
         if fstday(compras->date)<>fstday(compras->periodo)
            //hay que asentar la compra con fecha del periodo del libro iva compras
            qfecha:= lstday(compras->periodo)
         else
            qfecha:= compras->date
         endif

         ContraAsiento(compras->Interno,qfecha)

         //compra ya traspasada a la tesoreria
         //corregir el asiento
		   afecha:= qfecha

         xInterno:= ActRecurso(47)
         xnota:= compras->(LETRA+"-"+strzero(prefijo)+"-"+strzero(nrocomp)+"/"+razonsoc)

         compras->interno:= xinterno

         aParam:= {}
         aAdd(aParam,{"INTERNO",xinterno})
	 	   aAdd(aParam,{"P1",compras->tipogas,afecha,0,compras->(neto+exento+neto27+neto105),xnota})
         aAdd(aParam,{"P2",17,afecha,0,compras->(iva+iva27+iva105),xnota})
         aAdd(aParam,{"P3",17,afecha,0,compras->iva_adi,xnota})
         aAdd(aParam,{"P4",382,afecha,0,compras->perc_ret,xnota})
         aAdd(aParam,{"P5",925,afecha,0,compras->perc_ib,xnota})
         aAdd(aParam,{"P6",903,afecha,0,compras->imp_int,xnota})
         aAdd(aParam,{"P7",913,afecha,0,compras->ibmuni,xnota}) 
         aAdd(aParam,{"P8",898,afecha,compras->(total-saldo),0,xnota})
         aAdd(aParam,{"P9",compras->ctadev,afecha,compras->saldo,0,xnota})
         qpr("MODIFACT",aParam)

      endif
      //compras->date:= myDate()
      //compras->time:= time()

      dbcommitall()
      dbunlockall()
      Error("comprobante modificado")
   endif
Enddo
Restore Screen From Scr

Return

Procedure AnulaFact()
Local Scr:= SaveScreen()
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   xprov:= 0
   xfirma:= space(35)
   xcuit:= space(13)
   nRecu(1,5,15,70,"ANULACION DE COMPROBANTES")
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),xfirma:=proveed->nombre,xcuit:=proveed->cuit ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when .f.
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when .f.
   read
   if lastkey()==27
      exit
   endif
   xletra:= "A"
   xsuc:= 0
   xnro:= 0
   @ 6,6 Say "Comprobante:" color "W+/B" get xletra Picture "!" valid xletra$"ABCM"
   @ 6,21 Get xsuc Picture "99999" valid xsuc>=0
   @ 6,27 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,5)+str(xnro,8),,1,.f.)))
   read
   if lastkey()==27
      Loop
   endif
   if !compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,5)+str(xnro,8),,1,.f.))
      Loop
   endif
   if compras->OPAGO>0
      error("para anular este comprobante","debe anular la orden","de pago N§"+str(compras->OPAGO))
      Loop
   endif
   xcm:= 0
   cFact:= xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8)
   ctaprov->(dbSetOrder(1))
   ctaprov->(dbSeek(str(xprov,10)+cfact,.f.))
   while ctaprov->(!Eof() .and. prov_id==xprov .and. nrocomp==cfact)
      xcm++
      ctaprov->(dbSkip())
   enddo
   if xcm>1
      Error("Comprobante registra movimientos en cuenta corriente")
      Loop
   endif
   if confirm("Confirma Anulacion de Comprobante",{"Si","No"})==1
      if compras->interno<>0
         MenDesde("compra ya traspasada a la tesoreria","Anular Traspaso dia: "+dtoc(compras->date),"y espere unos minutos. sin cerrar esta pantalla")
         //deberia reprocesar este dia completo... en arqueo de ese dia y en tesoreria tambien
         while compras->interno<>0
            @ 1,1 Say compras->interno
         enddo
         MenHasta()
      endif   
      compras->(nrlock())
      compras->(dbDelete())
      ctaprov->(dbSetOrder(1))
      ctaprov->(dbSeek(str(xprov,10)+cfact,.f.))
      ctaprov->(nrlock())
      ctaprov->(dbDelete())
      dbcommitall()
      dbunlockall()
      Error("comprobante eliminado")
   endif
Enddo
Restore Screen From Scr
Return

Function CargaInicFact()
local scr:= saveScreen()
local aChProp:= {}
local aChTerc:= {}
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP") .or. alltrim(n_WhoAmi())=="JAVIER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xsolocta:= .t.
xprov:= 0
xfirma:= space(35)
xcuit:= space(13)
While .t.
   nRecu(2,5,23,75)
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),xfirma:=proveed->nombre,xcuit:=proveed->cuit ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when .f.
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when .f.
   read
   if lastkey()==27
      exit
   endif
   xletra:= "A"
   xsuc:= 0
   xnro:= 0
   xfecha:= myDate()
   xtc:= 1
   xtotalb:= 0
   xneto:= 0
   xiva:= 0
   xivaadi:= 0
   xperc:= 0
   xpib:= 0
   ximpint:= 0
   xexento:= 0
   xtotal:= 0
   xCta:= 0
   xVto:= ctod('')
   while .t.
      xconc:= space(25)
      nChProp:= 0
      nChTerc:= 0
      nEfec:= 0
      nSaldo:= 0
      aChProp:= {}
      aChTerc:= {}
      cCta:= space(10)
      cCH:= space(10)
      @10,6 Say "Fecha:" color "W+/B" get xfecha valid !empty(xfecha) .and. xFecha<=myDate()
      @11,6 Say "Tipo Comp.:" color "W+/B" get xtc Picture "99" valid {||x:= ayutc(@xtc),say(vertc(xtc),11,21),x}
      @12,6 Say "Comprobante:" color "W+/B" get xletra Picture "!" valid xletra$"ABCM"
      @12,21 Get xsuc Picture "99999" valid xsuc>=0
      @12,27 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. valifac(xprov,xfecha,xletra,xsuc,xnro,xcuit))
      @13,6 Say "Total Comp:" color "W+/B" get xtotalb Picture "9999999.99" valid xtotalb>0
      @20,6 Say "Cuenta:" color "W+/B" get xCta Picture "99999" valid {|| xx:= ayugastos(xCta,"E"), xconc:= padr(tipogas->descrip,25),xx}
      @21,6 Say "Concepto:" color "W+/B" get xconc Picture "@!" valid !empty(xconc)
      @22,6 Say "Vencimiento:"  color "W+/B" get xvto valid !empty(xvto) .and. xvto >= xfecha when nsaldo<>0 .or. xsolocta
      xopcion:= 1
      xrecord:= 0
      __lista:= getlist
      read
      if lastkey()==27
         exit
      endif
      if xsolocta
         xexento:= xtotalb
         xtotal:= xtotalb
         nSaldo:= xtotal
      endif
      if confirm("Confirma datos",{"Si","No"})==1
         xid:= 0
         cFact:= xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8)
         xsigno:= aTComp[xtc,2]
         compras->(ndbAppend())
         compras->prov_id:=xprov
         compras->razonsoc:= xfirma
         compras->cuit:= xcuit
         compras->tipogas:= xcta
         compras->deta:= xconc
         compras->PERIODO:= ctod("01/01/2000")
         compras->FECHA:= xfecha
         compras->TIPOCOM_ID:= xtc
         compras->ctadev:= 980
         compras->LETRA:= xletra
         compras->PREFIJO:= xsuc
         compras->NROCOMP:= xnro
         compras->NETO:= xneto*xsigno
         compras->IVA:= xiva*xsigno
         compras->IVA_ADI:= xivaadi*xsigno
         compras->PERC_RET:= xperc*xsigno
         compras->PERC_IB:= xpib*xsigno
         compras->IMP_INT:= ximpint*xsigno
         compras->EXENTO:= xexento*xsigno
         compras->TOTAL:= xtotal*xsigno
         compras->SALDO:= nSaldo*xsigno
         compras->OPAGO:= xid
         compras->VTO:= xvto
         compras->USERID:= n_userid()
         compras->date:= ctod("01/01/2000")
         compras->time:= "00:00:00"
         //grabo la cuenta corriente
         ctaprov->(ndbAppend())
         ctaprov->codint  := 1
         ctaprov->prov_id := xprov
         ctaprov->nrocomp := cFact
         ctaprov->fecha   := xfecha
         ctaprov->VTO     := xvto
         ctaprov->date    := ctod("01/01/2000")
         ctaprov->ctadev  := 980
         if xsigno>0
            ctaprov->debe    := nSaldo
         else
            ctaprov->haber   := nSaldo
         endif
         dbunlockall()
         dbcommitall()
      endif
   enddo
enddo
restore Screen From Scr
return

Function valiIva(_neto,_iva,xalic,xrow,xcol)
   local rta:= .t.
   local auxdif:= 0
   if _neto==0 
      if _iva>0
         _neto := round(_iva/(xalic/100),2)
         auxdif:= abs(xtot-(_neto+_iva))
         if auxdif<1
            _neto := xtot-_iva
         endif
         @ xrow,xcol say str(_neto,10,2)
      else
         if _iva<0
            rta:= .f.
         endif
      endif
   else
      rta:= abs(round(_neto*(xalic/100),2)-_iva)<=1
      if !rta
         if _iva>0
            _neto := round(_iva/(xalic/100),2)
            auxdif:= abs(xtot-(_neto+_iva))
            if auxdif<1
               _neto := xtot-_iva
            endif   
            @ xrow,xcol say str(_neto,10,2)
            rta:= .t.
         endif
      else
         auxdif:= abs(xtot-(_neto+_iva))
         if auxdif<1
            _neto := xtot-_iva
            @ xrow,xcol say str(_neto,10,2)
            rta:= .t.
         endif   
      endif
   endif
return rta

function calcdif()
   xdif:= round(xtot-(xneto+xiva+xneto27+xiva27+xneto105+xiva105+xivaadi+xperc+xpib+ximpint+xibmuni),2)
   if xdif<>0
      say("Dif: "+str(xdif,10,2),12,65)
   else
      say(space(15),12,65)
   endif
return round(xdif,2)

Function wiva(xalic)
//xalic 21 10.5 27
if xtotalb==0
	do case
	case xalic==21
		xiva:= round(xneto*(xalic/100),2)
	case xalic==27
		xiva27:= round(xneto27*(xalic/100),2)
	case xalic==10.5
		xiva105:= round(xneto105*(xalic/100),2)
	end case
	xtotal:= xtot
	xexento:= xtot-(xneto+xiva+xneto27+xiva27+xneto105+xiva105+xivaadi+xperc+xpib+ximpint+xibmuni)
   xdif:= 0
   if xexento<0
      xdif:= round(xexento,2)
      xexento:= 0
   endif
	say(str(xexento,10,2),20,18)
	say(str(xtotal,10,2),21,18)
   if xdif<>0
      say("Dif: "+str(xdif,10,2),12,65)
   else
      say(space(15),12,65)
   endif
endif
return xtotalb==0

Function ayuprov(x)
local ca:= select()
local rta:= .f.
if x==0
   if ayuda2("ID ENTIDAD        CUIT","STR(ID)+'|'+NOMBRE+'|'+CUIT",,"proveed",{{"Nombre:",2},{"CUIT..:",3},{"C¢digo:",1}})
      x:= proveed->id
      rta:= .t.
   else
      rta:= .f.
   endif
else
   if proveed->(cmpreturn(x,,1,.f.))
      rta:= .t.
   else
      rta:= .f.
   endif
endif
return rta

Function existefac(xprov,xletra,xsuc,xnro)
local rta:= .t.
if compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,5)+str(xnro,8),,1,.f.))
   rta:= .t.
else
   rta:= .f.
endif
return rta


Function valifac(xprov,xfecha,xletra,xsuc,xnro,xcuit)
local rta:= .t.
local xcomp:= ""
local xsaldo:= 0
local xop:= ""
if compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,5)+str(xnro,8),,1,.f.))
   if xprov==-1
      While compras->(!Eof() .and. prov_id==xprov .and. letra==xletra .and. prefijo==xsuc .and. nrocomp==xnro)
         if compras->cuit==xcuit
            error("Comprobante ya registrado","con fecha "+dtoc(compras->fecha))
            rta:= .f.
            exit
         endif
         compras->(dbSkip())
      enddo
   else
      xcomp:= xletra+"-"+strzero(xsuc,5)+"-"+strzero(xnro,8)
      if compras->opago<>0
         xop:= alltrim(str(compras->opago))+", "
      else
         xop:= ""
      endif
      xsaldo:= compras->saldo
      if ctaprov->(dbseek(str(xprov,10)+xcomp,.f.))
         xsaldo:= 0
         while ctaprov->(!eof() .and. prov_id==xprov .and. nrocomp==xcomp)
	    xsaldo+= ctaprov->(debe-haber)
	    if ctaprov->codint==2
	       xop+= alltrim(str(ctaprov->nroop))+", "
	    endif
	    ctaprov->(dbskip())
	 enddo
	 xop:= left(xop,len(xop)-2)
	 if !empty(alltrim(xop))
	    xop:= "OP: "+xop
	 endif
	 if !empty(xsaldo)
	    xOp+= " Saldo: "+alltrim(str(xsaldo,10,2))
         endif
      endif      
      error("Comprobante ya registrado","con fecha "+dtoc(compras->fecha),xop)
      rta:= .f.
   endif
endif
return rta

Function ayutc(x)
if x>=1 .and. x<=len(aTipoComp)
   Return .t.
else
   x:= Confirm("Seleccione",aTipoComp,5,50,"M")
   Return x>0
endif
return .t.

Function vertc(x)
local rta:= "     "
if x>0 .and. x<=len(aTComp)
   rta:= aTComp[x,1]
endif
Return rta

Function vertc3419(x,l)
local rta:= "99"
Local aTC3419:={{"FACT.",1},;
                {"N.CR.",-1},;
                {"N.DB.",1},;
                {"TCK. ",1},;
                {"P.CAJ",1},;
                {"RECI.",1},;
                {"LIQ. ",1}}
do case
case x==1
   do case
   case l=="A"
      rta:= "01"
   case l=="B"
      rta:= "06"
   case l=="C"
      rta:= "11"
   endcase
case x==2
   do case
   case l=="A"
      rta:= "03"
   case l=="B"
      rta:= "08"
   case l=="C"
      rta:= "13"
   endcase
case x==3
   do case
   case l=="A"
      rta:= "02"
   case l=="B"
      rta:= "07"
   case l=="C"
      rta:= "12"
   endcase
case x==4
   rta:= "39"
case x==5
   rta:= "39"
case x==6
   do case
   case l=="A"
      rta:= "04"
   case l=="B"
      rta:= "09"
   case l=="C"
      rta:= "15"
   endcase
case x==7
   rta:= "39"
endcase
Return rta

Function BuscaComp()
local ca:= select()
local xop
select compras
Set Filter to prov_id==xprov .and. PERIODO==ctod("01/"+xperi)
if ayuda2("  COMPROBANTE    FECHA   PROVEEDOR                  TOTAL","LETRA+'-'+STRTRAN(STR(PREFIJO)+'-'+STR(NROCOMP),' ','0')+'|'+DTOC(FECHA)+'|'+verProv(prov_id)+'|'+str(total)",,"COMPRAS",{{"Fecha:",2,dtos(ctod("01/"+xperi))}})
   xrecord:= compras->(recno())
   xfecha:= compras->FECHA
   xtc   :=  compras->TIPOCOM_ID
   xsigno:= aTComp[xtc,2]
   xletra:= compras->LETRA
   xsuc:= compras->PREFIJO
   xnro:= compras->NROCOMP
   xneto:= compras->NETO*xsigno
   xiva:= compras->IVA*xsigno
   xivaadi:= compras->IVA_ADI*xsigno
   xperc:= compras->PERC_RET*xsigno
   xpib:= compras->PERC_IB*xsigno
   ximpint:= compras->IMP_INT*xsigno
   xexento:= compras->EXENTO*xsigno
   xtotal:= compras->TOTAL*xsigno
   say(proveed->nombre,11,15)
   say(str(xtotal,10,2),19,18)
   ReDrawGet(__Lista)
   xop:= confirm("Seleccione:",{"Modificar","Borrar"})
   if xop==0
      xopcion:= 1
   else
      xopcion:= xop+1
   endif
   if xop==2
      ReadKill(.t.)
   endif
endif
Set Filter to
select (ca)
return

Function verprov(x)
return proveed->(cmpreturn(x,{|| nombre},1,.f.))

Procedure lst_ivacompras2()
local scr:= saveScreen()
local fec1
local fec2
marg:= space(3)
xcli:= 0
xperi:= strtran(str(month(fstday(myDate())-1),2)+"/"+str(year(fstday(myDate())-1),4)," ","0")
xperi2:= xperi
While .t.
   h2:= 1
   nRecu(5,5,22,75)
   @ 8,6 Say "Periodo:" color "W+/B" get xperi  Picture "99/9999" valid !empty(ctod("01/"+xperi))
   @ 9,6 Say "Periodo:" color "W+/B" get xperi2  Picture "99/9999" valid !empty(ctod("01/"+xperi2))
   @10,6 Say "Hoja Desde:" color "W+/B" get h2 Picture "999999" valid h2>0
   read
   if lastkey()==27
      exit
   endif
   if ctod("01/"+xperi)>param->cierrecomp .and. xperi==strtran(str(month(fstday(myDate())-1),2)+"/"+str(year(fstday(myDate())-1),4)," ","0")
      if confirm("Cierra el libro de "+xperi+"?",{"No","Si"})==2
         xcambia:= .f.
         if day(mydate())<15
	         if confirm("Seguro de cerrar el iva de "+xperi+" antes del dia 15",{"No","SI"})==2
	            xcambia:= .t.
	         endif
	      else
	         xcambia:= .t.
	      endif
	      if xcambia
            param->(nrlock())
            param->cierrecomp:= ctod("01/"+xperi)
            param->(dbcommit())
            param->(dbunlock())
	      endif
      endif
   endif
   h:= 1
   startprn(,1)
   titivacomp(@h,@h2,xperi,marg)
   fec1:= ctod("01/"+xperi)
   fec2:= ctod("01/"+xperi2)
   while fec1<=fec2
      xneto:= 0
      xiva:= 0
      xiva_adi:= 0
      xperc_ret:= 0
      xpib:= 0
      ximp_int:= 0
      xexento:= 0
      xtotal:= 0
      h:= 1
      xxcol:= 0
      xxop:= 1 //Confirm("Formato ASCII Resol.3419?",{"No","Si"})
      if xxop==0
         Loop
      endif
      dano:= year(fec1)
      dmes:= month(fec1)
      proveed->(dbSetOrder(1))
      compras->(dbSetOrder(2))
      compras->(dbSeek(dtos(fec1),.f.))
      while compras->(!Eof() .and. periodo==fec1)
         if compras->prov_id > 0 .and. compras->letra<>"L"
            proveed->(dbSeek(compras->prov_id,.f.))
            ? marg,strzero(dmes,2)+"/"+strzero(dano,4),proveed->nombre,proveed->cuit,VerTr(proveed->tiporesp),;
               compras->fecha,vertc(compras->tipocom_id),compras->letra+"-"+strtran(str(compras->prefijo,5)," ","0")+"-"+strtran(str(compras->nrocomp,8)," ","0")
            xxcol:= pcol()
            ?? "",compras->neto,compras->iva,compras->iva_adi,compras->perc_ret,compras->perc_ib,compras->imp_int,compras->exento,compras->total
            xneto += compras->neto
            xiva += compras->iva
            xiva_adi += compras->iva_adi
            xperc_ret += compras->perc_ret
            xpib += compras->perc_ib
            ximp_int += compras->imp_int
            xexento += compras->exento
            xtotal += compras->total
         endif
         compras->(dbSkip())
      enddo
      ? marg,"        TOTAL GRL.",space(xxcol-12-len(marg)),str(xneto,10,2),str(xiva,10,2),str(xiva_adi,10,2),str(xperc_ret,10,2),str(xpib,10,2),str(ximp_int,10,2),str(xexento,10,2),str(xtotal,10,2)
      fec1:= lstday(fec1)+1
   enddo
   EndPrn(,,,,,'./ivacompras.txt') //"LPT2")
enddo
restore Screen From Scr
return

Procedure lst_ivacompras()
local scr:= saveScreen()
marg:= space(3)
xcli:= 0
xperi:= strtran(str(month(fstday(myDate())-1),2)+"/"+str(year(fstday(myDate())-1),4)," ","0")
while .t.
	h2:= 1
	nRecu(5,5,22,75)
	@ 8,6 Say "Periodo:" color "W+/B" get xperi  Picture "99/9999" valid !empty(ctod("01/"+xperi))
	@ 9,6 Say "Hoja Desde:" color "W+/B" get h2 Picture "999999" valid h2>0
	read
	if lastkey()==27
		exit
	endif
	if ctod("01/"+xperi)>param->cierrecomp .and. xperi==strtran(str(month(fstday(myDate())-1),2)+"/"+str(year(fstday(myDate())-1),4)," ","0")
		if confirm("Cierra el libro de "+xperi+"?",{"No","Si"})==2
			xcambia:= .f.
			if day(mydate())<15
				if confirm("Seguro de cerrar el iva de "+xperi+" antes del dia 15",{"No","SI"})==2
					xcambia:= .t.
				endif
			else
				xcambia:= .t.
			endif
			if xcambia
				param->(nrlock())
				param->cierrecomp:= ctod("01/"+xperi)
				param->(dbcommit())
				param->(dbunlock())
			endif
		endif
	endif
	xneto:= 0
	xiva:= 0
	xiva_adi:= 0
	xperc_ret:= 0
	xpib:= 0
	ximp_int:= 0
	xibmuni:= 0
	xexento:= 0
	xtotal:= 0
	h:= 1
	xxcol:= 0
	xxop:= 1
	dano:= year(ctod("01/"+xperi))
	dmes:= month(ctod("01/"+xperi))
	startprn(.f.,1) //.f.
	setOrientation(1)
    _netos21:= _netos0:= _netos105:= _netos27:= _netose:= 0
    _iva21:= _iva0:= _iva105:= _iva27:= _ivae:= 0
	proveed->(dbSetOrder(1))
	compras->(dbSetOrder(2))
	compras->(dbSeek(dtos(ctod("01/"+xperi)),.f.))
	while compras->(!Eof() .and. periodo==ctod("01/"+xperi))
		if compras->prov_id > 0 .and. compras->letra<>"L"
			titivacomp(@h,@h2,xperi,marg)
			proveed->(dbSeek(compras->prov_id,.f.))
			setcomp(.t.)
			? proveed->nombre,proveed->cuit,VerTr(proveed->tiporesp),;
				compras->fecha,vertc(compras->tipocom_id),compras->letra+"-"+strtran(str(compras->prefijo,5)," ","0")+"-"+strtran(str(compras->nrocomp,8)," ","0")
			xxcol:= pcol()
		   if compras->iva<>0
				_aux:= round(compras->iva/compras->neto*100,1)
		   else
				_aux:= 0
		   endif
         _aux2:= ""
         _aux3:= " "
         cneto0:= 0
         cneto21:= 0
         civa21:= 0
         cneto105:= 0
         civa105:= 0
         cneto27:= 0
         civa27:= 0
         cnetoe:= 0
         civae:= 0		    
         do case
         case _aux==0
            _Netos0+= compras->neto
            cneto0:= compras->neto
         case _aux==21
            _Netos21+= compras->neto
            _iva21+= compras->iva
            cneto21:= compras->neto
            civa21:= compras->iva
         case _aux==10.5
            _Netos105+= compras->neto
            _iva105+= compras->iva
            cneto105:= compras->neto
            civa105:= compras->iva
         case _aux==27
            _Netos27+= compras->neto
            _iva27+= compras->iva
            cneto27:= compras->neto
            civa27:= compras->iva
         otherwise
            _aux2:= alltrim(str(_aux,10,2))
            _aux3:= "*"
            _Netose+= compras->neto
            _ivae+= compras->iva
            cnetoe:= compras->neto
            civae:= compras->iva
         endcase
         cneto27+= compras->neto27
         civa27+= compras->iva27
         cneto105+= compras->neto105
         civa105+= compras->iva105
         _netos27+= compras->neto27
         _iva27+= compras->iva27
         _netos105+= compras->neto105
         _iva105+= compras->iva105

			aAl:= {}
			if cneto21<>0
				aAdd(aAL,{"  21%",str(cneto21,11,2),str(civa21,10,2)})
			endif
			if cneto27<>0
				aAdd(aAL,{"  27%",str(cneto27,11,2),str(civa27,10,2)})
			endif
			if cneto105<>0
				aAdd(aAL,{"10,5%",str(cneto105,11,2),str(civa105,10,2)})
			endif
			if cnetoe<>0
				aAdd(aAL,{"****%",str(cnetoe,11,2),str(civae,10,2)})
			endif
			if cneto0<>0
				aAdd(aAL,{"   0%",str(cneto0,11,2),str(0,10,2)})
			endif
			if len(aAl)==0
				aAdd(aAL,{"   0%",str(0,11,2),str(0,10,2)})
			endif

			?? aAl[1,1],aAl[1,2],aAl[1,3],str(compras->iva_adi,7,2),str(compras->perc_ret,9,2),str(compras->perc_ib,9,2),str(compras->imp_int,8,2),str(compras->ibmuni,9,2),str(compras->exento,10,2),compras->total,_aux2
			for a:= 2 to len(aAl)
				? space(xxcol)+aAl[a,1],aAl[a,2],aAl[a,3]
			end for
         setcomp(.f.)
			xneto += compras->(neto+neto27+neto105)
			xiva += compras->(iva+iva27+iva105)
			xiva_adi += compras->iva_adi
			xperc_ret += compras->perc_ret
			xpib += compras->perc_ib
			ximp_int += compras->imp_int
			xibmuni += compras->ibmuni
			xexento += compras->exento
			xtotal += compras->total
		endif
		compras->(dbSkip())
	enddo
	setcomp(.t.)
   ? "----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
	? "TOTAL GRL.",space(xxcol-len(marg)-4),str(xneto,12,2),str(xiva,10,2),str(xiva_adi,7,2),str(xperc_ret,9,2),str(xpib,9,2),str(ximp_int,8,2),str(xibmuni,9,2),str(xexento,10,2),str(xtotal,14,2)
   ? "----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
	? "        NETO ALIC.         IVA"
	? str(_netos0,12,2)," 0.00%",str(0,10,2)
	? str(_netos105,12,2),"10.50%",str(_iva105,10,2)
	? str(_netos21,12,2),"21.00%",str(_iva21,10,2)
	? str(_netos27,12,2),"27.00%",str(_iva27,10,2)
	? str(_netose,12,2),"ERROR%",str(_ivae,10,2)
	setcomp(.f.)
	eject
	ferase("ivacompras.pdf")
	endprn(1,.f.,,,,,.t.,,"ivacompras.pdf")
	if file("ivacompras.pdf")
		__run("chmod 777 ivacompras.pdf")
		__run("evince ivacompras.pdf")
        if confirm("Envia mail al Estudio Contable",{"Si","No"})==1
			__run('php -f /var/www/phpmailer/mailivacompras.php')
    	    error("iva compras enviado al Estudio Contable por mail","mailivacompras.php")
		endif
	endif
enddo
restore Screen From Scr
return

Procedure titivacomp(h,h2,xp,marg)
if h==1 .or. prow()>38
   if h>1
      eject
   endif
   h++
   ? "LISTADO DE I.V.A. COMPRAS                                  HOJA N§",str(h2++,6)
   ? "EMPRESA:",empresa
   ? "PERIODO:",nNegrita(xp)
   SetComp(.t.)
   ? "-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
   ? "NOMBRE                                  CUIT      CONT. FECHA   COMPROBANTE            %ALIC       NETO        IVA IVA ADI   PER/RET  PER.I.B.  IMP.IN.   I.B.MU.     EXENTO          TOTAL"
   // 12345678901234567890123456789012345 1234567890123 1234 12345678 12345 1-12345 12345678 12345 1234567890 1234567890 1234567 123456789 123456789 12345678 123456789 1234567890 12345678901234
   ? "-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
   SetComp(.f.)
endif
return

Procedure lstCtaCte()
local scr:= saveScreen()
local xcta2:= 0
While .t.
   xFecCorte:= ctod('')
   nRecu(5,5,10,70)
   xFecha:= myDate()
   @ 6,6 Say "Fecha Vencim." Get xFecha
   @ 7,6 Say "Tipo Prov.:" Get xCta2 Picture "99999" valid ayugastos(xCta2,"E")
   @ 8,6 Say "Fecha Corte:" Get xFecCorte
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   tsaldprov:= 0
   select ctaprov
   if !empty(xFecCorte)
      set filter to ctadev==xCta2 .and. date<=xFecCorte
   else
      set filter to ctadev==xCta2
   endif
   dbSetOrder(1)
   dbGoTop()
   While !Eof()
      xsaldprov:= 0
      xprov:= prov_id
      xpv:= .t.
      while !Eof() .and. prov_id==xprov
         xcomp:= nrocomp
         xok:= .f.
         xrn:= recno()
         xsaldo:= 0
         while !Eof() .and. prov_id==xprov .and. nrocomp==xcomp
            if codint==1 .and. vto<=xFecha
               xok:= .t.
            endif
            xsaldo+= debe-haber
            dbSkip()
            work()
         enddo
         xsaldo:= round(xsaldo,2)
         if xok .and. xsaldo<>0
            if xpv
               xpv:= .f.
               titsaldo(@h,xfecha)
               ? "Proveedor:",xprov,verprov(xprov)
            endif
            xsaldo:= 0
            dbGoto(xrn)
            while !Eof() .and. prov_id==xprov .and. nrocomp==xcomp
               xsaldo+= debe-haber
               xsaldprov+= debe-haber
               tsaldprov+= debe-haber
               titsaldo(@h,xfecha)
               ? fecha,nrocomp,vto,str(debe,10,2),nroop,str(haber,10,2),str(xsaldo,10,2)
               dbSkip()
            enddo
         endif
      EndDo
      if !xpv
         titsaldo(@h,xfecha)
         ? "   Saldo proveedor:",xprov,verprov(xprov),str(xsaldprov,10,2)
      endif
   EndDo
   ? "----------------------------------------------------"
   ? "Saldo de Acreedores Varios:",str(tsaldprov,10,2)
   eject
   endprn()
   set filter to
enddo
restore screen from scr
Return

Procedure titsaldo(h,xfecha)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? nExpande(empresa)
   ? nNegrita("Saldos de Compras en Cta.Cte.   Vto:"+dtoc(xFecha)+"   Hoja:"+str(h++,3))
   ? "-----------------------------------------------------------------------------"
   ? "Fecha    Comprobante     Vencim.    Importe      O.Pago    Importe      Saldo"
    //12345678 123456789012345 12345678 1234567890 1234567890 1234567890 1234567890
   ? "-----------------------------------------------------------------------------"
endif
return
