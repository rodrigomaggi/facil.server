#include "inkey.ch"
#include "print.ch"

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
aAdd(aStru,{"COMP" ,"C",15,0})
aAdd(aStru,{"VTO"  ,"D", 8,0})
aAdd(aStru,{"FEC"  ,"D", 8,0})
aAdd(aStru,{"TOTAL","N",10,2})
aAdd(aStru,{"ABONA","N",10,2})
aAdd(aStru,{"CTA"  ,"N", 5,0})
aAdd(aStru,{"DCTA" ,"C",30,0})
aAdd(aStru,{"TPROV","N", 5,0})
aAdd(aStru,{"DTP"  ,"C",30,0})
aAdd(aStru,{"SERVPERS","C",15,0})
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
         xcomp:= nrocomp
         xsaldo:= 0
         xvto:= ctod('')
         xfec:= ctod('')
         xtotal:= 0
	 xservpers:= ""
         xCta:= 0
         xCta2:= 0
         xletra:= left(xcomp,1)
         xsuc:= val(substr(xcomp,3,4))
         xnro:= val(substr(xcomp,8,8))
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
   xtotal:= 0
   select tempo
   go top
   while !Eof()
      if abona<>0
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
      @15,30 Say "Chq.Prop:" get nCHProp Picture "9999999.99"  when {|| nChProp:= xTotal-(nEfec+nChTerc+nAnti+nDesc),.t.} valid nChProp>=0
      @15,55 Say "Nº Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh,@cCta)
      @16,55 Say "  Cta:" get cCta Picture "@!" valid ayuBancos(@cCta) when nchprop>0 .and. !empty(cCh)
      @16,30 Say "Chq.Ter.:" get nCHTerc Picture "9999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,xTotal-(nEfec+nChProp+nAnti+nDesc),@aChTerc) when {|| nChTerc:= xTotal-(nEfec+nChProp+nAnti+nDesc),.t.}
      @17,30 Say "Anticipo:" get nAnti   Picture "9999999.99" when {|| nAnti:= xTotal-(nChTerc+nChProp+nEfec+nDesc),.t.} valid TomaAnti(xProv,@nAnti,xTotal-(nChTerc+nChProp+nEfec+nDesc),@aResult)
      @18,30 Say "Efectivo:" get nEfec   Picture "9999999.99" when {|| nEfec:= xTotal-(nChTerc+nChProp+nAnti+nDesc),.t.}
      @19,30 Say "Descuen.:" get nDesc   Picture "9999999.99" when {|| nDesc:= xTotal-(nChTerc+nChProp+nAnti+nEfec),.t.}
      read
      if lastkey()==27
         Loop
      endif
      if abs(nChProp+nChTerc+nEfec+nAnti+nDesc-xtotal)>0.001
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
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      //hago orden de pago
      xid:= ActRecurso(45)
      xfirma:= proveed->nombre
      xsigno:= 1
      //grabo e imprimo la op de un gasto varios
      opago->(ndbAppend())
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
            nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE)
            CtaBan->NroInt := nInterno
         endFor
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
      ? nNegrita("                                  O.Pago Nº "+alltrim(str(xid,10)))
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
      ? "Forma de Pago:   Efectivo:",str(nEfec*xsigno,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,10,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,10,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,10,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,10,2)
      endif
      ? "                 Anticipo:",str(nAnti*xsigno,12,2)
      ? "                Descuento:",str(nDesc*xsigno,12,2)
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                    Total:",str((nEfec*xsigno)+(nAnti*xsigno)+(nDesc*xsigno)+nchprop+nchterc,12,2)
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
               ? "    Importe Cheque:",Str(cheq_Ter->importe_ch,10,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,10,2)
               ? "     Pago a Cuenta:",Str(xPAC,10,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),10,2)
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
      ? "     Tira Nº",Str(opago->numtira,10)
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
            xpref:= val(substr(nrocomp,3,4))
            xnro:= val(substr(nrocomp,8,8))
            xfec:= fecha
            if compras->(dbSeek(STR(xprov,10)+xLETRA+STR(xPREF,4)+STR(xNRO,8)+DTOS(xFEC),.f.))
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
            xpref:= val(substr(nrocomp,3,4))
            xnro:= val(substr(nrocomp,8,8))
            xfec:= fecha
            if compras->(dbSeek(STR(xprov,10)+xLETRA+STR(xPREF,4)+STR(xNRO,8)+DTOS(xFEC),.f.))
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

   aAdd(aDatos,{"NºANT."   ,"M","NROANTI","9999999999",".F.",".T.",Nil   })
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
local cFact:= xletra+'-'+strzero(xsuc,4)+'-'+strzero(xnro,8)
ctaprov->(dbSetOrder(1))
ctaprov->(dbSeek(str(xprov,10)+cfact,.f.))
while ctaprov->(!Eof() .and. prov_id==xprov .and. nrocomp==cfact)
   rta+= ctaprov->(debe-haber)
   ctaprov->(dbSkip())
   work()
enddo
Return rta

Function CargaCompras()
local scr:= saveScreen()
local aChProp:= {}
local aChTerc:= {}
local xcta2:= 0
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
esrendi:= Confirm("Seleccione",{"Carga Normal","Rendicion"})==2
xprov:= 0
xfirma:= space(35)
xcuit:= space(13)
xperi:= strtran(str(month(fstday(myDate())-1),2)+"/"+str(year(fstday(myDate())-1),4)," ","0")
While .t.
   nRecu(2,5,24,75)
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= xprov==-1 .or. ayuprov(@xprov),xfirma:=if(xprov==-1,Space(35),proveed->nombre),xcuit:=if(xprov==-1,space(13),proveed->cuit) ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when xprov==-1
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when xprov==-1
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
   xCta2:= 914
   xVto:= ctod('')
   xPFD:= ctod('')
   xPFH:= ctod('')
   while .t.
      xPFD:= ctod('')
      xPFH:= ctod('')
      xCuota:= 0
      xconc:= space(25)
      nChProp:= 0
      nChTerc:= 0
      nEfec:= 0
      nSaldo:= 0
      nAnti:= 0
      aChProp:= {}
      aChTerc:= {}
      cCta:= space(10)
      cCH:= space(10)
      if xprov==-1
         xletra:= "B"
      endif
      xServPers:= space(15)
      servpers->(dbsetorder(2))
      if servpers->(dbseek(str(xprov,10),.f.))
         @10,30 Say "ID:" color "W+/B" get xServPers valid ayuSubCuentas(@xServPers,xprov)
      endif	 
      @10,6 Say "Fecha:" color "W+/B" get xfecha valid !empty(xfecha) .and. xFecha<=myDate()
      @11,6 Say "Tipo Comp.:" color "W+/B" get xtc Picture "99" valid {||x:= ayutc(@xtc),say(vertc(xtc),11,21),x}
      @12,6 Say "Comprobante:" color "W+/B" get xletra Picture "!" valid xletra$"ABCML" when xprov>0
      @12,21 Get xsuc Picture "9999" valid xsuc>=0 when xprov>0 
      @12,26 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. valifac(xprov,xfecha,xletra,xsuc,xnro,xcuit)) when xprov>0 
      @13,40 Say "Total Comp. B:" color "W+/B" get xtotalb Picture "9999999.99" valid {||xexento:= xtotalb, xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xtotalb>=0} when xletra$"BCL"
      @13,6 Say "Neto......:" color "W+/B" get xneto   Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xneto>=0} when xtotalb==0
      @14,6 Say "IVA.......:" color "W+/B" get xiva    Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xiva>=0} when wiva(xtotalb,@xneto,@xiva,@xivaadi,@xperc,@xpib,@ximpint,@xexento,@xtotal,.t.)
      @15,6 Say "IVA.Adic..:" color "W+/B" get xivaadi Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xivaadi>=0} when xtotalb==0
      @16,6 Say "Ret./Perc.:" color "W+/B" get xperc   Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xperc>=0} when xtotalb==0
      @17,6 Say "Per.In.Br.:" color "W+/B" get xpib    Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xpib>=0} when xtotalb==0
      @18,6 Say "Imp.Int...:" color "W+/B" get ximpint Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), ximpint>=0} when xtotalb==0
      @19,6 Say "Exento....:" color "W+/B" get xexento Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xexento>=0} when xtotalb==0
      @20,6 Say "Total.....:" color "W+/B"
      @21,6 Say "Cuenta:" color "W+/B" get xCta Picture "99999" valid {|| xx:= ayugastos(xCta,"E"), xconc:= padr(tipogas->descrip,25),xx}
      @22,6 Say "Concepto:" color "W+/B" get xconc Picture "@!" valid !empty(xconc)

      if !esrendi
         @15,30 Say "Chq.Prop:" get nCHProp Picture "9999999.99"  when {|| nChProp:= if(aTComp[xtc,2]>0,xTotal-(nEfec+nChTerc+nSaldo+nAnti),0),aTComp[xtc,2]>0} valid nChProp>=0
         @15,55 Say "Nº Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh,@cCta)
         @16,55 Say "  Cta:" get cCta Picture "@!" valid ayuBancos(@cCta) when nchprop>0 .and. !empty(cCh)
         @16,30 Say "Chq.Ter.:" get nCHTerc Picture "9999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,xTotal-(nEfec+nChProp+nSaldo+nAnti),@aChTerc) when {|| nChTerc:= if(aTComp[xtc,2]>0,xTotal-(nEfec+nChProp+nSaldo+nAnti),0),aTComp[xtc,2]>0}
         @17,30 Say "Efectivo:" get nEfec   Picture "9999999.99" when {|| nEfec:= xTotal-(nChTerc+nChProp+nSaldo+nAnti),.t.}
         @18,30 Say "Saldo...:" get nSaldo  Picture "9999999.99" when {|| nSaldo:= Round(xTotal-(nChTerc+nChProp+nEfec+nAnti),2),.t.}
         @19,30 Say "Anticipo:" get nAnti   Picture "9999999.99" when {|| nAnti:= xTotal-(nChTerc+nChProp+nEfec+nSaldo),.t.}
      endif

      @23,6 Say "Vencimiento:"  color "W+/B" get xvto valid !empty(xvto) .and. xvto >= xfecha when nsaldo<>0 .or. !empty(xservpers)
      @23,30 Say "Cuenta:" color "W+/B" get xCta2 Picture "99999" valid ayugastos(xCta2,"E") when nsaldo<>0
      if servpers->(dbseek(str(xprov,10),.f.))
         @ 24,6 Say "Cuota:" Get xCUOTA Picture "9" valid ayuservcta(@xcuota)
         //@ 23,6 Say "Periodo Facturado desde:" Get xPFD valid !empty(xPFD) when wpf(xservpers,@xpfd,@xpfh)
	 //@ 23,40 Say "Hasta:" Get xPFH valid xPFH>=xPFD     
      endif      
      xopcion:= 1
      xrecord:= 0
      __lista:= getlist
      read
      servpers->(dbsetorder(1))
      if lastkey()<>13
         exit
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
         if !esrendi
            aFP:= FormaPago(nEfec,0,.t.,.t.,.f.,0,.t.)
         else
            aFP:= {nEfec,0,nEfec,0,0,0,0,0,0,0,0,0,0,0,0}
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
            if esrendi
               if rendi->(dbseek(dtos(myDate())+"A",.f.,.t.))
                  xid:= rendi->opago
               else
                  xid:= ActRecurso(45)
                  rendi->(ndbappend())
                  rendi->fecha:= myDate()
                  rendi->hora:= time()
                  rendi->opago:= xid
                  rendi->status:= "A"
                  rendi->userid:= n_userid()
               endif
            else
               xid:= ActRecurso(45)
            endif
         else
            xid:= 0
         endif
         cFact:= xletra+'-'+strzero(xsuc,4)+'-'+strzero(xnro,8)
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
         compras->IVA_ADI:= xivaadi*xsigno
         compras->PERC_RET:= xperc*xsigno
         compras->PERC_IB:= xpib*xsigno
         compras->IMP_INT:= ximpint*xsigno
         compras->EXENTO:= xexento*xsigno
         compras->TOTAL:= xtotal*xsigno
         compras->SALDO:= nSaldo*xsigno
         compras->OPAGO:= xid
         compras->USERID:= n_userid()
	 compras->SERVPERS:= xServPers
	 compras->PFD:= xpfd
	 compras->PFH:= xpfh
         compras->date:= myDate()
         compras->time:= time()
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
         endif
         if xid<>0
            //grabo e imprimo la op de un gasto varios
            opago->(ndbAppend())
            opago->supervisor:= n_userid()
            opago->codint:= 7 //orden de pago por gastos varios con factura
            opago->tipogas:= xcta
            opago->id:= xid
            opago->compr:= xletra+'-'+strzero(xsuc,4)+'-'+strzero(xnro,8)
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
            opago->saldocta:= nSaldo*xsigno
            opago->anticipo := nAnti*xsigno
	    opago->prov_id:= xprov
	    opago->servpers:= xservpers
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
                  nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE)
                  CtaBan->NroInt := nInterno
               endFor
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
            if !esrendi
               StartPrn(.f.,1)
               ? nExpande(empresa)
               ? nNegrita("                                  O.Pago Nº "+alltrim(str(xid,10)))
               ? nNegrita("                                      Fecha "+dtoc(myDate()))
               ?
               ? "Paguese a:",xfirma,if(!empty(xservpers)," ID:"+xservpers,"")
               ?
               ? "En concepto de pago de Factura:",alltrim(cFact),"/",alltrim(xconc)
               ?
               ? "Forma de Pago:   Efectivo:",str(nEfec*xsigno,12,2)
               if !empty(opago->pesos)
                  ? "                         -> En Pesos:",str(opago->pesos,10,2)
               endif
               if !empty(opago->dolar)
                  ? "                         -> En Dolar:",str(opago->dolar,10,2)
               endif
               if !empty(opago->bonos)
                  ? "                         -> En LECOR:",str(opago->bonos,10,2)
               endif
               if !empty(opago->lecop)
                  ? "                         -> En LECOP:",str(opago->lecop,10,2)
               endif
               ? "          Cheques Propios:",str(nchprop,12,2)
               ? "      Cheques de Terceros:",str(nchterc,12,2)
               ? "         Saldo en Cta.Cte:",str(nSaldo*xsigno,12,2),"  Vto:",xvto
               if nAnti<>0
               ? "                Anticipos:",str(nAnti*xsigno,12,2)
               endif
               ? "                    Total:",str((nEfec*xsigno)+nchprop+nchterc+(nSaldo*xsigno)+(nAnti*xsigno),12,2)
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
                     if cheq_Ter->pagoacta<>0
                        xpac:= xImpo
                     endif
                     cheq_Ter->(dbGoto(aChTerc[i,3]))
                     ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_Ter->importe_ch,10,2),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(cheq_ter->nrofactura)
                     if cheq_ter->dev_che
                        ?? " (Cheque Devuelto)"
                     endif
                     if xPAC<>0
                        ? "                     Pago a cuenta"
                        ? "    Importe Cheque:",Str(cheq_Ter->importe_ch,10,2)
                        ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,10,2)
                        ? "     Pago a Cuenta:",Str(xPAC,10,2)
                        ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),10,2)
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
               ? "     Tira Nº",Str(opago->numtira,10)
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
               eject
               EndPrn(1,.f.)
            else
               if confirm("Cierra Rendicion",{"No","Si"})==2
                  rendi->(nrlock())
                  rendi->status:= "C"
                  StartPrn(.f.,1)
                  ? nExpande(empresa)
                  ? nNegrita("                                  O.Pago Nº "+alltrim(str(xid,10)))
                  ? nNegrita("                                      Fecha "+dtoc(myDate()))
                  ?
                  ? "Rendicion de comprobantes"
                  ?
                  xtotefe:= 0
                  xtotpesos:= 0
                  xtotdolar:= 0
                  xtotbonos:= 0
                  xtotlecop:= 0
                  opago->(dbSetOrder(1))
                  opago->(dbSeek(xid,.f.))
                  while opago->(!Eof() .and. id==xid)
		     if opago->anulada
	                ? opago->compr,"ANULADO"
		     else
                     setcomp(.t.)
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
                     xtotpesos+= opago->pesos
                     xtotdolar+= opago->dolar
                     xtotbonos+= opago->bonos
                     xtotlecop+= opago->lecop
                     xtotefe+= opago->efectivo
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
restore Screen From Scr
return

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
   nRecu(1,5,15,70,"MODIFICACION DE COMPROBANTES")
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
   @ 6,21 Get xsuc Picture "9999" valid xsuc>=0
   @ 6,26 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,4)+str(xnro,8),,1,.f.)))
   xnletra:= "A"
   xnsuc:= 0
   xnnro:= 0
   @ 7,6 Say "Nuevo Comp.:" color "W+/B" get xnletra Picture "!" valid xnletra$"ABCM "
   @ 7,21 Get xnsuc Picture "9999" valid xnsuc>=0 when !empty(xnletra)
   @ 7,26 Get xnnro Picture "99999999" valid lastkey()==K_UP .or. (xnnro>0 .and. !compras->(cmpreturn(str(xprov,10)+xnletra+str(xnsuc,4)+str(xnnro,8),,1,.f.))) when !empty(xnletra)
   read
   if lastkey()==27
      Loop
   endif

   if xnletra<>" "
      if compras->(cmpreturn(str(xprov,10)+xnletra+str(xnsuc,4)+str(xnnro,8),,1,.f.))
         Error("comprobante nuevo ya registrado")
         Loop
      endif
   endif      

   if !compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,4)+str(xnro,8),,1,.f.))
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
   xivaant:= xiva
   xivaadi:= compras->IVA_ADI*xsigno
   xperc:= compras->PERC_RET*xsigno
   xpib:= compras->PERC_IB*xsigno 
   ximpint:= compras->IMP_INT*xsigno
   xexento:= compras->EXENTO*xsigno
   xtotal:= compras->TOTAL*xsigno
   auxtotal:= xtotal
   xtotalb:= 0

   ////////////////////////


   @10,6 Say "Fecha:" color "W+/B" get xfecha valid !empty(xfecha) .and. xFecha<=myDate()
   @11,6 Say "Tipo Comp.:" color "W+/B" get xtc Picture "99" valid {||x:= ayutc(@xtc),say(vertc(xtc),11,21),x}
   @13,40 Say "Total Comp. B:" color "W+/B" get xtotalb Picture "9999999.99" valid {||xexento:= xtotalb, xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xtotalb>=0} when xletra$"BC"
   @13,6 Say "Neto......:" color "W+/B" get xneto   Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xneto>=0} when xtotalb==0
   @14,6 Say "IVA.......:" color "W+/B" get xiva    Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xiva>=0} when wiva(xtotalb,@xneto,@xiva,@xivaadi,@xperc,@xpib,@ximpint,@xexento,@xtotal,.f.)
   @15,6 Say "IVA.Adic..:" color "W+/B" get xivaadi Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xivaadi>=0} when xtotalb==0
   @16,6 Say "Ret./Perc.:" color "W+/B" get xperc   Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xperc>=0} when xtotalb==0
   @17,6 Say "Per.In.Br.:" color "W+/B" get xpib    Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xperc>=0} when xtotalb==0
   @18,6 Say "Imp.Int...:" color "W+/B" get ximpint Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), ximpint>=0} when xtotalb==0
   @19,6 Say "Exento....:" color "W+/B" get xexento Picture "9999999.99" valid {|| xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2),say(str(xtotal,10,2),20,18), xexento>=0} when xtotalb==0
   @20,6 Say "Total.....:" color "W+/B"
   @21,6 Say "Cuenta:" color "W+/B" get xCta Picture "99999" valid {|| xx:= ayugastos(xCta,"E"), xconc:= padr(tipogas->descrip,25),xx}
   @22,6 Say "Concepto:" color "W+/B" get xconc Picture "@!" valid !empty(xconc)
   Read
   if lastkey()==27
      loop
   endif
   if round(xtotal,2)<>round(auxtotal,2)
      error("no se puede cambiar el monto total")
      Loop
   endif

   if aTComp[xtc,2] <> xsigno
      error("no se puede cambiar de signo")
      Loop
   endif

   xperi:= strtran(str(month(xFecha),2)+"/"+str(year(xFecha),4)," ","0")
   if fstday(xFecha) <= param->cierrecomp
      //si el libro esta cerrado
      //poner en el libro abierto
      xfecic:= lstday(param->cierrecomp)+1
      xperi:= strtran(str(month(xFecic),2)+"/"+str(year(xFecic),4)," ","0")
      Error("Cargando para libro IVA Compras "+xperi)
   endif

   xcm:= 0
   cFact:= xletra+'-'+strzero(xsuc,4)+'-'+strzero(xnro,8)
   if empty(xnletra)
      cNFact:= cFact
      xnletra:= xletra
      xnsuc:= xsuc
      xnnro:= xnro
   else
      cNFact:= xnletra+'-'+strzero(xnsuc,4)+'-'+strzero(xnnro,8)
   endif
   arec:= {}
   ctaprov->(dbSetOrder(1))
   ctaprov->(dbSeek(str(xprov,10)+cfact,.f.))
   while ctaprov->(!Eof() .and. prov_id==xprov .and. nrocomp==cfact)
      aadd(arec,ctaprov->(recno()))
      ctaprov->(dbSkip())
   enddo
   if confirm("Confirma Modificacion de Comprobante",{"Si","No"})==1
      compras->(nrlock())
      compras->LETRA:= xnletra
      compras->PREFIJO:= xnsuc
      compras->NROCOMP:= xnnro
      /////////////
      compras->tipogas:= xcta
      compras->deta:= xconc
      compras->PERIODO:= ctod("01/"+xperi)
      compras->FECHA:= xfecha
      compras->TIPOCOM_ID:= xtc
      compras->NETO:= xneto*xsigno
      compras->IVA:= xiva*xsigno
      compras->IVA_ADI:= xivaadi*xsigno
      compras->PERC_RET:= xperc*xsigno
      compras->PERC_IB:= xpib*xsigno
      compras->IMP_INT:= ximpint*xsigno
      compras->EXENTO:= xexento*xsigno
      compras->TOTAL:= xtotal*xsigno
      compras->USERID:= n_userid()
      /////////////
      ctaprov->(dbSetOrder(1))
      for x:= 1 to len(arec)
         ctaprov->(dbgoto(arec[x]))
         ctaprov->(nrlock())
         ctaprov->nrocomp:= cnfact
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
         if fstday(myDate())<>fstday(compras->periodo)
            //hay que asentar la compra con fecha del periodo del libro iva compras
            afecha:= lstday(compras->periodo)
         else
            afecha:= myDate()
         endif

         xInterno:= ActRecurso(47)
         xnota:= compras->(LETRA+"-"+strzero(prefijo)+"-"+strzero(nrocomp)+"/"+razonsoc)

         xActuCaja(compras->tipogas,afecha,0,compras->(neto+exento),xnota,0,0,.F.,,,xInterno)
         xActuCaja(17,afecha,0,compras->iva,xnota,0,0,.F.,,,xInterno)
         xActuCaja(17,afecha,0,compras->iva_adi,xnota,0,0,.F.,,,xInterno)
         xActuCaja(382,afecha,0,compras->perc_ret,xnota,0,0,.F.,,,xInterno)
         xActuCaja(925,afecha,0,compras->perc_ib,xnota,0,0,.F.,,,xInterno)
         xActuCaja(903,afecha,0,compras->imp_int,xnota,0,0,.F.,,,xInterno)
         xActuCaja(898,afecha,compras->(total-saldo),0,xnota,0,0,.F.,,,xInterno)
         //_av
         xActuCaja(compras->ctadev,afecha,compras->saldo,0,xnota,0,0,.F.,,,xInterno)
         compras->interno:= xinterno
         

         aParam:= {}
         aAdd(aParam,{"INTERNO",xinterno})
	 aAdd(aParam,{"P1",compras->tipogas,afecha,0,compras->(neto+exento),xnota})
         aAdd(aParam,{"P2",17,afecha,0,compras->iva,xnota})
         aAdd(aParam,{"P3",17,afecha,0,compras->iva_adi,xnota})
         aAdd(aParam,{"P4",382,afecha,0,compras->perc_ret,xnota})
         aAdd(aParam,{"P5",925,afecha,0,compras->perc_ib,xnota})
         aAdd(aParam,{"P6",903,afecha,0,compras->imp_int,xnota})
         aAdd(aParam,{"P7",898,afecha,compras->(total-saldo),0,xnota})
         aAdd(aParam,{"P8",compras->ctadev,afecha,compras->saldo,0,xnota})
         qpr("MODIFACT",aParam)

      endif
      compras->date:= myDate()
      compras->time:= time()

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
   @ 6,21 Get xsuc Picture "9999" valid xsuc>=0
   @ 6,26 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,4)+str(xnro,8),,1,.f.)))
   read
   if lastkey()==27
      Loop
   endif
   if !compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,4)+str(xnro,8),,1,.f.))
      Loop
   endif
   if compras->OPAGO>0
      error("para anular este comprobante","debe anular la orden","de pago Nº"+str(compras->OPAGO))
      Loop
   endif
   if compras->interno<>0
      Error("compra ya traspasada a la tesoreria")
      Loop
   endif
   xcm:= 0
   cFact:= xletra+'-'+strzero(xsuc,4)+'-'+strzero(xnro,8)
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
      @12,21 Get xsuc Picture "9999" valid xsuc>=0
      @12,26 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. valifac(xprov,xfecha,xletra,xsuc,xnro,xcuit))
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
         cFact:= xletra+'-'+strzero(xsuc,4)+'-'+strzero(xnro,8)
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

Function wiva(xtotalb,xneto,xiva,xivaadi,xperc,xpib,ximpint,xexento,xtotal,xivaant)
if xtotalb==0
   if xivaant
      xiva:= round(xneto*(_ivains/100),2)
   endif      
   xtotal:= round(xneto+xiva+xivaadi+xperc+xpib+ximpint+xexento,2)
   say(str(xtotal,10,2),20,18)
endif
return xtotalb==0

Function ayuprov(x)
local ca:= select()
local rta:= .f.
if x==0
   if ayuda2("ID ENTIDAD        CUIT","STR(ID)+'¦'+NOMBRE+'¦'+CUIT",,"proveed",{{"Nombre:",2},{"CUIT..:",3},{"Código:",1}})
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
if compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,4)+str(xnro,8),,1,.f.))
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
if compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,4)+str(xnro,8),,1,.f.))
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
      xcomp:= xletra+"-"+strzero(xsuc,4)+"-"+strzero(xnro,8)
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
if ayuda2("  COMPROBANTE    FECHA   PROVEEDOR                  TOTAL","LETRA+'-'+STRTRAN(STR(PREFIJO)+'-'+STR(NROCOMP),' ','0')+'¦'+DTOC(FECHA)+'¦'+verProv(prov_id)+'¦'+str(total)",,"COMPRAS",{{"Fecha:",2,dtos(ctod("01/"+xperi))}})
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

Procedure lst_ivacompras()
local scr:= saveScreen()
marg:= space(3)
xcli:= 0
xperi:= strtran(str(month(fstday(myDate())-1),2)+"/"+str(year(fstday(myDate())-1),4)," ","0")
While .t.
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
   xexento:= 0
   xtotal:= 0
   h:= 1
   xxcol:= 0
   xxop:= Confirm("Formato ASCII Resol.3419?",{"No","Si"})
   if xxop==0
      Loop
   endif
   dano:= year(ctod("01/"+xperi))
   dmes:= month(ctod("01/"+xperi))
   if xxop==1
      startprn(,1)
      setOrientation(1)
   else
      xcanreg:= 0
      Set Console Off
      Set Print On
      Set Print to ("IV"+right(str(dAno,4),2)+left(tmes(dMes),3)+".CPA")
      Set Device To Printer
      ?? '101';
         +right(str(dAno,4),2)+strzero(dMes,2);
         +right(str(dAno,4),2)+strzero(dMes,2);
         +'30694291674';
         +'FACIL S.A.                    ';
         +'0000';
         +SPACE(164)
   endif
   proveed->(dbSetOrder(1))
   compras->(dbSetOrder(2))
   compras->(dbSeek(dtos(ctod("01/"+xperi)),.f.))
   while compras->(!Eof() .and. periodo==ctod("01/"+xperi))
      if compras->prov_id > 0 .and. compras->letra<>"L"
         if xxop==1
            titivacomp(@h,@h2,xperi,marg)
         endif
         proveed->(dbSeek(compras->prov_id,.f.))
         if xxop==1
            setcomp(.t.)
            ? marg,proveed->nombre,proveed->cuit,proveed->ingbru,VerTr(proveed->tiporesp),;
              compras->fecha,vertc(compras->tipocom_id),compras->letra+"-"+strtran(str(compras->prefijo,4)," ","0")+"-"+strtran(str(compras->nrocomp,8)," ","0")
            xxcol:= pcol()
            ?? "",compras->neto,compras->iva,compras->iva_adi,compras->perc_ret,compras->perc_ib,compras->imp_int,compras->exento,compras->total
            setcomp(.f.)
         else
            xCanReg++
            xFactura:= strzero(compras->prefijo,4)+strzero(compras->nrocomp,8)
            ? '102';
             +Right(dtos(compras->fecha),6);
             +vertc3419(compras->tipocom_id,compras->letra);
             +xFactura;
             +'001';
             +'00';
             +'000000';
             +'00';
             +'0000000';
             +Left(proveed->nombre,30);
             +'80';
             +left(strtran(proveed->cuit,"-",""),11);
             +StrZero(compras->total*100,18);
             +StrZero(compras->imp_int*100,18);
             +StrZero(compras->neto*100,18);
             +StrZero(compras->(round((iva+iva_adi)/neto,2))*100,4);
             +StrZero(compras->(iva+iva_adi)*100,18);
             +StrZero(compras->exento*100,18);
             +StrZero(compras->perc_ret*100,18);
             +'01';
             +StrZero(10000,10);
             +' ';
             +Iif(compras->(iva+iva_adi)==0,'E',' ');
             +Space(8)
         endif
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
   if xxop==1
      setcomp(.t.)
      ? marg,"--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
      ? marg,"TOTAL GRL.",space(xxcol-12-len(marg)),str(xneto,10,2),str(xiva,10,2),str(xiva_adi,10,2),str(xperc_ret,10,2),str(xpib,10,2),str(ximp_int,10,2),str(xexento,10,2),str(xtotal,10,2)
      ? marg,"--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
      setcomp(.f.)
      eject
      endprn()
   else
      ? '103';
        +right(str(dAno,4),2)+strzero(dMes,2);
        +right(str(dAno,4),2)+strzero(dMes,2);
        +strzero(xcanreg,8);
        +space(201)
      ?
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen

      Set Console Off
      Set Print On
      Set Print to ("TO"+right(str(dAno,4),2)+left(tmes(dMes),3)+".CPA")
      Set Device To Printer
      ? "--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
      ? "TOTAL GRL.",str(xneto,10,2),str(xiva,10,2),str(xiva_adi,10,2),str(xperc_ret,10,2),str(xpib,10,2),str(ximp_int,10,2),str(xexento,10,2),str(xtotal,10,2)
      ? "--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
   endif
enddo
restore Screen From Scr
return

Procedure titivacomp(h,h2,xp,marg)
if h==1 .or. prow()>40
   if h>1
      eject
   endif
   h++
   ? "LISTADO DE I.V.A. COMPRAS                                  HOJA Nº",str(h2++,6)
   ? "EMPRESA:",empresa
   ? "PERIODO:",nNegrita(xp)
   SetComp(.t.)
   ? marg,"-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
   ? marg,"NOMBRE                                  CUIT        ING.BRUTOS  CONT. FECHA   COMPROBANTE                 NETO        IVA  IVA ADIC. PERC./RET. PER.IN.BR.   IMP.INT.     EXENTO      TOTAL"
        // 12345678901234567890123456789012345 1234567890123 1234567890123 1234 12345678 12345 1-1234 12345678 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890 1234567890
   ? marg,"-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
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
