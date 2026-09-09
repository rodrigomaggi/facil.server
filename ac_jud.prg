#INCLUDE "print.ch"
#INCLUDE "inkey.ch"

procedure ic()
   select ic
   dbgotop()
   while !eof()
      /*
    if !empty(codop)
	xcre:= codop+str(nrocred)
	cta_cte->(dbseek(xcre,.f.))
	xfec:= ctod("")
	xsaldo:= 0
	while cta_cte->(!eof() .and. codop+str(nrocred)==xcre)
	    xsaldo+= cta_cte->(debe-haber)
	    xfec:= cta_cte->fecmov
	    cta_cte->(dbskip())
	enddo
	ic->(nrlock())
	ic->deudacred:= xsaldo
	ic->fecdeucr:= xfec
    endif
    */
      if !empty(titu)
         xtit:= titu
         aj_tarj->(dbseek(str(xtit,8),.f.))
         xfec:= ctod("")
         xsaldo:= 0
         while aj_tarj->(!eof() .and. titular==xtit)
            xsaldo+= aj_tarj->(debe-haber)
            xfec:= aj_tarj->fecmov
            aj_tarj->(dbskip())
         enddo
         ic->(nrlock())
         ic->deudatarj:= xsaldo
         ic->fecdeutr:= xfec
      endif
      dbskip()
   enddo

Procedure sinmail()
   return //no usar mas
   select mae_cli
   dbgotop()
   while !eof()
      /*
   todo fama q no opero con facil
   y todo lo de facil q esta en abogado 
   */
      xdni:= mae_cli->codigo
      operoenfacil:= .f.
      sinmail:= .f.
      if tarjetas->(cmpreturn(mae_cli->codigo,,2,.f.))
         operoenfacil:= .t.
         if en_ajt(mae_cli->codigo) 
            if t_en_Abo()
               sinmail:= .t.
            endif
         endif
      endif
      mae_cred->(dbSetOrder(1))
      mae_cred->(dbSeek(xdni,.f.))
      While mae_cred->(!Eof() .and. codsolic==xdni)
         if !mae_cred->propio$NOPROPIO
            operoenfacil:= .t.
            if en_ajc(mae_cred->codop,mae_cred->nrocred) 
               if !caj_cred->(str(abogado,1))$"045"
                  sinmail:= .t.
               endif
            endif
         endif
         mae_cred->(dbSkip())
      enddo
  
      if !operoenfacil
         sinmail:= .t.
      endif
      if sinmail
         mae_cli->(nrlock())
         mae_cli->email:= "SIN MAIL"
      endif
      dbskip()
   enddo
return

Procedure ParGasJud()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return
   endif
   while .t.
      parleg->(dbgoto(1))
      _min1:= parleg->min1
      _min2:= parleg->min2
      _tasa1:= dap(parleg->tasa1)
      _aporte1:= dap(parleg->aporte1)
      _colegio1:= dap(parleg->colegio1)
      _tasa2:= dap(parleg->tasa2)
      _aporte2:= dap(parleg->aporte2)
      _colegio2:= dap(parleg->colegio2)
      _tasa3:= dap(parleg->tasa3)
      _aporte3:= dap(parleg->aporte3)
      _colegio3:= dap(parleg->colegio3)
      _ptasa1:= dapor(parleg->tasa1)
      _paporte1:= dapor(parleg->aporte1)
      _pcolegio1:= dapor(parleg->colegio1)
      _ptasa2:= dapor(parleg->tasa2)
      _paporte2:= dapor(parleg->aporte2)
      _pcolegio2:= dapor(parleg->colegio2)
      _ptasa3:= dapor(parleg->tasa3)
      _paporte3:= dapor(parleg->aporte3)
      _pcolegio3:= dapor(parleg->colegio3)
      _tasamin:= parleg->tasamin
      _aportemin:= parleg->aportemin
      nRecu(5,5,20,78)
      @ 6,6 Say "Deuda desde $0 hasta: $" Get _min1 Picture "9999999.99" valid _min1>0
      @ 7,6 Say "   Tasa: $" Get _tasa1 Picture "9999999.99" valid validato(@_tasa1,@_ptasa1)
      @ 7,30 Say "%" Get _ptasa1 Picture "999.99" valid validatop(@_ptasa1,@_tasa1)
      @ 8,6 Say " Aporte: $" Get _aporte1 Picture "9999999.99" valid validato(@_aporte1,@_paporte1)
      @ 8,30 Say "%" Get _paporte1 Picture "999.99" valid validatop(@_paporte1,@_aporte1)
      @ 9,6 Say "Colegio: $" Get _colegio1 Picture "9999999.99" valid validato(@_colegio1,@_pcolegio1)
      @ 9,30 Say "%" Get _pcolegio1 Picture "999.99" valid validatop(@_pcolegio1,@_colegio1)
      @10,6 Say "Deuda desde: $" Get _min1 Picture "9999999.99" when .f.
      @10,36 Say "hasta: $" Get _min2 Picture "9999999.99" valid _min2>min1
      @11,6 Say "   Tasa: $" Get _tasa2 Picture "9999999.99" valid validato(@_tasa2,@_ptasa2)
      @11,30 Say "%" Get _ptasa2 Picture "999.99" valid validatop(@_ptasa2,@_tasa2)
      @12,6 Say " Aporte: $" Get _aporte2 Picture "9999999.99" valid validato(@_aporte2,@_paporte2)
      @12,30 Say "%" Get _paporte2 Picture "999.99" valid validatop(@_paporte2,@_aporte2)
      @13,6 Say "Colegio: $" Get _colegio2 Picture "9999999.99" valid validato(@_colegio2,@_pcolegio2)
      @13,30 Say "%" Get _pcolegio2 Picture "999.99" valid validatop(@_pcolegio2,@_colegio2)
      @14,6 Say "Deuda desde: $" Get _min2 Picture "9999999.99" when .f.
      @15,6 Say "   Tasa: $" Get _tasa3 Picture "9999999.99" valid validato(@_tasa3,@_ptasa3)
      @15,30 Say "%" Get _ptasa3 Picture "999.99" valid validatop(@_ptasa3,@_tasa3)
      @16,6 Say " Aporte: $" Get _aporte3 Picture "9999999.99" valid validato(@_aporte3,@_paporte3)
      @16,30 Say "%" Get _paporte3 Picture "999.99" valid validatop(@_paporte3,@_aporte3)
      @17,6 Say "Colegio: $" Get _colegio3 Picture "9999999.99" valid validato(@_colegio3,@_pcolegio3)
      @17,30 Say "%" Get _pcolegio3 Picture "999.99" valid validatop(@_pcolegio3,@_colegio3)
      @18,6 Say "Tasa Minima: $" Get _tasamin Picture "9999999.99" valid _tasamin>=0
      @19,6 Say "Aporte Minimo: $" Get _aportemin Picture "9999999.99" valid _aportemin>=0
      read
      if lastkey()==27
         exit
      endif
      if confirm("Confirma datos:",{"Si","No"})==1
         parleg->(nrlock())
         parleg->min1      := _min1
         parleg->min2      := _min2
         parleg->tasa1     := gtod(_tasa1,_ptasa1)
         parleg->aporte1   := gtod(_aporte1,_paporte1)
         parleg->colegio1  := gtod(_colegio1,_pcolegio1)
         parleg->tasa2     := gtod(_tasa2,_ptasa2)    
         parleg->aporte2   := gtod(_aporte2,_paporte2)
         parleg->colegio2  := gtod(_colegio2,_pcolegio2)
         parleg->tasa3     := gtod(_tasa3,_ptasa3)    
         parleg->aporte3   := gtod(_aporte3,_paporte3)
         parleg->colegio3  := gtod(_colegio3,_pcolegio3)
         parleg->tasamin   := _tasamin  
         parleg->aportemin := _aportemin
         parleg->(dbunlock())
         parleg->(dbcommit()) 
         Error("Datos grabados")
         exit
      endif
   enddo
Return

function gtod(x,p)
   local rta:= ""
   if p>0
      rta:= "%"+alltrim(str(p,10,2))
   else
      rta:= alltrim(str(x,10,2))
   endif
return rta

function dapor(x)
   //dato a porcentaje
   local rta:= 0
   if left(x,1)=="%"
      rta:= val(substr(x,2))
   else
      rta:= 0
   endif   
return rta

function dap(x)
   //dato a porcentaje
   local rta:= 0
   if left(x,1)=="%"
      rta:= 0
   else
      rta:= val(x)
   endif   
return rta

Function validato(x,por)
   local rta:= .f.
   if x>=0
      if x>0
         por:= 0
      endif
      rta:= .t.
   else
      rta:= .f.
   endif   
return rta

Function validatop(x,pes)
   local rta:= .f.
   if x>=0
      if x>0
         pes:= 0
      endif
      rta:= .t.
   else
      rta:= .f.
   endif   
return rta


Procedure CarAbo()
   cod:= space(3)
   cre:= 0
   while .t.
      nRecu(4,4,10,70)
      @ 5,5 Say "Codigo:" get cod Picture "@!"
      @ 6,5 Say "Credito:" get cre Picture "9999999999"
      Read
      if lastkey()==27
         exit
      endif
      if mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
         CartaAboInt(,cod,cre,12,myDate())
      endif
   enddo
Return


//*********************************
Function JPrnResu(xtitu)
   local xdni:= 0
   local xcopi:= 3
   While .t.
      xfechacierre:= ctod("")
      resdesde:= "  /    "
      reshasta:= strzero(month(lstday(myDate())+1),2)+"/"+strzero(year(lstday(myDate())+1),4)
      nRecu(5,5,11,70)
      if xtitu==nil
         @ 6,6 Say "DNI:" get xdni picture "99999999" valid AyuCli(@xdni)
      else
         xdni:= xtitu
      endif
      @ 7,6 Say "Resumen Desde:" get resdesde picture "99/9999" when ctrldesde(xdni,@resdesde) valid !empty(ctod("01/"+resdesde))
      @ 8,6 Say "        Hasta:" get reshasta picture "99/9999" valid !empty(ctod("01/"+reshasta))
      @ 9,6 Say " Fecha Cierre:" get xfechacierre
      @10,6 Say "       Copias:" get xcopi Picture "9" valid xcopi>0
      Read
      if lastkey()==27
         exit
      endif
      if tarjetas->(cmpreturn(xdni,,2,.f.))
         if en_ajt(xdni,,tarjetas->ntarj)
            xDeuda:= 0
            xdDeuda:= 0
            fCierre:= ctod('')
            if !empty(caj_Tarj->fec2)
               fecjuicio:= caj_tarj->fec2
            else
               fecjuicio:= myDate()
            endif
            if !empty(xfechacierre)
               fecjuicio:= xfechacierre
            endif
            CalcuTarj(@fCierre,@xDeuda,fecjuicio,ctod("01/"+resdesde),ctod("01/"+reshasta),@xddeuda,,,xcopi)
         else
            xDeuda:= 0
            xdDeuda:= 0
            fCierre:= ctod('')
            fecjuicio:= myDate()
            CalcuTarj(@fCierre,@xDeuda,fecjuicio,ctod("01/"+resdesde),ctod("01/"+reshasta),@xdDeuda,,,xcopi)
         endif
      else
         Error("Cliente no tiene tarjetas","Verifique!!!")
      endif
   EndDo
Return

Function CalcuTarj(fCierre,xDeuda,fecjuicio,resdesde,reshasta,xdDeuda,imprime,auxsaldo,xcopi)
   // para calcular los pagos a cuenta
   // y para calcular la fecha de cierre del ultimo mov. cupon o pago
   local fultpagoe:=fultpago:= fultcupon:= xFec:= ctod(''),xDSaldo:= xSaldo:= 0,fv,fc,ccav:= .f.,aStru:= {},tmp,nArea,ca:= select()
   auxsaldo:= 0
   ifnil(@imprime,.t.)
   ifnil(@xcopi,1)
   claus:= .f.
   sencl:= .f.
   aStru:={}
   aAdd(aStru,{"fecha","D",8,0})
   aAdd(aStru,{"codint","N",2,0})
   aAdd(aStru,{"debe","N",12,2})
   aAdd(aStru,{"haber","N",12,2})
   aAdd(aStru,{"saldo","N",12,2})
   aAdd(aStru,{"nrocupon","N",7,0})
   aAdd(aStru,{"cuota","N",2,0})
   aAdd(aStru,{"ncuota","N",2,0})
   aAdd(aStru,{"moneda","C",1,0})
   tmp:= GetNomDbfAux("cta")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.,.t.)
   nArea:= select()
   index on dtos(fecha)+str(codint(codint),3)+str(nrocupon)+str(cuota) to (left(tmp,8))
   aj_tarj->(dbSeek(Str(tarjetas->titular),.f.))
   While aj_tarj->(!Eof() .and. titular==tarjetas->titular)
      if aj_tarj->codint==2
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with aj_tarj->fecmov
         replace (narea)->codint with 50
         replace (narea)->haber  with aj_tarj->haber
      endif
      aj_tarj->(dbSkip())
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   if fstday(cierres->fecCierre)==fstday(FecJuicio)
      cierres->(dbSkip(-1))
   else
      cierres->(dbSkip(-2))
   endif
   ful:= cierres->feccierre
   cierres->(dbSetOrder(1))
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(2))
   cta_tarj->(dbSeek(Str(tarjetas->titular),.f.))
   While cta_tarj->(!Eof() .and. titular==tarjetas->titular)
      do case
         case cta_tarj->codint==1
         case cta_tarj->codint==2
            (nArea)->(ndbAppend())
            replace (narea)->fecha  with cta_Tarj->fecalt
            replace (narea)->codint with 2
            replace (narea)->haber  with cta_tarj->haber
            replace (narea)->moneda with cta_tarj->moneda
         case cta_tarj->codint==11
            exit
         case cta_tarj->codint!=11
            if cta_tarj->fecalt <= ful //ojo diferencia con trasptar
               (nArea)->(ndbAppend())
               replace (narea)->fecha  with cta_Tarj->fecalt
               replace (narea)->codint with cta_Tarj->codint
               replace (narea)->haber  with cta_tarj->haber
               replace (narea)->debe  with cta_tarj->debe
               replace (narea)->moneda with cta_tarj->moneda
            endif
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(3))
   cup_item->(dbSeek(str(tarjetas->titular),.f.))
   while cup_item->(!Eof() .and. titular==tarjetas->titular)
      cupones->(dbSeek(cup_item->nrocupon,.f.))
      if cierres->(dbSeek(cup_item->(str(ano)+str(mes)),.f.))
         cierres->(dbSkip(-1))
         if !empty(cierres->feccierre)
            fc:= cierres->feccierre
         else
            fc:= fstday(ctod("1/"+strzero(cup_item->mes,2)+"/"+strzero(cup_item->ano,4))-1)+20
         endif
         if fc>min(ful,FecJuicio)
            fc:= min(ful,FecJuicio)
         endif
      else
         fc:= fstday(ctod("1/"+strzero(cup_item->mes,2)+"/"+strzero(cup_item->ano,4))-1)+20
         if fc>min(ful,FecJuicio)
            fc:= min(ful,FecJuicio)
         endif
      endif
      (nArea)->(ndbAppend())
      replace (narea)->fecha    with fc
      replace (narea)->codint   with 99
      replace (narea)->debe     with cupones->impCuota
      replace (narea)->nrocupon with cupones->nrocupon
      replace (narea)->cuota    with cup_item->cuota
      replace (narea)->ncuota   with cupones->cuotas
      replace (narea)->moneda   with cupones->moneda
      if fc < fecjuicio
         sencl:= .t.
      endif
      cup_item->(dbskip())
   endDo
   xsaldo:= 0
   xdsaldo:= 0
   fultliq:= ctod('')
   //busco ultima liquidacion
   select (narea)
   go top
   while !eof()
      if str(codint)$"^ 2^ 3^ 4^ 5^ 7^" //aca diferencia con trasptar
         if fecha>fultliq
            fultliq:= fecha
         endif
      endif
      skip
   endDo
   go top
   while !eof() .and. fecha<=fultliq
      if moneda=="D"
         xdsaldo+= debe-haber
      else
         xsaldo+= debe-haber
      endif
      skip
   endDo
   ///// en este punto xsaldo tiene el saldo del ultimo resumen que sale por sistema de Cart.Activa
   ///// ahora tengo que incorporar los resumenes hasta el pase a judiciales
   if empty(fultliq)
      getcact()
      fultliq:= cierres->FecCierre
   endif
   fliq:= fultliq
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fliq,.f.))
   cierres->(dbSkip())
   While cierres->(!Eof() .and. feccierre<ful)
   // sumar intereses, sellados
   dfeccierre:= min(cierres->feccierre,FecJuicio)
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      xCierreAnt:= cierres->FECCIERRE
      xVencAnt:=   cierres->FECVENC
      cierres->(dbSkip())
      if cierres->FECCIERRE > fecjuicio
         xvenctope:=  xVencAnt
      else
         xvenctope:=  xVencAnt+1
      endif
   else
      xCierreAnt:= ctod('')
      xVencAnt:=   ctod('')
      xvenctope:=  ctod('')
   endif
   xPagosAnt:= 0
   xSald_ant:= xSaldo
   xIntCob:= 0
   xOtrosGastos:= 0
   xDescuTarj:= 0
   xAjuste:= 0
   xDAjuste:= 0
   xCompras:= 0
   xInter:= 0
   xdPagosAnt:= 0
   xdSald_ant:= xdSaldo
   xdIntCob:= 0
   xdCompras:= 0
   xdInter:= 0
   Select (nArea)
   dbSeek(dtos(xCierreAnt+1),.t.)
   fultpago:= xCierreAnt
   aDat:= {}
   While (nArea)->(!Eof() .and. fecha<=dFecCierre)
      do case
         case codint==2 .or. codint==10 .or. codint==50 //pagos
            Inter:= 0
            dInter:= 0
            if (fecha>xVencAnt .and. (Round(xSaldo,2)>0 .or. Round(xdSaldo,2)>0)) .and. (xVencAnt<xvenctope)
               xdias:= fecha-fUltPago
               if xSaldo>0
                  Inter:=Round(xSaldo*(getTasaTar(fecha)/30*xDias),2)
                  xSaldo+=Inter
               endif
               if xdSaldo>0
                  dInter:=Round(xdSaldo*(getTasaTar(fecha)/30*xDias),2)
                  xdSaldo+=dInter
               endif
               fUltPago:= Fecha
               xInter+= Inter
               xDInter+= dInter
            endif
            if Moneda=="D"
               xDSaldo-= Round(Haber-Debe,2)
            else
               xSaldo-= Round(Haber-Debe,2)
            endif
            if Inter<>0
               aAdd(aDat,{fecha,Inter,6,"P"})
            EndIf
            if dInter<>0
               aAdd(aDat,{fecha,dInter,6,"D"})
            EndIf
         case CodInt==8 //gastos
            xOtrosGastos+=Round(Debe-Haber,2)
            xSaldo+= Round(Debe-Haber,2)
         case codint==99
            if moneda=="D"
               xDCompras+= Round(Debe-Haber,2)
               xDSaldo+= Round(Debe-Haber,2)
            else
               xCompras+= Round(Debe-Haber,2)
               xSaldo+= Round(Debe-Haber,2)
            endif
            OtherWise
            if moneda=="D"
               xDSaldo+= Round(Debe-Haber,2) //ERROR (01/08/02)
            else
               xSaldo+= Round(Debe-Haber,2)
            endif
      endcase
      Skip
   EndDo
   Inter:= 0
   dInter:= 0
   if ((Round(xSaldo,2)>0 .or. Round(xdSaldo,2)>0)  .and. xVencAnt<=myDate()) .and. (xVencAnt<xvenctope)
      xdias:= min(dFecCierre,myDate())-fUltPago
      if xSaldo>0
         Inter:= Round(xSaldo*(getTasaTar(min(dFecCierre,myDate()))/30*xdias),2)
         xInter+= Inter
         xSaldo+= Inter
      endif
      if xdSaldo>0
         dInter:= Round(xdSaldo*(getTasaTar(min(dFecCierre,myDate()))/30*xdias),2)
         xdInter+= dInter
         xdSaldo+= dInter
      endif
   endif
   if dFecCierre < fecjuicio
      hSellados:= Round((xCompras+xInter+xOtrosGastos)*param->sellado,2)
      hdSellados:= Round((xdCompras+xdInter)*param->sellado,2)
   else
      hSellados:= 0
      hdSellados:= 0
   endif
   xSaldo+= hSellados
   xdSaldo+= hdSellados
   //agregar los datos en la cuenta corriente
   For I:= 1 to len(aDat)
   (nArea)->(ndbAppend())
   replace (narea)->fecha  with aDat[i,1]
   replace (narea)->codint with aDat[i,3]
   replace (narea)->debe   with aDat[i,2]
   replace (narea)->moneda with aDat[i,4]
   EndFor
   if hSellados<>0
      (nArea)->(ndbAppend())
      replace (narea)->fecha  with dFecCierre
      replace (narea)->codint with 3
      replace (narea)->debe   with hSellados
      replace (narea)->moneda with "P"
   endif
   if Inter<>0
      //error(str(inter),str(memvar->Inter))
      //error(dtoc(myDate()),dtoc(xVencAnt),dtoc(xvenctope))
      (nArea)->(ndbAppend())
      replace (narea)->fecha  with dFecCierre
      replace (narea)->codint with 6 //7
      replace (narea)->debe   with memvar->Inter
      replace (narea)->moneda with "P"
   endif
   if hdSellados<>0
      (nArea)->(ndbAppend())
      replace (narea)->fecha  with dFecCierre
      replace (narea)->codint with 3
      replace (narea)->debe   with hdSellados
      replace (narea)->moneda with "D"
   endif
   if dInter<>0
      (nArea)->(ndbAppend())
      replace (narea)->fecha  with dFecCierre
      replace (narea)->codint with 6 //7
      replace (narea)->debe   with dInter
      replace (narea)->moneda with "D"
   endif
   cierres->(dbSkip())
   EndDo
   //busco ultimo pago
   //ultimo cupon
   fultpago:= ctod('')
   fultcupon:= ctod('')
   fultliq:= ctod('')
   Select (nArea)
   dbgoTop()
   While !Eof()
      if codint==99 .or. codint==7 //aca diferencia con trasptar
         //compras
         fultcupon:= fecha
      endif
      if codint==2 .or. codint==50 .or. codint==10
         fultpago:= fecha
      endif
      if str(codint)$"^ 2^ 3^ 4^ 5^" //aca 13/5/04 //aca diferencia con trasptar
         fultliq:= fecha
      endif
      dbskip()
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   if fstday(cierres->fecCierre)==fstday(FecJuicio)
      cierres->(dbSkip(-1))
   else
      cierres->(dbSkip(-2))
   endif
   ultres:= cierres->fecCierre
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fultcupon+1,.t.))
   fultcupon:= cierres->feccierre
   fultop:= max(fultcupon,fultpago)
   cierres->(dbSeek(fultop,.t.))
   cierres->(dbSkip(2))
   if ultres>=cierres->fecCierre
      ultres:= cierres->fecCierre
   else
      //ultres:= FecJuicio
   endif
   fultop:= ultRes
   xSaldo:= 0
   xDSaldo:= 0
   Select (nArea)
   dbgoTop()
   While !Eof() .and. fecha<=fultop
      if moneda=="D"
         xdSaldo+= debe-haber
      else
         xSaldo+= debe-haber
      endif
      dbskip()
   EndDo
   While !Eof() //agregado por rodrigo el 26/02/16 para restar los pagos posterior al ultimo resumen
      if codint==2 .or. codint==10
         if moneda=="D"
            xdSaldo+= debe-haber
         else
            xSaldo+= debe-haber
         endif
      endif
      dbskip()
   EndDo
   fCierre:= ultres
   xDeuda:= xSaldo
   xdDeuda:= xDSaldo
   if resdesde<>nil
      if imprime
         //startprn(,1)
      endif
      //agregado
      if imprime
         //buscar ultimo pago o cupon
         cierres->(dbSetOrder(2))
         cierres->(dbSeek(resdesde,.t.))
         while cierres->(!eof() .and. fstday(fecCierre)<=lstday(min(reshasta,ultres))+1)
            /*
            6 2003 vto 10/06/2003 cierre 21/05/2003
            cierres    10/07             21/06
            */
            dAno:= cierres->ano   //6
            dmes:= cierres->mes   //2003
            dCierreProx:= cierres->FECCIERRE //21/06/2003
            dVencProx:= cierres->FECVENC     //10/07/2003
            cierres->(dbSkip(-1))
            dVencAnt:= cierres->FECVENC     //10/07/2003
            dCierreAct:= cierres->FECCIERRE  //21/05/2003
            cierres->(dbSkip(-1))
            dCierreAnt:= cierres->FECCIERRE  //21/04/2003
            dVencAnt:=   cierres->FECVENC    //10/05/2003
            cierres->(dbSkip(2))
            if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
               Print_Liq(,dCierreAnt,dCierreAct,,,.f.,dVencProx,dCierreProx,dCierreProx > ultres,.t.,xcopi,dVencAnt)
            endif
            cierres->(dbSkip())
         enddo
      endif
      //fin agregado
      (nArea)->(dbGoTop())
      h:= 1
      xultsaldo:= 0
      xdultsaldo:= 0
      xxxsaldo:= 0
      xxxdSaldo:= 0
      ppp:= .t.
      qqq:= .t.
      pvez:= .t.
      auxsaldo:= 0
      while (nArea)->(!Eof())
         if filtro(fecha,resdesde,reshasta)
            //agregar
            if pvez
               cierres->(dbSetOrder(2))
               ffff:= (nArea)->fecha
               cierres->(dbSeek(ffff,.t.))
               ffff:= cierres->fecCierre
               pvez:= .f.
            endif
            if (narea)->fecha>ffff
               ppp2:= .f.
               ffff:= (nArea)->fecha
               cierres->(dbSeek(ffff,.t.))
               ffff:= cierres->fecCierre
               if cierres->fecCierre < fecjuicio
                  qqq:= .f.
                  if imprime
                     //?? "",str(xxxsaldo,10,2),str(xxxdsaldo,10,2)
                     //? "-------------------------------------------------------------------------"
                  endif
                  auxsaldo:= xxxsaldo+xxxdsaldo
               endif
               xTituRes(@h,.t.,xxxsaldo,cierres->fecvenc,fecjuicio,cierres->feccierre,xxxdsaldo,imprime)
            endif
            if (narea)->fecha>fultop .and. ppp
               qqq:= .f.
               if imprime
                  //?? "",str(xxxsaldo,10,2),str(xxxdsaldo,10,2)
                  //? "-------------------------------------------------------------------------"
               endif
               auxsaldo:= xxxsaldo+xxxdsaldo
               ppp:= .f.
               exit
            endif
            qqq:= .t.
            xTituRes(@h,.f.,xxxsaldo,cierres->fecvenc,fecjuicio,cierres->feccierre,xxxdsaldo,imprime)
            if (narea)->moneda=="D"
               xxxdsaldo+= (narea)->(debe-haber)
            else
               xxxsaldo+= (narea)->(debe-haber)
            endif
            auxsaldo:= xxxsaldo+xxxdsaldo
            xultsaldo:= xxxsaldo
            xdultsaldo:= xxxdsaldo
            if claus
               if (narea)->codint==99 .or. (narea)->codint==3
                  //cupones o sellados
                  if (narea)->debe-(narea)->haber <> 0
                     if sencl
                        sencl:= .f.
                        if imprime
                           //? nNegrita("     CUOTAS VENCIDAS POR APLICAR CLAUSULA NUMERO DECIMOTERCERA")
                        endif
                     endif
                     if imprime
                        if (narea)->moneda=="D"
                           //? Space(8),DescCodint((narea)->codint,narea),Space(10),str((narea)->debe-(narea)->haber,10,2)
                        else
                           //? Space(8),DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,10,2),Space(10)
                        endif
                     endif
                  endif
               else
                  if imprime
                     if (narea)->debe-(narea)->haber <> 0
                        if (narea)->moneda=="D"
                           //? (narea)->fecha,DescCodint((narea)->codint,narea),Space(10),str((narea)->debe-(narea)->haber,10,2)
                        else
                           //? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,10,2),Space(10)
                        endif
                     endif
                  endif
               endif
            else
               if imprime
                  if (narea)->debe-(narea)->haber <> 0
                     if (narea)->moneda=="D"
                        //? (narea)->fecha,DescCodint((narea)->codint,narea),Space(10),str((narea)->debe-(narea)->haber,10,2)
                     else
                        //? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,10,2),Space(10)
                     endif
                  endif
               endif
            endif
         else
            if (narea)->moneda=="D"
               xxxdsaldo+= (narea)->(debe-haber)
            else
               xxxsaldo+= (narea)->(debe-haber)
            endif
         endif
         (nArea)->(dbSkip())
      endDo
      if qqq
         if imprime
            //?? "",str(xultsaldo,10,2),str(xdultsaldo,10,2)
         endif
         auxsaldo:= xultsaldo+xdultsaldo
      endif
      if imprime
         //eject
         //endprn()
      endif
   endif
   (nArea)->(nUse())
   fErase(tmp)
   fErase(left(tmp,8)+'.ntx')
   select (ca)
Return


Procedure CargaGastosAdm()
   Select Caj_Tarj
   dbGoTop()
   While !Eof()
      if propio$"S " .and. str(abogado,1)$"045" .and. empty(cancela) .and. empty(fec3)
         xok:= .t.
         if tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
            if abogado==5
               //ver si esta en moratoria
               if enMoratoria(nil,nil,caj_tarj->titular)[2]
                  xok:= .f.
               endif
            endif
         else
            xok:= .f.
         endif
         if xok
            //agrego gasto de $15 por gastos administrativos
            liquida->(ordSetFocus(2))
            liquida->(cmpReturn(str(caj_tarj->titular+1,8),,2,.t.))
            liquida->(dbSkip(-1))
            if liquida->(!bof() .and. titular==caj_tarj->titular)
               cta_Tarj->(ndbAppend())
               replace cta_Tarj->USERID  with "CARGA INICIAL"
               replace cta_Tarj->TITULAR with tarjetas->titular
               replace cta_Tarj->DNI     with tarjetas->titular
               replace cta_Tarj->NTARJ   with tarjetas->nTarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 8
               replace cta_Tarj->DEBE    with param->gastojud
               replace cta_Tarj->HABER   with 0
               replace cta_Tarj->NROLIQ  with Liquida->nroLiq
               imputarj->(ndbappend())
               imputarj->titular := tarjetas->titular
               imputarj->ntarj := tarjetas->ntarj
               imputarj->codint:= 8
               imputarj->fecha:= myDate()
               imputarj->Liq:= liquida->nroliq
               imputarj->venc:= myDate()
               imputarj->gastos:= param->gastojud
               GastosTr->(ndbAppend())
               Replace GastosTr->userid with "CARGA INICIAL"
               Replace GastosTr->titular with tarjetas->titular
               Replace GastosTr->tarjeta with tarjetas->ntarj
               Replace GastosTr->monto with param->gastojud
               Replace GastosTr->fecha with myDate()
               Replace GastosTr->codigo with 14
               dbUnLockAll()
               dbCommitall()
            EndIf
            liquida->(ordSetFocus(1))
            /////////////////////
         endif
      endif
      dbSkip()
   EndDo
   /* credito
Select Caj_Cred
dbGoTop()
While !Eof()
   if propio$"S " .and. str(abogado,1)$"045" .and. empty(cancela) .and. empty(fec3)
      xok:= .t.
      if mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         if abogado==5
            //ver si esta en moratoria
            if EnMoratoria(codop,nrocred,nil)[1]
               xok:= .f.
            endif
         endif
      else
         xok:= .f.
      endif
      if xok
         mae_cred->(nRLock())
         Replace mae_cred->Gastos with mae_cred->Gastos+15
         gastoscr->(ndbAppend())
         Replace gastoscr->userid with "CARGA INICIAL"
         Replace gastoscr->codop with codop
         Replace gastoscr->nrocred with nrocred
         Replace gastoscr->monto with param->gastojud
         Replace gastoscr->fecha with myDate()
         Replace gastoscr->codigo with 14
      endif
   endif
   dbSkip()
EndDo
*/
Return

//********************************
Procedure DepJud()
   if !n_Login()
      Return
   endif
   if alltrim(n_WhoAmi())<>"LUIS"
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Return
      endif
   endif
   While .t.
      nRecu(4,5,24,78)
      xdni:= 0
      xcodop:= "   "
      xnumero:= 0
      xtarjeta:= space(19)
      xcta:= space(15)
      @ 5,6 Say "CUENTA:" get xcta Picture "@!" valid !empty(xcta) .and. ctajud->(cmpreturn(xcta,,1,.f.))
      read
      if lastkey()==K_ESC
         exit
      endif
      depjud->(dbSetOrder(4))
      depjud->(dbSeek(xcta+dtos(fstday(myDate())),.t.))
      xvolver:= .f.
      while depjud->(!eof()  .and. ctabanc==xcta)
         if depjud->importe > 10
            if !Autorizado("EXTRASUP")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO","SALDO CARGADO "+str(depjud->importe)+" "+dtoc(depjud->fecha))
               xvolver:= .t.
               exit
            endif
         endif
         depjud->(dbSkip())
      enddo
      if xvolver
         loop
      endif
      aCli:= {}
      sCli:= {}
      select ctajud
      dbSetOrder(1)
      dbSeek(xcta,.f.)
      while !Eof() .and. ctabanc==xcta
         if empty(titular)
            mae_cred->(cmpreturn(ctajud->(codop+str(nrocred)),,3,.f.))
            mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
            aAdd(sCli,alltrim(mae_cli->nombre))
            aAdd(aCli,{mae_cred->codsolic,0,"C"})
            xpos:= len(scli)

            axjuzgado:= 0
            xAjC:= en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !empty(caj_cred->fec2) .and. empty(caj_cred->cancela)
            if xAJC
               //buscar juzgado
               xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
               infabog->(dbSetOrder(1))
               if infabog->(dbSeek(xbuscar,.f.))
                  while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                     if !empty(infabog->nrosecreta)
                        axjuzgado:= infabog->nrosecreta
                        fxjuzgado:= infabog->fecha
                     endif
                     infabog->(dbSkip())
                  enddo
               endif
            endif
            if axjuzgado<>0
               SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
               sCli[xpos] += "CRE."+MAE_CRED->(alltrim(CODOP)+"/"+ALLTRIM(STR(NROCRED)))+" EN JUZ:"+secretar->(STR(JUZGADO)+'-'+alltrim(SECRETARIA))+" "+abogado->(cmpReturn(caj_cred->abogado,{|| alltrim(nombre) },1,.f.))
               aCli[xpos,2]:= caj_cred->(recno())
            endif
         else
            mae_cli->(cmpreturn(ctajud->titular,,1,.f.))
            aAdd(sCli,alltrim(mae_cli->nombre)+"/")
            aAdd(aCli,{ctajud->titular,0,"T"})
            xpos:= len(sCli)

            ////////
            xdni:= ctajud->titular

            if tarjetas->(cmpreturn(xdni,,1,.f.))
               axjuzgado:= 0
               xtarjeta:= tarjetas->ntarj
               xAJT:= en_ajt(xdni) .and. !empty(caj_tarj->fec2) .and. empty(caj_tarj->cancela)
               if xAJT
                  //buscar juzgado
                  xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
                  infabog->(dbSetOrder(1))
                  if infabog->(dbSeek(xbuscar,.f.))
                     while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                        if !empty(infabog->nrosecreta)
                           axjuzgado:= infabog->nrosecreta
                           fxjuzgado:= infabog->fecha
                        endif
                        infabog->(dbSkip())
                     enddo
                  endif
               endif
               if axjuzgado<>0
                  SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
                  sCli[xpos] += "TARJ JUZ.:"+secretar->(STR(JUZGADO)+'-'+alltrim(SECRETARIA))+" "+abogado->(cmpReturn(caj_tarj->abogado,{|| alltrim(nombre) },1,.f.))
                  aCli[xpos,2]:= caj_tarj->(recno())
               endif
            endif
            ////////

         endif
         dbSkip()
      enddo
      if len(sCli)==0
         Error("Cuenta no registrada")
         Loop
      endif
      xxop:= confirm("Seleccione:",sCli,6,6,"M")
      if xxop==0
         Loop
      endif
      xdni := aCli[xxop,1]
      if aCli[xxop,3]=="T"
         if !empty(aCli[xxop,2])
            caj_tarj->(dbGoto(aCli[xxop,2]))
            ximporte:= 0
            @ 6,6 Say "Importe:" color ngetcolor(6) Get xImporte Picture "9999999.99"
            Read
            if lastKey()!=27
               depjud->(ndbAppend())
               depjud->CTABANC    := xcta
               depjud->TITULAR    := xdni
               depjud->FECHA      := myDate()
               depjud->IMPORTE    := ximporte
               depjud->USERID     := n_userid()
            EndIf
         Else
            Error("Tarjeta Cancelada o Sin Juzgado")
         endif
      Else
         if !empty(aCli[xxop,2])
            caj_cred->(dbGoto(aCli[xxop,2]))
            xImporte:= 0
            @ 6,6 Say "Importe:" color ngetcolor(6) Get xImporte Picture "9999999.99"
            Read
            if lastKey()!=27
               depjud->(ndbAppend())
               depjud->CTABANC    := xcta
               depjud->CODOP      := caj_cred->codop
               depjud->NROCRED    := caj_cred->nrocred
               depjud->FECHA      := myDate()
               depjud->IMPORTE    := ximporte
               depjud->USERID     := n_userid()
            Endif
         Else
            Error("Credito Cancelado o Sin Juzgado")
         endif
      endif
   enddo
Return

function ayuHono(x)
   if empty(x)
      if ayuda2("CODIGO DESCRIPCION","STR(ID)+'¦'+DESCRIP",,"TIPHONO",{{"Codigo:",1}})
         x:= TIPHONO->ID
         return .t.
      else
         return .f.
      endif
   else
      return TIPHONO->(cmpReturn(x,,1,.f.))
   endif
return .f.

Procedure CargaHonoCred()
   local scr:= saveScreen()
   Local xdni:= 0
   local Cod:= "   "
   local Cre:= 0
   local auxhono:= 0
   local xcodhono:= 0

   if !n_Login()
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   xabog:= 0

   while .t.
      nRecu(5,5,11,70)
      @ 07,06 Say "Codigo:      Cr‚dito: "
      @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      @ 08,06 Say "Abogado:" color ngetcolor(6) Get xAbog  Picture "999" Valid {|| x:= AyuAbogado(@xAbog),say(abogado->nombre,8,40),x}
      @ 09,06 Say "Honorarios:" Get auxhono Picture "9999999.99" valid auxhono>=0 //when {|| auxhono:= if(en_ajc(cod,Cre),caj_cred->hono,0),.t.}
      @ 10,06 Say "Codigo:" Get xcodhono Picture "999" valid ayuHono(@xcodhono)
      Read
      if LastKey()==27
         exit
      endif
      @ 09,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
      if mae_cred->propio$NOPROPIO
         Error("Credito no es propio")
         Loop
      endif
      xAJ:= en_ajc(cod,Cre)
      if !xAj
         Error("Credito no esta en legales")
         Loop
      Endif
      if !rangos(xAbog,20,40)
         Error("El Abogado no es un abogado interno")
         Loop
      endif
      xabook:= .f.
      if caj_cred->abogado<>xabog
         cam_abo->(dbSetOrder(2))
         if cam_abo->(dbSeek(cod+str(cre,10),.f.))
            while cam_abo->(!Eof() .and. codop==cod .and. nrocred==cre)
               if cam_abo->abogant==xabog .or. cam_abo->abognue==xabog
                  xabook:= .t.
                  exit
               endif
               cam_abo->(dbSkip())
            enddo
         endif
      else
         xabook:= .t.
      endif
      if !xabook
         Error("El Credito nunca estuvo en este Abogado")
         Loop
      endif
      enco:= .f.
      if cta_hono->(cmpreturn(cod+str(cre,10)+str(xcodhono,3),,2,.f.))
         while cta_hono->(!eof() .and. codop==cod .and. nrocred==cre .and. codint==xcodhono)
            if cta_hono->abogado==xabog
               enco:= .t.
               exit
            endif
            cta_hono->(dbSkip())
         enddo
      endif
      if enco
         if Autorizado("EXTRASUP")
            xmens:= "Credito ya tiene Honorarios con este concepto. Agrega?"
         else
            Error("Credito ya tiene honorarios cargados","con este concepto","Hay que ser supervisor para modificar")
            Loop
         endif
      else
         xmens:= "Confirma Carga de Honorarios?"
      endif
      if confirm(xmens,{"Si","No"})==1
         //caj_cred->(nrlock())
         //caj_cred->Hono:= caj_cred->Hono+auxhono
         cta_hono->(ndbAppend())
         cta_hono->fecha:= myDate()
         cta_hono->codop:= cod
         cta_hono->nrocred:= cre
         cta_hono->codint:= xcodhono
         cta_hono->monto:= auxhono
         cta_hono->abogado:= xabog
         cta_hono->userid:= n_userid()
         dbunlockall()
         dbcommitall()
      endif
   enddo
   restore Screen From Scr
Return

Procedure Carga2HonoCred()
   local scr:= saveScreen()
   Local xdni:= 0
   local Cod:= "   "
   local Cre:= 0
   local auxhono:= 0
   local xcodhono:= 0

   if !n_Login()
      Return
   endif

   while .t.
      nRecu(5,5,10,70)
      @ 07,06 Say "Codigo:      Cr‚dito: "
      @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      @ 08,06 Say "Honorarios:" Get auxhono Picture "9999999.99" valid auxhono>=0
      @ 09,06 Say "Codigo:" Get xcodhono Picture "999" valid ayuHono(@xcodhono)
      Read
      if LastKey()==27
         exit
      endif
      @ 09,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
      if mae_cred->propio$NOPROPIO
         Error("Credito no es propio")
         Loop
      endif
      xAJ:= en_ajc(cod,Cre)
      if !xAj
         Error("Credito no esta en legales")
         Loop
      Endif
      if !rangos(caj_cred->Abogado,20,40)
         Error("credito no esta en abogado interno")
         Loop
      endif
      if cta_hon2->(cmpreturn(cod+str(cre,10)+str(xcodhono,3),,2,.f.))
         Error("Credito ya tiene honorarios cargados","Hay que ser supervisor para modificar")
         Loop
      else
         xmens:= "Confirma Carga de Honorarios?"
      endif
      if confirm(xmens,{"Si","No"})==1
         cta_hon2->(ndbAppend())
         cta_hon2->fecha:= myDate()
         cta_hon2->codop:= cod
         cta_hon2->nrocred:= cre
         cta_hon2->codint:= xcodhono
         cta_hon2->monto:= auxhono
         cta_hon2->userid:= n_userid()
         dbunlockall()
         dbcommitall()
      endif
   enddo
   restore Screen From Scr
Return

Procedure CobroEnFacil()
   local scr:= saveScreen()
   Local xdni:= 0
   local Cod:= "   "
   local Cre:= 0
   local auxhono:= 0

   if !n_Login()
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif

   while .t.
      nRecu(5,5,10,70)
      @ 07,06 Say "Codigo:      Cr‚dito: "
      @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      Read
      if LastKey()==27
         exit
      endif
      @ 09,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
      if mae_cred->propio$NOPROPIO
         Error("Credito no es propio")
         Loop
      endif
      xAJ:= en_ajc(cod,Cre)
      if !xAj
         Error("Credito no esta en legales")
         Loop
      Endif
      if !rangos(caj_cred->Abogado,20,40)
         Error("credito no esta en abogado interno")
         Loop
      endif
      if caj_cred->Abogado==30
         Error("credito esta en abogado extrajudicial")
         Loop
      endif
      if !empty(caj_cred->cobrojud)
         xmens:= "se puede cobrar en facil desde "+dtoc(caj_cred->cobrojud)+" borra?"
      else
         xmens:= "Confirma Cobranza en Facil?"
      endif
      if confirm(xmens,{"Si","No"})==1
         caj_cred->(nrlock())
         if !empty(caj_cred->cobrojud)
            caj_cred->cobrojud:= ctod("")
         else
            caj_cred->cobrojud:= myDate()
         endif
         dbunlockall()
         dbcommitall()
      endif
   enddo
   restore Screen From Scr
Return

Procedure PaseCredGJ()
   local scr:= saveScreen()
   Local xdni:= 0
   local Cod:= "   "
   local Cre:= 0

   if !n_Login()
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif

   while .t.
      nRecu(5,5,10,70)
      @ 07,06 Say "Codigo:      Cr‚dito: "
      @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      Read
      if LastKey()==27
         exit
      endif
      @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
      if mae_cred->propio$NOPROPIO
         Error("Credito no es propio")
         Loop
      endif
      xAJ:= en_ajc(cod,Cre)
      if !xAj
         Error("Credito no esta en legales")
         Loop
      Endif
      if !rangos(caj_cred->Abogado,20,40)
         Error("credito no esta en abogado interno")
      endif
      if !empty(caj_cred->GestJud)
         xmens:= "Credito pasado el "+dtoc(caj_cred->GestJud)+" Sacar?"
      else
         xmens:= "Pasar a Gestion Judicial?"
      endif
      if confirm(xmens,{"Si","No"})==1
         caj_cred->(nrlock())
         if empty(caj_cred->GestJud)
            caj_cred->GestJud:= myDate()
         else
            caj_cred->GestJud:= ctod("")
         endif
         dbunlockall()
         dbcommitall()
      endif
   enddo
   restore Screen From Scr
Return

Procedure ProyCob()
   local scr:= saveScreen()
   Local xdni:= 0
   local Cod:= "   "
   local Cre:= 0
   Local aDatos:= {}, aIndices:= {}
   Local aStru:= {}
   Local Tarj:= Space(19)
   aAdd(aStru, {"vto","C",5,0})
   aAdd(aStru, {"importe" ,"N",10,2})

   if !n_Login()
      Return
   endif

   auxdbf:= getnomdbfaux("pro",".dbf")
   dbCreate(auxdbf,aStru)
   nuse(auxdbf,,.f.,.t.,,"TEMPO")

   aAdd(aDatos,{"VTO","M","VTO" ,"99/99",".T.","!empty(ctod('01/'+vto))",Nil   })
   aAdd(aDatos,{"IMPORTE","M","IMPORTE","9999999.99" ,".T.","importe>=0",Nil   })

   while .t.
   nRecu(5,5,10,70)
   @ 06,06 Say "Tarjeta:" Get xDNI Picture "99999999" Valid {|| xx:= xdni==0 .or. ayuTarj(@xDNI,@Tarj,.t.), If(xx .and. xdni>0,Say(mae_cli->nombre,06,45),Say(space(50),06,45)),xx}
   @ 07,06 Say "Codigo:      Cr‚dito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1) when xdni==0
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) when xdni==0
   Read
   if LastKey()==27
      exit
   endif
   if xdni==0
      @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
      if mae_cred->propio$NOPROPIO
         Error("Credito no es propio")
         Loop
      endif
      xAJ:= en_ajc(cod,Cre)
      if !xAj
         Error("Credito no esta en legales")
         Loop
      Endif
   else
      if !en_ajt(xdni)
         Error("Tarjeta no esta en legales")
         Loop
      endif
   endif
   //grilla
   tempo->(ndbzap())
   aRec:= {}
   if xdni==0
      proycob->(dbSetOrder(1))
      proycob->(dbSeek(cod+str(cre,10),.f.))
      while proycob->(!Eof() .and. codop==cod .and. nrocred==cre)
         tempo->(ndbAppend())
         tempo->vto:= substr(dtoc(proycob->vto),4)
         tempo->importe:= proycob->importe
         aAdd(aRec,proycob->(recno()))
         proycob->(dbSkip())
      enddo
   else
      proycob->(dbSetOrder(2))
      proycob->(dbSeek(str(xdni,8),.f.))
      while proycob->(!Eof() .and. titular==xdni)
         tempo->(ndbAppend())
         tempo->vto:= substr(dtoc(proycob->vto),4)
         tempo->importe:= proycob->importe
         aAdd(aRec,proycob->(recno()))
         proycob->(dbSkip())
      enddo
   endif
   if len(aRec)>0
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
   endif
   for i:= 1 to 20
   tempo->(ndbAppend())
   endfor
   tempo->(dbGoTop())
   tempo->(abmTabla(10,5,20,70,aDatos))
   if confirm("Confirma datos",{"Si","No"})==1
      i:= 1
      tempo->(dbGoTop())
      while tempo->(!Eof())
         if !empty(ctod('01/'+tempo->vto)) .and. tempo->importe>=0
            if i<=len(aRec)
               proycob->(dbGoTo(aRec[i]))
               proycob->(nrlock())
               i++
            else
               proycob->(ndbAppend())
            endif
            proycob->fecha:= myDate()
            proycob->userid:= n_userid()
            if xdni==0
               proycob->codop:= cod
               proycob->nrocred:= cre
            else
               proycob->titular:= xdni
            endif
            proycob->vto:= ctod('01/'+tempo->vto)
            proycob->importe:= tempo->importe
         endif
         tempo->(dbSkip())
      enddo
      for p:= i to len(aRec)
      proycob->(dbGoTo(aRec[p]))
      proycob->(nrlock())
      proycob->(dbDelete())
      endfor
      dbunlockall()
      dbcommitall()
   endif
   enddo
   tempo->(nuse())
   ferase(auxdbf)
   restore Screen From Scr
Return

Procedure InfoProy()
   //compara lo proyectado de cobranzas y lo realmente cobrado.
   Local Scr:= SaveScreen()
   Local xPer1:= xPer2:= space(7)
   xabog:= 0
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Periodo desde:" Get xPer1 Picture "99/9999" valid !empty(ctod("01/"+xPer1))
      @ 7,6 Say "        hasta:" Get xPer2 Picture "99/9999" valid !empty(ctod("01/"+xPer2))
      @ 8,6 Say "Abogado:" color ngetcolor(6) Get xAbog  Picture "999" Valid {|| x:= AyuAbogado(@xAbog),say(abogado->nombre,8,40),x}
      read
      if lastkey()==27
         exit
      endif
      xop:= confirm("Seleccione:",{"Todos","Los que no registran pagos"})
      if xop==0
         loop
      endif
      h:= 1
      StartPrn(,1)
      gtotproy:= 0
      gtotcobr:= 0
      proycob->(dbSetOrder(3))
      proycob->(dbSeek(dtos(ctod("01/"+xPer1)),.f.))
      while proycob->(!Eof() .and. vto<=ctod("01/"+xPer2))
         auxvto:= proycob->vto
         xtotcobr:= 0
         xtotproy:= 0
         titProy(@h,xop)
         ? "Periodo:",substr(dtoc(auxvto),4)
         While proycob->(!eof() .and. vto==auxvto)
            //calcular cobraza en ese periodo
            xokabog:= .f.
            totadesc:= 0
            if !empty(proycob->codop)
               if en_ajc(proycob->codop,proycob->nrocred) .and. caj_cred->abogado==xabog
                  xokabog:= .t.
                  impupago->(dbSetOrder(1))
                  impupago->(dbSeek(proycob->(codop+str(nrocred)),.f.))
                  while impupago->(!Eof() .and. codop==proycob->codop .and. nrocred==proycob->nrocred)
                     if !empty(impupago->Recibo) .and. impupago->fecha>=auxvto .and. impupago->fecha<=lstday(auxvto)
                        totadesc+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
                     endif
                     impupago->(dbSkip())
                  enddo
               endif
            endif
            if !empty(proycob->titular)
               if en_ajt(proycob->titular) .and. caj_tarj->abogado==xabog
                  xokabog:= .t.
                  cta_tarj->(dbSetOrder(1))
                  cta_Tarj->(dbSeek(str(proycob->titular,8)+dtos(auxvto),.t.))
                  while cta_Tarj->(!Eof() .and. titular==proycob->titular .and. fecmov<=lstday(auxvto))
                     if !Empty(cta_tarj->nroRec)
                        do case
                           case cta_tarj->codint==2
                              totadesc+= cta_tarj->haber
                           case cta_tarj->codint==10
                              totadesc+= cta_tarj->haber
                        endcase
                     endif
                     cta_tarj->(dbSkip())
                  enddo
                  aj_tarj->(dbSetOrder(1))
                  aj_Tarj->(dbSeek(str(proycob->titular,8)+dtos(auxvto),.t.))
                  while aj_Tarj->(!Eof() .and. titular==proycob->titular .and. fecmov<=lstday(auxvto))
                     if !Empty(aj_tarj->Recibo)
                        if aj_Tarj->codint==2
                           totadesc+= aj_tarj->haber
                        endif
                     endif
                     aj_tarj->(dbSkip())
                  enddo
               endif
            endif
            if xokabog
               if xop==1
                  titProy(@h,xop)
                  ? proycob->codop,proycob->nrocred,proycob->titular,proycob->importe
                  ?? "",Str(totaDesc,10,2),"     %"+str(100/proycob->importe*totaDesc,7,2)
                  xtotcobr+= totaDesc
                  xtotproy+= proycob->importe
               else
                  if Round(totaDesc,2)==0
                     titProy(@h,xop)
                     ? proycob->codop,proycob->nrocred,proycob->titular
                     if !empty(proycob->codop)
                        mae_cred->(cmpreturn(proycob->(codop+str(nrocred)),,3,.f.))
                        mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                     else
                        mae_cli->(cmpreturn(proycob->titular,,1,.f.))
                     endif
                     ?? "",mae_cli->nombre
                     ?? "",proycob->importe
                     xtotproy+= proycob->importe
                  endif
               endif
            endif
            proycob->(dbskip())
         enddo
         if xop==1
            ? "     Total del periodo:",str(xtotproy,10,2)
            ?? "",str(xtotcobr,10,2),"     %"+str(100/xtotproy*xtotcobr,7,2)
         else
            ? "                                              Total del periodo:",str(xtotproy,10,2)
         endif
         gtotproy+= xtotproy
         gtotcobr+= xtotcobr
      enddo
      if xop==1
         ? "     Total del general:",str(gtotproy,10,2)
         ?? "",str(gtotcobr,10,2),"     %"+str(100/gtotproy*gtotcobr,7,2)
      else
         ? "                                              Total del general:",str(gtotproy,10,2)
      endif
      Eject
      EndPrn()
   enddo
   Restore Screen From Scr
Return

Function titProy(h,xop)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      if xop==1
         ? "Informe de Proyecciones de Cobranzas de Abogado",myDate(),"Hoja:",Str(h++,3)
         ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
         ?
         ? "-----------------------------------------------------------"
         ? "   Credito     Tarjeta  Proyectado    Cobrado        Porc. "
         ? "-----------------------------------------------------------"
         //123 1234567890 12345678 1234567890 1234567890      %1234567
      else
         ? Space(50),"Fecha:",myDate(),"Hoja:",Str(h++,3)
         ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
         ?
         ? "                      Solicitamos informacion de los siguientes creditos"
         ? "pasados que estaba proyectado cobrar y no registran pagos."
         ? "---------------------------------------------------------------------------"
         ? "   Credito     Tarjeta  Cliente                                  Proyectado"
         ? "---------------------------------------------------------------------------"
         //123 1234567890 12345678 1234567890123456789012345678901234567890 1234567890
      endif
   endif
return

Procedure PrnCartaMora()
   local getlist:= {}
   local scr:= saveScreen()
   local xok

   if empty(_fv)
      @ 1,1 Say "Fecha de Vencimiento:" Get _fv valid _fv>=myDate()
      read
      restore screen from scr
      if lastkey()==27
         return
      endif
   endif
   if carmora->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      xok:= Confirm("Carta ya enviada. Reimprime?",{"No","Si","Cambia Datos"})
      if xok==2
         xok:= .t.
      else
         if xok==2
            nRecu(5,5,10,70)
            carmora->(nrlock())
            ximporte:= carmora->importe
            @ 6,6 Say "Importe Calculado: "+Str(mae_cred->((cuotadeu*impcuota)+gastos),10,2)
            @ 7,6 Say " Importe en Carta: "+Str(ximporte,10,2)
            @ 8,6 Say "          Importe:" Get ximporte
            @ 9,6 Say "      Vencimiento:" Get _fv
            read
            if lastkey()<>27
               carmora->fecven := _fv
               carmora->importe:= ximporte
            endif
            carmora->(dbunlock())
            carmora->(dbcommit())
         endif
         xok:= .f.
      endif
   else
      xok:= confirm("confirma carta de mora",{"Si","No"})==1
   endif
   if xok
      en_ajc(mae_cred->codop,mae_cred->nrocred)
      cCartaMoraNue(caj_cred->codop,caj_cred->nrocred,mae_cred->codsolic,0,_fv)
      if mae_cred->codgara>0
         cCartaMoraNue(caj_cred->codop,caj_cred->nrocred,mae_cred->codsolic,mae_cred->codgara,_fv)
      endif
   endif

return

Procedure TPrnCartaMora(xdni)
   local getlist:= {}
   local scr:= saveScreen()
   local xok
   local xmes
   local xano
   local xup
   local xuc
   local xur
   local ximporte

   tarjetas->(cmpReturn(xdni,,1,.f.))
   if empty(_fv)
      @ 1,1 Say "Fecha de Vencimiento:" Get _fv valid _fv>=myDate()
      read
      restore screen from scr
      if lastkey()==27
         return
      endif
   endif
   if carmtar->(cmpreturn(str(tarjetas->titular),,1,.f.))
      xok:= Confirm("Carta ya enviada. Reimprime?",{"No","Si"})==2
   else
      //calcular el monto de moratoria
      //buscar el saldo del ultimo resumen que pago y sumarle solo
      //las compras futuras (si no tiene pagos buscar el resumen
      //en que entro la primer cuota del ultimo cupon)
      xup:= ctod("")
      xuc:= ctod("")
      xsaldo:= 0
      cup_item->(dbSetOrder(2))
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==tarjetas->titular)
         if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 .or. Cta_Tarj->CodInt==13 // pagos y Cartas
            xup:= cta_Tarj->fecmov
         endif
         if Cta_Tarj->CodInt==1
            cup_item->(dbSeek(str(cta_tarj->cupon),.f.))
            xuc:= cup_item->(atod({01,mes,ano}))
         endif
         xsaldo+= cta_tarj->(debe-haber)
         Cta_Tarj->(dbSkip())
      EndDo
      xur:= incmonth(fstday(max(xup,xuc)),1)
      ximporte:= 0
      xano:= 0
      xmes:= 0
      liquida->(dbSetOrder(2))
      liquida->(dbSeek(STR(tarjetas->TITULAR),.f.))
      while liquida->(!eof() .and. titular==tarjetas->titular .and. str(ano,4)+str(mes,2)<=str(year(xur),4)+str(month(xur),2))
         ximporte:= liquida->(sald_act+dsald_act)
         xano:= liquida->ano
         xmes:= liquida->mes
         liquida->(dbSkip())
      enddo
      liquida->(dbSetOrder(1))
      xmes++
      if xmes>12
         xmes-=12
         xano++
      endif
      cupones->(dbSetOrder(2))
      cup_item->(dbSetOrder(3))
      cup_item->(dbSeek( str(tarjetas->titular)+STR(xANO,4)+STR(xMES,2),.t.))
      while cup_item->(!Eof() .and. titular==tarjetas->titular)
         cupones->(dbSeek(cup_item->nrocupon,.f.))
         ximporte+= cupones->impCuota
         cup_item->(dbSkip())
      enddo
      cupones->(dbSetOrder(1))
      cup_item->(dbSetOrder(1))
      if ximporte<=0
         error("Error en monto")
         xok:= .f.
      else
         xok:= confirm("confirma carta de mora. $"+alltrim(str(ximporte,10,2)),{"Si","No"})==1
      endif
      if xok
         carmtar->(ndbAppend())
         carmtar->userid := n_userid()
         carmtar->titular:= tarjetas->titular
         carmtar->fecha  := myDate()
         carmtar->fecven := _fv
         carmtar->importe:= ximporte
      endif
   endif
   if xok
      en_ajt(tarjetas->titular,,tarjetas->ntarj)
      txtCMT(tarjetas->titular,0,_fv)
      if tarjetas->garante>0
         txtCMT(tarjetas->titular,tarjetas->garante,_fv)
      endif
   endif

return

//******************************
Function txtCMT(titu,gartarj,fv)
   local xNomb,xmoneda:= "$"
   mae_cli->(cmpReturn(titu,,1,.f.))
   tituNombre:= mae_cli->nombre
   if gartarj>0
      mae_cli->(cmpReturn(gartarj,,1,.f.))
   endif
   Startprint(,1)
   param->(nrlock())
   ncarta:= param->numcarta+1
   param->numcarta:= ncarta
   param->(dbcommit())
   param->(dbunlock())
   Startprint(,1)
   ?
   ?
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nExpande(direcc+" - "+telef+"    Carta N§ "+alltrim(str(ncarta)))
   ?
   ?
   ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
   ?
   ?
   ? "                               Ref.: PLAN DE REFINANCIACION DE DEUDA"
   ? "                                TARJETA FACIL CARD:",tarjetas->ntarj
   ? nNegrita("                                          CON QUITA DE INTERESES    ")
   ?
   ? "Señor/a:",mae_cli->nombre,if(gartarj>0,"  GARANTIA DE "+titunombre,"")
   ? "        ",mae_cli->domicilio
   ? "        ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   ? "        ",mae_cli->localidad
   ? "        ",mae_cli->codpost
   AddCarta(ncarta,mae_cli->codigo,"MORATAR","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"EXTRAJUDICIAL","MORATORIA DE TARJETA")
   ?
   ?
   ? "DE NUESTRA CONSIDERACION:"
   ? "                          Ponemos a  su  dispocicion, un plan de mo-"
   ? "ratoria que consiste en el pago del saldo de su deuda sin  intereses"
   ? "punitorios y en cuotas.-"
   ?
   ? "                          1) Plan A: Entrega y dos cuotas sin  inte-"
   ? "                             res."
   ?
   ? "                          2) Plan B: Hasta 6 cuotas sin entrega  con"
   ? "                             minimo de interes."
   ?
   ? "                          Saldo de su deuda a la fecha:",xmoneda,str(carmtar->importe,10,2)
   ?
   ? "                          Moneda de pago: PESOS"
   ?
   ? "                          Fecha de Vencimento del Plan:",fv
   ?
   ? "                          Es nuestro deber informarle  que  ante  su"
   ? "negativa iniciaremos las acciones judiciales tendientes al cobro con"
   ? "costas e intereses a su cargo."
   ?
   ? "                          Solicite  mayor informacion al Te.351-5551330."
   ?
   ?
   ? "                                     Saludamosle muy atte."
   Eject
   EndPrint()
   dbunlockall()
   dbcommitall()
Return nil





Procedure CargaAcc(xdni)
   Local scr:= saveScreen()
   Local GetList:= {}
   Local xmens:= space(50)
   Local xcod:= 0
   if xdni<>0
      nRecu(1,1,5,78)
      @ 2,2 Say "Accion.:" get xcod Picture "99999" valid {|| rta:= ayuaccion(@xcod),say(accion->descrip,2,30),rta}
      @ 3,2 Say "Mensaje:" get xmens Picture "@!"
      read
      if lastkey()==13
         prepjud->(ndbAppend())
         prepjud->dni := xdni
         prepjud->codint := xcod
         prepjud->mensaje := xmens
         prepjud->fecha:= myDate()
         prepjud->userid:= n_userid()
      endif
   endif
   KEYBOARD CHR(27)
   restore Screen From Scr
Return

function ayuaccion(xcod)
   local rta
   if empty(xcod)
      if Ayuda2("CODIGO ACCION","STR(CODINT)+'¦'+DESCRIP",,"ACCION",{{"CODIGO:",1}})
         rta:= .t.
         xcod:= accion->codint
      else
         rta:= .f.
      endif
   else
      rta:= accion->(cmpreturn(xcod,,1,.f.))
   endif
return rta

//********************************
Procedure DepJudCtaBan()
   Local xx
   Local xxop
   Local sCtas
   Local xCont
   Local xCtaBan
   if !n_Login()
      Return
   endif
   if alltrim(n_WhoAmi())<>"LUIS"
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Return
      endif
   endif
   While .t.
   nRecu(4,5,24,78)
   xdni:= 0
   xcodop:= "   "
   xnumero:= 0
   xtarjeta:= space(19)
   @ 5,6 Say "DNI....:" get xdni Picture "99999999" valid AyuCli(@xdni)
   read
   if lastkey()==K_ESC
      exit
   endif
   aStr:= {}
   aCtrl:= {}
   xAJ:= .f.
   xAJT:= .f.
   if tarjetas->(cmpreturn(xdni,,1,.f.))
      axjuzgado:= 0
      xtarjeta:= tarjetas->ntarj
      xAJT:= en_ajt(xdni) .and. !empty(caj_tarj->fec2) .and. empty(caj_tarj->cancela)
      if xAJT
         //buscar juzgado
         xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if !empty(infabog->nrosecreta)
                  axjuzgado:= infabog->nrosecreta
                  fxjuzgado:= infabog->fecha
               endif
               infabog->(dbSkip())
            enddo
         endif
      endif
      if axjuzgado<>0
         SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
         aAdd(aStr,"TARJ JUZ.:"+secretar->(STR(JUZGADO)+'-'+SECRETARIA)+" "+abogado->(cmpReturn(caj_tarj->abogado,{|| nombre },1,.f.)))
         aAdd(aCtrl,{"T",caj_tarj->(recno()),secretar->(recno()),abogado->(recno())})
      endif
   endif
   xAJC:= .f.
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(xdni,.f.))
   While mae_cred->(!Eof() .and. codsolic==xdni)
      if !mae_cred->propio$NOPROPIO
         axjuzgado:= 0
         xAjC:= en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !empty(caj_cred->fec2) .and. empty(caj_cred->cancela)
         if xAJC
            //buscar juzgado
            xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
            infabog->(dbSetOrder(1))
            if infabog->(dbSeek(xbuscar,.f.))
               while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                  if !empty(infabog->nrosecreta)
                     axjuzgado:= infabog->nrosecreta
                     fxjuzgado:= infabog->fecha
                  endif
                  infabog->(dbSkip())
               enddo
            endif
         endif
         if axjuzgado<>0
            SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
            aAdd(aStr,"CRE."+MAE_CRED->(CODOP+"/"+ALLTRIM(STR(NROCRED)))+" EN JUZ:"+secretar->(STR(JUZGADO)+'-'+SECRETARIA)+" "+abogado->(cmpReturn(caj_cred->abogado,{|| nombre },1,.f.)))
            aAdd(aCtrl,{"C",caj_cred->(recno()),secretar->(recno()),abogado->(recno())})
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   if len(aStr)==0
      Error("Credito o Tarjeta","No esta en accion judicial","o no tienen el juzgado cargado")
      Loop
   endif
   mae_cli->(cmpreturn(xdni,,1,.f.))
   @ 5,30 Say mae_cli->nombre
   xxop:= confirm("Seleccione:",aStr,6,6,"M")
   if xxop==0
      Loop
   endif
   if aCtrl[xxop,1]=="T"
   caj_tarj->(dbGoto(aCtrl[xxop,2]))
   secretar->(dbGoto(aCtrl[xxop,3]))
   abogado->(dbGoto(aCtrl[xxop,4]))
   aCtas:= {}
   sCtas:= GetCtaJud(nil,nil,caj_tarj->titular,@aCtas)
   xCont:= .t.
   if len(aCtas)>0
      mCtas:= {}
      For xxop:= 1 to len(aCtas)
      aAdd(mCtas,aCtas[xxop,1])
      EndFor
      xxop:= Confirm("Seleccione:",mCtas,5,5,"M")
      if xxop>0
         xCont:= .f.
         xx:= Confirm("Cta:"+mCtas[xxop],{"Modifica","Borra"})
         if xx>0
            if xx==2
               ctajud->(dbGoto(aCtas[xxop,2]))
               ctajud->(nrLock())
               ctajud->(dbDelete())
               ctajud->(dbunlock())
               ctajud->(dbcommit())
            else
               xSaldoCta:= 0
               xCtaBan:= mCtas[xxop]
               @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
               @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
               @ 8,6 Say "Saldo Cta. Nueva:" color ngetcolor(6) Get xSaldoCta Picture "9999999.99" valid xSaldoCta>=0 when !empty(xCtaBan)
               Read
               if lastKey()!=27
                  ctajud->(dbGoto(aCtas[xxop,2]))
                  ctajud->(nrLock())
                  ctajud->ctabanc:= xctaban
                  ctajud->userid := n_userid()
                  ctajud->(dbunlock())
                  ctajud->(dbcommit())
                  if xSaldoCta>0
                     depjud->(ndbAppend())
                     depjud->CTABANC    := xctaban
                     depjud->TITULAR    := caj_tarj->titular
                     depjud->FECHA      := myDate()
                     depjud->IMPORTE    := xSaldoCta
                     depjud->USERID     := n_userid()
                     sAbo:= alltrim(abogado->nombre)
                     sMat:= "MAT.:"+alltrim(abogado->matricula)
                     sCalle:= padr(alltrim(abogado->domicilio),len(abogado->domicilio),"-")
                     sAutos:= padr(alltrim(mae_cli->nombre)+'-ORDINARIO"',50,"-")
                     sJuz:= secretar->juzgado
                     CartaBanco(sAbo,sMat,sCalle,sAutos,sJuz,alltrim(xctaban))
                  endif
               endif
            endif
         endif
      endif
   endif
      if xCont
         xSaldoCta:= 0
         xCtaBan:= space(15)
         @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
         @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
         @ 8,6 Say "Saldo Cta. Nueva:" color ngetcolor(6) Get xSaldoCta Picture "9999999.99" valid xSaldoCta>=0 when !empty(xCtaBan)
         Read
         if lastKey()!=27
            if !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
               ctajud->(ndbAppend())
               ctajud->ctabanc:= xctaban
               ctajud->titular:= caj_tarj->titular
               ctajud->fecha  := myDate()
               ctajud->userid := n_userid()
               ctajud->(dbunlock())
               ctajud->(dbcommit())
               if xSaldoCta>0
                  depjud->(ndbAppend())
                  depjud->CTABANC    := xctaban
                  depjud->TITULAR    := caj_tarj->titular
                  depjud->FECHA      := myDate()
                  depjud->IMPORTE    := xSaldoCta
                  depjud->USERID     := n_userid()
                  sAbo:= alltrim(abogado->nombre)
                  sMat:= "MAT.:"+alltrim(abogado->matricula)
                  sCalle:= padr(alltrim(abogado->domicilio),len(abogado->domicilio),"-")
                  sAutos:= padr(alltrim(mae_cli->nombre)+'-ORDINARIO"',50,"-")
                  sJuz:= secretar->juzgado
                  CartaBanco(sAbo,sMat,sCalle,sAutos,sJuz,alltrim(xctaban))
               endif
            endif
         EndIf
      EndIf
   Else
   caj_cred->(dbGoto(aCtrl[xxop,2]))
   secretar->(dbGoto(aCtrl[xxop,3]))
   abogado->(dbGoto(aCtrl[xxop,4]))
   aCtas:= {}
   sCtas:= GetCtaJud(caj_cred->codop,caj_cred->nrocred,nil,@aCtas)
   xCont:= .t.
   if len(aCtas)>0
      mCtas:= {}
      For xxop:= 1 to len(aCtas)
      aAdd(mCtas,aCtas[xxop,1])
      EndFor
      xxop:= Confirm("Seleccione:",mCtas,5,5,"M")
      if xxop>0
         xCont:= .f.
         xx:= Confirm("Cta:"+mCtas[xxop],{"Modifica","Borra"})
         if xx>0
            if xx==2
               ctajud->(dbGoto(aCtas[xxop,2]))
               ctajud->(nrLock())
               ctajud->(dbDelete())
               ctajud->(dbunlock())
               ctajud->(dbcommit())
            else
               xSaldoCta:= 0
               xCtaBan:= mCtas[xxop]
               @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
               @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
               @ 8,6 Say "Saldo Cta. Nueva:" color ngetcolor(6) Get xSaldoCta Picture "9999999.99" valid xSaldoCta>=0 when !empty(xCtaBan)
               Read
               if lastKey()!=27
                  ctajud->(dbGoto(aCtas[xxop,2]))
                  ctajud->(nrLock())
                  ctajud->ctabanc:= xctaban
                  ctajud->userid := n_userid()
                  ctajud->(dbunlock())
                  ctajud->(dbcommit())
                  if xSaldoCta>0
                     depjud->(ndbAppend())
                     depjud->CTABANC    := xctaban
                     depjud->CODOP      := caj_cred->codop
                     depjud->NROCRED    := caj_cred->nrocred
                     depjud->FECHA      := myDate()
                     depjud->IMPORTE    := xSaldoCta
                     depjud->USERID     := n_userid()
                     sAbo:= alltrim(abogado->nombre)
                     sMat:= "MAT.:"+alltrim(abogado->matricula)
                     sCalle:= padr(alltrim(abogado->domicilio),len(abogado->domicilio),"-")
                     sAutos:= padr(alltrim(mae_cli->nombre)+'-EJECUTIVO"',50,"-")
                     sJuz:= secretar->juzgado
                     CartaBanco(sAbo,sMat,sCalle,sAutos,sJuz,alltrim(xctaban))
                  endif
               endif
            endif
         endif
      endif
   endif
      if xCont
         xSaldoCta:= 0
         xCtaBan:= space(15)
         @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
         @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
         @ 8,6 Say "Saldo Cta. Nueva:" color ngetcolor(6) Get xSaldoCta Picture "9999999.99" valid xSaldoCta>=0 when !empty(xCtaBan)
         Read
         if lastKey()!=27
            if !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
               ctajud->(ndbAppend())
               ctajud->ctabanc:= xctaban
               ctajud->codop  := caj_cred->codop
               ctajud->nrocred:= caj_cred->nrocred
               ctajud->fecha  := myDate()
               ctajud->userid := n_userid()
               ctajud->(dbunlock())
               ctajud->(dbcommit())
               if xSaldoCta>0
                  depjud->(ndbAppend())
                  depjud->CTABANC    := xctaban
                  depjud->CODOP      := caj_cred->codop
                  depjud->NROCRED    := caj_cred->nrocred
                  depjud->FECHA      := myDate()
                  depjud->IMPORTE    := xSaldoCta
                  depjud->USERID     := n_userid()
                  sAbo:= alltrim(abogado->nombre)
                  sMat:= "MAT.:"+alltrim(abogado->matricula)
                  sCalle:= padr(alltrim(abogado->domicilio),len(abogado->domicilio),"-")
                  sAutos:= padr(alltrim(mae_cli->nombre)+'-EJECUTIVO"',50,"-")
                  sJuz:= secretar->juzgado
                  CartaBanco(sAbo,sMat,sCalle,sAutos,sJuz,alltrim(xctaban))
               endif
            endif
         EndIf
      EndIf
   endif
   enddo
Return

Procedure CartaBanco(sAbo,sMat,sCalle,sAutos,sJuz,sCuenta)
   if confirm("Imprime carta al banco",{"Si","No"})==1
      Startprint(,1)
      ?
      ?
      ?
      ?
      ? nNegrita("                                          Cba, "+strfec)
      ?
      ? nNegrita("Señor Gerente")
      ? nNegrita("Banco Provincia de Cordoba")
      ? nNegrita("Sucursal Tribunales")
      ? nNegrita("S          /             D")
      ?
      ? PadL(sAbo+" "+sMat,75)
      ? 'con domicilio en calle '+sCalle+' de esta ciudad de Cordoba,'
      ? 'por la participacion  acordada  en  los  autos  caratulados  "FACIL S.A. C/'
      ? sAutos+', que se tramita por ante'
      ? 'el Juzgado de '+Str(sJuz,2)+' Nominacion Civil y Comercial,  solicito  por  la  presente'
      ? 'tenga a bien informar sobre los  fondos  existentes  en  la  cuenta  numero'
      ? sCuenta+".-"

      ? '                                 Sin otro particular saludo a Ud. muy atte.'
      ?
      ?
      ?
      ?
      ?
      ? PadL(PadC(sAbo,max(len(sAbo),len(sMat))),75)
      ? PadL(PadC(sMat,max(len(sAbo),len(sMat))),75)
      Eject
      EndPrint()
   endif
Return

Function GetCtaJud(xcod,xcre,xtit,aCtas)
   local rta:= ""
   aCtas:= {}
   if xtit==nil
      ctajud->(dbSetOrder(2))
      ctajud->(dbSeek(xcod+str(xcre,10),.f.))
      while ctajud->(!eof() .and. codop==xcod .and. nrocred==xcre)
         aAdd(aCtas,{ctajud->ctabanc,ctajud->(recno())})
         rta+= alltrim(ctajud->ctabanc)+"|"
         ctajud->(dbskip())
      enddo
   else
      ctajud->(dbSetOrder(3))
      ctajud->(dbSeek(str(xtit,8),.f.))
      while ctajud->(!eof() .and. titular==xtit)
         aAdd(aCtas,{ctajud->ctabanc,ctajud->(recno())})
         rta+= alltrim(ctajud->ctabanc)+"|"
         ctajud->(dbskip())
      enddo
   endif
return rta

Procedure CtrlSaldosTL()
   local rr
   startprn(,1)
   select caj_tarj
   dbgotop()
   while !eof()
      rr:= recno()
      if Empty(Caj_tarj->Cancela)
         xdni:= caj_tarj->titular
         tarjetas->(cmpreturn(xdni,,1,.f.))
         mae_cli->(cmpreturn(xdni,,1,.f.))
   
         mSaldo:= 0
         xAJ:= en_ajt(xdni,,tarjetas->ntarj)
         if xAJ
            lExJud:= !t_en_Abo()
            if !lExJud
               aDatos:= {}
               mSaldo:= Saldo_AJT(xdni,tarjetas->ntarj,@aDatos,.f.)
               if aDatos[1]<10
                  ? str(xdni,8),"SALDO: "+Str(aDatos[1],10,2)
               endif
            endif
         endif
      endif
      select caj_tarj
      dbgoto(rr)
      dbskip()
      work()
   enddo
   eject
   endprn()
Return

//*************************
Procedure TAccion_Jud(vDni,labona,lconsulta,aCobrador)
   // cargas en accion judicial de tarjetas
   local scr:= saveScreen(),xDNI:= 0,lpt,msaldo:= 0,Tarj:= Space(19),xCodigo:= 0,_numrec:= 0,lCancela:= " ",lImprime:= " ",xMarti:= " "
   local dmes:= 0,dano:= 0,saux,xDescuAcu:= 0
   local btarj:= {|| !PROPIO$NOPROPIO}
   ifnil(@labona,.f.)
   ifnil(@lconsulta,.f.)
   if !labona
      if !n_login()
         return
      endif
   endif
   While .t.
   aFP:= {}
   nRecu(10,10,23,78)
   //
   if vDni==Nil
      @ 11,11 Say "DNI:" color ngetcolor(6) Get xDNI Picture "99999999" Valid {|| xx:= ayuTarj(@xDNI,@Tarj,.t.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
      Read
      if LastKey()==27
         exit
      endif
   else
      xDni:= vDni
      @ 11,11 Say "DNI: "+Str(xDni,8) color nGetColor(6)
      if !Eval({|| xx:= ayuTarj(@xDNI,@Tarj,.t.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx})
         exit
      EndIf
   endif
   //
   mSaldo:= 0
   xAJ:= en_ajt(xdni,,tarjetas->ntarj)
   lExJud:= !t_en_Abo()
   aDatos:= {}
   _numrec:= 0
   lImprime:= " "
   xMarti:= " "
   lCancela:= " "
   condescu:= .f. //ti_desc->(cmpreturn(tarjetas->titular,,1,.f.))
   if condescu
      xcarta:= 0
      @ 1,1 Say "N§ de Carta:" Get xcarta valid xcarta==ti_desc->numcarta .or. xcarta==0
      read
      if lastkey()==27 .or. xcarta==0
         condescu:= .f.
      endif
   endif
   xda:= 0
   xfda:= ctod("")
   xuda:= ""
   mSaldo:= Saldo_AJT(xdni,tarjetas->ntarj,@aDatos,condescu,@xda,@xfda,@xuda)
   if aCobrador==nil
      aCobrador:= caj_tarj->titular
   endif
   if !empty(xfda)
      Error("Monto autorizado para cancelar hasta:"+dtoc(xfda),"$"+str(xda,10,2),"autorizado por: "+n_whoami(xuda))
   endif
   xMontoJuicio:= 0
   ximpo2:= 0
   xImpo:= 0
   xNroLiq:= ""
   xInteres:= 0
   xIntCob:= 0
   xPagos:= 0
   xGastos:= 0
   xDescuAcu:= 0
   xCartas:= 0
   if !xAJ
      // persona no esta en accion judicial
      xPer:= GetCAnt()
      dCierreAnt:= cierres->FecCierre
      xPer:= GetCAct()
      dCierreAct:= cierres->FecCierre
      dFecVenc:= cierres->fecvenc
      if Empty(xPer)
         Error("No esta cargado el archivo de cierres")
         Return
      endif
      dmes:= xPer[2]
      dano:= xPer[1]
      dmes1:= dmes+1
      dano1:= dano
      if dmes1>12
         dmes1:=1
         dano1++
      endif
      // calcular importe de deuda para pasar a legales
      msaldo:= 0
      ttotImp:= 0
      // calcular intereses desde el ultimo pago o ultimo resumen a hoy
      xFechaUP:= ctod('')
      Cta_tarj->(ordSetFocus(1))
      Cta_tarj->(dbSeek(Str(xdni,8),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni)
         if cta_tarj->(eval(btarj))
            if Cta_Tarj->Codint!=11
               mSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
            endif
            if Cta_Tarj->Codint==2
               xFechaUP:= Cta_Tarj->FecMov
            EndIf
         endif
         Cta_Tarj->(dbSkip())
      EndDo
      xImpo:= mSaldo
      //calcular sellado de compras futuras
      totcomp:= 0
      cupones->(dbSetOrder(2))
      cup_item->(dbSetOrder(3))
      cup_item->(dbSeek(str(xdni),.f.))
      while cup_item->(!Eof() .and. titular==xdni)
         if cup_item->(eval(btarj))
            if cup_item->(empty(nroliq))
               cupones->(dbSeek(cup_item->nrocupon,.f.))
               totcomp+= cupones->impCuota
            endif
         endif
         cup_item->(dbskip())
      endDo
      hSellados:= 0 //Round((totcomp)*param->sellado,2) 21/11/97
   endif
   if xAJ
      xmorato:= .f.
      rtamorato:= enMoratoria(nil,nil,caj_tarj->titular)
      if rtamorato[2]
         xmorato:= .t.
         if alltrim(moratarj->userid_a)<>"INCOB"
            if rtamorato[8]=="A" //.and. moratarj->plan_a>=300
               TPlanMora()
            endif
            ok4:= SetKey(K_F4,{|| pasePlanMora("T")})
            Error("TARJETA EN MORATORIA","F4 - Cambio Plan","PLAN ACT.:"+rtamorato[8]+if(rtamorato[8]=="A"," VENC:"+dtoc(rtamorato[10]),""))
            SetKey(K_F4,ok4)
            if rtamorato[8]=="C"
               TPlanMora()
            endif
         else
            Error("TARJETA EN MORATORIA INCOBRABLES","VENC:"+dtoc(rtamorato[10]))
         endif
      EndIf
      If Empty(aDatos[11])
         if lExJud
            @ 15,11 Say "DEUDA INI.: "+Str(aDatos[8],10,2)+" AL "+dtoc(aDatos[9]) color ngetcolor(6)
         else
            @ 15,11 Say "DEUDA INI.: "+Str(aDatos[8],10,2)+" AL "+dtoc(aDatos[9]) color ngetcolor(6)
            @ 16,11 Say "INT.COB...: "+Str(aDatos[2],10,2) color ngetcolor(6)
            @ 17,11 Say "INT.AL DIA: "+Str(aDatos[3],10,2) color ngetcolor(6)
            @ 18,11 Say "PAGOS.....:("+Str(aDatos[4],10,2)+")  Ultimo Pago el "+dtoc(aDatos[5]) color ngetcolor(6)
            @ 19,11 Say "DESCUENTOS:("+Str(aDatos[6],10,2)+")" color ngetcolor(6)
            @ 20,11 Say "RECARGOS..: "+Str(aDatos[7]+aDatos[13]+aDatos[10],10,2) color ngetcolor(6)
            @ 21,11 Say "SALDO ....: "+Str(aDatos[1],10,2) color ngetcolor(6)
         endif
      else
         //en juicio
         @ 15,11 Say "DEUDA INI.: "+Str(aDatos[8],10,2)+" AL "+dtoc(aDatos[9])+" JUICIO:"+Str(aDatos[12],10,2)+" AL "+dtoc(aDatos[11]) color ngetcolor(6)
         @ 16,11 Say "INT.COB...: "+Str(aDatos[2],10,2) color ngetcolor(6)
         if !empty(caj_tarj->fec3)
            @ 16,35 Say "EN INCOBRABLE: "+dtoc(caj_tarj->fec3)
         endif
         @ 17,11 Say "INT.AL DIA: "+Str(aDatos[3],10,2) color ngetcolor(6)
         @ 18,11 Say "PAGOS.....:("+Str(aDatos[4],10,2)+")  Ultimo Pago el "+dtoc(aDatos[5]) color ngetcolor(6)
         @ 19,11 Say "DESCUENTOS:("+Str(aDatos[6],10,2)+")" color ngetcolor(6)
         @ 20,11 Say "RECARGOS..: "+Str(aDatos[10]+aDatos[13],10,2) color ngetcolor(6)
         @ 21,11 Say "SALDO ....: "+Str(aDatos[1],10,2) color ngetcolor(6)
      endif

      //ver aca saldo matilde cambiado el 2 de julio para que aparezca el monto que autorizo matilde
      if !empty(xfda)
         //if  xfda>=myDate()
            xMDias:= max(mydate()-xfda,0)
            xMint:= round(xda*(xMDias*GetTasaAjt(xfda)/30),2)
            @ 22,11 Say "MATILDE: "+Str(xda+xMInt,10,2)+" "+dtoc(xfda)+" Int.Pun.:"+str(xMInt,10,2)  color ngetcolor(6)
            xda+= xMInt //le sumo los punitorios
         //endif
      endif

      if lconsulta
         nInkey(0)
         exit
      endif
      //////////
      if !Empty(Caj_tarj->Cancela)
         if Confirm("Tarjeta cancelada el "+Dtoc(Caj_tarj->Cancela),{"Salir","Continuar"})!=2
            if vDni==Nil
               loop
            else
               exit
            endif
         else
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               if vDni==Nil
                  loop
               else
                  exit
               endif
            endif
         endif
      endif
      if !empty(Caj_tarj->fec2)
         //en juicio
         if labona
            xCodigo:= 101
         else
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Loop
            endif
            xCodigo:= Confirm("Seleccione...",{"PAGOS      ",;
               "GASTOS     ",;
               "DESCUENTOS ",;
               "INTERESES  ",;
               "CANCELACION"},04,50,"M")
            xCodigo+= 100
         endif
      else
         if labona
            xCodigo:= 1
            if !empty(caj_tarj->fec3)
               xCodigo:= 101
            endif
         else
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Loop
            endif
            if lExjud
               xCodigo:= 4
            else
               xCodigo:= Confirm("Seleccione...",{"PAGOS                     ",;
                  "GASTOS INIC.JUICIO        ",;
                  "DESCUENTOS                ",;
                  "PASE DE ABOGADO           ",;
                  "OTROS GASTOS              ",;
                  "CANCELACION               ",;
                  "VOLVER A EXTRAJUDICIAL    "},04,50,"M")
            endif
         endif
      endif
      if LastKey()==27
         exit
      endif
      xNroInt:= caj_tarj->nroint
      /////////

      xDescu:= 0
      xFecAbo:=  Caj_tarj->FecAbog
      xAbogado:= Caj_Tarj->Abogado
      xInijui:= " "
      xImpoGast:= 0
      if xCodigo==3 .or. xCodigo==103
         if !Autorizado("SUPER")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Loop
         endif
      endif
      do case
         case aScan({1,3,101,103,104},xCodigo)>0
            xDescu:= 0
            if xMorato
               if rtamorato[2]
                  xImpo:= rtamorato[13]  //4]
                  xDescu:= mSaldo-rtamorato[4]
                  xImpo2:= rtamorato[4]
               endif
            endif
            @ 12,11 Say "IMPORTE...:" color ngetcolor(6) Get xImpo   Picture "9999999.99" Valid Rangos(xImpo,0.01)
            If xCodigo==1 .or. xCodigo==101
               @ 13,11 Say "IMPRIME...:" color ngetcolor(6) Get lImprime Picture "!" valid lImprime$"SN"
               if xCodigo==101
                  if !xMorato
                     @ 14,11 Say "CANCELA...:" color ngetcolor(6) Get lCancela Picture "!" valid lCancela$"SN"
                  else
                     lCancela:= "N"
                  endif
               else
                  @ 14,11 Say "CANCELA...:" color ngetcolor(6) Get lCancela Picture "!" valid lCancela$"SN"
               endif
               @ 14,30 Say "MARTILLERO:" Get xMarti Picture "!" valid xMarti$"SN"
            EndIf
         case xCodigo==4
            xFecAbo:= myDate()
            xImpoGast:= 0 //fijo por programa
            @ 24,10 Say " Pase al Abogado "
            @ 12,11 Say "ABOGADO...:" color ngetcolor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado) .and. xAbogado<>4
            @ 13,11 Say "GASTOS....:" color ngetcolor(6) Get xImpoGast Picture "999999.99" when {|| rta:= xAbogado==2,xImpoGast:= if(rta,3,0),rta } Valid {|| rta:= if(xImpoGast==3,.t.,.f.),rta:= if(!rta,autorizado("SUPER"),rta),rta}
            @ 14,11 Say "INICIA JUICIO:" color ngetcolor(6) Get xinijui Picture "!" valid xinijui$"SN" when xAbogado!=4
         case xCodigo==7
            if !Autorizado("EXTRASUP")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Loop
            endif
            xFecAbo:= ctod('')
            xImpoGast:= 0 //fijo por programa
            xAbogado:= 4
            //controlar si paso por error el mismo dia...
            if Caj_tarj->FecAbog<>mydate()
               Error("para volver a extrajudicial","tiene que ser el mismo dia")
               Loop
            endif	
            if cta_tarj->(dbseek(str(caj_tarj->titular)+dtos(mydate()),.f.,.t.))
               if cta_tarj->codint<>11
                  Error("Error de datos de cuenta corriente","El pase no es de hoy")
                  Loop
               endif
            endif
            aj_tarj->(dbsetorder(1))
            if aj_Tarj->(dbseek(str(caj_tarj->titular)+dtos(mydate()),.f.))
               if aj_tarj->codint==1
                  aj_tarj->(dbskip())
                  if aj_tarj->titular==caj_tarj->titular
                     Error("Pase a legales con movimientos posteriores")
                     Loop
                  endif
                  aj_tarj->(dbskip(-1))
               else
                  Error("el pase no es de hoy")
                  Loop
               endif	
            else
               Error("el pase no es de hoy")
               Loop
            endif
	
            if confirm("confirma voler a extrajudicial",{"No","Si"})==2
               Start_TTS()
               caj_Tarj->(nRLock())
               xpase:= PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,xAbogado,myDate())
               caj_Tarj->(nRLock())
               if xpase
                  aj_tarj->(nrlock())
                  aj_tarj->(dbDelete())
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
                  Replace caj_Tarj->FecAbog with ctod("")
                  Replace caj_Tarj->Fec2 with ctod("")
                  Replace caj_Tarj->Abogado with xAbogado
                  cta_tarj->(nrlock())
                  cta_tarj->(dbdelete())
                  cta_tarj->(ndbunlock())
                  cta_tarj->(dbcommit())
               endif
               caj_Tarj->(ndbunlock())
               caj_Tarj->(dbCommit())
               if xpase
                  boleAutom(8,xdni) //abogado
                  GastosTr->(dbSetOrder(2))
                  GastosTr->(dbSeek(Str(Caj_tarj->titular,8),.f.))
                  While GastosTr->(!Eof() .and. titular==caj_tarj->titular)
                     if GastosTr->codigo==5 .and. GastosTr->fecha==mydate()
                        GastosTr->(nrlock())
                        GastosTr->(dbDelete())
                        GastosTr->(ndbunlock())
                        GastosTr->(dbCommit())
                     endif
                     GastosTr->(dbSkip())
                  EndDo
               endif	
            endif	
         case xCodigo==105 .or. xCodigo==6                                                 //solo nudelman^
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Loop
            endif
            fcanc:= caj_tarj->cancela
            @ 12,11 Say "FECHA:" color ngetcolor(6) Get fcanc  valid !Empty(fCanc)
            Read
            if lastkey()==27
               Loop
            endif
            if Confirm("Confirma cancelacion?",{"Si","No"})==1
               Start_TTS()
               // poner descuento o recargo segun corresponda para llegar a cero
               // y poner fecha de cancelacion
               xsaldo:= 0
               aj_tarj->(dbSetOrder(1))
               aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
               while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
                  if aj_tarj->(eval(btarj))
                     xSaldo+= aj_tarj->(debe-haber)
                  endif
                  aj_tarj->(dbSkip())
               endDo
               if xSaldo>0
                  //poner un descuento
                  aj_tarj->(ndbAppend())
                  replace aj_tarj->TITULAR  with caj_tarj->titular
                  replace aj_tarj->FECMOV   with fcanc
                  replace aj_tarj->DEBE     with 0
                  replace aj_tarj->HABER    with xSaldo
                  replace aj_tarj->CODINT   with 10
                  replace aj_tarj->SUCURSAL with val(__LSUC)
                  replace aj_tarj->NROINT   with xNroInt
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
               endif
               if xSaldo<0
                  //poner un recargo (interes o gasto)
                  aj_tarj->(ndbAppend())
                  replace aj_tarj->TITULAR  with caj_tarj->titular
                  replace aj_tarj->FECMOV   with fcanc
                  replace aj_tarj->DEBE     with abs(xSaldo)
                  replace aj_tarj->HABER    with 0
                  replace aj_tarj->CODINT   with 10
                  replace aj_tarj->SUCURSAL with val(__LSUC)
                  replace aj_tarj->NROINT   with xNroInt
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
               endif
               caj_tarj->(nrLock())
               replace caj_tarj->cancela with fcanc
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
               End_TTS()
               Loop
            endif
         case xcodigo==2 .or. xcodigo==102 .or. xcodigo==5
            carga_gasbc(xdni)
            if empty(caj_tarj->fec2)
               xFeJ:= ctod('')
               Save Screen To Scr2
               nRecu(10,10,12,50)
               @ 11,11 Say "Fecha Iniciacion de Juicio:" Get xFeJ
               Read
               Restore Screen From Scr2
               if LastKey()==27
                  Loop
               Endif
               Start_TTS()
               caj_tarj->(nrLock())
               replace caj_tarj->fec2 with xFeJ
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
               End_TTS()
            endif
            Loop
      endcase
      Say("F9 -> Moratoria  F5 -> Cta.Cte Judicial  F3 -> Fechas   F8-> Cobrador   F10->Cancela ",maxrow(),00)
      oldkey5:= setkey(K_F5,{|cproc,nlinea,cvar| if(cproc=="TACCION_JUD",Show_AJ_Tarj(caj_tarj->titular),nil)})
      oldkey9:= setkey(K_F9,{|cproc,nlinea,cvar| if(cproc=="TACCION_JUD",Moratoria("T"),nil)})
      oldkey3:= setkey(K_F3,{|cproc,nlinea,cvar| if(cproc=="TACCION_JUD",InfLegTarj(caj_Tarj->titular),nil)})
      oldkey8:= SetKey(K_F8,{|cproc,nlinea,cvar| if(cproc=="TACCION_JUD",Cobrador(aCobrador),nil)})
      oldkey10:= setkey(K_F10,{|cproc,nlinea,cvar| if(cproc=="TACCION_JUD",CancelaCon(,,caj_tarj->titular),nil)})
      read
      setkey(K_F5,oldkey5)
      setkey(K_F9,oldkey9)
      setkey(K_F3,oldkey3)
      setkey(K_F8,oldkey8)
      setkey(K_F10,oldkey10)
      if lastkey()==27
         if vDni==Nil
            loop
         else
            exit
         endif
      endif
      Say("                                                                     ",maxrow(),00)
      if lCancela=="N"
         if !(empty(caj_tarj->fec2) .or. !empty(caj_tarj->fec3))
            aDatos[3]:= 0
         endif
      endif
      if lCancela=="S"
         xxDescu:= 0
         ////
         _mc:= aDatos[1]
         if !empty(xfda)
            if xfda<=mydate()
               _mc:= xda //este es el monto original
            else
               if aDatos[1]<xda
                  _mc:= xda //ya tiene los punitorios
               endif
            endif   
         endif	 
         ////
         if xImpo<_mc
            Error("Importe no alcanza para cancelar")
            if !n_Login()
               exit
            endif
            if !Autorizado("EXTRASUP")
               exit
            endif
         endif
         if xImpo<aDatos[1]
            xxDescu:= aDatos[1]-xImpo
         endif
      endif
      if xMorato .and. (xCodigo==1 .or. xCodigo==101)
         if xImpo == xImpo2
            lCancela:= "S"
         else
            xDescu:= 0
         endif
      endif
      If xCodigo==1 .or. xCodigo==101 .and. lastkey()!=27
         abog:= caj_Tarj->abogado
         if abog==0
            abog:= 4
         endif
         auditar:= .f.
         xrecendolar:= .t.                                                                             //1
         aFP:= FormaPago(xImpo,0,.t.,lCancela=="S",.f.,caj_tarj->abogado,,,,if(!empty(caj_tarj->fec3),nil,nil))
         if empty(aFP)
            if vDni==Nil
               loop
            else
               exit
            endif
         endif
      endif
   else
      @ 12,11 Say "PERSONA NO ESTA EN ACCION JUDICIAL" color ngetcolor(6)
      @ 15,11 Say "SALDO CTA.CTE.: "+Str(mSaldo+hSellados,10,2) color ngetcolor(6)
   endif
   if !(LastKey()!=27 .and. Confirm("CONFIRMA CARGA?",{"Si","No"})==1)
      if vDni==Nil
         loop
      else
         exit
      endif
   endif
   if !xAJ
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Loop
   endif
   tipocar:= ""
   cgar:= 0
   tgar:= 0
   //este movimiento es para cerrar la cta cte
   Start_TTS()
   caj_Tarj->(ordSetFocus(0))
   caj_Tarj->(dbGoBottom())
   xNroInt:= caj_Tarj->NroInt+1
   caj_Tarj->(ndbappend())
   replace caj_Tarj->TITULAR  with xDNI
   replace caj_Tarj->FECHA    with myDate()
   replace caj_Tarj->FECUPAG  with xFechaUP
   replace caj_Tarj->TIPO     with 1 // revisar tipos
   replace caj_Tarj->DEUDA    with mSaldo+hSellados
   replace caj_Tarj->NTARJ    with Tarjetas->NTarj
   replace caj_Tarj->NROINT   with xNroInt
   replace caj_tarj->ABOGADO  with 4
   replace caj_tarj->USERID   with n_UserId()
   ////////////////
   //agrego gasto de $15 por gastos administrativos
   //ver si no le pase los gastos al credito
   //GASTOSC2.NTX  >>>>  CODOP+STR(NROCRED)+DTOS(FECHA)
   xsengasto:= .f.
   gastoscr->(dbSetOrder(2))
   mae_cred->(ordSetFocus(1))
   mae_Cred->(cmpReturn(xDni,,1,.f.))
   While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
      if mae_cred->(eval(btarj))
         if gastoscr->(dbSeek(mae_cred->codop+str(mae_cred->nrocred)+dtos(myDate()),.f.))
            while gastoscr->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred .and. fecha==myDate())
               if gastoscr->codint==14
                  xsengasto:= .t.
                  exit
               endif
               gastoscr->(dbSkip())
            enddo
         endif
      endif
      mae_Cred->(dbSkip())
   EndDo

   if !xsengasto
      liquida->(ordSetFocus(2))
      liquida->(cmpReturn(str(xDNI+1,8),,2,.t.))
      liquida->(dbSkip(-1))
      if liquida->(!bof() .and. titular==xdni)
         liquida->(nRLock())
         cta_Tarj->(ndbAppend())
         replace cta_Tarj->USERID  with n_UserId()
         replace cta_Tarj->TITULAR with tarjetas->titular
         replace cta_Tarj->DNI     with tarjetas->titular
         replace cta_Tarj->NTARJ   with tarjetas->nTarj
         replace cta_Tarj->FECALT  with myDate()
         replace cta_Tarj->FECMOV  with myDate()
         replace cta_Tarj->CODINT  with 8
         replace cta_Tarj->DEBE    with param->gastojud

         replace cta_Tarj->HABER   with 0
         replace cta_Tarj->NROLIQ  with Liquida->nroLiq
         imputarj->(ndbappend())
         imputarj->titular := tarjetas->titular
         imputarj->ntarj := tarjetas->ntarj
         imputarj->codint:= 8
         imputarj->fecha:= myDate()
         imputarj->Liq:= liquida->nroliq
         imputarj->venc:= myDate()
         imputarj->gastos:= param->gastojud

         GastosTr->(ndbAppend())
         Replace GastosTr->userid with n_UserId()
         Replace GastosTr->titular with tarjetas->titular
         Replace GastosTr->tarjeta with tarjetas->ntarj
         Replace GastosTr->monto with param->gastojud

         Replace GastosTr->fecha with myDate()
         Replace GastosTr->codigo with 14
      EndIf
   endif
   liquida->(ordSetFocus(1))
   /////////////////////

   tipocar+= "T"
   tgar:= tarjetas->garante
   //calcular los intereses por financiacion no devengados hasta el momento

   //dividir el monto del pase en capital interes
   xFecIva:= fstday(caj_tarj->fecha)
   if day(caj_tarj->FECHA)<=14
      xFecIva:= fstday(xFecIva-1)
   endif
   tInt:= 0
   tIva:= 0
   Cup_item->(dbSetOrder(3))
   Cup_Item->(dbSeek(str(xdni,8)+str(year(xFecIva),4)+str(month(xFecIva),2),.t.))
   While Cup_Item->(!Eof() .and. titular==xdni)
   if cupones->(dbSeek(cup_item->nrocupon,.f.))
   if (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^")
      if cupones->coddev==1
      //ver aca
      if !empty(cupones->plan)
         xCapital:= round(cupones->(total/(1+comision)),2)
         xInteres:= round(cupones->total-xCapital,2)
         xaux:= xCapital
         For xcta:= 1 to cup_item->cuota
         if xaux>=cupones->impcuota
            CapCuo:= cupones->impcuota
         else
            CapCuo:= xAux
         endif
         Interes:= (cupones->impcuota-CapCuo)
         xAux-= CapCuo
         EndFor
      else
         xCapital:= round(cupones->(total/(1+(comision/100))),2)
         xInteres:= round(cupones->total-xCapital,2)
         xaux:= xCapital
         For xcta:= 1 to cup_item->cuota
         if xaux>=cupones->impcuota
            CapCuo:= cupones->impcuota
         else
            CapCuo:= xAux
         endif
         Interes:= (cupones->impcuota-CapCuo)
         xAux-= CapCuo
         EndFor
      endif
      else
         if !empty(cupones->plan)
            CapCuo:=cupones->(impcuota/(1+comision))
            Interes:=(cupones->ImpCuota-CapCuo)
         else
            //comercio 99/100/106
            CapCuo:=cupones->(impcuota/(1+(comision/100)))
            Interes:=(cupones->ImpCuota-CapCuo)
         endif
      endif
         tInt+= Interes
      else
         if cupones->montobase>0 .and. cupones->montobase<cupones->total
            if cupones->coddev==1
               xCapital:= round(cupones->montobase,2)
               xInteres:= round(cupones->total-xCapital,2)
               xaux:= xCapital
               For xcta:= 1 to cup_item->cuota
               if xaux>=cupones->impcuota
                  CapCuo:= cupones->impcuota
               else
                  CapCuo:= xAux
               endif
               Interes:= (cupones->impcuota-CapCuo)
               xAux-= CapCuo
               EndFor
            else
               CapCuo:=cupones->(montobase/cuotas)
               Interes:=(cupones->ImpCuota-CapCuo)
            endif
               tInt+= Interes
            endif
         endif
      endif
      Cup_Item->(dbSkip())
      EndDo
      Caj_tarj->IntNoDev:= tInt

      //ANULAR LOS PUNTOS OBTENIDOS PREMIO
      anulapuntos(xdni,"PASE TARJETA")
      ndbunlockall()
      dbCommitAll()
      End_TTS()
      boleAutom(8,xdni) //extrajudicial
      //ver creditos
      //pasar todos los cr‚ditos que tenga con saldo previo preguntar
      aCre:= {}
      crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
      // me fijo por garante
      crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
      if crta1 .or. crta2
         //existen credito personales
         if crta1
            mae_Cred->(cmpReturn(xDni,,1,.f.,,btarj))
            mae_cred->(ordSetFocus(1))
            While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
               if mae_cred->(eval(btarj))
                  if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                     if mae_cred->cuotAdeu>0
                        aAdd(aCre,{mae_cred->codop,mae_cred->nrocred})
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
                  if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                     if mae_cred->cuotAdeu>0
                        aAdd(aCre,{mae_cred->codop,mae_cred->nrocred})
                     endif
                  endif
               endif
               mae_Cred->(dbSkip())
            EndDo
         endif
      endif
      For i:= 1 to len(aCre)
      if !en_ajc(aCre[i,1],aCre[i,2])
         caj_Cred->(ordSetFocus(0))
         caj_Cred->(dbGoBottom())
         xNroInt:= caj_Cred->NroInt+1
         caj_Cred->(ndbappend())
         replace caj_Cred->CODOP    with aCre[i,1]
         replace caj_Cred->NROCRED  with aCre[i,2]
         replace caj_Cred->FECHA with myDate()
         replace caj_Cred->TIPO with 1 // revisar tipos
         replace caj_Cred->DEUDA with mSaldo
         replace caj_Cred->NROINT with xNroInt
         replace caj_Cred->ABOGADO with 4 //extrajudicial
         // cargar gastos
         if mae_cred->(cmpreturn(aCre[i,1]+str(aCre[i,2],10),,3,.f.))
            /*
               mae_cred->(nRLock())
               Replace mae_cred->Gastos with mae_cred->Gastos+param->gastojud

               gastoscr->(ndbAppend())
               Replace gastoscr->userid with n_UserId()
               Replace gastoscr->codop with aCre[i,1]
               Replace gastoscr->nrocred with aCre[i,2]
               Replace gastoscr->monto with param->gastojud

               Replace gastoscr->fecha with myDate()
               Replace gastoscr->codigo with 14
               */
         endif
         ndbunlock()
         dbCommitAll()
         tipocar+= "C"
         cgar:= mae_cred->codgara
      endif
      endfor
      //
      pCartaExJud(tipocar,0)
      if cgar>0
         pCartaExJud("C",cgar)
      endif
      if tgar>0
         pCartaExJud("T",tgar)
      endif
      Error("OPERACION FINALIZADA")
   else
      do case
         case xCodigo==1 .or. xCodigo==101          // PAGOS
            if monopat->bolso>0
               xllevaBolso:= .f. //Confirm("Lleva Bolso de $1.50",{"No","Si"})==2
            else
               xllevaBolso:= .f.
            endif
            if lImprime!='S'
               aj_tarj->(dbSetOrder(3))
               xcontador:= 0
               xkey:= aj_tarj->(Dtos(myDate())+Str(nroRecibo(caj_tarj->abogado),10))
               aj_tarj->(dbSeek(Dtos(myDate())+Str(nroRecibo(caj_tarj->abogado),10),.f.))
               while aj_tarj->(!Eof() .and. xkey==Dtos(myDate())+Str(nroRecibo(caj_tarj->abogado),10))
                  if aj_tarj->(eval(btarj))
                     if aj_tarj->nroint==2
                        xcontador++
                     endif
                  endif
                  aj_tarj->(dbSkip())
               endDo
               aj_tarj->(dbSetOrder(1))
               if xcontador>40
                  limprime:='S'
               endif
            endif
            if lImprime=='S'
               Start_TTS()
               _numrec:= actRecurso(if(val(__GESUC)==4,65,34))
               __recibo:= __B3+alltrim(str(_numrec,10))
               aj_tarj->(dbSetOrder(3))
               while aj_tarj->(dbSeek(Dtos(myDate())+Str(nroRecibo(caj_tarj->abogado),10),.f.))
                  aj_tarj->(nrLock())
                  replace aj_tarj->recibo with _numrec
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
               endDo
               aj_tarj->(dbSetOrder(1))
               morapag->(dbSetOrder(3))
               while morapag->(dbSeek(Dtos(myDate())+__B3+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  morapag->(nrLock())
                  replace morapag->recibo with __B3+AllTrim(Str(_numrec,10))
                  morapag->(ndbunlock())
                  morapag->(dbCommit())
               endDo
               morapag->(dbSetOrder(1))
               moratpag->(dbSetOrder(3))
               while moratpag->(dbSeek(Dtos(myDate())+__B3+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  moratpag->(nrLock())
                  replace moratpag->recibo with __B3+AllTrim(Str(_numrec,10))
                  moratpag->(ndbunlock())
                  moratpag->(dbCommit())
               endDo
               moratpag->(dbSetOrder(1))
               rec_fac->(dbSetOrder(1))
               while rec_fac->(dbSeek(Dtos(myDate())+__B3+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  rec_fac->(nrLock())
                  replace rec_fac->recibo with __B3+AllTrim(Str(_numrec,10))
                  rec_fac->(ndbunlock())
                  rec_fac->(dbCommit())
               endDo
               rec_fac->(dbSetOrder(1))
               promesas->(dbSetOrder(2))
               while promesas->(dbSeek(Dtos(myDate())+__B3+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  promesas->(nrLock())
                  replace promesas->recibo with __B3+AllTrim(Str(_numrec,10))
                  promesas->(ndbunlock())
                  promesas->(dbCommit())
               endDo
               promesas->(dbSetOrder(1))
               ventas->(dbSetOrder(1))
               while ventas->(dbSeek(Dtos(myDate())+__B3+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  ventas->(nrLock())
                  replace ventas->factura with __B3+AllTrim(Str(_numrec,10))
                  ventas->(ndbunlock())
                  ventas->(dbCommit())
               endDo
               ventas->(dbSetOrder(1))
               impuinte->(dbSetOrder(2))
               while impuinte->(dbSeek(Dtos(myDate())+__B3+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  impuinte->(nrLock())
                  replace impuinte->recibo with __B3+AllTrim(Str(_numrec,10))
                  impuinte->(ndbunlock())
                  impuinte->(dbCommit())
               endDo
               impuinte->(dbSetOrder(1))
            else
               if confirm("Recibo anterior:",{"no","si"})==1
                  _numrec:= nroRecibo(caj_tarj->abogado)
               else
                  Save Screen to xScr
                  @ 24,00 Say "   RECIBO:" GET _numrec Picture "99999999" valid _numrec>0
                  Read
                  Restore Screen From xScr
                  if lastkey()==27
                     exit
                  endif
               endif
               Start_TTS()
            endif
            lpt:= "LPT1"
            auxcap:= 0
            //actualizar intereses
            if Round(aDatos[3],2)!=0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xDNI
               replace aj_tarj->FECMOV   with myDate()
               replace aj_tarj->DEBE     with aDatos[3]
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 7
               replace aj_tarj->RECIBO   with _numrec
               replace aj_tarj->SUCURSAL with val(__LSUC)
               replace aj_tarj->NROINT   with xNroInt
               auxcap-= aDatos[3]
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with xImpo
            replace aj_tarj->CODINT   with 2
            replace aj_tarj->RECIBO   with _numrec
            replace aj_tarj->SUCURSAL with val(__LSUC)
            replace aj_tarj->NROINT   with xNroInt
            auxcap+= xImpo
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
            if xDescu>0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xDNI
               replace aj_tarj->FECMOV   with myDate()
               replace aj_tarj->DEBE     with 0
               replace aj_tarj->HABER    with xDescu
               replace aj_tarj->CODINT   with 4
               replace aj_tarj->RECIBO   with _numrec
               replace aj_tarj->SUCURSAL with val(__LSUC)
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            if Caj_tarj->IntNoDev>0 .and. auxcap>0
               tAImpu:= Caj_tarj->IntNoDev
               impuinte->(dbSetOrder(1))
               impuinte->(dbSeek(str(caj_tarj->Titular),.f.))
               while impuinte->(!eof() .and. titular==caj_tarj->Titular)
                  tAImpu-= impuinte->monto
                  impuinte->(dbSkip())
               Enddo
               if tAImpu>0
                  if auxcap>tAImpu
                     //imputo solo lo que queda
                     impuinte->(ndbAppend())
                     impuinte->fecha:= myDate()
                     impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                     impuinte->titular:= Caj_tarj->titular
                     impuinte->monto:= tAImpu
                     tAImpu:= 0
                  else
                     //imputo el total del recibo
                     impuinte->(ndbAppend())
                     impuinte->fecha:= myDate()
                     impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                     impuinte->titular:= caj_tarj->titular
                     impuinte->monto:= auxcap
                     tAImpu-= auxcap
                  endif
               endif
            endif

            if xMorato
               if rtamorato[2]
                  moraTPag->(ndbAppend())
                  replace moraTPag->Titular with caj_tarj->titular
                  replace moraTPag->FECPAGO with myDate()
                  replace moraTPag->RECIBO with __B3+AllTrim(Str(_numrec))
                  replace moraTPag->MONTO With xImpo
                  replace moraTPag->DESCU With xDescu
                  moraTPag->(ndbunlock())
                  moraTPag->(dbCommit())
               else
                  moraPag->(ndbAppend())
                  replace moraPag->Titular with caj_tarj->titular
                  replace moraPag->FECPAGO with myDate()
                  replace moraPag->RECIBO with __B3+AllTrim(Str(_numrec))
                  replace moraPag->MONTO With xImpo
                  replace moraPag->DESCU With xDescu
                  moraPag->(ndbunlock())
                  moraPag->(dbCommit())
               endif
            endif
            rec_fac->(ndbAppend())
            replace rec_fac->titular with tarjetas->titular
            replace rec_fac->recibo  with __B3+AllTrim(Str(_numrec))
            replace rec_fac->fecha   with myDate()
            replace rec_fac->total   with ximpo
            replace rec_fac->totp    with aFP[1]
            replace rec_fac->totd    with aFP[2]
            replace rec_fac->totb    with aFP[13]
            replace rec_fac->pesos   with aFP[3]
            replace rec_fac->dolar   with aFP[4]
            replace rec_fac->bonos   with aFP[5]
            replace rec_fac->lecop   with aFP[14]
            replace rec_fac->difdxp  with aFP[10]
            replace rec_fac->difbxp  with aFP[11]
            replace rec_fac->userid  with n_UserId()
            replace rec_fac->abogado with caj_tarj->abogado
            replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)
            num_de_tira:= rec_fac->numtira
            if xllevabolso
               replace rec_fac->bolso with 1.5
               monopat->(nrlock())
               monopat->bolso:= monopat->bolso - 1
               monopat->(ndbunlock())
               monopat->(dbcommit())
               ventas->(ndbappend())
               ventas->factura:= rec_fac->recibo
               ventas->fecha:= myDate()
               ventas->neto:= 1.24
               ventas->iva:= .26
               ventas->total:= 1.5
               ventas->bolso:= 1
            endif
            rec_Fac->(ndbunlock())
            rec_Fac->(dbcommit())
            promesas->(dbSetOrder(1))
            promesas->(dbSeek(str(tarjetas->titular),.f.))
            while promesas->(!Eof() .and. codigo==tarjetas->titular)
               if promesas->fecha <= myDate() .and. empty(promesas->recibo)
                  promesas->(nrlock())
                  promesas->recibo:= rec_fac->recibo
                  promesas->fecrecibo:= myDate()
               endif
               promesas->(dbSkip())
            enddo
            if xdescu<>0
               auditor(n_UserID(),"DESC.TARJ. (LEG) "+alltrim(str(xdescu,10,2)),__B3+AllTrim(Str(_numrec)),nil,nil,Tarjetas->titular)
            endif
            End_TTS()
         case xCodigo== 3 .or. xCodigo==103         // DESCUENTOS
            //actualizar intereses
            Start_TTS()
            if Round(aDatos[3],2)!=0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xDNI
               replace aj_tarj->FECMOV   with myDate()
               replace aj_tarj->DEBE     with aDatos[3]
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 7
               replace aj_tarj->RECIBO   with _numrec
               replace aj_tarj->SUCURSAL with val(__LSUC)
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with xImpo
            replace aj_tarj->CODINT   with 4
            replace aj_tarj->SUCURSAL with val(__LSUC)
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
            if ximpo<>0
               auditor(n_UserID(),"DESC.TARJ. (LEG 2) "+alltrim(str(ximpo,10,2)),nil,nil,nil,Tarjetas->titular)
            endif
            End_TTS()
         case xCodigo==104
            Start_TTS()
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with xImpo
            replace aj_tarj->HABER    with 0
            replace aj_tarj->CODINT   with 7
            replace aj_tarj->SUCURSAL with val(__LSUC)
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
            End_TTS()
         case xCodigo==4
            // pase de abogados
            xpase:= .t.
            Start_TTS()
            caj_Tarj->(nRLock())
            if Caj_tarj->Abogado!=xAbogado
               xpase:= PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,xAbogado,myDate())
               caj_Tarj->(nRLock())
               if xpase .and. empty(caj_Tarj->FecAbog)
                  Replace caj_Tarj->FecAbog with myDate()
               endif
            else
               xImpoGast:= 0
            endif
            if xpase .and. xinijui=="S"
               Replace caj_Tarj->Fec2 with myDate()
            endif
            if xpase
               Replace caj_Tarj->Abogado with xAbogado
            endif
            caj_Tarj->(ndbunlock())
            caj_Tarj->(dbCommit())
            if xpase
               boleAutom(9,xdni) //abogado
               ok:= .t.
               if xImpoGast>0 .and. xAbogado==2 //solo nudelman
                  GastosTr->(dbSetOrder(2))
                  GastosTr->(dbSeek(Str(xDni,8),.f.))
                  While GastosTr->(!Eof() .and. titular==xDni)
                     if GastosTr->codigo==5
                        Error("Existen $"+Str(GastosTr->monto),"Cargados el "+dtoc(GastosTr->fecha))
                        if !n_Login()
                           ok:= .f.
                           exit
                        endif
                        if !Autorizado("SUPER")
                           ok:= .f.
                           Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                           exit
                        endif
                        exit
                     endif
                     GastosTr->(dbSkip())
                  EndDo
               else
                  ok:= .f.
               endif
               if ok
                  GastosTr->(ndbAppend())
                  Replace GastosTr->userid with n_UserId()
                  Replace GastosTr->titular with xDni
                  Replace GastosTr->tarjeta with tarjetas->ntarj
                  Replace GastosTr->monto with xImpoGast
                  Replace GastosTr->fecha with myDate()
                  Replace GastosTr->codigo with 5
                  GastosTr->(ndbunlock())
                  GastosTr->(dbCommit())
                  aj_tarj->(ndbAppend())
                  replace aj_tarj->TITULAR  with xDNI
                  replace aj_tarj->FECMOV   with myDate()
                  replace aj_tarj->DEBE     with xImpoGast
                  replace aj_tarj->HABER    with 0
                  replace aj_tarj->CODINT   with 9
                  replace aj_tarj->SUCURSAL with val(__LSUC)
                  replace aj_tarj->NROINT   with xNroInt
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
               endif
            endif
            End_TTS()
         case xcodigo==2 .or. xcodigo==102 .or. xcodigo==5
            carga_gasbc(xdni)
      endcase
      mSaldo:= Saldo_AJT(xdni,tarjetas->ntarj,@aDatos)
      if mSaldo<=0.01 .and. !lCancela$"SN"
         if Confirm("Saldo menor o igual que cero. Pasa Cancelacion?",{"Si","No"})==1
            lCancela:="S"
         endif
      endif
      if lCancela=='S'
         caj_tarj->(nrLock())
         replace caj_tarj->cancela with myDate()
         caj_tarj->(ndbunlock())
         caj_tarj->(dbCommit())
         if mSaldo<0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with Abs(mSaldo)
            replace aj_tarj->HABER    with 0
            replace aj_tarj->CODINT   with 7
            replace aj_tarj->RECIBO   with _numrec
            replace aj_tarj->SUCURSAL with val(__LSUC)
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
         endif
         if mSaldo>0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with Abs(mSaldo)
            replace aj_tarj->CODINT   with 4
            replace aj_tarj->RECIBO   with _numrec
            replace aj_tarj->SUCURSAL with val(__LSUC)
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
         endif
      endif
      if !Empty(xAbogado)
         aj_Tarj->(ordSetFocus(1))
         aj_Tarj->(dbSeek(str(xdni,8),.f.))
         while aj_tarj->(!Eof() .and. titular==xdni)
            if empty(aj_tarj->abogado)
               aj_tarj->(nRLock())
               Replace aj_Tarj->abogado with xAbogado
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(dbSkip())
         endDo
      endif
      if xCodigo==1 .or. xCodigo==101          // PAGOS
         //imprimir recibo
         if lImprime=="S"
            PrintRecTJud(_numrec,xMarti)
            if if_conectada()
               Recibofiscalabog(__recibo,Caj_Tarj->Abogado,!empty(caj_tarj->cancela),esincobrable(caj_tarj->abogado,caj_tarj->fec2,caj_tarj->fec3))
            endif
            if fe_conectada()
               if str(caj_tarj->abogado,2)$"^ 0^ 4^ 5^ 6^ 7^11^16^30^" .or. esincobrable(caj_tarj->abogado,caj_tarj->fec2,caj_tarj->fec3)
                  ReciboFEabogEJ_INC(__Recibo,caj_tarj->abogado,!empty(caj_tarj->cancela),esincobrable(caj_cred->abogado,caj_tarj->fec2,caj_tarj->fec3))
               else
                  ReciboFEabog(__recibo,Caj_Tarj->Abogado,!empty(caj_tarj->cancela))
               endif
            endif
         endif
      endif
   endif
   if vDni!=nil
      exit
   endif
   EndDo
   Restore Screen From Scr
Return

Function PaseAbog(xtitular,xcodop,xnrocred,xaboAnt,xaboNue,xFec)
   local xopc
   local rta:= .t.
   cam_abo->(ndbAppend())
   if xtitular<>nil
      cam_abo->titular:= xtitular
      if xabonue==6
         caj_tarj->(nrlock())
         caj_tarj->fec3:= xFec
      endif
   else
      cam_Abo->codop:= xcodop
      cam_Abo->nrocred:= xnrocred
      if xabonue==6
         caj_cred->(nrlock())
         caj_cred->fec3:= xFec
         //agregar a incob
         incob->(ndbappend())
         incob->fecha:= mydate()
         incob->hora:= time()
         incob->codop:= xcodop
         incob->nrocred:= xnrocred
         incob->fec3:= xfec
      endif
   endif
   cam_abo->abogant:= xaboant
   cam_abo->abognue:= xabonue
   cam_abo->fecha:= xFec
   cam_abo->userid:= n_userid()
   cam_abo->(dbunlock())
   cam_abo->(dbcommit())
   if xaboant<>xabonue .and. xabonue==6
      xopc:= confirm("Pase a Incobrable por...",{"Saldo Minimo","Informe"})
      if xtitular<>nil
         tarjetas->(cmpreturn(xtitular,,1,.f.))
         mae_cli->(cmpreturn(xtitular,,1,.f.))
         infabog->(ndbappend())
         infabog->fecha     := xFec
         infabog->dni       := xtitular
         infabog->tarjeta   := tarjetas->ntarj
         if xopc==1
            infabog->obs1      := "PASE A INCOBRABLE POR SALDO MINIMO"
            pCartaIncob("T",0)
         else
            infabog->obs1      := "PASE A INCOBRABLE POR INFORME"
         endif
      else
         mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
         mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
         infabog->(ndbappend())
         infabog->fecha     := xFec
         infabog->dni       := mae_cred->codsolic
         infabog->codop     := xcodop
         infabog->nrocredito:= xnrocred
         if xopc==1
            infabog->obs1      := "PASE A INCOBRABLE POR SALDO MINIMO"
            pCartaIncob("C",0)
         else
            infabog->obs1      := "PASE A INCOBRABLE POR INFORME"
         endif
      endif
   endif
   if xaboant<>xabonue .and. !(str(xaboant,1)$"0456" .or. xaboant==30) .and. !(str(xabonue,1)$"0456" .or. xaboant==30)
      //es un cambio de abogado
      //imprimir texto
      if xtitular==nil .and. xaboant==20 .and. xabonue==23
         //controlar que los honorarios esten cargados
         if !cta_hon2->(cmpreturn(xcodop+str(xnrocred,10),,2,.f.))
            Error("Los honorarios no estan controlados")
            rta:= .t.
         else
            tothono1:= 0
            tothono2:= 0
            cta_hon2->(dbSetOrder(2))
            cta_hon2->(cmpreturn(xcodop+str(xnrocred,10),,2,.f.))
            While Cta_Hon2->(!Eof() .and. codop==xcodop .and. nrocred==xnrocred)
               tothono1+= Cta_Hon2->Monto
               Cta_Hon2->(dbSkip())
            enddo
            cta_hon2->(dbSetOrder(1))
            cta_hono->(dbSetOrder(2))
            cta_hono->(cmpreturn(xcodop+str(xnrocred,10),,2,.f.))
            While Cta_Hono->(!Eof() .and. codop==xcodop .and. nrocred==xnrocred)
               if Cta_Hono->abogado==20
                  tothono2+= Cta_Hono->Monto
               endif
               Cta_Hono->(dbSkip())
            enddo
            cta_hono->(dbSetOrder(1))
            if round(tothono1,2)<>round(tothono2,2)
               Error("Diferencia verificacion de honorarios","Auditor: "+str(tothono1,10,2),"Operador: "+str(tothono2,10,2))
               rta:= .t.
            endif
            if rta
               caj_cred->(nrlock())
               caj_cred->aboant:= 20
               caj_cred->renuncia:= myDate()
            endif
         endif
      else
         if xaboant<>23 .and. xaboant<>12
            //cartacambioabog(xtitular,xcodop,xnrocred,xaboAnt,xaboNue,xFec)
            CartaAboInt(xtitular,xcodop,xnrocred,xaboAnt,xFec)
         endif
      endif
   endif
   if rangos(xabonue,20,40)
      if xabonue==30
         //CartaAboInt(xtitular,xcodop,xnrocred,xabonue,xFec)
         if xtitular==Nil
            mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
            mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
            pCartaPreJud("C",0)
            if mae_cred->codgara>0
               pCartaPreJud("C",mae_cred->codgara)
            endif
         else
            mae_cli->(cmpreturn(xtitular,,1,.f.))
            pCartaPreJud("T",0)
            if tarjetas->(cmpreturn(xtitular,,1,.f.)) .and. tarjetas->garante>0
               pCartaPreJud("T",tarjetas->garante)
            endif
         endif
      else
         if !(xtitular==nil .and. xaboant==20 .and. xabonue==23)
            CartaAboInt(xtitular,xcodop,xnrocred,xabonue,xFec)
         endif
         if xtitular==Nil
            mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
            mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
            pCartaJudi("C",0)
            if mae_cred->codgara>0
               pCartaJudi("C",mae_cred->codgara)
            endif
         else
            mae_cli->(cmpreturn(xtitular,,1,.f.))
            pCartaJudi("T",0)
            if tarjetas->(cmpreturn(xtitular,,1,.f.)) .and. tarjetas->garante>0
               pCartaJudi("T",tarjetas->garante)
            endif
         endif
      endif
   endif
   if xtitular==nil
      if xaboant<>xabonue 
         if !(str(xabonue,1)$"0456")
            // pase a abogado
            //ver si tiene el pagare sellado
            if !ctrlpag->(dbseek(xcodop+str(xnrocred,10),.f.))
               Error("Pagare sin sellar","Verifique!!!")
            endif
         endif
      endif
   endif
   dbunlockall()
   dbcommitall()
Return rta

Procedure lstRenuAbog()
   select caj_tarj
   dbgotop()
   while !eof()
      if propio$" S" .and. abogado==12 .and. empty(cancela) .and. empty(fec3) //velazquez
         CartaCambioAbog(titular,,,12)
      endif
      dbskip()
      work()
   enddo
Return

Procedure CartaCambioAbog(xtitular,xcodop,xnrocred,xaboAnt,xaboNue,xFec)
   abogado->(cmpreturn(xaboant,,1,.f.))
   if xtitular<>nil
      mae_cli->(cmpreturn(xtitular,,1,.f.))
   else
      mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
      mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
   endif
   startprint(pLaser,1)
   setlpi(4)
   setcourier(.t.,8)
   setnegrita(.t.)
   ?
   ?
   ?
   ?
   ?
   ? '            HACE PRESENTE, RENUNCIA,'
   ? '                 EXPRESA RAZONES'
   setcourier(.t.,10)
   setnegrita(.t.)
   ?
   ?
   ? '     Señor Juez en lo Civil:'
   ? '                 El Dr.'+PadR(alltrim(abogado->nombre),30,'-')+', por derecho propio, y'
   ? '     en virtud de la participacion que tengo otorgada en estos autos caratu-'
   ? '     lados FACIL S.A C/'+PadR(alltrim(mae_cli->nombre),40,'-')+'.  EJECUTIVO,'
   ? '     con domicilio legal constituído en calle '+PadR(alltrim(abogado->domicilio),29,'-')+';'
   ? '     ante V.S respetuosamente comparece y dice:'
   ? '                 Que por razones convenidas de antemano con mi  representada'
   ? '     en estos autos, vengo a renunciar a  la  intervencion  en  esta  causa,'
   ? '     prestando conformidad para que la actora designe otra  defensa  letrada'
   ? '     en proteccion de sus derechos.'
   ? '                 Por todo ello a V.S. solicito:'
   ? '                 a.- Tenga presente lo manifestado'
   ? '                 b.- Tenga por renunciado la intervencion en esta causa  con'
   ? '     noticia a la actora.'
   ? '                 c.- PROVEA DE CONFORMIDAD'
   ? '                            ES DE LEY'
   eject
   endprint()
Return

Procedure CartaAboInt(xtitular,xcodop,xnrocred,xabo,xFec)
   abogado->(cmpreturn(xabo,,1,.f.))
   if xtitular<>nil
      mae_cli->(cmpreturn(xtitular,,1,.f.))
   else
      mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
      mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
   endif
   if confirm("Imprime Cartas Renuncia?",{"Si","No"})==1
      startprint(pLaser,1)
      setlpi(4)
      setcourier(.t.,8)
      setnegrita(.t.)
      ?
      ?
      ?
      ?
      ?
      ? '            HACE PRESENTE, RENUNCIA,'
      ? '                 EXPRESA RAZONES'
      setcourier(.t.,10)
      setnegrita(.t.)
      ?
      ?
      ? '     Señor Juez en lo Civil:'
      ? '                 El Dr.'+PadR(alltrim(abogado->nombre),30,'-')+', por derecho propio, y'
      ? '     en virtud de la participaci¢n que tengo otorgada en estos autos caratu-'
      ? '     lados FACIL S.A C/'+PadR(alltrim(mae_cli->nombre)+" - EJECUTIVO",52,'-')+','
      ? '     con domicilio legal constitu¡do en calle '+PadR(alltrim(abogado->domicilio),29,'-')+';'
      ? '     ante V.S respetuosamente comparece y dice:'
      ? '                 Que por razones convenidas de antemano con mi  representada'
      ? '     en estos autos, vengo a renunciar a  la  intervenci¢n  en  esta  causa,'
      ? '     prestando conformidad para que la actora designe otra  defensa  letrada'
      ? '     en protecci¢n de sus derechos.'
      ? '                 Por todo ello a V.S. solicito:'
      ? '                 a.- Tenga presente lo manifestado'
      ? '                 b.- Tenga por renunciado la intervenci¢n en esta causa  con'
      ? '     noticia a la actora.'
      ? '                 c.- PROVEA DE CONFORMIDAD'
      ? '                            ES DE LEY'
      eject
      xabo1:= alltrim(abogado->nombre)
      xdomi1:= alltrim(abogado->domicilio)
      setlpi(4)
      setcourier(.t.,8)
      setnegrita(.t.)
      ? '          CONVIENEN RENUNCIA PATROCINIO LETRADO,'
      ? '            CESION DE HONORARIOS PROFESIONALES'
      setcourier(.t.,12)
      setnegrita(.t.)
      ?
      ? '           Entre FACIL S.A., con domicilio legal en calle Avenida Olmos  nro.  20  2do'
      ? '        subsuelo Locales A, B y C, representada en este acto por ISAAC MAWAS y por  la'
      ? '        otra parte el Dr. '+padr(xabo1,30,'-')+', con domicilio legal en calle'
      ? '        '+padr(xdomi1,25,'-')+', todos de esta ciudad de C¢rdoba han acordado por el'
      ? '        presente el siguiente convenio sujeto a las siguientes cl usulas  y  condicio-'
      ? '        nes: PRIMERO: El Dr. '+padr(xabo1,57,'-')
      ? '        renuncia el patrocinio letrado y poder de los autos caratulados  FACIL S.A. C/'
      ? '        '+PadR(alltrim(mae_cli->nombre)+" - EJECUTIVO",78,'-')
      ? '        SEGUNDO: La renuncia efectuada responde a  cuestiones  meramente  funcionales,'
      ? '        permaneciendo el letrado renunciante con la tramitaci¢n de otras causas  enco-'
      ? '        mendadas  oportunamente. TERCERO: FACIL S.A presta conformidad con lo estable-'
      ? '        cido anteriormente. CUARTO: A los efectos procedimentales, y teniendo en cuen-'
      ? '        ta el convenio que da origen a la relaci¢n entre Facil S.A y el letrado renun-'
      ? '        ciante, se ha convenido que el Dr. '+padr(xabo1,32,'-')+' presentar '
      ? '        renuncia a su intervenci¢n en los mismos. QUINTO: El Dr. '+padr(xabo1,21,'-')
      ? '        cede el derecho al  cobro  de  sus  honorarios  profesionales  por  todas  las'
      ? '        instancias procesales a favor del Dr. ________________________________________'
      ? '        conforme lo pautado en el  convenio con FACIL S.A. SEXTO: Las partes manifies-'
      ? '        tan que luego de la presentaci¢n procesal nada tendr n que reclamarse por  los'
      ? '        autos mencionados. CONFORMES: Las partes suscriben dos ejemplares de un  mismo'
      ? '        tenor y efecto en la ciudad de C¢rdoba,'
      eject
      endprint()
   endif
Return

//***************

Function PrintRecTJud(num_rec,xMarti,xcyo)
   local x,rr,sc,aDatos:= {},xAbo:= 0,aDatos2:= {}
   local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod(''),tPunit:= tGastos:= tDescu:= tInteres:= 0
   local r1:= r2:= r3:= '',xTarj:= '',tAbona:= 0,gastosTarj:= 0,xmoneda:= 'Pesos '
   ifNil(@xMarti,"N")
   ifNil(@xcyo,.f.)
   if aj_tarj->(cmpReturn(DtoS(myDate())+Str(Num_Rec,10),,3,.f.))
   // recibo de credito
   fecRec:= myDate()
   aj_tarj->(dbSetOrder(3))
   While aj_tarj->(!Eof() .and. FecMov==myDate() .and. Str(Recibo,10)==Str(num_Rec,10))
      if str(aj_tarj->codint,2)$'^ 2^ 7'
         aj_tarj->(aAdd(aDatos,{Titular,Debe,Haber,CodInt}))
         tAbona+=   aj_Tarj->Haber
         tPunit+=   aj_tarj->Debe
      endif
      if str(aj_tarj->codint,2)$'^ 4'
         //aj_tarj->(aAdd(aDatos,{Titular,Debe,Haber,CodInt}))
         tDescu+=   aj_Tarj->Haber
      endif
      aj_tarj->(dbSkip())
   EndDo
   aj_tarj->(dbSetOrder(1))
   aDatos:= aSort(aDatos,,,{|x,y| x[1] < y[1]})
   aDatos2:= {}
   For I:= 1 To Len(aDatos)
   pos:= aScan(aDatos2,{|x| x[1] == aDatos[i,1]})
   if pos==0
      aAdd(aDatos2,{aDatos[i,1],aDatos[i,2],aDatos[i,3],aDatos[i,4]})
   else
      aDatos2[Pos,2]+= aDatos[i,2]
      aDatos2[Pos,3]+= aDatos[i,3]
      aDatos2[Pos,4]+= aDatos[i,4]
   endif
   EndFor
   CAJ_Tarj->(cmpReturn(aDatos2[1,1],,1,.f.))
   if Caj_Tarj->Abogado>0 .and. !Str(Caj_Tarj->Abogado,2)$"^ 4^16^"
      //recibo de varias tarjetas
      //abogado validar contra el primer credito
      xAbo:= Caj_Tarj->Abogado
   else
      Tarjetas->(cmpReturn(aDatos2[1,1],,2,.f.))
      dDni:= aDatos2[1,1]
   endif

   GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

   StartPrint(pRecLeg,0)
   SetPageL(51)
   ?
   ?
   ? Space(50),fecRec,'N§:B3-'+AllTrim(Str(num_rec,10))
   ?
   ?
   ?
   ?
   if xAbo==0
      CAJ_Tarj->(cmpReturn(aDatos2[1,1],,1,.f.))
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
   else
      if xcyo
         ? Space(12),"Dra. ADRIANA BLANCO, por cuenta y orden de Dra. DANIELA KAPLAN."
      else
         ? Space(12),abogado->(cmpReturn(xAbo,{|| Str(codigo)+' - '+nombre },1,.f.))
      endif	 
   endif
   ? Space(9),r1
   ? Space(2),r2
   ?
   ? space(30),if(!empty(caj_tarj->cancela),"¦CANCELACION. ","¦PAGO A CUENTA. ")
   ?
   ?
   SetComp(.t.)
   ? '    ¦'
   //
   For I:= 1 To Len(aDatos2)
   CAJ_Tarj->(cmpReturn(aDatos2[I,1],,1,.f.))
   ?? aDatos2[I,1],'->',Str(aDatos2[I,3],10,2)+'¦'
   ?? mae_cli->(cmpReturn(aDatos2[I,1],{|| left(nombre,10) },1,.f.)),if(!empty(caj_tarj->cancela),"¦CANC. ","¦A.CTA ")
   if moratpag->(cmpreturn(dtos(fecRec)+__B3+alltrim(str(num_rec)),,3,.f.))
      ?? "*M*"
   endif
   if i%2==0
      ? '    ¦'
   endif
   EndFor
   SetComp(.f.)
   //
   if xMarti=="S"
      ? "ESTE IMPORTE ABONADO NO INCLUYE GASTOS NI HONORARIOS"
      ? "DEL ABOGADO NI DEL MARTILLERO"
   endif
   While prow()<36
      ?
   EndDo
   //
   ?
   ? Space(32),space(10),Space(18),Str(tAbona,10,2)
   ?
   ?
   aMon:= GetMoneda(__B3+AllTrim(Str(num_rec,10)),fecrec) //{benpun,tp,td,fpp,fpd,fpb}
   ? "       ",Str(num_de_tira,10)
   if aMon[7]>0
      ? Space(43),"           Bolso $",Str(aMon[7],10,2)
      ? Space(43),"                  ",Str(tAbona+aMon[7],10,2)
   else
      ?
      ?
   endif
   Eject
   EndPrint()
   //EndCap("2")
   EndIf
Return nil

Function PrintRecEJ(num_rec,xtextoCER)
   local x,rr,sc,aDatos:= {},xAbo:= 0,aDatos2:= {}
   local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod(''),tPunit:= tGastos:= tDescu:= tInteres:= 0
   local r1:= r2:= r3:= '',xTarj:= '',tAbona:= 0,gastosTarj:= 0,xmoneda:= 'Pesos '
   ifnil(@xtextoCER,.f.)
   if cta_tarj->(cmpReturn(Num_Rec,,3,.f.))
      dDni:= cta_tarj->titular
      fecRec:= cta_tarj->FecMov
      xTarj:= cta_tarj->ntarj
      //recibo de tarjetas
      cta_tarj->(ordSetFocus(3))
      pagosTarj:= 0
      descuTarj:= 0
      While cta_tarj->(!Eof() .and. AllTrim(NroRec)==AllTrim(Num_Rec))
         do case
            case cta_tarj->codint==2
               pagosTarj+= cta_tarj->haber
            case cta_tarj->codint==10
               pagosTarj+= cta_tarj->haber
               gastosTarj+= cta_tarj->haber
            case cta_tarj->codint==12
               descuTarj+= cta_tarj->haber
         endcase
         cta_tarj->(dbSkip())
      EndDo
      cta_tarj->(ordSetFocus(1))

      GetNumLet(pagosTarj,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

      StartPrint(pRecLeg,0)
      SetPageL(51)
      ?
      ?
      ? Space(50),fecRec,'N§:'+AllTrim(num_rec)
      ?
      ?
      ?
      ?
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
      if moratpag->(cmpreturn(dtos(fecRec)+padr(alltrim(num_rec),14),,3,.f.))
         ?? " *M*"
      else
         ?? "    "
      endif
      ? Space(9),r1
      ? Space(2),r2
      ?
      ? space(30),if(!empty(caj_tarj->cancela),"¦CANCELACION. ","¦PAGO A CUENTA. ")
      ?
      ?
      ?
      ? Space(15),"Tarjeta:",xtarj,mae_cli->nombre," PAGO EN DEP.EXTRAJUDICIAL"
      //
      if xtextoCER
         rec_pen->(ndbappend())
         rec_pen->fecha:= myDate()
         rec_pen->recibo:= num_rec
         rec_pen->(dbunlock())
         setcomp(.t.)
         ? 'RECIBO A CUENTA DEUDA EN DOLARES'
         /*
      ? 'Sr. Cliente: Se comunica que todos los pagos realizados, cuya moneda de origen es DOLAR ESTADOUNIDENSE, serán computados como'
      ? 'PAGO A CUENTA del total del valor de la cuota, conforme a las normas que en lo sucesivo se dicten al respecto. En  virtud  de'
      ? 'lo dispuesto por la comunicacion B 7125 de fecha 13/02/2002 BCRA.'
      ? 'Asi mismo, si su prestamo se ve alcanzado por el CVS, su pago será tomado bajo la modalidad A CUENTA, hasta  tanto  el  M.E.,'
      ? 'reglamente la aplicacion del DCTO 762-02.'
      ? 'A todo evento la recepcion del pago no importa reconocimiento alguno de cancelacion de la cuota, ni de cuotas anteriores,  ni'
      ? 'la renuncia de FACIL S.A. por la percepcion de importes en el caso de encontrarse impagas conforme a la regulacion vigente.'
      */
         setcomp(.f.)
      endif
      if !empty(caj_tarj->cancela)
         ?
         ? "El presente recibo corresponde a cancelacion de su tarjeta",xtarj
         ? "al día de la fecha, en caso de registrarse futuras operaciones con la misma,"
         ? "no correspnde cancelacion"
         ?
      endif
      While prow()<36
         ?
      EndDo
      //
      ?
      ? Space(32),space(10),Space(18),Str(pagosTarj,10,2)
      aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb}
      ? "       ",Str(num_de_tira,10)
      /*
   if aMon[7]>0
      ? Space(43),"           Bolso $",Str(aMon[7],10,2)
      ? Space(43),"                  ",Str(pagostarj+aMon[7],10,2)
   else
      ?
      ?
   endif
   */
      if xtextoCER
         ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
         ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
         ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
         ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DAÑOS  Y")
         ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
         ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
      endif
      Eject
      EndPrint()
      //EndCap("2")
   EndIf
Return nil



//***************
Function ValidaCodi(x,enJuicio)
   local rta:= .f.
   if enJuicio
      if Empty(x)
         x:= Confirm("Seleccione...",{"PAGOS      ",;
            "GASTOS     ",;
            "DESCUENTOS ",;
            "INTERESES  "},10,50,"M")
      endif
      rta := x>0 .and. x<5
   else
      if Empty(x)
         x:= Confirm("Seleccione...",{"PAGOS                     ",;
            "GASTOS INIC.JUICIO        ",;
            "DESCUENTOS                "},10,50,"M")
      endif
      rta := x>0 .and. x<4
   endif
Return rta


//**********************
Function Ctrl_AJ_Tarj(x,msaldo,aDatos)
   local rta:= .f.,op:= 0,xtitu,xtarj,xAj
   aDatos:= {}
   msaldo:= 0
   xtitu:= val(tarjetas->(cmpreturn(x,{|| titular},1,.f.,.t.)))
   xtarj:= tarjetas->(cmpreturn(xtitu,{||ntarj},1,.f.,.t.))
   xAJ:= en_ajt(x,,xtarj)
   if xAj
      if t_en_abo()
         if AJ_Tarj->(cmpReturn(Str(x,8),,1,.f.))
            rta:= .t.
            AJ_Tarj->(ordSetFocus(1))
            While AJ_Tarj->(!Eof() .and. titular==x)
               mSaldo+= AJ_Tarj->(Debe-Haber)
               op:=aScan(aDatos,{|x| x[1]==AJ_Tarj->CodInt})
               if op==0
                  aAdd(aDatos,{AJ_Tarj->CodInt,aj_Tarj->Debe,aj_tarj->Haber})
               else
                  aDatos[op,2]+=aj_Tarj->Debe
                  aDatos[op,3]+=aj_Tarj->Haber
               Endif
               AJ_Tarj->(dbSkip())
            EndDo
         EndIf
      else
         rta:= .t.
      endif
   else
      rta:= .f.
   endif
Return Rta

//**********************
Function Ctrl_AJ_Blue(x,msaldo,aDatos)
   local rta:= .f.,op:= 0
   aDatos:= {}
   msaldo:= 0
   if BAJ_Tarj->(cmpReturn(Str(x,8),,1,.f.))
      rta:= .t.
      BAJ_Tarj->(ordSetFocus(1))
      While BAJ_Tarj->(!Eof() .and. titular==x)
         mSaldo+= BAJ_Tarj->(Debe-Haber)
         op:=aScan(aDatos,{|x| x[1]==BAJ_Tarj->CodInt})
         if op==0
            aAdd(aDatos,{BAJ_Tarj->CodInt,Baj_Tarj->Debe,Baj_tarj->Haber})
         else
            aDatos[op,2]+=baj_Tarj->Debe
            aDatos[op,3]+=baj_Tarj->Haber
         Endif
         BAJ_Tarj->(dbSkip())
      EndDo
   EndIf
Return Rta

//**********************
Function Show_AJ_Tarj(x)
   Local aDatos:= {},mSaldo:=0,rta:= .t.
   Local Scr:= SaveScreen()
   oldKey:= setKey(K_F5,Nil)
   xda:= 0
   xfda:= ctod("")
   xuda:= ""
   mSaldo:= Saldo_AJT(x,caj_tarj->ntarj,@aDatos,,@xda,@xfda,@xuda)

   /*        +-------------------------------------------- 1-Saldo
          ¦ +------------------------------------------ 2-Intereses Cobrados
          ¦ ¦ +---------------------------------------- 3-Interes Calculado al dia
          ¦ ¦ ¦ +-------------------------------------- 4-Pagos
          ¦ ¦ ¦ ¦ +------------------------------------ 5-Ultimo Pago
          ¦ ¦ ¦ ¦ ¦        +--------------------------- 6-Descuentos
          ¦ ¦ ¦ ¦ ¦        ¦ +------------------------- 7-Recargos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ +----------------------- 8-Deuda Inicial
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ +--------------------- 9-Fecha Proceso
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        +------------ 10-Gastos en judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ +---------- 11-Fecha paso a judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        +- 12-Deuda Inicial en Judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ +13-Gastos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ ¦          */
   StartPrn(,1)
   ? "Tarjeta en Legales:",caj_tarj->ntarj,mae_cli->(cmpreturn(x,{|| nombre},1,.f.))
   ? "Vencimiento...............:",tarjetas->(cmpreturn(x,{|| tarjetas->venc},2,.f.))
   xbuscar:= caj_tarj->ntarj+space(3)+str(0,10)
   lstInformeAbo(xbuscar,x,1)

   //agregar los cambios de abogado
   cam_abo->(dbSetOrder(1))
   if cam_abo->(dbSeek(str(caj_tarj->titular,8),.f.))
      ? "CAMBIOS DE ABOGADO"
      while cam_abo->(!eof() .and. titular==caj_tarj->titular)
         ? "ABOGADO:"+Abogado->(cmpReturn(cam_abo->abognue,{|| Nombre},1,.f.))+" "+dtoc(cam_abo->fecha)
         cam_abo->(dbSkip())
      enddo
   endif
   adriblan->(dbsetorder(1))
   if adriblan->(dbseek(caj_tarj->titular,.f.,.t.))
      if empty(adriblan->fecout)
         ? "Tarjeta en ADRIANA BLANCO",adriblan->fecha,str(adriblan->tmonto,10,2)
      else      
         ? "Tarjeta estuvo en ADRIANA BLANCO",adriblan->fecha,str(adriblan->tmonto,10,2),adriblan->fecout
      endif
   endif

   ? "Deuda Inicial.............:",Str(aDatos[ 8],10,2),"Fecha Pase:",aDatos[9]
   ? "Monto Iniciacion de Juicio:",Str(aDatos[12],10,2),"Fecha Pase:",aDatos[11]
   if !empty(caj_tarj->fec3)
      ? "Pase a Incobrable..........:",caj_tarj->fec3
   endif
   ? "Gastos....................:",Str(aDatos[10]+aDatos[13],10,2)
   ? "Intereses Devengados .....:",Str(aDatos[ 2],10,2)
   ? "Intereses al Dia .........:",Str(aDatos[ 3],10,2)
   ? "Pagos realizados .........:",Str(aDatos[ 4],10,2),"Ultimo Pago:",aDatos[5]
   ? "Descuentos Otorgados .....:",Str(aDatos[ 6],10,2)
   ? "Recargos .................:",Str(aDatos[ 7],10,2)
   ? "Saldo Actual .............:",Str(aDatos[ 1],10,2)
   if !empty(xfda)
      ? "Monto para cancelar: "+str(xda,10,2)+" "+dtoc(xfda)+" Autorizado: "+n_whoami(xuda)
   endif
   ?
   ? "Fecha de proceso.....:",caj_tarj->fecha
   ? "         ex.judicial.:",caj_tarj->fec1
   ? "         judicial....:",caj_tarj->fec2
   ? "         incobrable..:",caj_tarj->fec3
   ? "         cancelado...:",caj_tarj->cancela
   ?
   ? "DETALLE DE MOVIMIENTOS EN LEGALES (SIN ACTUALIZACION DE INT.AL DIA):"
   IF aj_tarj->(cmpReturn(STR(x,8),,1,.F.))
      ? "FECHA    DESCRIPCION      IMPORTE     RECIBO"
      ? "--------------------------------------------"
      aj_Tarj->(ordSetFocus(1))
      while aj_Tarj->(!Eof() .and. TITULAR==X)
         if aj_Tarj->nroint==caj_tarj->nroint
            do case
               case aj_tarj->codint==1
               case aj_tarj->codint==2 // pagos
                  ? aj_tarj->fecmov,"PAGOS.......:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
                  if rec_fac->(dbseek(aj_tarj->(dtos(fecmov)+"B"+str(sucursal,1)+"-"+padr(alltrim(str(recibo)),11)),.f.))
                     if rec_fac->aboco==-1
                        ?? " * ADRIANA BLANCO"	   
                     endif
                  endif	      
               case aj_tarj->codint==3
                  ? aj_tarj->fecmov,"GASTOS......:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
               case aj_tarj->codint==4
                  ? aj_tarj->fecmov,"DESCUENTOS..:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
               case aj_tarj->codint==5
                  ? aj_tarj->fecmov,"RECARGOS....:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
               case aj_tarj->codint==6
               case aj_tarj->codint==7
                  ? aj_tarj->fecmov,"INTERESES...:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
               case aj_tarj->codint==8
                  ? aj_tarj->fecmov,"COMPRAS.....:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
               case aj_tarj->codint==9
                  ? aj_tarj->fecmov,"OTROS GASTOS:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
               case aj_tarj->codint==10
                  ? aj_tarj->fecmov,"ARREGLO.....:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
            endcase
         endif
         aj_tarj->(dbSkip())
      enddo
   endif
   ? "-----------------------------------------------------------------"
   ? "Control de gastos cargados"
   Gastostr->(dbSetOrder(2))
   Gastostr->(dbSeek(str(caj_tarj->titular),.f.))
   While Gastostr->(!Eof() .and. titular==caj_tarj->titular)
      ? Gastostr->fecha,gastostr->monto,mot_gast->(cmpreturn(gastostr->codigo,{|| descrip },1,.f.))
      Gastostr->(dbSkip())
   EndDo
   ?
   //veo cuentas bancarias
   ctajud->(dbSetOrder(3))
   if ctajud->(dbSeek(str(caj_tarj->titular),.f.))
      ? "-----------------------------------------------------------------"
      ? "CTA.BANC.DEP.JUDICIALES:"
      while ctajud->(!Eof() .and. titular==caj_tarj->titular)
         ? "CTA:"+alltrim(ctajud->ctabanc)+" Fec.Alta:"+dtoc(ctajud->fecha)
         ctajud->(dbSkip())
      enddo
      depjud->(dbSetOrder(2))
      if depjud->(dbSeek(str(caj_tarj->titular),.f.))
         while depjud->(!Eof() .and. titular==caj_tarj->titular)
            ? "SALDO AL:"+dtoc(depjud->fecha)+" "+alltrim(depjud->ctabanc)+" "+str(depjud->importe,10,2)
            xfecant:= depjud->fecha
            xfectop:= myDate()
            depjud->(dbSkip())
            xmostrar:= .f.
            if depjud->(!Eof() .and. titular==caj_tarj->titular)
               if depjud->fecha <> xfecant
                  //mostrar pagos entre fechas
                  xfectop:= depjud->fecha-1
                  xmostrar:= .t.
               endif
            else
               xmostrar:= .t.
            endif
            if xmostrar
               xpagos:= 0
               aj_tarj->(dbSetOrder(1))
               aj_tarj->(dbSeek(str(caj_tarj->titular)+dtos(xfecant),.t.))
               while aj_tarj->(!Eof() .and. titular==caj_tarj->titular .and. fecmov<=xfectop)
                  if aj_tarj->codint==2
                     //sumo los pagos
                     xpagos += aj_tarj->(haber-debe)
                  endif
                  aj_tarj->(dbSkip())
               enddo
               ? " *** PAGOS:"+str(xpagos,10,2)
            endif
         enddo
      endif
   endif
   ?
   Eject
   EndPrn()
   Restore Screen From Scr
   SetKey(K_F5,oldkey)
Return rta

//**********************
Function Sh_AJ_Blue(x)
   Local aDatos:= {},mSaldo:=0,rta:= .t.
   Local Scr:= SaveScreen()
   oldKey:= setKey(K_F5,Nil)
   mSaldo:= S_AJT_blue(x,bcaj_tar->ntarj,@aDatos)

   /*        +-------------------------------------------- 1-Saldo
          ¦ +------------------------------------------ 2-Intereses Cobrados
          ¦ ¦ +---------------------------------------- 3-Interes Calculado al dia
          ¦ ¦ ¦ +-------------------------------------- 4-Pagos
          ¦ ¦ ¦ ¦ +------------------------------------ 5-Ultimo Pago
          ¦ ¦ ¦ ¦ ¦        +--------------------------- 6-Descuentos
          ¦ ¦ ¦ ¦ ¦        ¦ +------------------------- 7-Recargos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ +----------------------- 8-Deuda Inicial
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ +--------------------- 9-Fecha Proceso
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        +------------ 10-Gastos en judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ +---------- 11-Fecha paso a judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        +- 12-Deuda Inicial en Judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ +13-Gastos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ ¦          */
   StartPrn(,1)
   ? "Tarjeta en Legales:",bcaj_tar->ntarj,mae_cli->(cmpreturn(x,{|| nombre},1,.f.))
   ? "Vencimiento...............:",tarjetas->(cmpreturn(x,{|| tarjetas->venc},2,.f.))
   xbuscar:= bcaj_tar->ntarj+space(3)+str(0,10)
   lstInformeAbo(xbuscar,x,1)
   ? "Deuda Inicial.............:",Str(aDatos[ 8],10,2),"Fecha Pase:",aDatos[9]
   ? "Monto Iniciacion de Juicio:",Str(aDatos[12],10,2),"Fecha Pase:",aDatos[11]
   ? "Gastos....................:",Str(aDatos[10]+aDatos[13],10,2)
   ? "Intereses Devengados .....:",Str(aDatos[ 2],10,2)
   ? "Intereses al Dia .........:",Str(aDatos[ 3],10,2)
   ? "Pagos realizados .........:",Str(aDatos[ 4],10,2),"Ultimo Pago:",aDatos[5]
   ? "Descuentos Otorgados .....:",Str(aDatos[ 6],10,2)
   ? "Recargos .................:",Str(aDatos[ 7],10,2)
   ? "Saldo Actual .............:",Str(aDatos[ 1],10,2)
   ?
   ? "Fecha de proceso.....:",bcaj_tar->fecha
   ? "         ex.judicial.:",bcaj_tar->fec1
   ? "         judicial....:",bcaj_tar->fec2
   ? "         incobrable..:",bcaj_tar->fec3
   ? "         cancelado...:",bcaj_tar->cancela
   ?
   ? "DETALLE DE MOVIMIENTOS EN LEGALES (SIN ACTUALIZACION DE INT.AL DIA):"
   IF baj_tarj->(cmpReturn(STR(x,8),,1,.F.))
      ? "FECHA    DESCRIPCION      IMPORTE     RECIBO"
      ? "--------------------------------------------"
      baj_Tarj->(ordSetFocus(1))
      while baj_Tarj->(!Eof() .and. TITULAR==X)
         if baj_Tarj->nroint==bcaj_tar->nroint
            do case
               case baj_tarj->codint==1
               case baj_tarj->codint==2 // pagos
                  ? baj_tarj->fecmov,"PAGOS.......:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
               case baj_tarj->codint==3
                  ? baj_tarj->fecmov,"GASTOS......:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
               case baj_tarj->codint==4
                  ? baj_tarj->fecmov,"DESCUENTOS..:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
               case baj_tarj->codint==5
                  ? baj_tarj->fecmov,"RECARGOS....:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
               case baj_tarj->codint==6
               case baj_tarj->codint==7
                  ? baj_tarj->fecmov,"INTERESES...:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
               case baj_tarj->codint==8
                  ? baj_tarj->fecmov,"COMPRAS.....:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
               case baj_tarj->codint==9
                  ? baj_tarj->fecmov,"OTROS GASTOS:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
               case baj_tarj->codint==10
                  ? baj_tarj->fecmov,"ARREGLO.....:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
            endcase
         endif
         baj_tarj->(dbSkip())
      enddo
   endif
   Eject
   EndPrn()
   Restore Screen From Scr
   SetKey(K_F5,oldkey)
Return rta


Function Saldo_AJT(xdni,xtarj,aDatos,condescu,xda,xfda,xuda)
   local msaldo:= 0,ultpago:= ctod(''),xint:= 0,enJuicio:= .f.,xvenc:= ctod(''),xint2:= 0
   local msaldoaux:= 0,msaldoj:= 0,nointer:= .f.,xsaldopuro:= 0,xxsen:= .f.
   local btarj:= {|| !PROPIO$NOPROPIO}
   local feca
   /*        +-------------------------------------------- 1-Saldo
          ¦ +------------------------------------------ 2-Intereses Cobrados
          ¦ ¦ +---------------------------------------- 3-Interes Calculado al dia
          ¦ ¦ ¦ +-------------------------------------- 4-Pagos
          ¦ ¦ ¦ ¦ +------------------------------------ 5-Ultimo Pago
          ¦ ¦ ¦ ¦ ¦        +--------------------------- 6-Descuentos
          ¦ ¦ ¦ ¦ ¦        ¦ +------------------------- 7-Recargos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ +----------------------- 8-Deuda Inicial
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ +--------------------- 9-Fecha Proceso
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        +------------ 10-Gastos en judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ +---------- 11-Fecha paso a judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        +- 12-Deuda Inicial en Judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ +13-Gastos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ ¦          */
   aDatos:= {0,0,0,0,ctod(''),0,0,0,ctod(''),0,ctod(''),0,0}
   xda:= 0
   xfda:= ctod("")
   xuda:= ""
   feca:= ctod("")
   descauto->(dbsetorder(2))    
   if descauto->(dbseek(xdni,.f.,.t.))
      if descauto->importe>0
         xda:= descauto->importe
         xfda:= descauto->fecha+10
         feca:= descauto->fecalta
         xuda:= descauto->userid
      endif      
   endif
   descauto->(dbsetorder(1))    
   ifnil(@condescu,.f.)
   IF en_ajt(xdni,,xtarj)
      //if !empty(caj_tarj->Fec3)  05/01/2006 cambiado por matilde
      //                           ella dice que las tarjetas en incobrable
      //                           que vienen de un abogado el monto adeudado es
      //                           igual que si estuvieran en abogado
      if !empty(caj_tarj->fec3) .and. empty(caj_tarj->fec2)
         //esta en incobrables
         //tomo el saldo de cuenta corriente al ultimo pago o a la fecha del pase
         //a extrajudicial
         aDatos[8]:= caj_tarj->deuda
         aDatos[9]:= caj_tarj->fecha
         mSaldo:= 0
         cta_tarj->(dbSetOrder(1))
         cta_tarj->(dbSeek(str(xdni,8),.f.))
         while cta_tarj->(!eof() .and. titular==xdni .and. fecmov<=caj_tarj->fecha)
            if cta_tarj->codint<>11
               msaldo+= cta_tarj->(debe-haber)
            endif
            if !empty(feca)
               if cta_tarj->codint==2 .and. cta_tarj->fecmov>=feca
                  xda-= cta_tarj->(haber-debe)
               endif
            endif    
            cta_tarj->(dbSkip())
         enddo
         msaldoaux:= msaldo
         mfecha:= caj_tarj->fecha
         while cta_tarj->(!eof() .and. titular==xdni)
            msaldo+= cta_tarj->(debe-haber)
            if cta_tarj->codint==2
               msaldoaux:= msaldo
               mfecha:= cta_tarj->fecmov
               if !empty(feca)
                  if cta_tarj->codint==2 .and. cta_tarj->fecmov>=feca
                     xda-= cta_tarj->(haber-debe)
                  endif
               endif    
            endif
            cta_tarj->(dbSkip())
         enddo

         msaldo:= msaldoaux
         ultpago:= mfecha

         aDatos[12]:= msaldo
         aDatos[11]:= ultpago
         xtasaint:= 10

         IF aj_tarj->(cmpReturn(STR(xdni,8),,1,.F.))
            xintcalc:= 0
            aj_Tarj->(ordSetFocus(1))
            while aj_Tarj->(!Eof() .and. TITULAR==XDNI)
               if aj_Tarj->nroint==caj_tarj->nroint
                  do case
                     case aj_tarj->codint==1 // deuda inicial
                     case aj_tarj->codint==2 // pagos
                        xdias:= aj_tarj->fecmov-ultpago
                        xint:= msaldo*(((xtasaint/30)*xdias)/100)
                        if xint<0
                           xint:= 0
                        endif
                        xintcalc+= xint
                        msaldo+= xint
                        aDatos[5]:= aj_tarj->fecmov
                        ultpago:= aj_tarj->fecmov
                        mSaldo-= aj_tarj->haber
                        aDatos[4]+= aj_tarj->haber
                        if !empty(feca)
                           if aj_tarj->fecmov>=feca
                              xda-= aj_tarj->(haber-debe)
                           endif
                        endif    
                     case aj_tarj->codint==3 .or. aj_tarj->codint==5 .or. (aj_tarj->codint==10 .and. aj_tarj->debe>0)
                        //gastos
                        mSaldo+= aj_tarj->debe
                        aDatos[10]+= aj_tarj->debe
                     case aj_tarj->codint==4 .or. (aj_tarj->codint==10 .and. aj_tarj->haber>0) // descuentos
                        //descuentos
                        mSaldo-= aj_tarj->haber
                        aDatos[6]+= aj_tarj->haber
                     case aj_tarj->codint==7
                        //intereses cobrados
                        //restar al saldo los intereses calculados
                        mSaldo-= xintcalc
                        xintcalc:= 0
                        aDatos[2]+= aj_tarj->debe
                        mSaldo+= aj_tarj->debe
                        ultpago:= aj_tarj->fecmov
                     case aj_tarj->codint==9 //gastos
                        //gastos en extrajud
                        aDatos[13]+= aj_tarj->debe
                        mSaldo+= aj_tarj->debe
                  endcase
               endif
               aj_Tarj->(dbSkip())
            enddo
            if Empty(caj_tarj->cancela)
               xdias:= myDate()-ultpago
               xint:= msaldo*(((xtasaint/30)*xdias)/100)
               if xint<0
                  xint:= 0
               endif
               xintcalc+= xint
               mSaldo+= xint
            endif
            aDatos[1]:= msaldo
            aDatos[3]:= xintcalc
         endif
         return round(mSaldo,2)
      endif
      xxsen:= .f.
      //veo si tiene deuda inicial cargada
      if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
         aDatos[12]:= caj_tarj->deudajudi
         aDatos[11]:= caj_tarj->fecjudi
         mSaldoj:= caj_tarj->deudajudi
         mSaldoJuicio:= caj_tarj->deudajudi
         mSaldoAux:= caj_tarj->deudajudi
         xxsen:= .t.
      else
         cuentas->(dbsetorder(2))
         if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
            aDatos[12]:= cuentas->saldo
            mSaldoj:= cuentas->saldo
            mSaldoJuicio:= cuentas->saldo
            mSaldoAux:= cuentas->saldo
            xxsen:= .t.
         endif
         cuentas->(dbsetorder(1))
      endif
      aDatos[8]:= caj_tarj->deuda
      aDatos[9]:= caj_tarj->fecha
      xSen:= .t.
      IF aj_tarj->(cmpReturn(STR(xdni,8),,1,.F.,,btarj))
         aj_Tarj->(ordSetFocus(1))
         while aj_Tarj->(!Eof() .and. TITULAR==XDNI)
            if aj_tarj->(eval(btarj))
               if aj_Tarj->nroint==caj_tarj->nroint
                  if xSen .and. aj_tarj->fecmov>=caj_tarj->fec2
                     if xxsen
                        //veo si tiene deuda inicial cargada
                        if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
                           aDatos[12]:= caj_tarj->deudajudi
                           aDatos[11]:= caj_tarj->fecjudi
                           mSaldoj:= caj_tarj->deudajudi
                           mSaldoJuicio:= caj_tarj->deudajudi
                           mSaldoAux:= caj_tarj->deudajudi
                        else
                           cuentas->(dbsetorder(2))
                           if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
                              aDatos[12]:= cuentas->saldo
                              mSaldoj:= cuentas->saldo
                              mSaldoJuicio:= cuentas->saldo
                              mSaldoAux:= cuentas->saldo
                           endif
                           cuentas->(dbsetorder(1))
                        endif
                     else
                        mSaldoJuicio:= mSaldoAux
                        mSaldoj:= mSaldoAux
                     endif
                     xSen:= .f.
                  endif
                  do case
                     case aj_tarj->codint==1 // deuda inicial
                        mSaldo:= aj_tarj->debe
                        if xxsen
                           //veo si tiene deuda inicial cargada
                           if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
                              aDatos[12]:= caj_tarj->deudajudi
                              aDatos[11]:= caj_tarj->fecjudi
                              mSaldoj:= caj_tarj->deudajudi
                              mSaldoJuicio:= caj_tarj->deudajudi
                              mSaldoAux:= caj_tarj->deudajudi
                           else
                              cuentas->(dbsetorder(2))
                              if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
                                 aDatos[12]:= cuentas->saldo
                                 mSaldoj:= cuentas->saldo
                                 mSaldoJuicio:= cuentas->saldo
                                 mSaldoAux:= cuentas->saldo
                              endif
                              cuentas->(dbsetorder(1))
                           endif
                        else
                           mSaldoJuicio:= mSaldo
                           mSaldoj:= mSaldo
                           mSaldoAux:= mSaldo
                        endif
                        xSen:= .t.
                        ultPago:= aj_tarj->fecmov
                        cierres->(dbSetOrder(2))
                        cierres->(dbSeek(ultPago,.t.))
                        cierres->(dbSkip(-1))
                        if caj_Tarj->FECUPAG>cierres->fecCierre
                           ultPago:= caj_Tarj->FECUPAG
                        else
                           ultPago:= cierres->fecCierre
                        endif
                        cierres->(dbSetOrder(1))
                     case aj_tarj->codint==2 // pagos
                        aDatos[5]:= aj_tarj->fecmov
                        ultpago:= aj_tarj->fecmov
                        mSaldo-= aj_tarj->haber
                        mSaldoj-= aj_tarj->haber
                        mSaldoAux-= aj_tarj->haber
                        aDatos[4]+= aj_tarj->haber
                        if !empty(feca)
                           if aj_tarj->fecmov>=feca
                              xda-= aj_tarj->(haber-debe)
                           endif
                        endif    
                     case aj_tarj->codint==3 .or. aj_tarj->codint==5 .or. (aj_tarj->codint==10 .and. aj_tarj->debe>0)
                        mSaldo+= aj_tarj->debe
                        mSaldoj+= aj_tarj->debe
                        //   ultpago:= aj_tarj->fecmov
                        aDatos[10]+= aj_tarj->debe
                     case aj_tarj->codint==4 .or. (aj_tarj->codint==10 .and. aj_tarj->haber>0) // descuentos
                        mSaldo-= aj_tarj->haber
                        mSaldoj-= aj_tarj->haber
                        mSaldoAux-= aj_tarj->haber
                        //   ultpago:= aj_tarj->fecmov
                        aDatos[6]+= aj_tarj->haber
                     case aj_tarj->codint==7
                        if aj_tarj->fecmov>=caj_tarj->fec2
                           //no poner los intereses
                           nointer:= .t.
                        endif
                        aDatos[2]+= aj_tarj->debe
                        mSaldo+= aj_tarj->debe
                        mSaldoj+= aj_tarj->debe
                        mSaldoAux+= aj_tarj->debe
                        //ultpago:= aj_tarj->fecmov
                     case aj_tarj->codint==9 //gastos
                        aDatos[13]+= aj_tarj->debe
                        mSaldo+= aj_tarj->debe
                        mSaldoj+= aj_tarj->debe
                  endcase
               endif
               xsaldopuro+= aj_tarj->(debe-haber)
            endif
            aj_Tarj->(dbSkip())
         enddo
         if !Empty(Caj_tarj->Fec2)
            enJuicio:= .t.
            aDatos[11]:= caj_tarj->fec2
         endif
         if Empty(caj_tarj->cancela)
            if !enJuicio
               pordescu:= 0
               if condescu
                  cup_item->(dbSetOrder(3))
                  cup_item->(dbSeek(str(caj_tarj->titular+1,8),.t.))
                  cup_item->(dbSkip(-1))
                  do case
                     case cup_item->ano<=1999
                        pordescu:= 0.75
                     case cup_item->ano==2000
                        pordescu:= 0.55
                     case cup_item->ano==2001
                        pordescu:= 0.30
                  endcase
               endif
               cierres->(dbSetOrder(2))
               cierres->(dbSeek(ultPago+1,.t.))
               xCieUltPago:= cierres->fecCierre
               cierres->(dbSkip(-1))
               if ultpago<=cierres->fecVenc
                  ultPago:= cierres->fecCierre
               endif
               cierres->(dbSeek(myDate(),.t.))
               cierres->(dbSkip(-1))
               xvenc:= cierres->fecVenc
               xCierrePago:= cierres->fecCierre
               xint2:= 0
               if myDate()>xCieUltPago
                  //calcular intereses desde ultpago hasta el cierre
                  xDias:= xCieUltPago-ultpago
                  xint:= mSaldoAux*(xDias*GetTasaAjt(xCieUltPago)/30)
                  xint:= xint-(xint*pordescu)
                  mSaldoAux+=xInt
                  mSaldo+=xint
                  xInt2+=xInt
                  ultPago:= xCieUltPago
               endif
               fin:= .f.
               While !fin
                  cierres->(dbSeek(ultpago+1,.t.))
                  if cierres->feccierre<=myDate()
                     xDias:= cierres->fecCierre-ultpago
                     ultPago:= cierres->fecCierre
                  else
                     if myDate()>xvenc
                        xDias:= myDate()-ultpago
                     else
                        xDias:= 0
                     endif
                     fin:= .t.
                  endif
                  xint:= mSaldoAux*(xDias*GetTasaAjt(cierres->feccierre)/30)
                  xint:= xint-(xint*pordescu)
                  mSaldoAux+=xInt
                  mSaldo+=xint
                  xInt2+=xInt
               EndDo
               cierres->(dbSetOrder(1))
               ultpago:= myDate()
            else
               //intereses judiciales
               if nointer
                  xint:= 0
                  mSaldo:= xSaldoPuro
                  xMeses:= 0
               else
                  xUltPago:= fstDay(caj_tarj->fec2)
                  xMeses:= 0
                  While xUltPago<fstDay(myDate())
                     xMeses++
                     xUltPago:= IncMonth(xUltPago,1)
                  endDo
                  xint:= mSaldoJuicio*(xMeses*Param->tasaJUT)
                  mSaldo:= mSaldoJ
               endif
               mSaldo+=xint
               xInt2+=xInt
               UltPago:= myDate()
               if !xxsen
                  aDatos[12]:= mSaldoJuicio
               endif
            endif
         endif
      endif
   endif
   aDatos[1]:= mSaldo
   aDatos[3]:= xInt2
return round(mSaldo,2)

Function getTasaAjt(fecha)
   if fecha==nil
      rta:= param->tasaajt
   else
      if fecha<ctod('21/05/97')
         rta:= 0.10
      else
         rta:= param->tasaajt
      endif
   endif
Return rta

Function S_AJT_BLUE(xdni,xtarj,aDatos)
   local msaldo:= 0,ultpago:= ctod(''),xint:= 0,enJuicio:= .f.,xvenc:= ctod(''),xint2:= 0
   local msaldoaux:= 0,msaldoj:= 0,nointer:= .f.,xsaldopuro:= 0,xxsen:= .f.
   /*        +-------------------------------------------- 1-Saldo
          ¦ +------------------------------------------ 2-Intereses Cobrados
          ¦ ¦ +---------------------------------------- 3-Interes Calculado al dia
          ¦ ¦ ¦ +-------------------------------------- 4-Pagos
          ¦ ¦ ¦ ¦ +------------------------------------ 5-Ultimo Pago
          ¦ ¦ ¦ ¦ ¦        +--------------------------- 6-Descuentos
          ¦ ¦ ¦ ¦ ¦        ¦ +------------------------- 7-Recargos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ +----------------------- 8-Deuda Inicial
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ +--------------------- 9-Fecha Proceso
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        +------------ 10-Gastos en judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ +---------- 11-Fecha paso a judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        +- 12-Deuda Inicial en Judiciales
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ +13-Gastos
          ¦ ¦ ¦ ¦ ¦        ¦ ¦ ¦ ¦        ¦ ¦        ¦ ¦          */
   aDatos:= {0,0,0,0,ctod(''),0,0,0,ctod(''),0,ctod(''),0,0}
   IF en_ajt_blue(xdni,,xtarj)
      xxsen:= .f.
      //veo si tiene deuda inicial cargada
      if bcaj_tar->deudajudi<>0 .and. !empty(bcaj_tar->fecjudi)
         aDatos[12]:= bcaj_tar->deudajudi
         mSaldoj:= bcaj_tar->deudajudi
         mSaldoJuicio:= bcaj_tar->deudajudi
         mSaldoAux:= bcaj_tar->deudajudi
         xxsen:= .t.
      else
         if cuentas->(cmpreturn(bcaj_tar->ntarj,,2,.f.))//veo si fue a nudelman
            aDatos[12]:= cuentas->saldo
            mSaldoj:= cuentas->saldo
            mSaldoJuicio:= cuentas->saldo
            mSaldoAux:= cuentas->saldo
            xxsen:= .t.
         endif
      endif
      aDatos[8]:= bcaj_tar->deuda
      aDatos[9]:= bcaj_tar->fecha
      xSen:= .t.
      IF baj_tarj->(cmpReturn(STR(xdni,8),,1,.F.))
         baj_tarj->(ordSetFocus(1))
         while baj_tarj->(!Eof() .and. TITULAR==XDNI)
            if baj_tarj->nroint==bcaj_tar->nroint
               if xSen .and. baj_tarj->fecmov>=bcaj_tar->fec2
                  if xxsen
                     //veo si tiene deuda inicial cargada
                     if bcaj_tar->deudajudi<>0 .and. !empty(bcaj_tar->fecjudi)
                        aDatos[12]:= bcaj_tar->deudajudi
                        mSaldoj:= bcaj_tar->deudajudi
                        mSaldoJuicio:= bcaj_tar->deudajudi
                        mSaldoAux:= bcaj_tar->deudajudi
                     else
                        if cuentas->(cmpreturn(bcaj_tar->ntarj,,2,.f.))//veo si fue a nudelman
                           aDatos[12]:= cuentas->saldo
                           mSaldoj:= cuentas->saldo
                           mSaldoJuicio:= cuentas->saldo
                           mSaldoAux:= cuentas->saldo
                        endif
                     endif
                  else
                     mSaldoJuicio:= mSaldoAux
                     mSaldoj:= mSaldoAux
                  endif
                  xSen:= .f.
               endif
               do case
                  case baj_tarj->codint==1 // deuda inicial
                     mSaldo:= baj_tarj->debe
                     if xxsen
                        //veo si tiene deuda inicial cargada
                        if bcaj_tar->deudajudi<>0 .and. !empty(bcaj_tar->fecjudi)
                           aDatos[12]:= bcaj_tar->deudajudi
                           mSaldoj:= bcaj_tar->deudajudi
                           mSaldoJuicio:= bcaj_tar->deudajudi
                           mSaldoAux:= bcaj_tar->deudajudi
                        else
                           if cuentas->(cmpreturn(bcaj_tar->ntarj,,2,.f.))//veo si fue a nudelman
                              aDatos[12]:= cuentas->saldo
                              mSaldoj:= cuentas->saldo
                              mSaldoJuicio:= cuentas->saldo
                              mSaldoAux:= cuentas->saldo
                           endif
                        endif
                     else
                        mSaldoJuicio:= mSaldo
                        mSaldoj:= mSaldo
                        mSaldoAux:= mSaldo
                     endif
                     xSen:= .t.
                     ultPago:= baj_tarj->fecmov
                     cierres->(dbSetOrder(2))
                     cierres->(dbSeek(ultPago,.t.))
                     cierres->(dbSkip(-1))
                     if bcaj_tar->FECUPAG>cierres->fecCierre
                        ultPago:= bcaj_tar->FECUPAG
                     else
                        ultPago:= cierres->fecCierre
                     endif
                     cierres->(dbSetOrder(1))
                  case baj_tarj->codint==2 // pagos
                     aDatos[5]:= baj_tarj->fecmov
                     ultpago:= baj_tarj->fecmov
                     mSaldo-= baj_tarj->haber
                     mSaldoj-= baj_tarj->haber
                     mSaldoAux-= baj_tarj->haber
                     aDatos[4]+= baj_tarj->haber
                  case baj_tarj->codint==3 .or. baj_tarj->codint==5 .or. (baj_tarj->codint==10 .and. baj_tarj->debe>0)
                     mSaldo+= baj_tarj->debe
                     mSaldoj+= baj_tarj->debe
                     //   ultpago:= baj_tarj->fecmov
                     aDatos[10]+= baj_tarj->debe
                  case baj_tarj->codint==4 .or. (baj_tarj->codint==10 .and. baj_tarj->haber>0) // descuentos
                     mSaldo-= baj_tarj->haber
                     mSaldoj-= baj_tarj->haber
                     mSaldoAux-= baj_tarj->haber
                     //   ultpago:= baj_tarj->fecmov
                     aDatos[6]+= baj_tarj->haber
                  case baj_tarj->codint==7
                     if baj_tarj->fecmov>=bcaj_tar->fec2
                        //no poner los intereses
                        nointer:= .t.
                     endif
                     aDatos[2]+= baj_tarj->debe
                     mSaldo+= baj_tarj->debe
                     mSaldoj+= baj_tarj->debe
                     mSaldoAux+= baj_tarj->debe
                     //ultpago:= baj_tarj->fecmov
                  case baj_tarj->codint==9 //gastos
                     aDatos[13]+= baj_tarj->debe
                     mSaldo+= baj_tarj->debe
                     mSaldoj+= baj_tarj->debe
               endcase
            endif
            xsaldopuro+= baj_tarj->(debe-haber)
            baj_tarj->(dbSkip())
         enddo
         if !Empty(bcaj_tar->Fec2)
            enJuicio:= .t.
            aDatos[11]:= bcaj_tar->fec2
         endif
         if Empty(bcaj_tar->cancela)
            if !enJuicio
               cierres->(dbSetOrder(2))
               cierres->(dbSeek(ultPago+1,.t.))
               xCieUltPago:= cierres->fecCierre
               cierres->(dbSkip(-1))
               if ultpago<=cierres->fecVenc
                  ultPago:= cierres->fecCierre
               endif
               cierres->(dbSeek(myDate(),.t.))
               cierres->(dbSkip(-1))
               xvenc:= cierres->fecVenc
               xCierrePago:= cierres->fecCierre
               xint2:= 0
               if myDate()>xCieUltPago
                  //calcular intereses desde ultpago hasta el cierre
                  xDias:= xCieUltPago-ultpago
                  xint:= mSaldoAux*(xDias*GetTasaAjt(xCieUltPago)/30)
                  mSaldoAux+=xInt
                  mSaldo+=xint
                  xInt2+=xInt
                  ultPago:= xCieUltPago
               endif
               fin:= .f.
               While !fin
                  cierres->(dbSeek(ultpago+1,.t.))
                  if cierres->feccierre<=myDate()
                     xDias:= cierres->fecCierre-ultpago
                     ultPago:= cierres->fecCierre
                  else
                     if myDate()>xvenc
                        xDias:= myDate()-ultpago
                     else
                        xDias:= 0
                     endif
                     fin:= .t.
                  endif
                  xint:= mSaldoAux*(xDias*GetTasaAjt(cierres->feccierre)/30)
                  mSaldoAux+=xInt
                  mSaldo+=xint
                  xInt2+=xInt
               EndDo
               cierres->(dbSetOrder(1))
               ultpago:= myDate()
            else
               //intereses judiciales
               if nointer
                  xint:= 0
                  mSaldo:= xSaldoPuro
                  xMeses:= 0
               else
                  xUltPago:= fstDay(bcaj_tar->fec2)
                  xMeses:= 0
                  While xUltPago<fstDay(myDate())
                     xMeses++
                     xUltPago:= IncMonth(xUltPago,1)
                  endDo
                  xint:= mSaldoJuicio*(xMeses*Param->tasaJUT)
                  mSaldo:= mSaldoJ
               endif
               mSaldo+=xint
               xInt2+=xInt
               UltPago:= myDate()
               if !xxsen
                  aDatos[12]:= mSaldoJuicio
               endif
            endif
         endif
      endif
   endif
   aDatos[1]:= mSaldo
   aDatos[3]:= xInt2
return round(mSaldo,2)

Function AyuAbogado(x)
   if Empty(x)
      if Ayuda2("CODIGO    NOMBRE","STR(CODIGO)+'¦'+NOMBRE",,"ABOGADO",{{"NOMBRE:",2},{"CODIGO:",1}})
         x:= ABOGADO->CODIGO
         return .t.
      else
         return .f.
      endif
   endif
Return ABOGADO->(cmpReturn(x,,1,.f.))

//******************************************
// acc.jud de creditos

//*************************
Procedure CAccion_Jud(pcod,pcred)
   // cargas en accion judicial de creditos
   local scr:= saveScreen(),cod:= "   ",cre:= 0,xAj,xCodigo:= 0,aDatos:= {}
   local adbfs
   local btarj:= {|| !PROPIO$NOPROPIO}
   local strCred:= {}
   if !n_Login()
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
   strCred:= {}
   aDatos:= {}
   xCodigo:= 0
   if pcod==nil
      nRecu(09,01,20,70)
      @ 10,02 Say "Codigo:      Cr‚dito: "
      @ 10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      Read
      if LastKey()==27
         exit
      endif
   else
      aDbfs:= savedbfs()
      close data
      if !mae_cred->(cmpreturn(pcod+str(pcred,10),,3,.f.))
         exit
      endif
      Error(pcod,str(pcred))
      cod:= pcod
      cre:= pcred 
   endif
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      if pcod==nil
         Loop
      else
         exit
      endif
   endif
   xdni:= mae_cred->codSolic
   mcr:= mae_cred->(recno())
   //alertar si hay otros creditos sin cancelar y en que estado.
   mae_cli->(cmpreturn(xdni,,1,.f.))
   strCred:= verCredito(xdni,,,.t.) //muestro el estado de todos los creditos
   mae_cred->(dbgoto(mcr))
   mSaldo:= 0
   xAJ:= en_ajc(cod,Cre)
   aMensaje:= {}
	
   aAdd(aMensaje,strCred) //agrego el estado de los creditos a los mensajes

   if xAj
   xpagos:= 0
   xsaldo:= 0
   xultimo:= ctod("")
   cta_Cte->(dbSetOrder(1))
   cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
   while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      if cta_cte->codint==2
         if cta_cte->fecalt>xultimo
            xultimo := cta_cte->fecalt
         endif
      endif
      if cta_cte->codint==2 .and. cta_cte->fecalt>=myDate()-30 
         //pagos
         xpagos+= cta_cte->(haber-debe)
      endif
      xsaldo+= cta_cte->(debe-haber)
      cta_cte->(dbSkip())
   enddo
   if xsaldo==0
      aAdd(aMensaje,{"Atencion Cr‚dito con saldo 0","Verifique"})
   else
      if xpagos>0
         aAdd(aMensaje,{"Credito con pagos en los ultimos 30 dias","Ultimo Pago: "+dtoc(xUltimo),"Verifique"})
      else
         if !empty(xUltimo)
            aAdd(aMensaje,{"Ultimo Pago Credito: "+dtoc(xUltimo),"Verifique"})
         else
            aAdd(aMensaje,{"Credito sin pagos","Verifique"})
         endif
      endif
   endif
   //ver si tiene tarjeta y en que estado
   if tarjetas->(cmpreturn(mae_cred->codsolic,,1,.f.))
      xtitu:= tarjetas->titular
      xFechaUP:= ctod('')
      xsaldot:= 0
      Cta_tarj->(ordSetFocus(1))
      Cta_tarj->(dbSeek(Str(xdni,8),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni)
         if cta_tarj->(eval(btarj))
            if Cta_Tarj->Codint==2
               xFechaUP:= Cta_Tarj->FecMov
            EndIf
            if Cta_Tarj->Codint<>11
               xsaldot+= cta_tarj->(debe-haber)
            endif		
         endif
         Cta_Tarj->(dbSkip())
      EndDo
      if en_ajt(tarjetas->titular,,tarjetas->ntarj)
         if empty(caj_tarj->cancela)
            if !empty(caj_tarj->fec3)
               aAdd(aMensaje,{"Tarjeta en incobrable"})
            else
               if str(caj_tarj->abogado,1)$"045"
                  aAdd(aMensaje,{"tiene tarjeta en ExtraJudicial","Ultimo pago en: "+dtoc(xFechaup),"Saldo:"+str(xsaldot,10,2)})
               else
                  aAdd(aMensaje,{"tiene tarjeta en Abogado"})
               endif
            endif
         endif
      else
         aAdd(aMensaje,{"Tiene tarjeta","Ultimo pago en: "+dtoc(xFechaup),"Saldo:"+str(xsaldot,10,2)})
      endif
   endif
   //fin de ver tarjeta
   saymsg(aMensaje)
   ___pa:= Confirm("Credito ya esta en legales",{"Ok","Pase a Abogado"})==2
   __usernew:= ""
   if ___pa
      // si tiene mensajes en el credito. tiene que autorizar matilde
      if menscr->(dbseek(caj_cred->(codop+str(nrocred)),.f.))
         Error("Tiene Mensaje","Tiene que autorizar Matilde")
         //acaaaaa
         __userant:= n_userid()
         __usernew:= ""
         if n_Login()
            if !Autorizado("EXTRASUP")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               ___pa:= .f.
            else
               __usernew:= n_userid()
            endif
         else
            ___pa:= .f.
         endif
         n_ReLogin(__userant)
      endif
   endif      
   if ___pa
      // abogado
      xAbo:= caj_cred->abogado
      xJuicio:= " "
      @ 18,11 Say "Codigo de Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid xAbo<>caj_cred->abogado .and. AyuAbogado(@xAbo)
      if empty(caj_cred->fec2)
         @ 19,11 Say "Pasa a Juicio:" color ngetcolor(6) Get xJuicio Picture "!" valid xJuicio$"SN" when !str(xAbo,1)$"045"
      endif
      Read
      if lastKey()!=27
         if !empty(__usernew)
            Auditor(__usernew,"Autoriza el pase a Abogado: "+alltrim(str(xAbo)),,caj_cred->codop,caj_cred->nrocred,)
         endif
         if xAbo==2 .and. xAbo!=caj_cred->abogado
            tmonto:= 3
            //cambio abogado a nudelman
            //agregar gasto de 3 $
            //control
            ok:= .t.
            Gastoscr->(dbSetOrder(2))
            Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
            While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
               if Gastoscr->codigo==5 //GASTO INFORME NUDELMAN
                  Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha))
                  if !n_Login()
                     ok:= .f.
                     exit
                  endif
                  if !Autorizado("SUPER")
                     Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                     ok:= .f.
                     exit
                  endif
                  exit
               endif
               Gastoscr->(dbSkip())
            EndDo
            if ok
               Start_TTS()
               gastoscr->(ndbAppend())
               Replace gastoscr->userid with n_UserId()
               Replace gastoscr->codop with cod
               Replace gastoscr->nrocred with cre
               Replace gastoscr->monto with tmonto
               Replace gastoscr->fecha with myDate()
               Replace gastoscr->codigo with 5
               gastoscr->(ndbunlock())
               gastoscr->(dbCommit())
               mae_cred->(nRLock())
               if mae_cred->codop=="RM "
                  mae_cred->(addmoviRM(codop,nrocred,0,tMonto,"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred))))
               endif
               Replace mae_cred->Gastos with mae_cred->Gastos+tMonto
               mae_cred->(ndbunlock())
               mae_cred->(dbCommit())
               End_TTS()
            endif
         endif
         caj_cred->(nrLock())
         if PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,xAbo,myDate())
            caj_cred->(nrLock())
            replace caj_cred->abogado with xabo
            if empty(caj_cred->FecAbog)
               replace caj_cred->fecabog with myDate()
            endif
            if xjuicio=="S" .and. empty(caj_cred->fec2)
               replace caj_cred->fec2 with myDate()
            endif
         endif
         caj_cred->(ndbunlock())
         caj_cred->(dbCommit())
      EndIf
   endif
   Else
   //no esta en extrajudicial
   verif:= 0
   if !Empty(mae_Cred->cancelado) .or. mae_cred->cuotadeu <= 0
      aAdd(aMensaje,{"Credito ya cancelado ("+mae_cred->codop+str(mae_cred->nrocred)+")"})
      //Error("Credito ya cancelado")
      verif:= 1
   else
      // control contra la cta_cte
      upago:= ctod('')
      xpagos:= 0
      xsaldo:= 0
      cta_Cte->(dbSetOrder(1))
      cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
      while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
         if cta_cte->codint==2 .and. cta_cte->fecalt==myDate()
            //pagos
            xpagos+= cta_cte->(haber-debe)
         endif
         if cta_cte->codint==2 .and. cta_cte->fecalt>upago
            upago:= cta_cte->fecalt
         endif
         xsaldo+= cta_cte->(debe-haber)
         cta_cte->(dbSkip())
      enddo
      if empty(upago)
         //error("Sin pagos registrados")
         aAdd(aMensaje,{"Sin pagos registrados"})
      else
         //error("Ultimo pago registrado "+dtoc(upago))
         aAdd(aMensaje,{"Ultimo pago registrado "+dtoc(upago)})
      endif
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         xFechaUP:= ctod('')
         xSaldot:= 0
         Cta_tarj->(ordSetFocus(1))
         Cta_tarj->(dbSeek(Str(xdni,8),.t.))
         While cta_tarj->(!Eof() .and. titular==xdni)
            if Cta_Tarj->Codint==2
               xFechaUP:= Cta_Tarj->FecMov
            EndIf
            if Cta_Tarj->Codint<>11
               xsaldot+= cta_tarj->(debe-haber)
            endif		
            Cta_Tarj->(dbSkip())
         EndDo
         if empty(xFechaUP)
            //error("Tarjeta Facil Card","Sin pagos registrados")
            aAdd(aMensaje,{"Tarjeta Facil Card","Sin pagos registrados","Saldo Cta.Cte Tarjeta: "+alltrim(str(xsaldot,15,2))})
         else
            //error("Tarjeta Facil Card","Ultimo pago registrado "+dtoc(xFechaUP))
            aAdd(aMensaje,{"Tarjeta Facil Card","Ultimo pago registrado "+dtoc(xFechaUP),"Saldo Cta.Cte Tarjeta: "+alltrim(str(xsaldot,15,2))})
         endif
      endif
      if xsaldo==0
         //Error("Atencion Cr‚dito con saldo 0","Verifique")
         aAdd(aMensaje,{"Atencion Cr‚dito con saldo 0","Verifique"})
         verif:= 1
      else
         if xpagos>0
            //Error("Cr‚dito con pagos hoy","Verifique")
            aAdd(aMensaje,{"Cr‚dito con pagos hoy","Verifique"})
            verif:= 2
         endif
      endif
   endif
   saymsg(aMensaje)
   if verif==2
      if Confirm("Cargo Igualmente?",{"No","Si"})!=2
         verif:= 1
      endif
   endif
   if verif<>1 .and. Confirm("Confirma Carga?",{"Si","No"})==1
   tipocar:= ""
   cgar:= 0
   tgar:= 0
   caj_Cred->(ordSetFocus(0))
   caj_Cred->(dbGoBottom())
   xNroInt:= caj_Cred->NroInt+1
   caj_Cred->(ndbappend())
   replace caj_Cred->CODOP    with cod
   replace caj_Cred->NROCRED  with cre
   replace caj_Cred->FECHA with myDate()
   replace caj_Cred->TIPO with 1 // revisar tipos
   replace caj_Cred->DEUDA with mSaldo
   replace caj_Cred->NROINT with xNroInt
   replace caj_Cred->ABOGADO with 4 //extrajudicial
   replace caj_Cred->USERID with n_UserId()
   //ver si cargo gasto de tarjeta

   xsengasto:= .f.
   //GASTOST2.NTX  >>>>  STR(TITULAR)+DTOS(FECHA)
   gastostr->(dbSetOrder(2))
   if gastostr->(dbSeek(str(mae_cred->codsolic)+dtos(myDate()),.f.))
      while gastostr->(!eof() .and. titular==mae_cred->codsolic .and. fecha==myDate())
         if gastostr->codigo==14
            xsengasto:= .t.
            exit
         endif
         gastostr->(dbSkip())
      enddo
   endif

   if !xsengasto
      mae_cred->(nRLock())
      if mae_cred->codop=="RM "
         mae_cred->(addmoviRM(codop,nrocred,0,param->gastojud,"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred))))
      endif	
      Replace mae_cred->Gastos with mae_cred->Gastos+param->gastojud

      gastoscr->(ndbAppend())
      Replace gastoscr->userid with n_UserId()
      Replace gastoscr->codop with cod
      Replace gastoscr->nrocred with cre
      Replace gastoscr->monto with param->gastojud

      Replace gastoscr->fecha with myDate()
      Replace gastoscr->codigo with 14
   endif
   dbunlockall()
   dbCommitAll()
   tipocar+= "C"
   cgar:= mae_cred->codgara
   //ANULAR LOS PUNTOS OBTENIDOS PREMIO
   anulapuntos(xdni,"PASE CREDITO")
   if tarjetas->(cmpreturn(xdni,,1,.f.))
   if !en_ajt(xdni,,tarjetas->ntarj)
      //ver el saldo
      // persona no esta en accion judicial
      xPer:= GetCAnt()
      dCierreAnt:= cierres->FecCierre
      xPer:= GetCAct()
      dCierreAct:= cierres->FecCierre
      dFecVenc:= cierres->fecvenc
      if Empty(xPer)
         Error("No esta cargado el archivo de cierres")
         Return
      endif
      dmes:= xPer[2]
      dano:= xPer[1]
      dmes1:= dmes+1
      dano1:= dano
      if dmes1>12
         dmes1:=1
         dano1++
      endif
      // calcular importe de deuda para pasar a legales
      msaldo:= 0
      ttotImp:= 0
      // calcular intereses desde el ultimo pago o ultimo resumen a hoy
      xFechaUP:= ctod('')
      Cta_tarj->(ordSetFocus(1))
      Cta_tarj->(dbSeek(Str(xdni,8),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni)
         if Cta_Tarj->Codint!=11
            mSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         endif
         if Cta_Tarj->Codint==2
            xFechaUP:= Cta_Tarj->FecMov
         EndIf
         Cta_Tarj->(dbSkip())
      EndDo
      xImpo:= mSaldo
      if round(xImpo,2)>0.01 .and. Confirm("Tarjeta:"+tarjetas->ntarj+" con saldo "+Str(xImpo,10,2),{"Pasa a legales","No pasa a legales"})==1
         //este movimiento es para cerrar la cta cte
         Start_TTS()
         caj_Tarj->(ordSetFocus(0))
         caj_Tarj->(dbGoBottom())
         xNroInt:= caj_Tarj->NroInt+1
         caj_Tarj->(ndbappend())
         replace caj_Tarj->TITULAR  with xDNI
         replace caj_Tarj->FECHA    with myDate()
         replace caj_Tarj->FECUPAG  with xFechaUP
         replace caj_Tarj->TIPO     with 1 // revisar tipos
         replace caj_Tarj->DEUDA    with mSaldo
         replace caj_Tarj->NTARJ    with Tarjetas->NTarj
         replace caj_Tarj->NROINT   with xNroInt
         replace caj_tarj->ABOGADO  with 4
         replace caj_tarj->USERID   with n_UserId()

         tipocar+= "T"
         tgar:= tarjetas->garante
         //calcular los intereses por financiacion no devengados hasta el momento

         //dividir el monto del pase en capital interes
         xFecIva:= fstday(caj_tarj->fecha)
         if day(caj_tarj->FECHA)<=14
            xFecIva:= fstday(xFecIva-1)
         endif
         tInt:= 0
         tIva:= 0
         Cup_item->(dbSetOrder(3))
         Cup_Item->(dbSeek(str(xdni,8)+str(year(xFecIva),4)+str(month(xFecIva),2),.t.))
         While Cup_Item->(!Eof() .and. titular==xdni)
            if cupones->(dbSeek(cup_item->nrocupon,.f.))
               if (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^106^")
                  if cupones->coddev==1
                  //ver aca
                  if !empty(cupones->plan)
                     xCapital:= round(cupones->(total/(1+comision)),2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to cup_item->cuota
                     if xaux>=cupones->impcuota
                        CapCuo:= cupones->impcuota
                     else
                        CapCuo:= xAux
                     endif
                     Interes:= (cupones->impcuota-CapCuo)
                     xAux-= CapCuo
                     EndFor
                  else
                     xCapital:= round(cupones->(total/(1+(comision/100))),2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to cup_item->cuota
                     if xaux>=cupones->impcuota
                        CapCuo:= cupones->impcuota
                     else
                        CapCuo:= xAux
                     endif
                     Interes:= (cupones->impcuota-CapCuo)
                     xAux-= CapCuo
                     EndFor
                  endif
                  else
                     if !empty(cupones->plan)
                        CapCuo:=cupones->(impcuota/(1+comision))
                        Interes:=(cupones->ImpCuota-CapCuo)
                     else
                        //comercio 99/100/106
                        CapCuo:=cupones->(impcuota/(1+(comision/100)))
                        Interes:=(cupones->ImpCuota-CapCuo)
                     endif
                  endif
                     tInt+= Interes
                  else
                     if cupones->montobase>0 .and. cupones->montobase<cupones->total
                        if cupones->coddev==1
                           xCapital:= round(cupones->montobase,2)
                           xInteres:= round(cupones->total-xCapital,2)
                           xaux:= xCapital
                           For xcta:= 1 to cup_item->cuota
                           if xaux>=cupones->impcuota
                              CapCuo:= cupones->impcuota
                           else
                              CapCuo:= xAux
                           endif
                           Interes:= (cupones->impcuota-CapCuo)
                           xAux-= CapCuo
                           EndFor
                        else
                           CapCuo:=cupones->(montobase/cuotas)
                           Interes:=(cupones->ImpCuota-CapCuo)
                        endif
                           tInt+= Interes
                        endif
                     endif
                  endif
                  Cup_Item->(dbSkip())
               EndDo
               Caj_tarj->IntNoDev:= tInt

               totcomp:= 0
               cupones->(dbSetOrder(2))
               cup_item->(dbSetOrder(3))
               cup_item->(dbSeek(str(xdni),.f.))
               while cup_item->(!Eof() .and. titular==xdni)
                  if cup_item->(empty(nroliq))
                     cupones->(dbSeek(cup_item->nrocupon,.f.))
                     totcomp+= cupones->impCuota
                  endif
                  cup_item->(dbskip())
               endDo
               hSellados:= 0 //Round((totcomp)*param->sellado,2)
               ndbunlockall()
               dbCommitAll()
               End_TTS()
               boleAutom(8,xdni) //extrajudicial
               if mae_cred->codgara<>0
                  boleAutom(11,mae_cred->codgara) //por  garantia
               endif
            else
               boleAutom(8,xdni) //extrajudicial
               if mae_cred->codgara<>0
                  boleAutom(11,mae_cred->codgara) //por  garantia
               endif
            endif
            //
         endif
      endif
         //mando cartas
         /* anulado el 17 de agosto.... se hace un nuevo proceso para unificar las cargas
			pCartaExJud(tipocar,0)
			if cgar>0
				pCartaExJud("C",cgar)
			endif
			if tgar>0
				pCartaExJud("T",tgar)
			endif
			*/
         //para imprimir se utiliza el modulo CEJ ... cartas ExtraJudicial.
			
         ndbunlockall()
         dbCommitAll()
         Error("OPERACION FINALIZADA")
      endif
   endif
   if pcod<>nil
      exit
   endif
   EndDo
   if pcod<>nil
      restdbfs(adbfs)
   endif
   Restore Screen From Scr
Return

//*************************
Procedure paseabo30()
   // cargas en accion judicial de creditos
   local scr:= saveScreen(),cod:= "   ",cre:= 0,xAj,xCodigo:= 0,aDatos:= {}
   if !n_Login()
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
      aDatos:= {}
      xCodigo:= 0
      xnumcar:= 0
      nRecu(09,01,20,70)
      @ 10,02 Say "Codigo:      Cr‚dito: "
      @ 10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      @ 11,10 get xnumcar Picture "99999"
      Read
      if LastKey()==27
         exit
      endif
      if mae_cred->propio$NOPROPIO
         Error("Credito no es propio")
         Loop
      endif
      xdni:= mae_cred->codSolic
      mSaldo:= 0
      xAJ:= en_ajc(cod,Cre)
      if xAj
         // abogado
         xAbo:= 30
         caj_cred->(nrLock())
         if PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,xAbo,myDate())
            caj_cred->(nrLock())
            replace caj_cred->abogado with xabo
            if empty(caj_cred->FecAbog)
               replace caj_cred->fecabog with myDate()
            endif
         endif
      Else
         caj_Cred->(ordSetFocus(0))
         caj_Cred->(dbGoBottom())
         xNroInt:= caj_Cred->NroInt+1
         caj_Cred->(ndbappend())
         replace caj_Cred->CODOP    with cod
         replace caj_Cred->NROCRED  with cre
         replace caj_Cred->FECHA with myDate()
         replace caj_Cred->TIPO with 1 // revisar tipos
         replace caj_Cred->DEUDA with 0
         replace caj_Cred->NROINT with xNroInt
         replace caj_Cred->ABOGADO with 30 //extrajudicial
         replace caj_Cred->USERID with n_UserId()
         if PaseAbog(,caj_cred->codop,caj_Cred->nrocred,0,30,myDate())
            caj_cred->(nrLock())
            if empty(caj_cred->FecAbog)
               replace caj_cred->fecabog with myDate()
            endif
         endif
      endif
      cta_hono->(ndbappend())
      cta_hono->fecha:= myDate()
      cta_hono->codop:= cod
      cta_hono->nrocred:= cre
      cta_hono->codint:= 105
      cta_hono->monto := 30
      cta_hono->abogado:= 30
      cta_hono->userid := n_userid()
      ctrlcart->(ndbappend())
      ctrlcart->cartanum:= xnumcar
      ctrlcart->fecha:= myDate()
      ctrlcart->hora:= time()
      ctrlcart->dni:= xdni
      ctrlcart->tipocart:= "MORA ACTA"
      ctrlcart->codop:= cod
      ctrlcart->nrocred:= cre
      ctrlcart->(dbunlock())
      ctrlcart->(dbcommit())
      dbunlockall()
      dbCommitAll()
      Error("OPERACION FINALIZADA")
   EndDo
   Restore Screen From Scr
Return


//*************************
Procedure Cancela_Cred()
   // cancelaciones por juicios
   local scr:= saveScreen(),cod:= "   ",cre:= 0,xAj,xCodigo:= 0,aDatos:= {}
   While .t.
   aDatos:= {}
   xCodigo:= 0
   nRecu(10,10,22,70)
   @ 10,02 Say "Codigo:      Cr‚dito: "
   @ 10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   xdni:= mae_cred->codSolic
   mSaldo:= 0
   xAJ:= en_ajc(cod,Cre)
   if !xAj
      //en ac_jud
      Error("Credito no esta en legales")
   Else
   If Confirm("Confirma cancelacion por juicio:",{"Si","No"})==1
      if !n_Login()
         Loop
      endif
      if !Autorizado("SUPER")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
      Mae_oper->(cmpReturn(Cod,,1,.f.))
      cuotasAdeuCtrl:= 0
      tDias:= tPunit:= tSaldo:= 0
      aDatos:= {}
      For I:= 1 To Mae_Cred->Cuotas
      punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
      saldoCuot:= SaldoCuota(I)
      aAdd(aDatos,{I,VencimCuot(I),UltPago(I),DiasPunit(I),Round(SaldoCuot*PunitAux,2),0}) // Round(SaldoCuot*(1+punitAux),2)})
      aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
      if abs(round(aDatos[i,6],2))>=0.01
         cuotasAdeuCtrl++
      endif
      tDias += aDatos[i,4]
      tPunit+= aDatos[i,5]
      tSaldo+= aDatos[i,6]
      EndFor
   endIf
   Endif
   EndDo
   Restore Screen From Scr
Return

Function en_AJC(cod,cre,fec)
   local rta:= .f.
   if fec==nil
      rta:= CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))
   else
      rta:= CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))
      if rta
         rta:= caj_cred->fecha<=fec
      endif
   endif
return rta

Procedure Cobrador(xdni,xfo,xconclave)
   local scr:= saveScreen(),xCobrador:= 0,;
      xPorQue:= xInforme1:= xInforme2:= xInforme3:= xInforme1T:= xInforme2T:= xInforme3T:= Space(70),;
      xmodo:= 0,xFec:= myDate(),xFecInfo:= xFecInfoT:= ctod(''),;
      GetList:= {} //no borrar esta linea
   local xdeta:= " "
   local xdta:= "A"
   local ca:= select()
   local xfoto:= 0
   if xdni==nil
      xdni:= 0
      nrecu(5,5,20,70)
      @ 6,6 Say "DNI:" get xdni picture "99999999" valid AyuCli(@xdni)
      read
   endif
   if valtype(xdni)=="A"
      xcob:= confirm("Seleccione:",xdni,5,5,"M")
      if xcob==0
         select (ca)
         return
      endif
      xdni:= val(xdni[xcob])
   endif
   if xdni==0
      Select (ca)
      return
   endif
   ifnil(@xconclave,.t.)
   if xconclave
      if !n_Login()
         Select (ca)
         Return
      endif
      if !Autorizado("COBRA")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Select (ca)
         Return
      endif
   endif
   if infoCob->(cmpReturn(xdni,,1,.f.))
      infocob->(dbSetOrder(1))
      infoCob->(cmpReturn(xdni+1,,1,.t.))
      infocob->(dbSkip(-1))
      Error("persona ya esta en cobrador",str(infoCob->titular),cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.)))
      if xfo==nil
         xModo:= Confirm("",{"Modifica","Borra","manda a otro cobrador","ver informes de ...","carga informe"},,,,,4)
         //                      1         2                 3                   4                    5
      else
         xmodo:= xfo
      endif
      if xModo>=1 .and. xModo<=2 //3
         if !Autorizado("EXTRASUP")
            Select (ca)
            Return
         endif
      endif
      if xModo!=3
         xCobrador:= infoCob->codCob
         xPorQue  := infocob->porque
         xInforme1:= infoCob->informe1
         xInforme2:= infoCob->informe2
         xInforme3:= infoCob->informe3
         xFec     := infoCob->FecCob
         xFecInfo := infoCob->FecInfo
         xInforme1T:= infoCob->informe1T
         xInforme2T:= infoCob->informe2T
         xInforme3T:= infoCob->informe3T
         xFecInfoT := infoCob->FecInfoT
         xDTA := infocob->dta
      endif
      if xModo==0
         Restore Screen From Scr
         Select (ca)
         Return
      endif
   endif
   nRecu(05,10,20,70)
   @ 06,11 Say "Cobrador.:" color nGetColor(6) Get xCobrador Picture "999" valid {|| xxx:= AyuCobrador(@xCobrador),Say(Cobrador->Nombre),xxx} when xModo==0 .or. xModo==3
   @ 07,11 Say "Porque?..:" color nGetColor(6) Get xPorQue   Picture "@!S45" when xmodo==0 .or. xmodo==3
   @ 08,11 Say "Observa..:" color nGetColor(6) Get xInforme1 Picture "@!S45" when xmodo==1 .or. xmodo==5
   @ 09,11 Say "          " color nGetColor(6) Get xInforme2 Picture "@!S45" when xmodo==1 .or. xmodo==5
   @ 10,11 Say "          " color nGetColor(6) Get xInforme3 Picture "@!S45" when xmodo==1 .or. xmodo==5
   @ 11,11 Say "Fecha....:" color nGetColor(6) Get xFec When .f.
   @ 12,11 Say "Fecha Inf:" color nGetColor(6) Get xFecInfo Valid xFecInfo>=xFec .and. xFecInfo<=myDate() when (xmodo==1 .or. xmodo==5) .and. !empty(xinforme1+xinforme2+xinforme3)
   @ 13,11 Say "Inf.Labo.:" color nGetColor(6) Get xInforme1T Picture "@!S45" when xmodo==1 .or. xmodo==5
   @ 14,11 Say "          " color nGetColor(6) Get xInforme2T Picture "@!S45" when xmodo==1 .or. xmodo==5
   @ 15,11 Say "          " color nGetColor(6) Get xInforme3T Picture "@!S45" when xmodo==1 .or. xmodo==5
   @ 16,11 Say "Fecha Inf:" color nGetColor(6) Get xFecInfoT Valid xFecInfoT>=xFec .and. xFecInfoT<=myDate() when (xmodo==1 .or. xmodo==5) .and. !empty(xinforme1T+xinforme2T+xinforme3T)
   @ 17,11 Say "Dom/Trab/Ambos:" color nGetColor(6) Get xDTA Valid xDTA$"DTA"
   if xmodo==5
      @ 18,11 Say "Foto:" color nGetColor(6) Get xfoto Picture "9999999" Valid xfoto>=0
   endif
   if xModo==4
      clear gets
      nInkey(15)
      Restore Screen From Scr
      Select (ca)
      Return nil
   endif
   if xModo==2
      clear gets
   else
      Read
      if lastkey()==27
         Restore Screen From Scr
         Select (ca)
         Return nil
      endif
   endif
   if confirm("Confirma datos",{"Si","No"})<>1
      Restore Screen From Scr
      Select (ca)
      Return nil
   endif
   if xModo==0 .or. xModo==3
      infoCob->(ndbAppend())
      replace infocob->userid with n_UserId()
   else
      infoCob->(nrLock())
   endif
   if xModo==2
      infoCob->(dbDelete())
   else
      replace infoCob->titular with xdni
      replace infoCob->codCob with xCobrador
      replace infoCob->fecCob with xFec
      replace infoCob->porque   with xporque
      replace infoCob->informe1 with xInforme1
      replace infoCob->informe2 with xInforme2
      replace infoCob->informe3 with xInforme3
      replace infoCob->fecinfo with xFecInfo
      replace infoCob->informe1t with xInforme1t
      replace infoCob->informe2t with xInforme2t
      replace infoCob->informe3t with xInforme3t
      replace infoCob->fecinfot with xFecInfot
      if !empty(xInforme1+xInforme2+xInforme3) .and. empty(infocob->feccar)
         replace infoCob->feccar With myDate()
         replace infocob->caruser with n_UserId()
      endif
      if !empty(xInforme1t+xInforme2t+xInforme3t) .and. empty(infocob->feccart)
         replace infoCob->feccart With myDate()
         replace infocob->carusert with n_UserId()
      endif
      replace infocob->dta with XDTA
   endif
   infoCob->(ndbunlock())
   infoCob->(dbCommit())
   if xfoto>0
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

      if !fotos->(cmpreturn(_foto,,1,.f.))
         fotos->(ndbappend())
         fotos->dni:= xdni
         fotos->foto:= _foto
         fotos->fecha:= mydate()
         fotos->tipo:= "INFORME COBRADOR"
         mae_cli->(cmpreturn(xdni,,1,.f.))
         fotos->detalle:= mae_cli->(alltrim(domicilio)+"|"+alltrim(getbarrio(barrio))+"|"+alltrim(mae_cli->localidad))
         fotos->userid:= n_userid()	       
         fotos->(dbunlock())
         fotos->(dbcommit())
      endif
   endif
   if xmodo==0 .or. xmodo==3
      xdeta:= ""
      //ver referencias
      mae_cred->(dbsetorder(1))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!eof() .and. codsolic==xdni)
         if mae_cred->propio$"S "
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  xdeta += mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
               endif
            else
               if mae_cred->cuotadeu>0
                  xdeta += mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
               endif
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      mae_cred->(dbsetorder(2))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!eof() .and. codgara==xdni)
         if mae_cred->propio$"S "
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  xdeta += "GAR: "+mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
               endif
            else
               if mae_cred->cuotadeu>0
                  xdeta += "GAR: "+mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
               endif
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         if en_ajt(tarjetas->titular,,tarjetas->ntarj)
            if empty(caj_tarj->cancela)
               xdeta+= "TARJ"
            endif
         else
            GetCAnt()
            if cierres->(!bof())
               dCierreAct:= cierres->feccierre
               dCierreNext:= nCierre(dCierreAct,1)
               mMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct)
               if mMora>0
                  xDeta+= "TARJ"
               endif
            endif
         endif
      endif
      if confirm("IMPRIME?",{"SI","NO"})==1
         prnInfoCob(xdni,xcobrador,xdeta,xdta)
      endif
   endif
   Restore Screen From Scr
   Select (ca)
Return nil

Function ayuCobrador(x)
   if Empty(x)
      if Ayuda2("CODIGO NOMBRE","STR(CODIGO)+'¦'+NOMBRE",,"COBRADOR",{{"NOMBRE:",2},{"CODIGO:",1}})
         x:= COBRADOR->CODIGO
         return .t.
      else
         return .f.
      endif
   endif
Return cobrador->(cmpReturn(x,,1,.f.))

Function EnMoratoria(cod,cre,titu,lvenc,deudacred,deudatarj)
   local cred:= .f.,tarj:= .f.,cpagosmor:= tpagosmor:= 0
   local saldocred:= saldotarj:= 0,cplan:= " ",tplan:= " "
   local vsaldocred:= vsaldotarj:= 0
   local btarj:= {|| !PROPIO$NOPROPIO }
   local aCuotas:= {}
   local tCuotas:= {}
   local xok
   local csaldohono:= tsaldohono:= 0
   local cvsaldohono:= tvsaldohono:= 0
   local cpagoshono:= tpagoshono:= 0
   local en_dolar:= .f.
   local fvc
   local pvc:= " "
   local fvt
   local pvt:= " "
   local rrr
   ifnil(@lvenc,.t.)
   if cod!=nil
   if en_ajc(cod,cre) .and. !caj_cred->(str(abogado,1))$"045"
      if caj_cred->abogado==11
         cok:= .t.
      else
         if rangos(caj_cred->abogado,20,40) 
            cok:= !empty(caj_cred->cobrojud)
         else
            cok:= !empty(caj_cred->fec3)
         endif
      endif
   else
      cok:= .t.
   endif
   if cok
   if lvenc
      //moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
      moracred->(cmpReturn(cod+Str(cre,10),,1,.f.,,,.t.))
      if deudacred==nil .or. moracred->planact=="A"
         xok:= moracred->(codop+str(nrocred))==cod+Str(cre,10) .and. moracred->fecven>=myDate()
      else
         xok:= moracred->(codop+str(nrocred))==cod+Str(cre,10)
         // .and. moracred->fecven>=myDate()
      endif
   else
      moracred->(dbSetOrder(1))
      moracred->(cmpReturn(cod+Str(cre+1,10),,1,.t.))
      moracred->(dbSkip(-1))
      xok:= moracred->(codop+str(nrocred))==cod+Str(cre,10)
   endif
   if xok
      mae_oper->(cmpreturn(cod,,1,.f.))
      if mae_oper->moneda==2
         if !str(statusacta(),1)$"023" //sin acta o con acta firmada o cancelada
            en_dolar:= .t.
         endif
      endif
      if cod=="NH " .and. cre==52
         en_dolar:= .t.
         //credito litvinof va con cvs por disposicion cr. mawas
      endif
      if moracred->sincvs == "S"
         en_dolar:= .f.
      endif
      cred:= .t.
      cplan:= moracred->planact
      aCuotas:= {}
      if cplan=="C"
         //armar el plan de cuotas
         xven:= moracred->primvto
         xmcuo:=round(moracred->(plan_c/cuotas),2)
         For ncuo:= 1 to moracred->cuotas
         mhono:= 0
         if ncuo <= moracred->nctahono
            mhono:= moracred->mctahono
         endif                                                      //    10
         aAdd(aCuotas,{xmcuo,xven,xmcuo,ctod(''),0,mhono,ctod(''),0,mhono,1,0,0})
         xven:= incmonth(xven,1)
         endfor
      endif
         totdescu:= 0
         ncuo:= 1
         moracpag->(cmpReturn(cod+Str(cre,10),,1,.t.))
         while moracpag->(!Eof() .and. codop==cod .and. nrocred==cre)
            if Rangos(moracpag->FecPago,moracred->fecha,moracred->fecven)
               cpagosmor+= moracpag->monto
               if cplan=="C" .and. cpagosmor>moracred->anti+.001
                  xpago:= moracpag->monto
                  totdescu+= moracpag->descu
                  while round(xpago,2)>0 .and. ncuo<=len(acuotas)
                     if en_dolar
                        if moracpag->fecPago>=ctod("10/04/2003")
                           xcvsant:= aCuotas[ncuo,10]
                           xcvsnue:= 1+GetCvs(moracpag->fecPago)
                           if xcvsant<xcvsnue
                              xcvsinc:= xcvsnue/xcvsant
                              mcvs:= round(aCuotas[ncuo,3]*(xcvsinc-1),2)
                           else
                              xcvsinc:= 1
                              mcvs:= 0
                           endif
                           aCuotas[ncuo,3]+= mcvs
                           aCuotas[ncuo,10]:= xcvsnue
                           aCuotas[ncuo,11]+= mcvs
                        endif
                     endif
                     if moracpag->fecPago>(aCuotas[ncuo,2])
                        xdias:= moracpag->fecPago-max(aCuotas[ncuo,2],aCuotas[ncuo,4])
                        xpuni:= if(moracred->tasapuni<>0,moracred->tasapuni,0.12)/30*xdias*aCuotas[ncuo,3]
                     else
                        xpuni:= 0
                     endif
                     aCuotas[ncuo,5]+= xpuni
                     aCuotas[ncuo,4]:= moracpag->fecPago
                     aCuotas[ncuo,3]+= xpuni
                     if totdescu>0
                        if totdescu>aCuotas[ncuo,3]
                           totdescu-= aCuotas[ncuo,3]
                           aCuotas[ncuo,12]+= aCuotas[ncuo,3]
                           aCuotas[ncuo,3]:= 0
                        else
                           aCuotas[ncuo,12]+= totdescu
                           aCuotas[ncuo,3]-= totdescu
                           totdescu:= 0
                        endif
                     endif
                     if xpago<aCuotas[ncuo,3]
                        aCuotas[ncuo,3]-= xpago
                        xpago:= 0
                     else
                        xdif:= aCuotas[ncuo,3]
                        aCuotas[ncuo,3]:= 0
                        xpago-= xdif
                     endif
                     if round(aCuotas[ncuo,3],2)<=0 .and. ncuo<moracred->cuotas
                        aCuotas[ncuo,3]:= round(aCuotas[ncuo,3],2)
                        ncuo++
                     endif
                     if nCuo==moracred->cuotas
                        if round(aCuotas[ncuo,3],2)<=0
                           aCuotas[ncuo,3]:= round(aCuotas[ncuo,3],2)
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            moracpag->(dbSkip())
         enddo
         ///
         cpagoshono:= 0
         ncuo:= 1
         honocred->(cmpReturn(cod+Str(cre,10),,1,.t.))
         while honocred->(!Eof() .and. codop==cod .and. nrocred==cre)
            if Rangos(honocred->FecPago,moracred->fecha,moracred->fecven)
               cpagoshono+= honocred->monto
               if cplan=="C" .and. cpagoshono>moracred->antihono+.001 .and. moracred->nctahono>0
                  xpago:= honocred->monto
                  while round(xpago,2)>0 .and. ncuo<=len(acuotas)
                     aCuotas[ncuo,7]:= honocred->fecPago
                     if xpago<aCuotas[ncuo,6]
                        aCuotas[ncuo,6]-= xpago
                        xpago:= 0
                     else
                        xdif:= aCuotas[ncuo,6]
                        aCuotas[ncuo,6]:= 0
                        xpago-= xdif
                     endif
                     if round(aCuotas[ncuo,6],2)<=0 .and. ncuo<moracred->nctahono
                        ncuo++
                     endif
                     if nCuo==moracred->nctahono
                        if round(aCuotas[ncuo,6],2)<=0
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            honocred->(dbSkip())
         enddo
         ///
         do case
            case moracred->planact=="A"
               saldocred:= moracred->plan_a
               vsaldocred:= moracred->plan_a
               csaldohono:= moracred->hono
               cvsaldohono:= moracred->hono
            case moracred->planact=="C"
               saldocred:= 0
               vsaldocred:= 0
               csaldohono:= 0
               cvsaldohono:= 0
               for ncuo:= 1 to moracred->cuotas
               //sumar los punitorios al dia de cada cuota
               //con saldo y vencida
               if en_dolar
                  if aCuotas[ncuo,3] > 0
                     xcvsant:= aCuotas[ncuo,10]
                     xcvsnue:= 1+GetCvs(myDate())
                     if xcvsant<xcvsnue
                        xcvsinc:= xcvsnue/xcvsant
                        mcvs:= round(aCuotas[ncuo,3]*(xcvsinc-1),2)
                     else
                        xcvsinc:= 1
                        mcvs:= 0
                     endif
                     aCuotas[ncuo,3]+= mcvs
                     aCuotas[ncuo,10]:= xcvsnue
                     aCuotas[ncuo,11]+= mcvs
                  endif
               endif
               if myDate()>aCuotas[ncuo,2] .and. aCuotas[ncuo,3] > 0
                  xdias:= myDate()-max(aCuotas[ncuo,2],aCuotas[ncuo,4])
                  xpuni:= if(moracred->tasapuni<>0,moracred->tasapuni,0.12)/30*xdias*aCuotas[ncuo,3]
               else
                  xpuni:= 0
               endif
               if xpuni>0
                  aCuotas[ncuo,5]+= xpuni
                  aCuotas[ncuo,3]+= xpuni
               endif
               aCuotas[ncuo,3]:= round(aCuotas[ncuo,3],2)
               if aCuotas[ncuo,2]<=lstday(myDate())
                  vsaldocred+= aCuotas[ncuo,3]
                  cvsaldohono+= aCuotas[ncuo,6]
               else
                  if vsaldocred==0
                     vsaldocred+= aCuotas[ncuo,3]
                  endif
               endif
               saldocred+= aCuotas[ncuo,3]
               csaldohono+= aCuotas[ncuo,6]
               endfor
               otherwise
               saldocred:= moracred->plan_a
               vsaldocred:= moracred->plan_a
               csaldohono:= moracred->hono
               cvsaldohono:= moracred->hono
         endcase
         if moracred->planact<>"C"
            saldocred-= cpagosmor
            vsaldocred-= cpagosmor
            csaldohono-= cpagoshono
            cvsaldohono-= cpagoshono
         endif
         if saldocred+csaldohono<=0
            cred:= .f.
         endif
         if cred .and. deudacred<>nil .and. moracred->planact=="C"
            if moracred->fecven<myDate()
               //si esta vencida la moratoria
               if saldocred+csaldohono<deudacred
                  //y el saldo de la moratoria es menor a la deuda de f8
                  //la dejo vencida
                  cred:= .f.
                  //sino queda activa
               endif
            endif
         endif
      endif
      endif
   endif
   if titu!=nil
   if en_ajt(titu) .and. !(caj_tarj->(str(abogado,1))$"0456" .or. caj_tarj->abogado==11)
      if rangos(caj_tarj->abogado,20,40)
         tok:= .t.
      else
         tok:= .f.
      endif
   else
      tok:= .t.
   endif
   if tok
   if lvenc
      moratarj->(cmpReturn(str(titu,8)+dtos(myDate()),,1,.t.))
      xok:= moratarj->titular==titu .and. moratarj->fecven>=myDate()
   else
      moratarj->(dbSetOrder(1))
      moratarj->(cmpReturn(str(titu+1,8),,1,.t.))
      moratarj->(dbSkip(-1))
      xok:= moratarj->titular==titu
   endif
   if xok
      tarj:= .t.
      tplan:= moratarj->planact
      tCuotas:= {}
      if tplan=="C"
         //armar el plan de cuotas
         xven:= moratarj->primvto
         xmcuo:=moratarj->(plan_c/cuotas)
         For ncuo:= 1 to moratarj->cuotas
         mhono:= 0
         if ncuo <= moratarj->nctahono
            mhono:= moratarj->mctahono
         endif
         aAdd(tCuotas,{xmcuo,xven,xmcuo,ctod(''),0,mhono,ctod(''),0,mhono})
         xven:= incmonth(xven,1)
         endfor
      endif
         ncuo:= 1
         moratpag->(cmpReturn(Str(titu,8),,1,.t.))
         while moratpag->(!Eof() .and. titular==titu)
            if Rangos(moratpag->FecPago,moratarj->fecha,moratarj->fecven)
               tpagosmor+= moratpag->monto
               if tplan=="C" .and. tpagosmor>moratarj->anti+.001
                  xpago:= moratpag->monto
                  while round(xpago,2)>0 .and. ncuo<=len(tcuotas)
                     if moratpag->fecPago>tCuotas[ncuo,2]
                        xdias:= moratpag->fecPago-max(tCuotas[ncuo,2],tCuotas[ncuo,4])
                        xpuni:= 0.12/30*xdias*tCuotas[ncuo,3]
                     else
                        xpuni:= 0
                     endif
                     tCuotas[ncuo,5]+= xpuni
                     tCuotas[ncuo,4]:= moratpag->fecPago
                     tCuotas[ncuo,3]+= xpuni
                     if xpago<tCuotas[ncuo,3]
                        tCuotas[ncuo,3]-= xpago
                        xpago:= 0
                     else
                        xdif:= tCuotas[ncuo,3]
                        tCuotas[ncuo,3]:= 0
                        xpago-= xdif
                     endif
                     if round(tCuotas[ncuo,3],2)<=0 .and. ncuo<moratarj->cuotas
                        tCuotas[ncuo,3]:= round(tCuotas[ncuo,3],2)
                        ncuo++
                     endif
                     if nCuo==moratarj->cuotas
                        if round(tCuotas[ncuo,3],2)<=0
                           tCuotas[ncuo,3]:= round(tCuotas[ncuo,3],2)
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            moratpag->(dbSkip())
         enddo
         ///
         tpagoshono:= 0
         ncuo:= 1
         honotarj->(cmpReturn(Str(titu,8),,1,.t.))
         while honotarj->(!Eof() .and. titular==titu)
            if Rangos(honotarj->FecPago,moratarj->fecha,moratarj->fecven)
               tpagoshono+= honotarj->monto
               if cplan=="C" .and. tpagoshono>moratarj->antihono+.001
                  xpago:= honotarj->monto
                  while round(xpago,2)>0 .and. ncuo<=len(tcuotas)
                     tCuotas[ncuo,7]:= honotarj->fecPago
                     if xpago<tCuotas[ncuo,6]
                        tCuotas[ncuo,6]-= xpago
                        xpago:= 0
                     else
                        xdif:= tCuotas[ncuo,6]
                        tCuotas[ncuo,6]:= 0
                        xpago-= xdif
                     endif
                     if round(tCuotas[ncuo,6],2)<=0 .and. ncuo<moratarj->nctahono
                        ncuo++
                     endif
                     if nCuo==moratarj->nctahono
                        if round(tCuotas[ncuo,6],2)<=0
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            honotarj->(dbSkip())
         enddo
         ///
         do case
            case moratarj->planact=="A"
               saldotarj:= moratarj->plan_a
               vsaldotarj:= moratarj->plan_a
               tsaldohono:= moratarj->hono
               tvsaldohono:= moratarj->hono
            case moratarj->planact=="C"
               saldotarj:= 0
               vsaldotarj:= 0
               tsaldohono:= 0
               tvsaldohono:= 0
               for ncuo:= 1 to moratarj->cuotas
               //sumar los punitorios al dia de cada cuota
               //con saldo y vencida
               if myDate()>tCuotas[ncuo,2] .and. tCuotas[ncuo,3] > 0
                  xdias:= myDate()-max(tCuotas[ncuo,2],tCuotas[ncuo,4])
                  xpuni:= 0.12/30*xdias*tCuotas[ncuo,3]
               else
                  xpuni:= 0
               endif
               if xpuni>0
                  tCuotas[ncuo,5]+= xpuni
                  tCuotas[ncuo,3]+= xpuni
               endif
               tCuotas[ncuo,3]:= round(tCuotas[ncuo,3],2)
               if tCuotas[ncuo,2]<=lstday(myDate())
                  vsaldotarj+= tCuotas[ncuo,3]
                  tvsaldohono+= tCuotas[ncuo,6]
               else
                  if vsaldotarj==0
                     vsaldotarj+= tCuotas[ncuo,3]
                  endif
                  if tvsaldohono==0
                     tvsaldohono+= tCuotas[ncuo,6]
                  endif
               endif
               saldotarj+= tCuotas[ncuo,3]
               tsaldohono+= tCuotas[ncuo,6]
               endfor
               otherwise
               saldotarj:= moratarj->plan_a
               vsaldotarj:= moratarj->plan_a
               tsaldohono:= moracred->hono
               tvsaldohono:= moracred->hono
         endcase
         if moratarj->planact<>"C"
            saldotarj-= tpagosmor
            vsaldotarj-= tpagosmor
            tsaldohono-= tpagoshono
            tvsaldohono-= tpagoshono
         endif
         if saldotarj+tsaldohono<=0
            tarj:= .f.
         endif
      endif
      endif
   endif
   if cred
      fvc:= moracred->fecven
      pvc:= moracred->planact
   else
      fvc:= ctod("")
      if cod!=nil 
         rrr:= moracred->(recno())
         moracred->(dbSetOrder(1))
         moracred->(cmpReturn(cod+Str(cre+1,10),,1,.t.))
         moracred->(dbSkip(-1))
         if moracred->(codop+str(nrocred))==cod+Str(cre,10)
            fvc:= moracred->fecven
            pvc:= moracred->planact
         endif
         moracred->(dbgoto(rrr))
      endif
   endif
   if tarj
      fvt:= moratarj->fecven
      pvt:= moratarj->planact
   else
      fvt:= ctod("")
      if titu!=nil 
         rrr:= moratarj->(recno())
         moratarj->(dbSetOrder(1))
         moratarj->(cmpReturn(str(titu+1,8),,1,.t.))
         moratarj->(dbSkip(-1))
         if moratarj->titular==titu
            fvt:= moratarj->fecven
            pvt:= moratarj->planact
         endif
         moratarj->(dbgoto(rrr))
      endif
   endif
Return {cred,tarj,saldocred,saldotarj,cpagosmor,tpagosmor,cplan,tplan,fvc,fvt,vsaldocred,acuotas,vsaldotarj,tcuotas,csaldohono,tsaldohono,cvsaldohono,tvsaldohono,cpagoshono,tpagoshono,pvc,pvt}
//       1    2      3           4        5         6       7     8    9  10       11      12       13         14  hono. 15          16          17          18        19         20    21  22


Function ACPlanMora(lcarga)
   Local i
   local xMontoCR:= 0
   local xHonoCR:= 0
   local xPrimCuota:= 0
   local xMeses:= 0
   local xVto
   local auxvto
   local xplan:= {}
   local tmonto:= 0
   local tAporte:= 0
   local tColegio:= 0
   local tTasa:= 0
   local nAntiCred:= 0
   local nAntiHono:= 0
   local auxscr:= saveScreen()
   local xcer:= 0
   local montocer:= 0
   ifnil(@lcarga,.t.)
   xMontoCR:= 0
   xHonoCR:= 0
   xPrimCuota:= 0
   xMeses:= 0
   xMontoCR:= DeudaIni(@xPrimCuota)
   xVto:= VencimCuot(xPrimCuota)
   auxvto:= fstDay(xVto)
   While auxvto<fstDay(myDate())
      xMeses++
      auxvto:= IncMonth(auxvto,1)
   endDo

   tothono20:= 0
   tothono23:= 0
   tothono:= 0
   cta_hono->(dbSetOrder(2))
   cta_hono->(cmpreturn(caj_cred->(codop+str(nrocred,10)),,2,.f.))
   While Cta_Hono->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
      tothono+= Cta_Hono->Monto
      if Cta_hono->abogado==20
         tothono20+= Cta_Hono->Monto
      endif
      if Cta_hono->abogado==23
         tothono23+= Cta_Hono->Monto
      endif
      Cta_Hono->(dbSkip())
   enddo
   cta_hono->(dbSetOrder(1))

   tAporte:= 0
   tColegio:= 0
   tTasa:= 0
   tMonto:= xMontoCR
   
   Do Case
      Case tMonto<=parleg->Min1 //  515
   
         if "%"$parleg->Tasa1
            _p:= val(strtran(strtran(parleg->Tasa1,"%","")," ",""))/100
            tTasa:= tMonto*_p 
         else	
            _p:= val(strtran(parleg->Tasa1," ",""))
            tTasa:= _p //0
         endif
      
         if "%"$parleg->Aporte1
            _p:= val(strtran(strtran(parleg->Aporte1,"%","")," ",""))/100
            tAporte:= tMonto*_p 
         else	
            _p:= val(strtran(parleg->Aporte1," ",""))
            tAporte:= _p //42
         endif

         if "%"$parleg->Colegio1
            _p:= val(strtran(strtran(parleg->Colegio1,"%","")," ",""))/100
            tColegio:= tMonto*_p 
         else	
            _p:= val(strtran(parleg->Colegio1," ",""))
            tColegio:= _p //30
         endif
      
      Case tMonto<=parleg->Min2 // 1500

         if "%"$parleg->Tasa2
            _p:= val(strtran(strtran(parleg->Tasa2,"%","")," ",""))/100
            tTasa:= tMonto*_p //  *0.02
         else	
            _p:= val(strtran(parleg->Tasa2," ",""))
            tTasa:= _p
         endif
      
         if "%"$parleg->Aporte2
            _p:= val(strtran(strtran(parleg->Aporte2,"%","")," ",""))/100
            tAporte:= tMonto*_p 
         else	
            _p:= val(strtran(parleg->Aporte2," ",""))
            tAporte:= _p //42
         endif

         if "%"$parleg->Colegio2
            _p:= val(strtran(strtran(parleg->Colegio2,"%","")," ",""))/100
            tColegio:= tMonto*_p 
         else	
            _p:= val(strtran(parleg->Colegio2," ",""))
            tColegio:= _p //30
         endif

         OtherWise

         if "%"$parleg->Tasa3
            _p:= val(strtran(strtran(parleg->Tasa3,"%","")," ",""))/100
            tTasa:= tMonto*_p //  *0.02
         else	
            _p:= val(strtran(parleg->Tasa3," ",""))
            tTasa:= _p
         endif
      
         if "%"$parleg->Aporte3
            _p:= val(strtran(strtran(parleg->Aporte3,"%","")," ",""))/100
            tAporte:= tMonto*_p //0.02
         else	
            _p:= val(strtran(parleg->Aporte3," ",""))
            tAporte:= _p 
         endif

         if "%"$parleg->Colegio3
            _p:= val(strtran(strtran(parleg->Colegio3,"%","")," ",""))/100
            tColegio:= tMonto*_p 
         else	
            _p:= val(strtran(parleg->Colegio3," ",""))
            tColegio:= _p //30
         endif

   EndCase

   if tTasa>0 .and. tTasa<parleg->TasaMin //15
      tTasa:= parleg->TasaMin //15
   endif
   if tAporte>0 .and. tAporte<parleg->AporteMin //42
      tAporte:= parleg->AporteMin //42
   endif
   
   xMontoCR+= xMontoCR*(xMeses*0.03)
   //si es un credito en dolares
   //sumarle el CER
   mae_oper->(cmpreturn(caj_cred->codop,,1,.f.))
   if mae_oper->moneda==2
      //en dolares
      xCER:= GetCER(myDate())
      MontoCER:= xMontoCR*xCER
      xMontoCR+= MontoCER
   endif
   if caj_cred->abogado==30
      xMontoCR+=  10 //sumar gastos
      xHonoCR:= 100 //antes 50 23/4/02
   else
      xMontoCR+=  tAporte+tColegio+tTasa+10 //sumar gastos
      xHonoCR:= Round(xMontoCr*.20,2)
   endif
   if tothono>xHonoCR
      xHonoCR:= tothono
   endif
   //restar los pagos de honorarios y los pagos de credito
   cpagoshono:= 0
   honocred->(cmpReturn(caj_cred->(codop+Str(nrocred,10)),,1,.t.))
   while honocred->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
      cpagoshono+= honocred->monto
      honocred->(dbSkip())
   enddo
   xHonoCR-= round(cpagoshono,2)
   if xHonoCR<0
      xHonoCR:= 0
   endif
   nnPagos:= 0
   nnDeudaini:= 0
   nnGastos:= 0
   xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni)
   xMontoCr-= nnPagos
   if xMontoCr<=0
      xMontoCr:= 0
   endif
   //
   if !empty(caj_cred->fec3)
      xHonoCR:= 0
   endif
   nAntiCred:= xMontoCR/(if(xMontoCr>=300,10,5)+1)
   if caj_cred->abogado==30
      nAntiHono:= xhonocr
   else
      nAntiHono:= xhonocr/2
   endif
   minantic:= xMontoCR/(if(xMontoCr>=300,10,5)+1)
   minantih:= xhonocr/2
   if Autorizado("EXTRASUP")
      minantic:= 0
      minantih:= 0
   endif
   if lcarga
      nRecu(4,4,10,70)
      if Autorizado("EXTRASUP")
         @ 5,5 Say "   Total de Credito: "+Str(xMontoCr,10,2)+"  Pago minimo: "+Str(xMontoCR/(if(xMontoCr>=300,10,5)+1),10,2)
         @ 5,5 Say "   Total de Credito:" Get xMontoCR Picture "9999999.99" valid xMontoCR>0
      else
         @ 5,5 Say "   Total de Credito: "+Str(xMontoCr,10,2)+"  Pago minimo: "+Str(xMontoCR/(if(xMontoCr>=300,10,5)+1),10,2)
      endif
      @ 6,5 Say "           Anticipo:" Get nAntiCred Picture "9999999.99" valid nAntiCred>=minantic .and. nAntiCred<=xMontoCr
      if xHonoCR>0 .and. caj_cred->abogado<>30 .and. empty(caj_cred->fec3)
         if Autorizado("EXTRASUP")
            @ 7,5 Say "Total de Honorarios: "+Str(xHonoCr ,10,2)+"  Pago minimo: "+Str(xhonocr/2 ,10,2)
            @ 7,5 Say "Total de Honorarios:" Get xHonoCr Picture "9999999.99" valid xHonoCR>0
         else
            @ 7,5 Say "Total de Honorarios: "+Str(xHonoCr ,10,2)+"  Pago minimo: "+Str(xhonocr/2 ,10,2)
         endif
         @ 8,5 Say "           Ant.Hono:" Get nAntiHono Picture "9999999.99" valid nAntiHono >= minantih .and. nAntiHono<=xHonoCr
      endif
      @ 9,5 Say "Mas intereses por financiacion:"
      read
   endif
   StartPrn(.T.,1)
   ? Empresa
   ? "Fecha de emision:",myDate(),time()
   ? "----------------------------------------------------------"
   ? "Cliente:",mae_cred->codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   ? "Credito:",mae_cred->codop,mae_cred->nrocred
   ?
   if lcarga
      ? "----------------------------------------------------------"
      ? "Presione <ALT P> para cargar plan de pago y honorarios"
      ? "----------------------------------------------------------"
   else
      ?
      ? "Atencion para este plan se debe ingresar primero que se le"
      ? "Puede cobrar al cliente"
      ?
   endif
   ? "Plan A:",Str(xMontoCR,10,2)
   ?? "   Honorarios",Str(xHonoCR,10,2)
   ? "--------------------------------------------- Honorarios ----------"
   ? "Ct. Anticipo       Cuota      Total¦Anticipo       Cuota      Total"
   ? "-------------------------------------------------------------------"
   For i:= 1 to if(xMontoCr>=300,10,5)
   xanti:= nAntiCred
   xplanc:= morafinan(xMontoCR,xanti,i)
   ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
   if xhonocr>0 .and. caj_cred->abogado<>30 .and. empty(caj_cred->fec3)
      if i<=3
         hanti:= nAntiHono
         ?? "",str(hanti,10,2),str((xhonocr-hanti)/i,10,2),str(xhonocr,10,2)
      else
         hanti:= 0
      endif
   else
      if i==1
         hanti:= xHonoCR
      else
         hanti:= 0
      endif
   endif
   aAdd(xplan,{xanti,xplanc,hanti})
   endFor
   planok:= .f.
   Eject
   if lcarga
      okap:= SetKey(K_ALT_P,{|| RegPlan(xMontoCR,xHonoCR,xplan,tothono20,tothono23)})
   endif
   EndPrn()
   if lcarga
      setkey(K_ALT_P,okap)
      if planok
         if moracred->planact=="C"
            PrnPlanAbo()
         endif
      endif
   endif
   restore Screen From AuxScr
Return

Procedure RegPlan(xMontoCR,xHonoCR,xplan,tothono20,tothono23)
   local scr:= SaveScreen()
   local xcuotas:= 0
   local xctahono:= 0
   local getlist:= {}
   planok:= .f.
   nRecu(02,02,05,22)
   @ 3,3 Say "        Cuotas:" Get xcuotas valid xcuotas>=0 .and. xcuotas<=if(xMontoCr>=300,10,5) Picture "99"
   if caj_cred->abogado<>30 .and. xHonoCR>0
      @ 4,3 Say "Cta Honorarios:" Get xctahono valid xctahono>=0 .and. xctahono<=min(xcuotas,3) Picture "99"
   else
      xctahono:= 0
   endif
   Read
   if lastkey()<>27
      nRecu(02,24,05,78)
      if xcuotas==0
         @ 03,25 Say "   Credito: "+AllTrim(Str(xmontoCr,10,2))
      else
         @ 03,25 Say "   Credito: Antic.:"+AllTrim(Str(xplan[xcuotas,1],10,2))+"+ "+AllTrim(Str(xcuotas,3))+" x "+AllTrim(Str((xplan[xcuotas,2])/xcuotas,10,2))+" = "+AllTrim(Str(xplan[xcuotas,2]+xplan[xcuotas,1],10,2))
      endif
      if xctahono==0
         @ 04,25 Say "Honorarios: "+AllTrim(Str(xHonoCR,10,2))
      else
         @ 04,25 Say "Honorarios: Antic.:"+AllTrim(Str(xplan[xctahono,3],10,2))+"+ "+AllTrim(Str(xctahono,3))+" x "+AllTrim(Str((xhonocr-xplan[xctahono,3])/xctahono,10,2))+" = "+AllTrim(Str(xHonoCr,10,2))
      endif
      if confirm("Confirma datos",{"Si","No"})==1
         moracred->(ndbAppend())
         moracred->userid_A := n_userid()
         replace moracred->codop    with mae_cred->codop
         replace moracred->nrocred  with mae_cred->nrocred
         replace moracred->fecha    with myDate()

         saldocr:= Cal_Cred(mae_cred->codop,mae_cred->nrocred)
         saldocr:= saldocr[1]

         replace moracred->montoCR  with xMontoCR
         replace moracred->PLAN_A   with xMontoCR
         replace moracred->DEUDA    with saldocr
         if xcuotas==0
            replace moracred->PLANACT  with "A"
         else
            replace moracred->PLANACT  with "C"
         endif
         replace moracred->HONO     with xhonocr
         if xhonocr>0
            //agregado el 14/08/03
            //descontar honorarios previos al arreglo
            if tothono20<>0
               cta_hono->(ndbAppend())
               cta_hono->fecha:= myDate()
               cta_hono->codop:= mae_cred->codop
               cta_hono->nrocred:= mae_cred->nrocred
               cta_hono->codint:= 102
               cta_hono->monto:= -tothono20
               cta_hono->abogado:= 20
               cta_hono->userid:= n_userid()
            endif
            if tothono23<>0
               cta_hono->(ndbAppend())
               cta_hono->fecha:= myDate()
               cta_hono->codop:= mae_cred->codop
               cta_hono->nrocred:= mae_cred->nrocred
               cta_hono->codint:= 102
               cta_hono->monto:= -tothono23
               cta_hono->abogado:= 23
               cta_hono->userid:= n_userid()
            endif
            //fin del agregado
            cta_hono->(ndbAppend())
            cta_hono->fecha:= myDate()
            cta_hono->codop:= mae_cred->codop
            cta_hono->nrocred:= mae_cred->nrocred
            cta_hono->codint:= 101
            cta_hono->monto:= xhonocr
            cta_hono->abogado:= caj_cred->abogado
            cta_hono->userid:= n_userid()
         endif

         if xcuotas==0
            moracred->fecven:= myDate()
         else
            if day(myDate())<=15
               xPVenc:= lstday(myDate())+10
            else
               xPVenc:= lstday(myDate())+25
            endif
            xvenpc:= incmonth(xpvenc,xcuotas-1)+20

            moracred->fecvencec:=xvenPC
            moracred->fecven:=xvenPC
            moracred->PrimVto:=xPVenc
         endif

         moracred->plan_a:= xMontoCR
         if xcuotas==0
            moracred->plan_c:= 0
            moracred->cuotas:= 0
            moracred->anti  := 0
            moracred->antihono:= 0
            moracred->nctahono:= 0
            moracred->mctahono:= 0
         else
            moracred->plan_c:= xplan[xcuotas,2]
            moracred->cuotas:= xcuotas
            moracred->anti  := xplan[xcuotas,1]
            if xctahono==0
               moracred->antihono:= moracred->hono
               moracred->nctahono:= 0
               moracred->mctahono:= 0
            else
               moracred->antihono:= xplan[xctahono,3]
               moracred->nctahono:= xctahono
               moracred->mctahono:= moracred->((hono-antihono)/nctahono)
            endif
            moracred->userid_C := n_userid()
         endif
         regmora:= moracred->(recno())
         emiteanti:= .t.
         moracred->(ndbunlock())
         moracred->(dbcommit())
         planok:= .t.
         keyboard (chr(27))
      endif
   endif
   Restore Screen From Scr
Return

Function PresuMoratoria()
   local xmonto:= 0
   local xxanti:= 0
   nRecu(5,5,22,90)
   while .t.
   @ 6,6 Say "Monto:" Get xmonto Picture "9999999.99" valid xmonto>0
   @ 7,6 Say "Anticipo:" Get xxAnti Picture "9999999.99" valid xxanti>=0
   read
   if lastkey()==27
      exit
   endif
   @ 8,6 clear to 21,89
   @ 8,6 say "-----------------------------------"
   @ 9,6 say "Ct. Anticipo       Cuota      Total"
   @10,6 say "-----------------------------------"
   if xmonto>=300
   For i:= 1 to 10
   xanti:= 0 // xxanti
   if xanti<xmonto/(i+1)
      //falta para el anticipo
      xanti:= xmonto/(i+1)
   endif
   xplanc:= morafinan(xmonto,xanti,i)
   @10+i,6 say str(i,2)+" "+str(xanti,10,2)+" "+str(xplanc/i,10,2)+" "+str(xplanc,10,2)
   endFor
   else
   i:= 2
   xanti:= 0 // xxanti
   if xanti<xmonto/(i+1)
      //falta para el anticipo
      xanti:= xmonto/(i+1)
   endif
   xplanc:= morafinan(xmonto,xanti,i)
   @10+i,6 say str(i,2)+" "+str(xanti,10,2)+" "+str(xplanc/i,10,2)+" "+str(xplanc,10,2)
   endif
   if xxanti>0
   @ 8,50 say "Anticipo de: "+alltrim(str(xxanti,10,2))+" + "
   @ 9,50 say "Ct.     Cuota      Total"
   @10,50 say "------------------------"
   ii:= 0
   if xmonto>=300
      For i:= 1 to 10
      xanti:= xxanti
      if xanti>=xmonto/(i+1)
         ii++
         xplanc:= morafinan(xmonto,xanti,i)
         @10+ii,50 say str(i,2)+" "+str(xplanc/i,10,2)+" "+str(xplanc,10,2)
      endif	    
      endFor
   else
      i:= 2
      xanti:= xxanti
      if xanti>=xmonto/(i+1)
         xplanc:= morafinan(xmonto,xanti,i)
         @11,50 say str(i,2)+" "+str(xplanc/i,10,2)+" "+str(xplanc,10,2)
      endif	
   endif
   endif
   enddo
return

Function verplanmora(rtaMorato)
   local reng:= 6
   local i
   if rtaMorato[1] .and. rtaMorato[7]=="C"
   @ reng,36 clear to maxrow(),maxcol()
   @ reng,36 say "Moratoria > Ant: "+alltrim(str(moracred->anti))+" "+alltrim(str(moracred->(plan_c/cuotas),10,2))+" x "+alltrim(str(moracred->cuotas))+" = "+alltrim(str(moracred->plan_c))
   reng++
   @ reng,36 say ""
   ?? "-----------------------------------------------------"
   reng++
   @ reng,36 say ""
   ?? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"
   reng++
   @ reng,36 say ""
   ?? "-----------------------------------------------------"
   For i:= 1 to min(len(rtaMorato[12]),20)
   reng++
   @ reng,36 say ""
   ?? str(i,2),str(rtaMorato[12,i,1],10,2),rtaMorato[12,i,2],str(rtaMorato[12,i,3],10,2),rtaMorato[12,i,4],Str(rtaMorato[12,i,5],10,2)
   EndFor
   endif
Return

Function CPlanMora(deudacred)
   Local rtaMorato,i
   rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,,deudacred)
   if deudacred<>nil
      verplanmora(rtaMorato)
   endif
   if rtaMorato[1]
   //esta en moratoria
   StartPrn(,1)
   ? Empresa
   ? "Fecha de emision:",myDate(),time()
   ? "----------------------------------------------------------"
   ? "Cliente:",mae_cred->codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   ? "Credito:",mae_cred->codop,mae_cred->nrocred
   ?
   ? "Plan A:",moracred->plan_a
   if moracred->hono>0
      ?? "   Honorarios",moracred->hono
   endif
   ?
   ? "Plan Actual:",rtaMorato[7]
   if rtaMorato[7]=="C"
   ?? " Anticipo:",moracred->anti,str(moracred->(plan_c/cuotas),10,2),"x",moracred->cuotas,moracred->plan_c
   if moracred->hono>0
      ? "Ant.Honorarios:",moracred->antihono,str(moracred->mctahono,10,2),"x",moracred->nctahono
   endif
   ? "-----------------------------------------------------------------------------------------"
   ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios         CVS Honor.   Saldo Ult.Pago"
   ? "-----------------------------------------------------------------------------------------"
   For i:= 1 to len(rtaMorato[12])
   ? str(i,2),str(rtaMorato[12,i,1],10,2),rtaMorato[12,i,2],str(rtaMorato[12,i,3],10,2),rtaMorato[12,i,4],Str(rtaMorato[12,i,5],10,2),str(rtaMorato[12,i,11],10,2)
   if rtaMorato[12,i,9]>0
      ?? "",str(rtaMorato[12,i,9],7,2),str(rtaMorato[12,i,6],7,2),rtaMorato[12,i,7]
   endif
   EndFor
   else
   ? "--------------------------------------------- Honorarios ----------"
   ? "Ct. Anticipo       Cuota      Total¦Anticipo       Cuota      Total"
   ? "-------------------------------------------------------------------"
   if moracred->plan_a>=300
      For i:= 1 to 10
      xanti:= rtaMorato[5]
      if xanti<moracred->plan_a/(i+1)
         //falta para el anticipo
         xanti:= moracred->plan_a/(i+1)
      endif
      xplanc:= morafinan(moracred->plan_a,xanti,i)
      ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
      if moracred->hono>0
         if i<=3
            hanti:= rtaMorato[19]
            if hanti<moracred->hono/2
               hanti:= moracred->hono/2
            endif
            ?? "",str(hanti,10,2),str(moracred->(hono-hanti)/i,10,2),str(moracred->hono,10,2)
         endif
      endif
      endFor
   else
      i:= 2
      xanti:= rtaMorato[5]
      if xanti<moracred->plan_a/(i+1)
         //falta para el anticipo
         xanti:= moracred->plan_a/(i+1)
      endif
      xplanc:= morafinan(moracred->plan_a,xanti,i)
      ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
      if moracred->hono>0
         hanti:= rtaMorato[19]
         if hanti<moracred->hono/2
            hanti:= moracred->hono/2
         endif
         ?? "",str(hanti,10,2),str(moracred->(hono-hanti)/i,10,2),str(moracred->hono,10,2)
      endif
   endif
   endif
   Eject
   EndPrn()
   else
   if rtamorato[9]<mydate() .and. rtamorato[9]>=mydate()-5
      Error("Credito con moratoria vencida hace menos de 5 dias")
   endif
   endif
Return

Function TPlanMora()
   Local rtaMorato,i
   rtaMorato:= enMoratoria(,,tarjetas->titular)
   if rtaMorato[2]
   //esta en moratoria
   StartPrn(,1)
   ? Empresa
   ? "Fecha de emision:",myDate(),time()
   ? "----------------------------------------------------------"
   ? "Cliente:",tarjetas->titular,mae_cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
   ? "Tarjeta:",tarjetas->ntarj
   ?
   ? "Plan A:",moratarj->plan_a
   if moratarj->hono>0
      ?? "   Honorarios",moratarj->hono
   endif
   ?
   ? "Plan Actual:",rtaMorato[8]
   if rtaMorato[8]=="C"
   ?? " Anticipo:",moratarj->anti,str(moratarj->(plan_c/cuotas),10,2),"x",moratarj->cuotas,moratarj->plan_c
   if moratarj->hono>0
      ? "Ant.Honorarios:",moratarj->antihono,str(moratarj->mctahono,10,2),"x",moratarj->nctahono
   endif
   ? "------------------------------------------------------------------------------"
   ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios  Honor.   Saldo Ult.Pago"
   ? "------------------------------------------------------------------------------"
   For i:= 1 to len(rtaMorato[14])
   ? str(i,2),str(rtaMorato[14,i,1],10,2),rtaMorato[14,i,2],str(rtaMorato[14,i,3],10,2),rtaMorato[14,i,4],Str(rtaMorato[14,i,5],10,2)
   if rtaMorato[14,i,9]>0
      ?? "",str(rtaMorato[14,i,9],7,2),str(rtaMorato[14,i,6],7,2),rtaMorato[14,i,7]
   endif
   EndFor
   else
   ? "--------------------------------------------- Honorarios ----------"
   ? "Ct. Anticipo       Cuota      Total¦Anticipo       Cuota      Total"
   ? "-------------------------------------------------------------------"
   if moratarj->plan_a>=300
      For i:= 1 to 10
      xanti:= rtaMorato[6]
      if xanti<moratarj->plan_a/(i+1)
         //falta para el anticipo
         xanti:= moratarj->plan_a/(i+1)
      endif
      xplanc:= morafinan(moratarj->plan_a,xanti,i)
      ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
      if moratarj->hono>0
         if i<=3
            hanti:= rtaMorato[20]
            if hanti<moratarj->hono/2
               hanti:= moratarj->hono/2
            endif
            ?? "",str(hanti,10,2),str(moratarj->(hono-hanti)/i,10,2),str(moratarj->hono,10,2)
         endif
      endif
      endFor
   else
      i:= 2
      xanti:= rtaMorato[6]
      if xanti<moratarj->plan_a/(i+1)
         //falta para el anticipo
         xanti:= moratarj->plan_a/(i+1)
      endif
      xplanc:= morafinan(moratarj->plan_a,xanti,i)
      ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
      if moratarj->hono>0
         hanti:= rtaMorato[20]
         if hanti<moratarj->hono/2
            hanti:= moratarj->hono/2
         endif
         ?? "",str(hanti,10,2),str(moratarj->(hono-hanti)/i,10,2),str(moratarj->hono,10,2)
      endif
   endif
   endif
   Eject
   EndPrn()
   KeyBoard(Chr(0))
   nInkey()
   else
   if rtamorato[10]<mydate() .and. rtamorato[10]>=mydate()-5
      Error("Tarjeta con moratoria vencida hace menos de 5 dias")
      KeyBoard(Chr(0))
      nInkey()
   endif
   endif
Return

Function PasePlanMora(modo,xdeuda)
   local scr:= saveScreen(),rtamorato:= {.f.,.f.},getlist:= {}
   ok4:= setkey(K_F4,{|| nil})
   if !n_Login()
      restore Screen From Scr
      setkey(K_F4,ok4)
      Return
   endif
   if !Autorizado("FACTURACION")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      restore Screen From Scr
      setkey(K_F4,ok4)
      Return
   endif
   ocurs:= SetCursor(1)
   while .t.
      xvenpc:= ctod('')
      xPVenc:= ctod('')
      xcuotas:= 0
      xctahono:= 0
      xplan:= " "
      nRecu(5,5,10,70)
      if modo=="C"
         rtamorato:= enMoratoria(mae_cred->codop,mae_Cred->nrocred,nil)
         if rtamorato[1]
            xplan:= rtamorato[7]
            @ 6,6 Say "Plan Credito:" Get xplan valid xplan$"AC" Picture "!"
            @ 9,6 Say "Cuotas.....:" Get xcuotas ;
               when {|| xcuotas:= if(xplan=="C" .and. moracred->plan_a<300,2,xcuotas), xplan=="C" .and. moracred->plan_a>=300} ;
               valid xcuotas>=1 .and. xcuotas<=10 Picture "99"
            if moracred->(hono-antihono)>0
               @ 9,40 Say "Cta Hono:" Get xctahono ;
                  when {|| xctahono:= if(xplan=="C" .and. moracred->plan_a<300,2,xctahono), xplan=="C" .and. moracred->plan_a>=300} ;
                  valid xctahono>=1 .and. xctahono<=3 Picture "99"
            endif
         else
            exit
         endif
      else
         rtamorato:= enMoratoria(nil,nil,tarjetas->titular)
         if rtamorato[2]
            xplan:= rtamorato[8]
            @ 6,6 Say "Plan Tarjeta:" Get xplan valid xplan$"AC" Picture "!"
            @ 9,6 Say "Cuotas.....:" Get xcuotas ;
               when {|| xcuotas:= if(xplan=="C" .and. moratarj->plan_a<300,2,xcuotas), xplan=="C" .and. moratarj->plan_a>=300} ;
               valid xcuotas>=1 .and. xcuotas<=10 Picture "99"
            if moratarj->(hono-antihono)>0
               @ 9,40 Say "Cta Hono:" Get xctahono ;
                  when {|| xctahono:= if(xplan=="C" .and. moratarj->plan_a<300,2,xctahono), xplan=="C" .and. moratarj->plan_a>=300} ;
                  valid xctahono>=1 .and. xctahono<=3 Picture "99"
            endif
         else
            exit
         endif
      endif
      xplanAnt:= xplan
      read
      if lastkey()!=K_ENTER
         exit
      endif
      if xplanant==xplan
         Loop
      endif
      if modo=="C"
         if xplan=="C"
            if day(myDate())<=15
               xPVenc:= lstday(myDate())+10
            else
               xPVenc:= lstday(myDate())+25
            endif
            xvenpc:= incmonth(xpvenc,xcuotas-1)+20
            if (moracred->plan_a/(xcuotas+1))-rtamorato[5]>0.01
               Error("NO ESTA CUBIERTA LA PRIMER CUOTA","VERIFIQUE!")
               Loop
            endIf
            if (moracred->hono/2)-rtamorato[19]>0.01
               Error("NO ESTA CUBIERTO EL ANTICIPO DE HONORARIOS","VERIFIQUE!")
               Loop
            endif
         endif
      else
         if xplan=="C"
            if day(myDate())<=15
               xPVenc:= lstday(myDate())+10
            else
               xPVenc:= lstday(myDate())+25
            endif
            xvenpc:= incmonth(xpvenc,xcuotas-1)+20
            if (moratarj->plan_a/(xcuotas+1))-rtamorato[6]>0.01
               Error("NO ESTA CUBIERTA LA PRIMER CUOTA","VERIFIQUE!")
               Loop
            endIf
            if (moratarj->hono/2)-rtamorato[20]>0.01
               Error("NO ESTA CUBIERTO EL ANTICIPO DE HONORARIOS","VERIFIQUE!")
               Loop
            endif
         endif
      endif
      if xplanAnt=="A" .and. xplan=="B"
         //estaba en plan a y paso a plan b
         //permitido a cualquiera el cambio
         //verificar que exista el plan en cecor
         if modo=="C"
            planb:= .t.
            Mae_oper->(cmpReturn(mae_cred->CodOp,,1,.f.))
         endif
      else
         if !n_Login()
            Loop
         endif
         if !(Autorizado("EXTRASUP") .or. alltrim(n_WhoAmi())=="MARIANA" .or. alltrim(n_WhoAmi())=="CESAR")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Loop
         endif
         if MODO=="C"
            auditor(n_UserID(),"(C) PASE PLAN "+xplanant+" .. "+xplan,nil,Mae_Cred->CodOp,Mae_Cred->NroCred,NIL)
         else
            auditor(n_UserID(),"(T) PASE PLAN "+xplanant+" .. "+xplan,nil,nil,nil,Tarjetas->titular)
         endif
      endif
      if modo=="C"
         moracred->(nRLock())
         moracred->planact:=xplan
         if xplanant=="C"
            moracred->fecven:= moracred->fecvencec
         endif
         if xplan=="B"
            //indicar el saldo de plan b
            moracred->plan_b:= (moracred->plan_a-rtamorato[3])+redo(rtamorato[3]*1.20)
            moracred->userid_B := n_userid()
         endif
         if xplan=="C"
            moracred->fecvencec:=moracred->fecven
            moracred->fecven:=xvenPC
            moracred->PrimVto:=xPVenc
            moracred->plan_c:= morafinan(moracred->plan_a,rtamorato[5],xcuotas)
            moracred->cuotas:= xcuotas
            moracred->anti:= rtamorato[5]
            moracred->antihono:= rtamorato[19]
            moracred->nctahono:= xctahono
            moracred->mctahono:= moracred->((hono-antihono)/xctahono)

            moracred->userid_C := n_userid()
            //pasar a abogado matilde
            if en_ajc(mae_cred->codop,mae_Cred->nrocred)
               if !rangos(caj_cred->abogado,20,40) 
                  if Caj_cred->Abogado<>5
                     PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,5,myDate())
                     caj_cred->(nrlock())
                     caj_cred->abogado:= 5
                     caj_Cred->(ndbunlock())
                     caj_Cred->(dbCommit())
                  endif
               endif
            endif
            PrnPlanC()
         endif
         moracred->(ndbunlock())
         moracred->(dbcommit())
      else
         moratarj->(nRLock())
         moratarj->planact:=xplan
         if xplanant=="C"
            moratarj->fecven:= moratarj->fecvencec
         endif
         if xplan=="B"
            //indicar el saldo de plan b
            moratarj->plan_b:= (moratarj->plan_a-rtamorato[4])+redo(rtamorato[4]*1.20)
            moratarj->userid_B := n_userid()
         endif
         if xplan=="C"
            moratarj->fecvencec:=moratarj->fecven
            moratarj->fecven:=xvenPC
            moratarj->PrimVto:=xPVenc
            moratarj->plan_c:= morafinan(moratarj->plan_a,rtamorato[6],xcuotas)
            moratarj->cuotas:= xcuotas
            moratarj->anti:= rtamorato[6]
            moratarj->antihono:= rtamorato[20]
            moratarj->nctahono:= xctahono
            moratarj->mctahono:= moratarj->((hono-antihono)/xctahono)
            moratarj->userid_C := n_userid()
            PrnPlanT()
         endif
         moratarj->(ndbunlock())
         moratarj->(dbcommit())
      endif
      exit
   enddo
   SetCursor(ocurs)
   restore Screen From Scr
   setkey(K_F4,ok4)
Return

Procedure PrnPlanC()
   Startprint(,1)
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("     Solicitud Moratoria con quita de interes")
   ?
   ? "     1) Deudor:",mae_cli->(cmpreturn(mae_Cred->codsolic,{|| nombre},1,.f.))
   ?
   ? "     2) Codeudor:",mae_cli->(cmpreturn(mae_Cred->codgara,{|| nombre},1,.f.))
   ?
   ? "     3) Moratoria solicitada por Credito",mae_cred->codop,mae_Cred->nrocred
   ?
   ? "     A) Monto de deuda original $",str(moracred->deuda,10,2)
   ?
   ? "     B) Fecha de acogimiento moratoria",moracred->fecha
   ?
   ? "     C) Monto moratoria:",str(moracred->plan_a,10,2)
   ? "                Entrega:",str(moracred->anti,10,2)
   ? "                  Saldo:",moracred->(str(plan_a-anti,10,2))
   ?
   ? "        Plan elegido Cuotas N§",moracred->cuotas,"Monto: $ ",alltrim(moracred->(str(plan_c/cuotas,10,2)))," 1§ Vto.:",moracred->primvto
   ?
   ? '     Por la presente presto conformidad el plan de refinanciacion de'
   ? '     deuda con quita de intereses, mediante pago en cuotas mensuales'
   ? '     detallado precedentemente. Dejo constancia que la falta de pago'
   ? '     de una cuota, dará por caducado el presente plan y autorizo  al'
   ? '     acreedor a efectuar la deuda total detallada en el apartado "A"'
   ? '     con mas sus intereses y actualizacion desde la fecha de  acogi-'
   ? '     miento al plan (tasa punitorio mensual 9%).'
   ?
   ?
   ?
   ?
   ? '          ---------------- ---------------- ----------------'
   ? '             Firma deudor   Firma codeudor   Firma acreedor '
   eject
   Endprint()
Return

Procedure PrnPlanAbo()
   Startprint(,1)
   ?
   ?
   ? "Abogado N§",caj_cred->abogado
   ?
   ?
   ? nNegrita("     Acuerdo entre las partes.    Cordoba, "+dtoc(moracred->fecha))
   ?
   ? "     1) Deudor:",mae_cli->(cmpreturn(mae_Cred->codsolic,{|| nombre},1,.f.))
   ?
   ? "     2) Codeudor:",mae_cli->(cmpreturn(mae_Cred->codgara,{|| nombre},1,.f.))
   ?
   ? "     3) Credito",mae_cred->codop,mae_Cred->nrocred
   ?
   if moracred->nctahono>0
      ? "     Monto..:",str(moracred->plan_a,10,2)        ,"          Honorarios:",str(moracred->hono,10,2)
      ? "     Entrega:",str(moracred->anti,10,2)          ,"             Entrega:",str(moracred->antihono,10,2)
      ? "     Saldo..:",moracred->(str(plan_a-anti,10,2)) ,"               Saldo:",str(moracred->hono-moracred->antihono,10,2)
   else
      ? "     Monto..:",str(moracred->plan_a,10,2)
      ? "     Entrega:",str(moracred->anti,10,2)
      ? "     Saldo..:",moracred->(str(plan_a-anti,10,2))
   endif
   ?
   ? "     Plan elegido Cuotas N§",moracred->cuotas,"Monto: $ ",alltrim(moracred->(str(plan_c/cuotas,10,2)))," 1§ Vto.:",moracred->primvto
   if moracred->nctahono>0
      ? "       Honorarios Cuotas N§",moracred->nctahono,"Monto: $ ",alltrim(moracred->(str((hono-antihono)/nctahono,10,2)))," 1§ Vto.:",moracred->primvto
   endif
   ?
   ? '     Por la presente presto conformidad el plan de refinanciacion de'
   ? '     deuda mediante pago en cuotas mensuales iguales y  consecutivas'
   ? '     detallado precedentemente. Dejo constancia que la falta de pago'
   ? '     de una cuota, dará por caducado el presente plan y autorizo  al'
   ? '     acreedor a ejectuar la deuda total mas los intereses y actuali-'
   ? '     zaciones correspondientes. Tasa punitorio mensual 9%.'
   if moracred->nctahono>0
      ? '     Presto conformidad a los honorarios pactados con el letrado in-'
      ? '     terviniente, dejando constancia que la falta de pago del  saldo'
      ? '     de honorarios autorizo a su ejecucion mediante via de apremio.'
   endif
   ?
   ?
   ?
   ?
   ? '                            ---------------- ----------------'
   ? '                               Firma deudor   Firma codeudor '
   eject
   Endprint()
Return

Procedure PrnPlanT()
   Startprint(,1)
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                      Cordoba, "+strfec)
   ?
   ? nNegrita("     Solicitud Moratoria con quita de interes")
   ?
   ? "     1) Deudor:",mae_cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
   ?
   ? "     2) Codeudor:",mae_cli->(cmpreturn(tarjetas->garante,{|| nombre},1,.f.))
   ?
   ? "     3) Moratoria solicitada por Credito",tarjetas->ntarj
   ?
   ? "     A) Monto de deuda original $",str(moratarj->saldocc,12,2) //poner la deuda total //str(moratarj->deuda,10,2)
   ?
   ? "     B) Fecha de acogimiento moratoria",dtoc(mydate()) //cambiado el 30/07/2013//moratarj->fecha
   ?
   ? "     C) Monto moratoria:",str(moratarj->plan_a,10,2)
   ? "                Entrega:",str(moratarj->anti,10,2)
   ? "                  Saldo:",moratarj->(str(plan_a-anti,10,2))
   ?
   ? "        Plan elegido Cuotas N§",moratarj->cuotas,"Monto: $ ",moratarj->(alltrim(str(plan_c/cuotas,10,2)))," 1§ Vto.:",moratarj->primvto
   ?
   ? '     Por la presente presto conformidad el plan de refinanciacion de'
   ? '     deuda con quita de intereses, mediante pago en cuotas mensuales'
   ? '     detallado precedentemente. Dejo constancia que la falta de pago'
   ? '     de una cuota, dará por caducado el presente plan y autorizo  al'
   ? '     acreedor a efectuar la deuda total detallada en el apartado "A"'
   ? '     con mas sus intereses y actualizacion desde la fecha de  acogi-'
   ? '     miento al plan (tasa punitorio mensual 9%).'
   ?
   ?
   ?
   ?
   ? '          ---------------- ---------------- ----------------'
   ? '             Firma deudor   Firma codeudor   Firma acreedor '
   eject
   Endprint()
Return

Function morafinan(plana,anti,cuo)
   /* cambio el 3/1/01 11:00
local acoef:= {0.06,;
               0.058,;
               0.058,;
               0.058,;
               0.058,;
               0.059,;
               0.059,;
               0.06,;
               0.06,;
               0.06}
               */
   local acoef:= {0.06,;
      0.055,;
      0.055,;
      0.055,;
      0.055,;
      0.052,;
      0.052,;
      0.05,;
      0.05,;
      0.05}
   acoef:= {}
   mcoef->(dbgotop())
   while mcoef->(!eof())
      aAdd(acoef,mcoef->coef)
      mcoef->(dbskip())
   enddo	
   if plana>=300
      return round(((plana-anti)*(1+(acoef[cuo]*cuo))),2)
   else
      return round((plana*(1+(0.055*cuo)))-anti,2) //antes 1.07 total.
   endif
return 0

Function AltaMoratoria(xdni,pideclave) //modulo nuevo para dar de altas moratorias nuevas y/o modificar moratorias vigentes
   local scr:= savescreen()
   local i
   local aCred
   local GetList:= {}

   aCred:= {}
   if pideclave
      if !n_Login()
         Return
      endif
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Return
      endif
   endif
   nRecu(4,4,25,80)
   @ 5,5 Say "Credito        Vencim.   Monto Morat.         Obs."
   mae_cred->(ordSetFocus(1))
   if mae_Cred->(cmpReturn(xDni,,1,.f.))
   While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
   if En_AJC(mae_cred->codop,mae_cred->nrocred) .and. empty(caj_cred->cancela) .and. (str(caj_cred->abogado,1)$"045" .or. !empty(caj_cred->fec3) .or. caj_cred->abogado==11)
   xplanc:= .f.
   xFecc:= mydate()
   xMontoCRAnt:= 0
   modi_borra:= .f.
   cod:= mae_Cred->codop
   cre:= mae_Cred->nrocred
   moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
   if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate()
      if moracred->plan_c==0
         //ya tiene moratoria... posibilidad de modificar... o borrar
         modi_borra:= .t.
         xFecc:= moracred->fecven
         xMontoCRAnt:= moracred->montocr
      else
         //con plan c... no se toca
         xplanc:= .t.
      endif
   endif
   if !xplanc
      xMontoCR:= 0
      For xcta:= mae_Cred->(cuotas-cuotadeu+1) to mae_Cred->cuotas
      xPagosCta:= 0
      cta_cte->(dbSetOrder(1))
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+str(xcta,2),.f.))
      while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. cuota==xcta)
         if cta_cte->codint==2
            xPagosCta+= cta_cte->(haber-debe)
         endif
         cta_cte->(dbSkip())
      enddo
      if mae_Cred->impcuota>xPagosCta
         xMontoCR+= mae_cred->impcuota-xPagosCta
         if VencimCuot(xcta) < myDate()
            //es una cuota vencida
            //sumarle el 10%
            xMontoCr+= (mae_cred->impcuota-xPagosCta)*0.10
         endif
      endif
      endfor
      var:= "xmontocr"+alltrim(str(len(aCred)+1))
      &var:= xmontocr
      var2:= "xFecc"+alltrim(str(len(aCred)+1))
      &var2:= xFecc

      aAdd(aCred,{mae_cred->(recno()),xfecc,xMontoCr,xMontoCRAnt,modi_borra})

      @ 5+len(aCred),5 Say mae_cred->(codop+str(nrocred)) get &var2 valid !empty(&var2)
      @ 5+len(aCred),30 Say "$" Get &var Picture "999999999.99" valid &var>=0
      if xMontoCRAnt<>0
         @ 5+len(aCred),55 Say "Morat.Vigente: "+str(xMontoCRAnt)
      endif
   endif
   endif
   mae_Cred->(dbSkip())
   EndDo
   if len(aCred)>0
   Read
   if lastkey()==13 .and. confirm("Confirma datos",{"Si","No"})==1
      aMC:= {}
      aGarMC:= {}
      for i:= 1 to len(aCred)
      mae_cred->(dbgoto(aCred[i,1]))
      cod:= mae_Cred->codop
      cre:= mae_Cred->nrocred
      titu:= mae_cred->codSolic
      garcred:= mae_cred->codGara

      var:= "xmontocr"+alltrim(str(i))
      var2:= "xFecc"+alltrim(str(i))

      if &var==0 //xmontocr
         //puede ser no hago nada o borrar...
         if aCred[i,5]
            //borrar
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
            if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate()
               moracred->(nrlock())
               moracred->(dbdelete())
               moracred->(dbunlock())
               moracred->(dbcommit())
            else
               Error("Error borrando moratoria",cod+str(cre,10))
            endif
         else
            //no hago nada
         endif
      else
         //puede ser moratoria nueva o modificar
         if aCred[i,5]
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
            if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate()
               moracred->(nrlock())
               moracred->montocr:= &var
               moracred->plan_a:= &var
               moracred->fecven:= &var2
               moracred->planact:= "A"
               moracred->userid_a:= n_userid()
               moracred->(dbunlock())
               moracred->(dbcommit())
            else
               Error("Error modificando moratoria",cod+str(cre,10))
            endif
         else
            //alta
            moracred->(ndbappend())
            moracred->codop := cod
            moracred->nrocred:= cre
            moracred->fecha:= mydate()
            moracred->planact:= "A"
            moracred->userid_a:= n_userid()
            moracred->montocr:= &var
            moracred->plan_a:= &var
            moracred->fecven:= &var2

            saldocr:= Cal_Cred(cod,cre)
            saldocr:= saldocr[1]
            moracred->DEUDA := saldocr

            moracred->(dbunlock())
            moracred->(dbcommit())

            aAdd(aMC,{cod,cre,titu,garcred,saldocr,moracred->fecven,moracred->montocr})
            if garcred>0
               if aScan(aGarMC,garcred)==0
                  aAdd(aGarMC,garcred)
               endif
            endif
            /*
						cCM_CT(cod,cre,titu,0,0,"C",saldocr,0,moracred->fecven,ctod(''))
						if garcred>0
							cCM_CT(cod,cre,titu,garcred,0,"C",saldocr,0,moracred->fecven,ctod(''))
						endif
						*/
         endif
      endif
      endfor
      if len(aMC)>0
         //imprimir carta varios credito
         cCM_CT(,,titu,0,0,"C",0,0,aMC[1,6],ctod(''),aMC)
         for g:= 1 to len(aGarMC)
         cCM_CT(,,titu,aGarMC[g],0,"C",0,0,aMC[1,6],ctod(''),aMC)
         endfor
      endif
      endif
   endif
   endif
   restore screen from scr
return



//***********************************************
Function MoraNueva(tarjCred,pideclave,auxdni) //auxdni 20/09/2018 para que se busquen los creditos de este dni
   local scr:= saveScreen(),;
      xmodoc:= xModot:= 0,xFect:= xFecc:= myDate(),;
      xmontoCR:= xmontoTAR:= 0,;
      xHonoCR:= xHonoTAR:= 0,;
      cod,cre,titu,;
      xxop,;
      GetList:= {} //no borrar esta linea
   local tarj:= .f.,cred:= .f.,borrat:= borrac:= .f.,cmv:= .f., tmv:= .f.
   Local xPagosCta
   Local xcta
   Local xrn
   Local xor
   Local ddmes
   Local ddano
   Local dCierreAnt
   Local xfup
   Local xStr1:= xStr2:= ""
   Local ca:= select()
   ttDatos:= {}
   if auxdni<>nil
      AltaMoratoria(auxdni,pideclave)
      return
   endif
   if pideclave
      if !n_Login()
         Return
      endif
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Return
      endif
   endif
   cred2:= tarj2:= .f.
   ifnil(@tarjCred,"A")
   cod:= "   "
   cre:= 0
   if auxdni<>nil .and. tarjcred$"AC"
      //buscar los creditos de este dni y elegir uno
      //si no elijo ninguno tarjcred no deberia ser A de ambos... deberia ser T de tarjeta
      //posicionar mae_cred ...
      vercredito(auxdni,@cre,@cod)
      if empty(cre)
         if tarjcred=="A"
            tarjcred:= "T"
         else
            if tarjcred=="C"
               Error("Seleccione algun credito","Vuelva a intentarlo")
               return
            endif
         endif
      else
         mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
      endif
   endif
   titu:= 0
   garcred:= 0
   gartarj:= 0
   do Case
      Case tarjcred="A"
         cod:= mae_Cred->codop
         cre:= mae_Cred->nrocred
         titu:= mae_cred->codSolic
         garcred:= mae_cred->codGara
         cred2:= En_AJC(cod,cre) .and. empty(caj_cred->cancela) .and. (str(caj_cred->abogado,1)$"045" .or. !empty(caj_cred->fec3) .or. caj_cred->abogado==11)
         tarj2:= tarjetas->(cmpReturn(titu,,2,.f.)) .and. en_ajt(titu) .and. empty(caj_tarj->cancela) .and. (str(caj_tarj->abogado,1)$"045" .or. !empty(caj_tarj->fec3) .or. caj_tarj->abogado==11)
         gartarj:= tarjetas->garante
         if cred2
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()-5),,1,.t.))
            if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven<myDate()
               cmv:= .t.
            endif
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
            if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate()
               cmv:= .f.
               cred:= .t.
            endif
         endif
         if tarj2
            moratarj->(cmpReturn(str(titu,8)+dtos(myDate()-5),,1,.t.))
            if moratarj->titular==titu .and. moratarj->fecven<myDate()
               tmv:= .t.
            endif
            moratarj->(cmpReturn(str(titu,8)+dtos(myDate()),,1,.t.))
            if moratarj->titular==titu .and. moratarj->fecven>=myDate()
               tmv:= .f.
               tarj:= .t.
            endif
         endif
      Case TarjCred$"T"
         titu:= tarjetas->titular
         tarj2:= tarjetas->(cmpReturn(titu,,2,.f.)) .and. en_ajt(titu) .and. empty(caj_tarj->cancela) .and. (str(caj_tarj->abogado,1)$"0456" .or. caj_tarj->abogado==11)
         gartarj:= tarjetas->garante
         if tarj2
            moratarj->(cmpReturn(str(titu,8)+dtos(myDate()-5),,1,.t.))
            if moratarj->titular==titu .and. moratarj->fecven<myDate()
               tmv:= .t.
            endif
            moratarj->(cmpReturn(str(titu,8)+dtos(myDate()),,1,.t.))
            if moratarj->titular==titu .and. moratarj->fecven>=myDate()
               tmv:= .f.
               tarj:= .t.
            endif
         endif
         cred:= .f.
         cred2:= .f.
      Case TarjCred$"C"
         tarj2:= .f.
         cod:= mae_Cred->codop
         cre:= mae_Cred->nrocred
         titu:= mae_cred->codSolic
         garcred:= mae_cred->codGara
         tarjetas->(cmpReturn(titu,,2,.f.))
         gartarj:= tarjetas->garante
         cred2:= En_AJC(cod,cre) .and. empty(caj_cred->cancela) .and. (str(caj_cred->abogado,1)$"045" .or. caj_cred->abogado==11)
         if cred2
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()-5),,1,.t.))
            if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven<myDate()
               cmv:= .t.
            endif
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
            if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate()
               cred:= .t.
               cmv:= .f.
            endif
         endif
   endCase
   if pideclave
      //control
      if !empty(cod)
         //verificar si el credito esta en extrajudicial o en que esta
         xstr1:= ""
         if En_AJC(cod,cre)
            if str(caj_cred->abogado,1)$"045" .or. caj_cred->abogado==11
               xstr1:= "CRED. EN EXTRAJUD. "
            else
               xstr1:= "CRED. EN ABOGADO "
            endif
            if !empty(caj_cred->cancela)
               xstr1+= "CANCELADO "
            endif
         else
            xstr1:= "CRED. EN CART.ACT. "
         endif
         //buscar ultimo pago
         cta_cte->(dbSetOrder(1))
         cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred+1,10)),.t.))
         cta_cte->(dbSkip(-1))
         while cta_cte->(!Bof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
            if cta_cte->codint==2
               xstr1+= "ULT.PAGO: "+dtoc(cta_cte->fecalt)
               exit
            endif
            cta_cte->(dbSkip(-1))
         enddo
      endif
      xstr2:= ""
      if tarjetas->(cmpReturn(titu,,2,.f.))
         if en_ajt(titu)
            if str(caj_tarj->abogado,1)$"0456" .or. caj_tarj->abogado==11
               xstr2:= "TARJ. EN EXTRAJUD. "
            else
               xstr2:= "TARJ. EN ABOGADO. "
            endif
            if !empty(caj_tarj->cancela)
               xstr2+= "CANCELADA "
            endif
         else
            xstr2:= "TARJ. EN CART.ACT. "
         endif
         //buscar ultimo pago
         xfup:= ctod('')
         cta_tarj->(dbSetOrder(1))
         cta_tarj->(dbSeek(str(titu+1,8),.t.))
         cta_tarj->(dbSkip(-1))
         while cta_tarj->(!Bof() .and. titular==titu)
            if cta_tarj->codint==2 .or. cta_Tarj->codint==10
               xfup:= cta_Tarj->fecmov
               exit
            endif
            cta_tarj->(dbSkip(-1))
         enddo
         aj_tarj->(dbSetOrder(1))
         aj_tarj->(dbSeek(str(titu+1,8),.t.))
         aj_tarj->(dbSkip(-1))
         while aj_tarj->(!Bof() .and. titular==titu)
            if aj_tarj->codint==2
               if aj_tarj->fecmov>xfup
                  xfup:= aj_Tarj->fecmov
               endif
               exit
            endif
            aj_tarj->(dbSkip(-1))
         enddo
         if !empty(xfup)
            xstr2+= "ULT.PAGO: "+dtoc(xfup)
         endif
      else
         xstr2:= "CLIENTE SIN TARJETA"
      endif
      //fin de control
   endif
   if pideclave
      mens:= ""
      if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.,.t.))
         mens:= " CREDITO "
      endif
      if moratarj->(cmpReturn(str(titu,8),,1,.f.,.t.))
         mens+= " TARJETA "
      endif
      if !empty(mens)
         Error(mens,"con moratoria anterior")
         if Confirm("Ver Datos de Moratoria Anterior",{"Si","No"})==1
            if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.))
               StartPrn(,1)
               ? cod,cre
               ? "---------------------------------------------------------------------------"
               ? " Emision Vencim.     Deuda     Plan A     Plan B     Plan C   Venc C   Plan"
               ? "---------------------------------------------------------------------------"
               While moracred->(!Eof() .and. (codop+str(nrocred)==cod+Str(cre,10)))
                  ? moracred->fecha,moracred->FecVen,moracred->montocr,moracred->plan_a
                  if moracred->planact<>"A"
                     ??  "",moracred->plan_b,moracred->plan_c,moracred->fecvencec,moracred->planact
                  else
                     ??  "",space(10),space(10),space(8),moracred->planact
                  endif
                  moracred->(dbSkip())
               EndDo
               Eject()
               EndPrn()
            endif
            if moratarj->(cmpReturn(str(titu,8),,1,.f.))
               StartPrn(,1)
               ? titu
               ? "---------------------------------------------------------------------------"
               ? " Emision Vencim.     Deuda     Plan A     Plan B     Plan C   Venc C   Plan"
               ? "---------------------------------------------------------------------------"
               While moratarj->(!Eof() .and. titular==titu)
                  ? moratarj->fecha,moratarj->FecVen,moratarj->montotar,moratarj->plan_a
                  if moratarj->planact<>"A"
                     ?? "",moratarj->plan_b,moratarj->plan_c,moratarj->fecvencec,moratarj->planact
                  else
                     ??  "",space(10),space(10),space(8),moratarj->planact
                  endif
                  moratarj->(dbSkip())
               EndDo
               Eject()
               EndPrn()
            endif
         EndIf
      endif
   endif
   if cred2
      if cmv
         moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()-5),,1,.t.))
         if moracred->(codop+str(nroCred)==cod+Str(cre,10))
            Error("Credito esta con moratoria","vencida el "+dtoc(moracred->fecven))
            xxop:= Confirm("",{"Actualiza","Dejar vencida"})
            if xxop==1
               moracred->(nrlock())
               moracred->fecven := moracred->fecven + 5
               moracred->MontoCR:= moracred->MontoCR*1.01
               moracred->PLAN_A := moracred->MontoCR
               moracred->(dbunlock())
               moracred->(dbCommit())
            endif
            Restore Screen From Scr
            Select (ca)
            Return
         endif
      else
         moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
         if moracred->(codop+str(nroCred)==cod+Str(cre,10))
            Error("Credito ya esta con moratoria")
            if Autorizado("EXTRASUP")
               xModoc:= Confirm("",{"Modifica","Borra"})
               if xModoc==0
                  Restore Screen From Scr
                  Select (ca)
                  Return
               endif
            else
               Restore Screen From Scr
               Select (ca)
               Return
            endif
         endif
      endif
   endif
   if tarj2
      if tmv
         moratarj->(cmpReturn(str(titu,8)+dtos(myDate()-5),,1,.t.))
         if moratarj->(titular==titu)
            Error("Tarjeta esta con moratoria","vencida el "+dtoc(moratarj->fecven))
            xxop:= Confirm("",{"Actualiza","Dejar vencida"})
            if xxop==1
               moratarj->(nrlock())
               moratarj->fecven := moratarj->fecven + 5
               moratarj->MontoTAR:= moratarj->MontoTAR*1.01
               moratarj->PLAN_A := moratarj->MontoTAR
               moratarj->(dbunlock())
               moratarj->(dbCommit())
            endif
            Restore Screen From Scr
            Select (ca)
            Return
         endif
      else
         moratarj->(cmpReturn(str(titu,8)+dtos(myDate()),,1,.t.))
         if moratarj->(titular==titu)
            Error("Tarjeta ya esta con moratoria")
            if Autorizado("EXTRASUP")
               xModot:= Confirm("",{"Modifica","Borra"})
               if xModot==0
                  Restore Screen From Scr
                  Select (ca)
                  Return
               endif
            else
               Restore Screen From Scr
               Select (ca)
               Return
            endif
         endif
      endif
   endif
   if !Autorizado("EXTRASUP")
      Restore Screen From Scr
      Select (ca)
      Return
   endif
   if xModoc==1 .or. xModoc==2
   xFecc:= moracred->fecven
   xMontoCR:= moracred->MontoCR
   else
   mae_cred->(cmpReturn(cod+Str(cre,10),,3,.f.))
   xMontoCR:= 0
   For xcta:= mae_Cred->(cuotas-cuotadeu+1) to mae_Cred->cuotas
   xPagosCta:= 0
   cta_cte->(dbSetOrder(1))
   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+str(xcta,2),.f.))
   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. cuota==xcta)
      if cta_cte->codint==2
         xPagosCta+= cta_cte->(haber-debe)
      endif
      cta_cte->(dbSkip())
   enddo
   if mae_Cred->impcuota>xPagosCta
      xMontoCR+= mae_cred->impcuota-xPagosCta
      if VencimCuot(xcta) < myDate()
         //es una cuota vencida
         //sumarle el 10%
         xMontoCr+= (mae_cred->impcuota-xPagosCta)*0.10
      endif
   endif
   endfor
   xFecc:= ctod(moracred->(cmpreturn(dtos(myDate()),{|| dtoc(fecven)},3,.f.,.t.)))
   if empty(xFecc)
      xFecc:= ctod(moratarj->(cmpreturn(dtos(myDate()),{|| dtoc(fecven)},3,.f.,.t.)))
   endif
   endif
   if xModot==1 .or. xModot==2
      xFect:= moratarj->fecven
      xMontoTAR:= moratarj->MontoTAR
   else
      //saldo de resumen mas cuotas a vencer - pagos
      xrn:= liquida->(recno())
      xor:= liquida->(indexord())
      liquida->(dbSetOrder(2))
      liquida->(dbSeek(str(titu+1,8),.t.))
      liquida->(dbSkip(-1))
      if liquida->titular==titu
         dCierreAnt:= liquida->feccierre
         xMontoTar:= liquida->(sald_Act+dsald_act)
         ddano:= liquida->ano
         ddmes:= liquida->mes+1
         if ddmes==13
            ddmes:= 1
            ddano:= liquida->ano+1
         endif
         xMontoTar+= fcomprastar(titu,ddmes,ddano)
         liquida->(dbSetOrder(xor))
         liquida->(dbGoTo(xrn))
         xrn:= cta_tarj->(recno())
         xor:= cta_tarj->(indexord())
         Cta_Tarj->(ordSetFocus(1))
         Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
         While Cta_Tarj->(!Eof() .and. Titular==Titu)
            if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
               xMontoTar-= Cta_tarj->(Haber-Debe)
            endif
            Cta_Tarj->(dbSkip())
         EndDo
         cta_Tarj->(dbSetOrder(xor))
         cta_Tarj->(dbGoTo(xrn))
         if xMontoTar<0
            xMontoTar:= 0
         endif
      endif
      xFect:= ctod(moratarj->(cmpreturn(dtos(myDate()),{|| dtoc(fecven)},3,.f.,.t.)))
      if empty(xFect)
         xFect:= ctod(moracred->(cmpreturn(dtos(myDate()),{|| dtoc(fecven)},3,.f.,.t.)))
      endif
   endif
   nRecu(06,10,23,70)
   if pideclave
      @ 20,11 Say xstr1
      @ 21,11 Say xstr2
   endif
   if cred2
      @ 07,11 Say "Venc. Credito:" color nGetColor(6) Get xFecc valid xFecc>=myDate()
      @ 08,11 Say "Monto Credito:" color nGetColor(6) Get xMontoCR  Picture "9999999.99" Valid xMontoCR>=0
      if xModoc<2
         Read
         if lastkey()!=K_ENTER
            cred:= .f.
            xMontoCr:= 0
         endif
      else
         Clear Gets
         if confirm("Borra",{"Si","No"})!=1
            Restore Screen From Scr
            Select (ca)
            Return
         endif
         borrac:= .t.
      endif
   endif
   if tarj2
      @ 09,11 Say "Venc. Tarjeta:" color nGetColor(6) Get xFect valid xFect>=myDate()
      @ 10,11 Say "Monto Tarjeta:" color nGetColor(6) Get xMontoTAR Picture "9999999.99" Valid xMontoTAR>=0
      if xModot<2
         Read
         if lastkey()!=K_ENTER
            tarj:= .f.
            xMontoTar:= 0
         endif
      else
         Clear Gets
         if confirm("Borra",{"Si","No"})!=1
            Restore Screen From Scr
            Select (ca)
            Return
         endif
         borrat:= .t.
      endif
   endif
   if cred2 .and. xmontocr>0
      if xModoc==0
         if xmontocr>0
            moracred->(ndbAppend())
            moracred->userid_A := n_userid()
         endif
      else
         moracred->(nrLock())
      endif
      if xModoc!=2
         replace moracred->codop    with cod
         replace moracred->nrocred  with cre
         if xmodoc==0
            replace moracred->fecha    with myDate()
         endif
         planb:= .t.
         mae_oper->(cmpreturn(cod,,1,.f.))
         if mae_oper->moneda==2
            planb:= .f.
         endif
         if mae_oper->moneda==3
            planb:= .f.
         endif
         if cod$"^J  ^L  ^L2 ^"
            planb:= .f.
         endif
         saldocr:= Cal_Cred(cod,cre)
         saldocr:= saldocr[1] //+saldocr[2]
         replace moracred->fecven   with xFecc
         replace moracred->montoCR  with xMontoCR
         replace moracred->PLAN_A   with xMontoCR
         replace moracred->DEUDA    with saldocr
         replace moracred->PLANACT  with "A"
      endif
      moracred->(ndbunlock())
      moracred->(dbCommit())
   endif
   if borrac
      moracred->(nrlock())
      moracred->(dbDelete())
      moracred->(ndbunlock())
      moracred->(dbcommit())
   endif
   if tarj2 .and. xmontotar>0
      if xModot==0
         if xmontotar>0
            moratarj->(ndbAppend())
            moratarj->userid_A := n_userid()
         endif
      else
         moratarj->(nrLock())
      endif
      if xModot!=2
         replace moratarj->titular  with titu
         if xmodot==0
            replace moratarj->fecha    with myDate()
         endif
         if caj_tarj->abogado==11
            saldotr:= Saldo_AJT(titu,tarjetas->ntarj,@ttDatos)
         endif
         xinteres:= 0
         xintcob:= 0
         dtarje:= 0
         xdinteres:= 0
         xdintcob:= 0
         xnroliq:= ""
         wtarje:= .f.
         xcartas:= 0
         xSalGast:= 0
         if caj_tarj->abogado<>11
            saldotr:= saldo_tarj(titu,@xInteres,@xIntCob,@xNroLiq,@wtarje,@xCartas,,,,,@xSalGast,.t.,@xDInteres,@xDIntCob,@DTarje)
            saldotr+= dTarje
            xrn:= liquida->(recno())
            xor:= liquida->(indexord())
            liquida->(dbSetOrder(2))
            liquida->(dbSeek(str(titu+1,8),.t.))
            liquida->(dbSkip(-1))
            if liquida->titular==titu
               _ddano:= liquida->ano
               _ddmes:= liquida->mes+1
               if _ddmes==13
                  _ddmes:= 1
                  _ddano:= liquida->ano+1
               endif
               saldotr+= fcomprastar(titu,_ddmes,_ddano)
            endif
            liquida->(dbgoto(xrn))
            liquida->(dbsetorder(xor))
         endif
         ttDatos:= {}
         replace moratarj->fecven   with xFect
         replace moratarj->montoTAR with xMontoTAR
         replace moratarj->PLAN_A   with xMontoTAR
         replace moratarj->DEUDA    with saldotr
         replace moratarj->PLANACT  with "A"
      endif
      moratarj->(ndbunlock())
      moratarj->(dbCommit())
      en_ajt(titu)
      ndbunlockall()
      dbCommitAll()
   endif
   if borrat
      moratarj->(nrlock())
      moratarj->(dbDelete())
      moratarj->(ndbunlock())
      moratarj->(dbcommit())
   endif
   saldocr:= 0
   saldotr:= 0
   if cred2
      saldocr:= moracred->deuda
   endif
   if tarj2
      saldotr:= moratarj->deuda
   endif
   do case
      case (xModot<2 .and. tarj2 .and. xmontotar>0) .and. (xModoc<2 .and. cred2 .and. xmontocr>0)
         cCM_CT(cod,cre,titu,0,0,"A",saldocr,saldotr,xfecc,xfect)
         do case
            case garcred==gartarj .and. garcred>0
               cCM_CT(cod,cre,titu,garcred,gartarj,"A",saldocr,saldotr,xfecc,xfect)
            case garcred>0
               cCM_CT(cod,cre,titu,garcred,0,"A",saldocr,saldotr,xfecc,xfect)
            case gartarj>0
               cCM_CT(cod,cre,titu,0,gartarj,"A",saldocr,saldotr,xfecc,xfect)
         endcase
      case (xModot<2 .and. tarj2 .and. xmontotar>0)
         cCM_CT("",0,titu,0,0,"T",saldocr,saldotr,ctod(''),xfect)
         if gartarj>0
            cCM_CT("",0,titu,0,gartarj,"T",saldocr,saldotr,ctod(''),xfect)
         endif
      case (xModoc<2 .and. cred2 .and. xmontocr>0)
         cCM_CT(cod,cre,titu,0,0,"C",saldocr,saldotr,xfecc,ctod(''))
         if garcred>0
            cCM_CT(cod,cre,titu,garcred,0,"C",saldocr,saldotr,xfecc,ctod(''))
         endif
         otherwise
         Error("Error en moratoria.","Moratoria no registrada.","Ver situacion del cliente")
   endcase
   Restore Screen From Scr
   Select (ca)
Return nil

Function Redo(x)
   local t:= val(right(str(x*100,10),3))
   local r:= val(left(str(x*100,10),7))
   do case
      case rangos(t,0,250)
         t:= r*10
      case rangos(t,251,750)
         t:= (r*10)+5
      case rangos(t,751,999)
         t:= (r*10)+10
   endcase
Return Int(t)

//***********************************************
Function PlanMoraTr(_importe)
   local scr:= saveScreen(),;
      xmodoc:= 0,xFecc:= myDate()+5,;
      xmontoCR:= 0,;
      xHonoCR:= 0,;
      cod,cre,titu,;
      xxop,;
      GetList:= {} //no borrar esta linea
   local cred:= .f.,borrac:= .f.
   Local xPagosCta
   Local xcta
   Local xrn
   Local xor
   Local xPrimCuota
   Local xMeses
   Local xVto
   Local auxvto
   Local ca:= select()
   local solocarga:= .t.
   ttDatos:= {}
   if !n_Login()
      Return
   endif
   if Autorizado("EXTRASUP")
      solocarga:= .f.
   endif
   emiteanti:= .f.
   titu:= tarjetas->titular
   if !(En_AJT(tarjetas->titular) .and. empty(caj_tarj->cancela) .and. (str(caj_tarj->abogado,1)$"0456" .or. caj_tarj->abogado==11))
      Restore Screen From Scr
      Select (ca)
      Return
   endif
   moratarj->(cmpReturn(Str(tarjetas->titular)+dtos(myDate()),,1,.t.))
   if moratarj->titular==tarjetas->titular .and. moracred->fecven>=myDate()
      Error("Tarjeta ya esta con moratoria")
      if solocarga
         Restore Screen From Scr
         Select (ca)
         Return
      endif
      xModoc:= Confirm("Borra?",{"Si","No"})
      if xModoc<>1
         Restore Screen From Scr
         Select (ca)
         Return
      endif
      borrac:= .t.
   else
      EJTPlanMora(_importe)
      Restore Screen From Scr
      Select (ca)
      Return nil
   endif
   if borrac
      moratarj->(nrlock())
      moratarj->(dbDelete())
      moratarj->(ndbunlock())
      moratarj->(dbcommit())
   endif
   Restore Screen From Scr
   Select (ca)
Return nil

Function EJTPlanMora(_importe)
   Local i
   local xMontoCR:= 0
   local xHonoCR:= 0
   local xPrimCuota:= 0
   local xMeses:= 0
   local xVto
   local auxvto
   local xplan:= {}
   local tAporte:= 0
   local tColegio:= 0
   local tTasa:= 0
   local nAntiCred:= 0
   local nAntiHono:= 0
   local xsaldo:= 0
   local ultcta:= 0
   local pci:= 0
   local xgastos:= 0
   local auxscr:= saveScreen()
   local xtotpagos:= 0
   xtotpagos:= 0
   xMontoCR:= 0
   xHonoCR:= 0
   xPrimCuota:= 0
   xMeses:= 0
   ultcta:= 0
   cta_tarj->(dbSetOrder(1))
   cta_tarj->(dbSeek(str(tarjetas->titular),.f.))
   while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
      if cta_tarj->fecmov==myDate()
         if cta_tarj->codint==2 .or. cta_tarj->codint==10
            xtotpagos+= cta_tarj->(haber-debe)
         endif
      endif
      cta_tarj->(dbSkip())
   enddo
   xMontoTR:= _importe
   xtotpagos:= round(xtotpagos,2)
   if xtotpagos>0
      nAntiCred:= Round(xMontoTR/3,2)
      nAntiCred+= round(xMontoTR-(nAntiCred*3),2)
      if xtotpagos<nantiCred
         Error("Falta para cubrir el anticipo","Importe que falta:"+str(nAntiCred-xtotpagos,10,2),"Primero emita el recibo")
         return
      endif
      planok:= .f.
      EJTRegPlan(xMontoTR,,nAntiCred,xtotpagos)
      if planok
         PrnPlanEJ()
      endif
      return
   endif
   StartPrn(.T.,1)
   ? Empresa
   ? "Fecha de emision:",myDate(),time()
   ? "----------------------------------------------------------"
   ? "Cliente:",tarjetas->titular,mae_cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
   ? "Tarjetas Facil Card:",tarjetas->ntarj
   ?
   ? "----------------------------------------------------------"
   ? "Presione <ALT P> para cargar plan de pago"
   ? "----------------------------------------------------------"
   ? "Monto Base:",Str(xMontoTR,10,2)
   ? "Opcion 1:"
   nAntiCred:= Round(xMontoTR/3,2)
   nAntiCred+= round(xMontoTR-(nAntiCred*3),2)
   ? "Entrega..:",Str(nAntiCred,10,2)
   ? "+ 2 Pagos:",Str(Round(xMontoTR/3,2),10,2)
   ? "Opcion 2:"
   ? "-----------------------------------"
   ? "Ct. Cuota      Total"
   ? "-----------------------------------"
   For i:= 1 to 6
   xplanc:= xMontoTR*(1+(0.04*i))
   ? str(i,2),str(xplanc/i,10,2),str(xplanc,10,2)
   aAdd(xPlan,Str(i,1)+" Cuotas de "+alltrim(str(xplanc/i,10,2)))
   endFor
   planok:= .f.
   Eject
   okap:= SetKey(K_ALT_P,{|| EJTRegPlan(xMontoTR,xPlan,nAntiCred)})
   EndPrn()
   setkey(K_ALT_P,okap)
   if planok
      PrnPlanEJ()
   endif
   restore Screen From AuxScr
Return

Procedure EJTRegPlan(xMontoTR,xPlan,nAntiCred,auxpagos)
   local scr:= SaveScreen()
   local xcuotas:= 0
   local xopcion:= 0
   local getlist:= {}
   local apagos:= {}
   local xpos
   local totpagos:= 0
   planok:= .f.
   if auxpagos==nil
      xOpcion:= Confirm("Elija Opcion:",{"Opcion 1","Opcion 2"},5,5,"M")
      if xOpcion==0
         return
      endif
   else
      xopcion:= 1
   endif
   if xOpcion==1
      //controlar que tenga el pago del anticipo
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(tarjetas->titular),.f.))
      while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
         if cta_tarj->fecmov==myDate()
            if cta_tarj->codint==2 .or. cta_tarj->codint==10
               totpagos+= cta_cte->(haber-debe)
               xpos:= aScan(aPagos,{|x| x[1]==cta_cte->recibo})
               if xpos==0
                  aAdd(aPagos,{cta_cte->recibo,cta_cte->(haber-debe)})
               else
                  aPagos[xpos,2]+= cta_cte->(haber-debe)
               endif
            endif
         endif
         cta_tarj->(dbSkip())
      enddo
      if Round(totpagos,2)<Round(nAntiCred,2)
         Error("Falta para cubrir el anticipo","Importe que falta:"+str(nAntiCred-totpagos,10,2),"Primero emita el recibo")
         return
      endif
   endif
   if xOpcion==2
      xCuotas:= Confirm("Elija Cuotas:",xPlan,5,5,"M")
      if xCuotas==0
         return
      endif
   endif
   if confirm("Confirma datos",{"Si","No"})==1
   dtarje:= 0
   saldotr:= saldo_tarj(tarjetas->titular,,,,,,,,,,,.t.,,,@DTarje)
   saldotr+= dTarje

   _s:= 0
   cta_tarj->(dbsetorder(1))
   cta_tarj->(dbseek(str(tarjetas->titular),.f.))
   while cta_tarj->(!eof() .and. titular==tarjetas->titular)
      _s+= cta_tarj->(debe-haber)
      cta_Tarj->(dbskip())
   enddo
  
   moratarj->(ndbAppend())
   moratarj->userid_A := n_userid()
   replace moratarj->titular  with tarjetas->titular
   replace moratarj->fecha    with myDate()

   replace moratarj->montoCR  with xMontoTR
   replace moratarj->PLAN_A   with xMontoTR
   replace moratarj->DEUDA    with saldotr
   replace moratarj->SALDOCC  with _s
   replace moratarj->PLANACT  with "C"

   xPVenc:= myDate()+30
   xvenpc:= incmonth(xpvenc,xcuotas-1)+20
   moratarj->fecvencec:=xvenPC
   moratarj->fecven:=xvenPC
   moratarj->PrimVto:=xPVenc
   moratarj->plan_a:= xMontoTR
   if xOpcion==1
      moratarj->plan_c:= xMontoTR-totpagos
      moratarj->cuotas:= 2
      moratarj->anti  := totpagos
   else
      moratarj->plan_c:= xMontoTR*(1+(0.04*xcuotas))
      moratarj->cuotas:= xcuotas
      moratarj->anti  := 0
   endif
   moratarj->userid_C := n_userid()
   if xOpcion==1
      //registrar los pagos por anticipo
      for xpos:= 1 to len(aPagos)
      moratpag->(ndbAppend())
      replace moratpag->titular with tarjetas->titular
      replace moratpag->fecPago with myDate()
      replace moratpag->Recibo  with aPagos[xpos,1]
      replace moratpag->Monto   with aPagos[xpos,2]
      replace moratpag->Descu   with 0
      replace moratpag->userid  with n_userid()
      moratpag->(ndbunlock())
      moratpag->(dbcommit())
      endfor
   endif
      moratarj->(ndbunlock())
      moratarj->(dbcommit())
      planok:= .t.
      if auxpagos==nil
         keyboard (chr(27))
      endif
   endif
   Restore Screen From Scr
Return

//***********************************************
Function PlanMoraCr(_importe)
   local scr:= saveScreen(),;
      xmodoc:= 0,xFecc:= myDate()+5,;
      xmontoCR:= 0,;
      xHonoCR:= 0,;
      cod,cre,titu,;
      xxop,;
      GetList:= {} //no borrar esta linea
   local cred:= .f.,borrac:= .f.
   Local xPagosCta
   Local xcta
   Local xrn
   Local xor
   Local xPrimCuota
   Local xMeses
   Local xVto
   Local auxvto
   Local ca:= select()
   local solocarga:= .t.
   ttDatos:= {}
   if !n_Login()
      Return
   endif
   if Autorizado("EXTRASUP")
      solocarga:= .f.
   endif
   emiteanti:= .f.
   cod:= mae_Cred->codop
   cre:= mae_Cred->nrocred
   titu:= mae_cred->codSolic
   garcred:= mae_cred->codGara
   if !(En_AJC(cod,cre) .and. empty(caj_cred->cancela) .and. (str(caj_cred->abogado,1)$"0456" .or. caj_tarj->abogado==11))
      Restore Screen From Scr
      Select (ca)
      Return
   endif
   moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
   if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate()
      Error("Credito ya esta con moratoria")
      if solocarga
         Restore Screen From Scr
         Select (ca)
         Return
      endif
      xModoc:= Confirm("Borra?",{"Si","No"})
      if xModoc<>1
         Restore Screen From Scr
         Select (ca)
         Return
      endif
      borrac:= .t.
   else
      EJPlanMora(_importe)
      Restore Screen From Scr
      Select (ca)
      Return nil
   endif
   if borrac
      moracred->(nrlock())
      moracred->(dbDelete())
      moracred->(ndbunlock())
      moracred->(dbcommit())
   endif
   Restore Screen From Scr
   Select (ca)
Return nil

Function EJPlanMora(_importe)
   Local i
   local xMontoCR:= 0
   local xHonoCR:= 0
   local xPrimCuota:= 0
   local xMeses:= 0
   local xVto
   local auxvto
   local xplan:= {}
   local tAporte:= 0
   local tColegio:= 0
   local tTasa:= 0
   local nAntiCred:= 0
   local nAntiHono:= 0
   local xsaldo:= 0
   local ultcta:= 0
   local pci:= 0
   local xgastos:= 0
   local auxscr:= saveScreen()
   local xtotpagos:= 0
   xtotpagos:= 0
   xMontoCR:= 0
   xHonoCR:= 0
   xPrimCuota:= 0
   xMeses:= 0
   ultcta:= 0
   cta_cte->(dbSetOrder(1))
   cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
   while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      if cta_cte->fecalt<myDate()
         if cta_cte->cuota>ultcta
            ultcta:= cta_cte->cuota
         endif
      else
         if cta_cte->codint==2
            xtotpagos+= cta_cte->(haber-debe)
         endif
         if cta_cte->codint==5
            xgastos+= cta_cte->(debe-haber)
         endif
      endif
      cta_cte->(dbSkip())
   enddo
   if ultcta>0
      pci:= ultcta
      xsaldo:= mae_cred->impcuota
      cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(ultcta,2),.f.))
      while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred .and. cuota==ultcta)
         if cta_cte->fecalt<myDate()
            xsaldo+= cta_cte->(debe-haber)
         endif
         cta_cte->(dbSkip())
      enddo
      if xsaldo<=0.001
         pci++
      endif
   else
      pci:= 1
   endif
   xMontoCR:= _importe //mae_cred->(((cuotas-pci+1)*impcuota)+gastos+xgastos)
   xtotpagos:= round(xtotpagos,2)
   if xtotpagos>0
      nAntiCred:= Round(xMontoCR/3,2)
      nAntiCred+= round(xMontoCR-(nAntiCred*3),2)
      if xtotpagos<nantiCred
         Error("Falta para cubrir el anticipo","Importe que falta:"+str(nAntiCred-xtotpagos,10,2),"Primero emita el recibo")
         return
      endif
      planok:= .f.
      EJRegPlan(xMontoCR,,nAntiCred,xtotpagos)
      if planok
         PrnPlanEJ()
      endif
      return
   endif
   StartPrn(.T.,1)
   ? Empresa
   ? "Fecha de emision:",myDate(),time()
   ? "----------------------------------------------------------"
   ? "Cliente:",mae_cred->codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   ? "Credito:",mae_cred->codop,mae_cred->nrocred
   ?
   ? "----------------------------------------------------------"
   ? "Presione <ALT P> para cargar plan de pago"
   ? "----------------------------------------------------------"
   ? "Monto Base:",Str(xMontoCR,10,2)
   ? "Opcion 1:"
   nAntiCred:= Round(xMontoCR/3,2)
   nAntiCred+= round(xMontoCR-(nAntiCred*3),2)
   ? "Entrega..:",Str(nAntiCred,10,2)
   ? "+ 2 Pagos:",Str(Round(xMontoCR/3,2),10,2)
   ? "Opcion 2:"
   ? "-----------------------------------"
   ? "Ct. Cuota      Total"
   ? "-----------------------------------"
   For i:= 1 to 6
   xplanc:= xMontoCR*(1+(0.04*i))
   ? str(i,2),str(xplanc/i,10,2),str(xplanc,10,2)
   aAdd(xPlan,Str(i,1)+" Cuotas de "+alltrim(str(xplanc/i,10,2)))
   endFor
   planok:= .f.
   Eject
   okap:= SetKey(K_ALT_P,{|| EJRegPlan(xMontoCR,xPlan,nAntiCred)})
   EndPrn()
   setkey(K_ALT_P,okap)
   if planok
      PrnPlanEJ()
   endif
   restore Screen From AuxScr
Return

Procedure EJRegPlan(xMontoCR,xPlan,nAntiCred,auxpagos)
   local scr:= SaveScreen()
   local xcuotas:= 0
   local xopcion:= 0
   local getlist:= {}
   local apagos:= {}
   local xpos
   local totpagos:= 0
   planok:= .f.
   if auxpagos==nil
      xOpcion:= Confirm("Elija Opcion:",{"Opcion 1","Opcion 2"},5,5,"M")
      if xOpcion==0
         return
      endif
   else
      xopcion:= 1
   endif
   if xOpcion==1
      //controlar que tenga el pago del anticipo
      cta_cte->(dbSetOrder(1))
      cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
      while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
         if cta_cte->codint==2 .and. cta_cte->fecalt==myDate()
            totpagos+= cta_cte->(haber-debe)
            xpos:= aScan(aPagos,{|x| x[1]==cta_cte->recibo})
            if xpos==0
               aAdd(aPagos,{cta_cte->recibo,cta_cte->(haber-debe)})
            else
               aPagos[xpos,2]+= cta_cte->(haber-debe)
            endif
         endif
         cta_cte->(dbSkip())
      enddo
      if Round(totpagos,2)<Round(nAntiCred,2)
         Error("Falta para cubrir el anticipo","Importe que falta:"+str(nAntiCred-totpagos,10,2),"Primero emita el recibo")
         return
      endif
   endif
   if xOpcion==2
      xCuotas:= Confirm("Elija Cuotas:",xPlan,5,5,"M")
      if xCuotas==0
         return
      endif
   else
      xCuotas:= 2
   endif
   if confirm("Confirma datos",{"Si","No"})==1
   saldocr:= Cal_Cred(mae_cred->codop,mae_cred->nrocred)
   saldocr:= saldocr[1]

   moracred->(ndbAppend())
   moracred->userid_A := n_userid()
   replace moracred->codop    with mae_cred->codop
   replace moracred->nrocred  with mae_cred->nrocred
   replace moracred->fecha    with myDate()

   replace moracred->montoCR  with xMontoCR
   replace moracred->PLAN_A   with xMontoCR
   replace moracred->DEUDA    with saldocr
   replace moracred->PLANACT  with "C"

   xPVenc:= myDate()+30
   xvenpc:= incmonth(xpvenc,xcuotas-1)+20
   moracred->fecvencec:=xvenPC
   moracred->fecven:=xvenPC
   moracred->PrimVto:=xPVenc
   moracred->plan_a:= xMontoCR
   if xOpcion==1
      moracred->plan_c:= xMontoCR-totpagos
      moracred->cuotas:= 2
      moracred->anti  := totpagos
   else
      moracred->plan_c:= xMontoCR*(1+(0.04*xcuotas))
      moracred->cuotas:= xcuotas
      moracred->anti  := 0
   endif
   moracred->userid_C := n_userid()
   if xOpcion==1
      //registrar los pagos por anticipo
      for xpos:= 1 to len(aPagos)
      moracpag->(ndbAppend())
      replace moracpag->codop   with mae_cred->codop
      replace moracpag->nrocred with mae_cred->nrocred
      replace moracpag->fecPago with myDate()
      replace moracpag->Recibo  with aPagos[xpos,1]
      replace moracpag->Monto   with aPagos[xpos,2]
      replace moracpag->Descu   with 0
      replace moracpag->userid  with n_userid()
      moracpag->(ndbunlock())
      moracpag->(dbcommit())
      endfor
   endif
      moracred->(ndbunlock())
      moracred->(dbcommit())
      planok:= .t.
      if auxpagos==nil
         keyboard (chr(27))
      endif
   endif
   Restore Screen From Scr
Return

Procedure PrnPlanEJ()
   /*
Startprint(,1)
?
?
?
?
?
? nNegrita("     Solicitud Moratoria con quita de interes")
?
? "     1) Deudor:",mae_cli->(cmpreturn(mae_Cred->codsolic,{|| nombre},1,.f.))
?
? "     2) Codeudor:",mae_cli->(cmpreturn(mae_Cred->codgara,{|| nombre},1,.f.))
?
? "     3) Moratoria solicitada por Credito",mae_cred->codop,mae_Cred->nrocred
?
? "     A) Monto de deuda original $",str(moracred->deuda,10,2)
?
? "     B) Fecha de acogimiento moratoria",moracred->fecha
?
? "     C) Monto moratoria:",str(moracred->plan_c,10,2)
?
? "        Plan elegido Cuotas N§",moracred->cuotas,"Monto: $ ",alltrim(moracred->(str(plan_c/cuotas,10,2)))," 1§ Vto.:",moracred->primvto
?
? '     Por la presente presto conformidad el plan de refinanciacion de'
? '     deuda con quita de intereses, mediante pago en cuotas mensuales'
? '     detallado precedentemente. Dejo constancia que la falta de pago'
? '     de una cuota, dará por caducado el presente plan y autorizo  al'
? '     acreedor a efectuar la deuda total detallada en el apartado "A"'
? '     con mas sus intereses y actualizacion desde la fecha de  acogi-'
? '     miento al plan (tasa punitorio mensual 9%).'
?
?
?
?
? '          ---------------- ---------------- ----------------'
? '             Firma deudor   Firma codeudor   Firma acreedor '
?
? '     Cargado por:',n_whoami()
eject
Endprint()
*/
Return


//***********************************************
Function MoraAboCr()
   local scr:= saveScreen(),;
      xmodoc:= 0,xFecc:= myDate()+5,;
      xmontoCR:= 0,;
      xHonoCR:= 0,;
      cod,cre,titu,;
      xxop,;
      GetList:= {} //no borrar esta linea
   local cred:= .f.,borrac:= .f.
   Local xPagosCta
   Local xcta
   Local xrn
   Local xor
   Local xPrimCuota
   Local xMeses
   Local xVto
   Local auxvto
   Local ca:= select()
   ttDatos:= {}
   if !n_Login()
      Return
   endif
   if !(Autorizado("ACJUD") .or. Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   emiteanti:= .f.
   cod:= mae_Cred->codop
   cre:= mae_Cred->nrocred
   titu:= mae_cred->codSolic
   garcred:= mae_cred->codGara
   if !(En_AJC(cod,cre) .and. empty(caj_cred->cancela) .and. rangos(caj_cred->abogado,20,40))
      Restore Screen From Scr
      Select (ca)
      Return
   endif
   moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
   if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate()
      Error("Credito ya esta con moratoria")
      xModoc:= Confirm("",{"Modifica","Borra"})
      if xModoc==0
         Restore Screen From Scr
         Select (ca)
         Return
      endif
   else
      ACPlanMora()
      Restore Screen From Scr
      Select (ca)
      Return nil
   endif
   if xModoc==1 .or. xModoc==2
      xFecc:= moracred->fecven
      xMontoCR:= moracred->MontoCR
      xHonoCR:= moracred->HONO
   endif
   nRecu(06,10,23,70)
   @ 07,11 Say "Venc. Cr‚dito:" color nGetColor(6) Get xFecc valid xFecc>=myDate()
   @ 08,11 Say "Monto Cr‚dito:" color nGetColor(6) Get xMontoCR  Picture "9999999.99" Valid xMontoCR>0
   @ 08,40 Say "Honorarios:" Get xHonoCR Picture "9999999.99" Valid xHonoCR >= 0
   if xModoc<2
      Read
      if lastkey()!=K_ENTER
         xMontoCr:= 0
         xHonoCR:= 0
      endif
   else
      Clear Gets
      if confirm("Borra",{"Si","No"})!=1
         Restore Screen From Scr
         Select (ca)
         Return
      endif
      borrac:= .t.
   endif
   if xmontocr>0
      if xModoc==0
         moracred->(ndbAppend())
         moracred->userid_A := n_userid()
      else
         moracred->(nrLock())
      endif
      if xModoc!=2
         replace moracred->codop    with cod
         replace moracred->nrocred  with cre
         if xmodoc==0
            replace moracred->fecha    with myDate()
         endif
         saldocr:= Cal_Cred(cod,cre)
         saldocr:= saldocr[1]
         replace moracred->fecven   with xFecc
         replace moracred->montoCR  with xMontoCR
         replace moracred->PLAN_A   with xMontoCR
         replace moracred->DEUDA    with saldocr
         replace moracred->PLANACT  with "A"
         replace moracred->HONO     with xhonocr
         if xhonocr>0
            cta_hono->(ndbAppend())
            cta_hono->fecha:= myDate()
            cta_hono->codop:= cod
            cta_hono->nrocred:= cre
            cta_hono->codint:= 101
            cta_hono->monto:= xhonocr
            cta_hono->abogado:= caj_cred->abogado
            cta_hono->userid:= n_userid()
         endif
      endif
      moracred->(ndbunlock())
      moracred->(dbCommit())
   endif
   if borrac
      moracred->(nrlock())
      moracred->(dbDelete())
      moracred->(ndbunlock())
      moracred->(dbcommit())
   endif
   Restore Screen From Scr
   Select (ca)
Return nil

Function DeudaIni(xCuotas,auxFecha)
   local xCuotaImp:= 0,xSaldo:= 0
   xCuotas:= 0
   cta_cte->(dbSetOrder(1))
   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=if(auxfecha==nil,if(empty(caj_cred->fec2),myDate(),caj_cred->fec2),auxFecha))
      if cta_Cte->Cuota>xCuotas
         xCuotas:= cta_Cte->Cuota
      endif
      cta_cte->(dbSkip())
   enddo
   if xCuotas>0
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
      xSaldo:= mae_cred->impcuota
      while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=if(empty(caj_cred->fec2),myDate(),caj_cred->fec2))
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
   xdeudaini:= 0
   if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if cardolar->deudajud>0
         xDeudaini:= cardolar->deudajud
      endif
   endif
   if xDeudaini==0
      if xCuotaImp<=0
         xDeudaIni:= 0
         xCuotas:= 0
      else
         xDeudaIni:= (mae_Cred->ImpCuota*xCuotaImp)
      endif
   endif
Return Round(xDeudaIni,2)


//******************************
Function cCartaMoraNue(cod,Cre,titu,garcred,fv)
   local xNomb,xmoneda:= "$"
   mae_cli->(cmpReturn(titu,,1,.f.))
   tituNombre:= mae_cli->nombre
   if garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   endif
   if !carmora->(cmpreturn(cod+str(cre,10),,1,.f.))
      carmora->(ndbAppend())
      carmora->codop  := cod
      carmora->nrocred:= cre
   else
      carmora->(nrlock())
   endif
   carmora->userid := n_userid()
   carmora->fecha  := myDate()
   carmora->fecven := fv
   carmora->importe:= mae_cred->((cuotadeu*impcuota)+gastos)
   Startprint(,1)
   param->(nrlock())
   ncarta:= param->numcarta+1
   param->numcarta:= ncarta
   param->(dbcommit())
   param->(dbunlock())
   Startprint(,1)
   ?
   ?
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nExpande(direcc+" - "+telef+"    Carta N§ "+alltrim(str(ncarta)))
   ?
   ?
   ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
   ?
   ?
   ? "                               Ref.: PLAN DE REFINANCIACION DE DEUDA"
   xMoneda:= "$"
   ? "                                     CREDITO:",alltrim(cod)+"/"+alltrim(str(cre))
   mae_oper->(cmpreturn(cod,,1,.f.))
   if mae_oper->moneda==2
      xmoneda:= "U$S"
   else
      xmoneda:= "$"
   endif
   ? nNegrita("                                          CON QUITA DE INTERESES    ")
   ?
   ? "Señor/a:",mae_cli->nombre,if(garcred>0,"  GARANTIA DE "+titunombre,"")
   ? "        ",mae_cli->domicilio
   ? "        ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   ? "        ",mae_cli->localidad
   ? "        ",mae_cli->codpost
   AddCarta(ncarta,mae_cli->codigo,"MORACRE",cod,cre,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"EXTRAJUDICIAL","MORATORIA DE CREDITO")
   ?
   ?
   ? "DE NUESTRA CONSIDERACION:"
   ? "                          Ponemos a  su  dispocicion, un plan de mo-"
   ? "ratoria que consiste en el pago del saldo de su deuda sin  intereses"
   ? "punitorios y en cuotas.-"
   ?
   ? "                          1) Plan A: Entrega y dos cuotas sin  inte-"
   ? "                             res."
   ?
   ? "                          2) Plan B: Hasta 6 cuotas sin entrega  con"
   ? "                             minimo de interes."
   ?
   ? "                          Saldo de su deuda a la fecha:",xmoneda,str(mae_cred->((cuotadeu*impcuota)+gastos),10,2)
   ?
   ? "                          Moneda de pago: PESOS"
   ?
   ? "                          Fecha de Vencimento del Plan:",fv
   ?
   ? "                          Es nuestro deber informarle  que  ante  su"
   ? "negativa iniciaremos las acciones judiciales tendientes al cobro con"
   ? "costas e intereses a su cargo."
   ?
   ? "                          Solicite  mayor informacion al Te.351-5551330."
   ?
   ?
   ? "                                     Saludamosle muy atte."
   Eject
   EndPrint()
   dbunlockall()
   dbcommitall()
Return nil

//******************************
Function Moratoria(tarjCred,pideclave,auxdni) //donde auxdni es para buscar todos los creditos de ese dni
   //si auxdni es nil... es el programa viejo y mae_cred ya viene posicionado 20/09/2018
   local scr:= saveScreen(),;
      xmodo:= 0,xFec:= myDate(),rta,;
      xmontoCR:= xmontoTAR:= 0,;
      cod,cre,titu,;
      GetList:= {} //no borrar esta linea

   ifnil(@pideclave,.t.)
   rta:= MoraNueva(tarjCred,pideclave,auxdni)
   if !pideclave
      KEYBOARD CHR(27)
   endif
return rta

Function pCartaMorator(cod,Cre,titu,garcred,gartarj)
   local xNomb,xmoneda:= "$"
   mae_cli->(cmpReturn(titu,,1,.f.))
   tituNombre:= mae_cli->nombre
   do case
      case garcred==gartarj .and. garcred>0
         mae_cli->(cmpReturn(garcred,,1,.f.))
      case garcred>0
         mae_cli->(cmpReturn(garcred,,1,.f.))
      case gartarj>0
         mae_cli->(cmpReturn(gartarj,,1,.f.))
   endcase
   Startprint(,1)
   param->(nrlock())
   ncarta:= param->numcarta+1
   param->numcarta:= ncarta
   param->(dbcommit())
   param->(dbunlock())
   Startprint(,1)
   ?
   ?
   ? nExpande(empresa)
   ? nNegrita("Pr‚stamos personales")
   ? "---------------------------------------------------------------------------"
   ? nExpande(direcc+" - "+telef+"    Carta N§ "+alltrim(str(ncarta)))
   ?
   ?
   ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
   ?
   ?
   ? "                               Ref.: PLAN DE CANCELACION DE DEUDA"
   ? "                                       Y CONDONACION DE INTERES  "
   ? "Señor/a:",mae_cli->nombre,if(garcred+gartarj>0,"  GARANTIA DE "+titunombre,"")
   ? "        ",mae_cli->domicilio
   ? "        ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   ? "        ",mae_cli->localidad
   ? "        ",mae_cli->codpost
   if garcred+gartarj==0
      AddCarta(nCarta,mae_cli->codigo,"REF2",cod,cre,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"EXTRAJUDICIAL","MORATORIA A GARANTE")
   else
      if garcred>0
         AddCarta(nCarta,mae_cli->codigo,"REF2",cod,cre,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"EXTRAJUDICIAL","MORATORIA A GARANTE CREDITO")
      else
         AddCarta(nCarta,mae_cli->codigo,"REF2","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"EXTRAJUDICIAL","MORATORIA A GARANTE TARJETA")
      endif
   endif
   ?
   ?
   ? "DE NUESTRA CONSIDERACION:"
   ? "                         Ponemos a  su  dispocicion, la  posibilidad"
   ? "de cancelar la totalidad de su deuda, beneficiándose de lo siguiente:"
   ?
   ? "                          A* Condonacion de Inter‚s, recargos y puni-"
   ? "                             torios hasta la fecha."
   ?
   ? "                          B* La liberacion de su nombre en el SEVEN."
   ?
   ? "                          C* Evitar gastos por honorarios que se oca-"
   ? "                             sionarían en la etapa judicial con embar-"
   ? "                             go de sus bienes y salario."
   ?
   ? "Como verá es una oportunidad, que si la puede abonar se ahorraría casi"
   ? "el 100% de la deuda detallada al pie, para ello deberá apersonarse an-"
   ? "tes del dia "+dtoc(morator->fecven)+", en el horario de 9 horas a 13 horas, donde será"
   ? "atendido por el Area de Gestion de Moratorias."
   ?
   ? "DETALLE DE LA DEUDA"
   ?
   xMoneda:= "$"
   if garcred>0 .or. garcred+gartarj==0
      mae_oper->(cmpreturn(cod,,1,.f.))
      if mae_oper->moneda==2
         //dolar
         xmoneda:= "U$S"
      else
         xmoneda:= "$"
      endif
      ? "            CREDITO N§ "+cod+"-"+str(cre,10)+"      PAGO DE CONTADO "+xMoneda,allTrim(str(morator->montoCR))
   endif
   ?
   if gartarj>0 .or. garcred+gartarj==0
      ? "            TARJETA FACIL CARD             PAGO DE CONTADO $",allTrim(str(morator->montoTAR))
      ? "       ",tarjetas->ntarj
   endif
   ?
   ? "Le recordamos que por los montos detallados precedentemente deberán ser"
   ? "abonados de contado efectivo ("+xMoneda+"), no pudiendo acceder a un nuevo plan de"
   ? "refinanciamiento. Por otra parte en caso de no ser abonada la deuda, nos"
   ? "veremos obligados a entrar sin más trámites a juicio."
   ?
   ?
   ? "                       A la espera de su visita, lo saludamos muy atte."
   ?
   ?
   ?
   ?
   ? "                                                ------------------"
   ? "                                                  "+empresa
   Eject
   EndPrint()
Return nil



Function ListaMoratoria()
   local scr:= saveScreen(),xFec1:= xFec2:= myDate(),xModo:= " ",h:= 1
   lCanc:= " "
   lVenc:= " "
   while .t.
      h:= 1
      nRecu(10,10,20,70)
      @ 11,11 Say "Fecha desde:" color nGetColor(6) Get xFec1 valid !Empty(xFec1)
      @ 12,11 Say "Fecha hasta:" color nGetColor(6) Get xFec2 valid xFec2>=xFec1
      @ 13,11 Say "Fecha de [C]arga/[V]encimiento:" color nGetColor(6) Get xModo Picture "!" valid xModo$"CV"
      @ 14,11 Say "Cancelados (S/N/T)" color nGetColor(6) Get lCanc Picture "!" valid lCanc$"SNT"
      @ 15,11 Say "Vencidas (S/N/T)" color nGetColor(6) Get lVenc Picture "!" valid lVenc$"SNT"
      read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      nind1=GetNomDbfAux("MORA",OrdBagExt())
      select moracred
      do Case
         case xModo=="C"
            moracred->(dbSetOrder(3))
            moracred->(dbSeek(dtos(xFec1),.t.))
            auxi:= "'"+dtos(xFec2)+"'"
            index on codop+str(nrocred)+dtos(fecha) to (nind1) while dtos(fecha)<=&auxi.
            xst:= "(Carga)"
         case xModo=="V"
            moracred->(dbSetOrder(2))
            moracred->(dbSeek(dtos(xFec1),.t.))
            auxi:= "'"+dtos(xFec2)+"'"
            index on codop+str(nrocred)+dtos(fecven) to (nind1) while dtos(fecven)<=&auxi.
            xst:= "(Vencimientos)"
      endCase
      go top
      while !Eof()
         xok:= .f.
         if en_ajc(moracred->codop,moracred->nrocred)
            do case
               case lcanc=="S"
                  xok:= !empty(caj_cred->cancela)
               case lcanc=="N"
                  xok:= empty(caj_cred->cancela)
               case lcanc=="T"
                  xok:= .t.
            endcase
         endif
         if xok
            xok:= str(caj_cred->abogado,1)$"045" .or. caj_cred->abogado==11
         endif
         if xok
            if lvenc<>"T"
               xok:= .f.
               if moracred->planact=="A"
                  do case
                     case lvenc=="S"
                        xok:= moracred->fecven<myDate()
                     case lvenc=="N"
                        xok:= moracred->fecven>=myDate()
                  endcase
               else
                  do case
                     case lvenc=="S"
                        xok:= moracred->fecven<myDate()
                     case lvenc=="N"
                        xok:= moracred->fecven>=myDate()
                  endcase
               endif
            endif
         endif
         if xok
            titMorator(@h,xFec1,xFec2,xst)
            SetComp(.t.)
            ? moracred->codop,;
               moracred->nrocred,;
               moracred->fecha,;
               moracred->fecven,;
               moracred->plan_a,;
               moracred->plan_b,;
               moracred->plan_c
            if en_ajc(moracred->codop,moracred->nrocred)
               ?? " cancelacion:",caj_cred->cancela
            endif
            xpagos2:= 0
            moracpag->(dbSetOrder(1))
            moracpag->(dbSeek(moracred->(CODOP+STR(NROCRED)+DTOS(FECHA)),.T.))
            while moracpag->(!Eof() .and. codop==moracred->codop .and. ;
                  nrocred==moracred->nrocred .and. fecpago<=moracred->fecven)
               ? "  Recibo:",moracpag->recibo,moracpag->fecpago,"pago:",moracpag->monto,"descuento:",moracpag->descu
               xpagos2+= moracpag->monto
               moracpag->(dbSkip())
            EndDo
            // control contra la cta_cte
            xpagos:= 0
            xsaldo:= 0
            cta_Cte->(dbSetOrder(1))
            cta_cte->(dbSeek(moracred->(CODOP+STR(NROCRED)),.f.))
            while cta_cte->(!Eof() .and. codop==moracred->codop .and. nrocred==moracred->nrocred)
               if cta_cte->codint==2 .and. rangos(cta_cte->fecalt,moracred->fecha,moracred->fecven)
                  //pagos
                  xpagos+= cta_cte->(haber-debe)
               endif
               xsaldo+= cta_cte->(debe-haber)
               cta_cte->(dbSkip())
            enddo
            if abs(Round(xSaldo,2))>=0.05
               ?? "CTA.CTA",str(xSaldo,10,2)
            endif
            rec_dol->(dbSetOrder(2))
            rec_dol->(dbSeek(moracred->(CODOP+STR(NROCRED)),.f.))
            while rec_dol->(!Eof() .and. codop==moracred->codop .and. nrocred==moracred->nrocred)
               if rec_dol->(total-tomado)>0
                  xpagos+= rec_dol->(total-tomado)
               endif
               rec_dol->(dbSkip())
            enddo
            if xpagos-xpagos2<=-0.02
               ? " Error: en pagos   cta.cte:",xpagos,"  arch.moratorias:",xpagos2
            endif
            SetComp(.f.)
         endif
         moracred->(dbSkip())
      enddo
      nind2=GetNomDbfAux("MORA",OrdBagExt())
      select moratarj
      do Case
         case xModo=="C"
            moratarj->(dbSetOrder(3))
            moratarj->(dbSeek(dtos(xFec1),.t.))
            auxi:= "'"+dtos(xFec2)+"'"
            index on str(titular)+dtos(fecha) to (nind2) while dtos(fecha)<=&auxi.
            xst:= "(Carga)"
         case xModo=="V"
            moratarj->(dbSetOrder(2))
            moratarj->(dbSeek(dtos(xFec1),.t.))
            auxi:= "'"+dtos(xFec2)+"'"
            index on str(titular)+dtos(fecven) to (nind2) while dtos(fecven)<=&auxi.
            xst:= "(Vencimientos)"
      endCase
      go top
      while !Eof()
         xok:= .f.
         if en_ajt(moratarj->titular)
            do case
               case lcanc=="S"
                  xok:= !empty(caj_tarj->cancela)
               case lcanc=="N"
                  xok:= empty(caj_tarj->cancela)
               case lcanc=="T"
                  xok:= .t.
            endcase
         endif
         if xok
            xok:= str(caj_tarj->abogado,1)$"045" .or. caj_tarj->abogado==11
         endif
         if xok
            if lvenc<>"T"
               xok:= .f.
               if moratarj->planact=="A"
                  do case
                     case lvenc=="S"
                        xok:= moratarj->fecven<myDate()
                     case lvenc=="N"
                        xok:= moratarj->fecven>=myDate()
                  endcase
               else
                  do case
                     case lvenc=="S"
                        xok:= moratarj->fecven<myDate()
                     case lvenc=="N"
                        xok:= moratarj->fecven>=myDate()
                  endcase
               endif
            endif
         endif
         if xok
            titMorator(@h,xFec1,xFec2,xst)
            SetComp(.t.)
            ? moratarj->titular,;
               space(5),;
               moratarj->fecha,;
               moratarj->fecven,;
               moratarj->plan_a,;
               moratarj->plan_b,;
               moratarj->plan_c
            if en_ajt(moratarj->titular)
               ?? " cancelacion:",caj_tarj->cancela
            endif
            moratpag->(dbSetOrder(2))
            moratpag->(dbSeek(morator->(STR(TITULAR)+DTOS(FECHA)),.T.))
            while moratpag->(!Eof() .and. titular==moratarj->titular .and. fecpago<= moratarj->fecven)
               ? "  Recibo:",moratpag->recibo,moratpag->fecpago,"pago:",moratpag->monto,"descuento:",moratpag->descu
               moratpag->(dbSkip())
            EndDo
            SetComp(.f.)
         endif
         moratarj->(dbSkip())
      enddo
      moracred->(nuse())
      ferase(nind1)
      moratarj->(nuse())
      ferase(nind2)
      eject
      endprn()
   enddo
   restore Screen From Scr
Return

Function titMorator(h,xFec1,xFec2,xst)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nExpande("LISTADO DE MORATORIAS "+xst)
      ?
      ? nNegrita("Periodo:"+dtoc(xFec1)+"-"+dtoc(xFec2)+"          Hoja:"+Str(h,3))
      ? nNegrita("Emision:"+dtoc(myDate()))
      SetComp(.t.)
      ? "Cr‚dito/Tarjeta Fecha   Vencim.   Plan A     Plan B     Plan C"
      SetComp(.f.)
      h++
   endif


Function PagosMoratoria()
   local scr:= saveScreen(),xFec1:= xFec2:= myDate(),h:= 1
   while .t.
      h:= 1
      nRecu(10,10,20,70)
      @ 11,11 Say "Fecha desde:" color nGetColor(6) Get xFec1 valid !Empty(xFec1)
      @ 12,11 Say "Fecha hasta:" color nGetColor(6) Get xFec2 valid xFec2>=xFec1
      read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      moracpag->(dbSetOrder(2))
      moracpag->(dbSeek(dtos(xFec1),.t.))
      while moracPag->(!Eof() .and. fecpago<=xFec2)
         titPMorator(@h,xFec1,xFec2)
         ? moracPag->codop,;
            moracPag->nrocred,;
            moracPag->fecpago,;
            moracPag->recibo,;
            moracPag->monto,;
            moracPag->Descu
         moracPag->(dbSkip())
      enddo
      moracpag->(dbSetOrder(1))

      moratpag->(dbSetOrder(2))
      moratpag->(dbSeek(dtos(xFec1),.t.))
      while moratPag->(!Eof() .and. fecpago<=xFec2)
         titPMorator(@h,xFec1,xFec2)
         ? PadR(Str(moratPag->Titular),14),;
            moratPag->fecpago,;
            moratPag->recibo,;
            moratPag->monto,;
            moratPag->Descu
         moratPag->(dbSkip())
      enddo
      moratpag->(dbSetOrder(1))

      eject
      endprn()
   enddo
   restore Screen From Scr
Return


Function titPMorator(h,xFec1,xFec2)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nExpande("PAGOS DE MORATORIAS")
      ?
      ? nNegrita("Periodo:"+dtoc(xFec1)+"-"+dtoc(xFec2)+"          Hoja:"+Str(h,3))
      ? nNegrita("Emision:"+dtoc(myDate()))
      ? "Credito/Tarjeta Fecha       Recibo      Importe    Descuento"
      h++
   endif

//************************
Function infLegTarj(xdni)
   local scr:= saveScreen(),op,getList:= {},xAbo,xFec
   if !n_Login()
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   if xdni==nil
      xdni:= 0
      nRecu(5,5,8,50)
      @ 6,6 Say "DNI:" Get xDni Picture "99999999" Valid AyuCli(@xdni)
      Read
      if lastkey()==27
         Restore Screen From Scr
         Return
      endif
   endif
   if !tarjetas->(cmpReturn(xdni,,2,.f.))
      Error("No es titular de tarjeta de credito")
      Return
   endif
   if en_ajt(xdni) //,,tarjetas->ntarj)
      while .t.
         nRecu(10,10,20,70)
         @ 11,11 Say "Proceso     "+dtoc(caj_tarj->fecha  ) color nGetColor(6)
         @ 12,11 Say "Ex.Judicial "+dtoc(caj_tarj->fec1   ) color nGetColor(6)
         @ 13,11 Say "Judicial    "+dtoc(caj_tarj->fec2   ) color nGetColor(6)
         @ 14,11 Say "Incobrable  "+dtoc(caj_tarj->fec3   ) color nGetColor(6)
         @ 16,11 Say "Cancelado   "+dtoc(caj_tarj->cancela) color nGetColor(6)
         @ 17,11 Say "Abogado     "+abogado->(cmpReturn(caj_tarj->abogado,{|| nombre},1,.f.)) color nGetColor(6)
         op:= Confirm("Seleccione:",{"Juicio","Incob","Cancel","Extra.Jud"})
         if op==0
            exit
         endif
         do case
            case op==1
               // juicio
               xFec:= caj_tarj->fec2
               @ 18,11 Say "Accion Judicial:" color ngetcolor(6) Get xFec
               Read
               if lastKey()!=27
                  caj_tarj->(nrLock())
                  replace caj_tarj->fec2 with xFec
                  caj_tarj->(ndbunlock())
                  caj_tarj->(dbCommit())
               EndIf
            case op==2
               // incobrable
               xFec:= caj_tarj->fec3
               @ 18,11 Say "Incobrable:" color ngetcolor(6) Get xFec
               Read
               if lastKey()!=27
                  if empty(xFec)
                     xabogado:= caj_tarj->abogado
                     xobs:= space(30)
                     @ 18,11 Say "Sacado de Incobrable por:" color ngetcolor(6) Get xObs Picture "@!"
                     if xabogado==6
                        @ 19,11 Say "ABOGADO...:" color ngetcolor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado) .and. xAbogado<>4 .and. xabogado<>6
                     endif
                     read
                     caj_tarj->(nrLock())
                     replace caj_tarj->fec3 with xFec
                     infabog->(ndbappend())
                     infabog->fecha     := myDate()
                     infabog->dni       := caj_tarj->titular
                     infabog->tarjeta   := tarjetas->ntarj
                     infabog->obs1:= "SACADO DE INCOBRABLE POR: "+xobs
                     infabog->(ndbunlock())
                     infabog->(dbCommit())
                     if xabogado<>caj_tarj->abogado
                        xpase:= PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,xAbogado,mydate())
                        caj_tarj->(nrLock())
                        if xpase
                           Replace caj_Tarj->Abogado with xAbogado
                        endif
                     endif
                  else
                     if Caj_Tarj->Abogado<>6
                        xpase:= PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,6,xFec)
                        caj_tarj->(nrLock())
                        if xpase
                           Replace caj_Tarj->Abogado with 6
                        endif
                     endif
                  endif
                  caj_tarj->(ndbunlock())
                  caj_tarj->(dbCommit())
               EndIf
            case op==3
               // cancela
               if !Autorizado("SUPER")
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  Return
               endif
               xFec:= caj_tarj->cancela
               @ 18,11 Say "Cancelacion:" color ngetcolor(6) Get xFec
               Read
               if lastKey()!=27
                  caj_tarj->(nrLock())
                  replace caj_tarj->cancela with xFec
                  caj_tarj->(ndbunlock())
                  caj_tarj->(dbCommit())
               EndIf
            case op==4
               // extra.judicial
               xFec:= caj_tarj->fec1
               @ 18,11 Say "Extra Judicial:" color ngetcolor(6) Get xFec
               Read
               if lastKey()!=27
                  caj_tarj->(nrLock())
                  replace caj_tarj->fec1 with xFec
                  caj_tarj->(ndbunlock())
                  caj_tarj->(dbCommit())
               EndIf
         endCase
      endDo
   else
      Error("no esta en legales")
   endif
   Restore Screen From Scr
Return

Function GastosJBlue()
   local scr:= saveScreen(),xFec1:= xFec2:= myDate(),h:= 1,xAbogado:= 0,xtot1:= xtot2:= 0
   while .t.
      h:= 1
      nRecu(10,10,20,70)
      @ 11,11 Say "Fecha desde:" color nGetColor(6) Get xFec1 valid !Empty(xFec1)
      @ 12,11 Say "Fecha hasta:" color nGetColor(6) Get xFec2 valid xFec2>=xFec1
      @ 13,11 Say "Abogado:" color nGetColor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado)
      read
      if lastkey()==27
         exit
      endif
      aj_tarj->(dbSetOrder(2))
      aj_tarj->(dbSeek(dtos(xFec1),.t.))
      xFecAux:= ctod('')
      startprn(,1)
      while aj_tarj->(!Eof() .and. fecmov<=xFec2)
         if aj_tarj->codint==3 .or. aj_tarj->codint==9
            caj_tarj->(dbSeek(aj_tarj->titular,.f.))
            if !Empty(aj_tarj->abogado)
               ok:= aj_tarj->abogado==xAbogado
            else
               ok:= caj_tarj->abogado==xAbogado
            endif
            if ok
               if xFecAux!= aj_tarj->fecmov
                  if !Empty(xFecAux)
                     ?
                     ? "Total dia",xFecAux,xTot1
                     ?
                  endif
                  xFecAux:= aj_tarj->fecmov
                  xtot1:= 0
               endif
               titGJBlue(@h,xFec1,xFec2)
               ? aj_tarj->fecmov,;
                  aj_tarj->titular,;
                  aj_tarj->(debe-haber)
               if aj_tarj->codint==9
                  ?? " **** "
               endif
               xtot1+= aj_tarj->(debe-haber)
               xtot2+= aj_tarj->(debe-haber)
            endif
         endif
         aj_tarj->(dbSkip())
      enddo
      aj_tarj->(dbSetOrder(1))
      if !Empty(xFecAux)
         ?
         ? "Total dia",xFecAux,xTot1
         ?
         ? "Total gral         ",xTot2
      endif
      eject
      endprn()
   enddo
   restore Screen From Scr
Return

Function titGJBlue(h,xFec1,xFec2)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nExpande("GASTOS FACIL CARD (LEGALES)")
      ?
      ? nNegrita("Periodo:"+dtoc(xFec1)+"-"+dtoc(xFec2)+"  Abogado:"+Abogado->nombre+"          Hoja:"+Str(h,3))
      ? nNegrita("Emision:"+dtoc(myDate()))
      ? "  Fecha   Titular        Importe"
      h++
   endif
return

Function pasesTarj()
   local scr:= saveScreen()
   if !n_Login()
      Restore Screen From Scr
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Restore Screen From Scr
      Return
   endif
   xfec:= myDate()
   nRecu(10,10,20,50)
   @ 11,11 Say "Fecha pase:" Get xFec Valid !Empty(xFec)
   Read
   if lastkey()==27
      Restore Screen From Scr
      Return
   endif
   startprn(,1)
   xjtotdia:= 0
   cta_tarj->(dbSetOrder(4))
   cta_tarj->(dbSeek(dtos(xfec),.f.))
   while cta_Tarj->(!Eof() .and. fecalt==xfec)
      if cta_Tarj->codint==11
         //pase a extrajudicial
         xjtotdia+= cta_Tarj->(haber-debe)
      endif
      cta_Tarj->(dbSkip())
   enddo
   cta_tarj->(dbSetOrder(1))
   xjjtotdia:= 0
   aj_tarj->(dbSetOrder(2))
   aj_tarj->(dbSeek(dtos(xfec)+str(1,2),.f.))
   h:= 1
   titpases(@h,xfec)
   while aj_tarj->(!Eof() .and. fecmov==xfec .and. codint==1)
      titpases(@h,xfec)
      ? aj_tarj->titular,mae_cli->(cmpReturn(aj_tarj->titular,{|| nombre},1,.f.)),;
         str(aj_tarj->(debe-haber),12,2)
      caj_tarj->(dbSetOrder(1))
      if caj_Tarj->(dbSeek(aj_tarj->titular,.f.))
         if abs(aj_Tarj->(debe-haber)-caj_Tarj->deuda)>=0.01
            ?? " **** Error 1 ****"
         endif
      else
         ?? " **** Error 2 ****"
      endif
      xjjtotdia+=aj_tarj->(debe-haber)
      aj_tarj->(dbSkip())
   enddo
   aj_tarj->(dbSetOrder(1))
   ? "TOTAL DEL PASE A LEGALES:                        ",str(xjjtotdia,12,2)
   if abs(xjtotdia-xjjtotdia)>=0.01
      ?? " ***** Error en total contra ctas corrientes *****"
   endif
   Eject
   EndPrn()
Return

Function titpases(h,xfec)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nNegrita("Emision:"+dtoc(myDate())+"                 Hoja "+Str(h,3))
      ? "PASES A LEGALES DEL DIA: ",xFec
      ? "---------------------------------------------------------------------"
      ? "   DNI   NOMBRE                                     DEUDA INICIAL    "
      ? "---------------------------------------------------------------------"
      h++
   endif
return

Function ctrlcob()
   local xFec1:= xFec2:= mydate()
   while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1
   @ 7,6 Say "      hasta:" Get xFec2
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aDatos:= {}
   select infocob
   set filter to feccob>=xfec1 .and. feccob<=xfec2
   dbgotop()
   while !eof()
      xxconf:= .f.
      xpos:= ascan(aDatos,{|x| x[1]==titular})
      if xpos>0
         aDatos[xpos,3]:= feccob
         aDatos[xpos,5]:= fecinfo
         aDatos[xpos,6]:= fecinfot
         _dta:= aDatos[xpos,4]
         do case
            case _dta=="J"
               xxconf:= !empty(infocob->fecinfo)
            case _dta=="A"
               xxconf:= !empty(infocob->fecinfo) .and. !empty(infocob->fecinfot)
            case _dta=="D"
               xxconf:= !empty(infocob->fecinfo)
            case _dta=="T"
               xxconf:= !empty(infocob->fecinfot)
         endcase
         if xxconf
            aDatos[xpos,8]:= .f.
         else
            if aDatos[xpos,7]<feccob
               aDatos[xpos,8]:= .f.
            endif    
         endif	
      endif   
      xxconf:= .f.
      if xpos==0 .and. feccob>date()-365
         fup:= ctod("")
         xdni:= titular
         xjub:= .f.
         mae_cli->(cmpreturn(xdni,,1,.f.))
         if empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
            if empresas->rubro == 3
               //es un jubilado
               xjub:= .t.
            endif
         endif
         if xjub
            xxconf:= !empty(infocob->fecinfo)
         else
            xxconf:= .f.
            do case
               case infocob->dta=="A"
                  xxconf:= !empty(infocob->fecinfo) .and. !empty(infocob->fecinfot)
               case infocob->dta=="D"
                  xxconf:= !empty(infocob->fecinfo)
               case infocob->dta=="T"
                  xxconf:= !empty(infocob->fecinfot)
            endcase
         endif
         if !xxconf
            //ver si pago la tarjeta o el credito
            fup:= ctod('')
            mae_cred->(dbsetorder(1))
            mae_cred->(dbseek(xdni,.f.))
            while mae_cred->(!eof() .and. codsolic==xdni)
               cta_cte->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
               cta_cte->(dbSkip(-1))
               if cta_cte->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                  While cta_cte->(!bof() .and. cta_cte->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred)))
                     if cta_cte->codint == 2
                        if fup<cta_cte->fecalt
                           fup:= cta_cte->fecalt
                        endif
                        exit
                     endif
                     cta_cte->(dbSkip(-1))
                  Enddo
               endif
               rec_dol->(dbSetOrder(2))
               if rec_dol->(dbSeek(mae_cred->(codop+Str(nrocred)),.f.,.t.))
                  if fup<rec_dol->fecha
                     fup:= rec_dol->fecha
                  endif
               endif
               mae_cred->(dbskip())
            enddo
            if tarjetas->(cmpreturn(xdni,,1,.f.))
               xxxtitu:= tarjetas->titular
               cta_tarj->(dbSeek(str(xxxtitu+1,8),.t.))
               cta_tarj->(dbSkip(-1))
               if cta_tarj->titular == xxxtitu
                  While cta_tarj->(!bof() .and. cta_tarj->titular == xxxtitu)
                     if cta_tarj->codint == 2
                        if fup<cta_tarj->fecmov
                           fup:= cta_tarj->fecmov
                        endif     
                        exit
                     endif
                     cta_tarj->(dbskip(-1))
                  enddo
               endif
            endif
         endif
         if !xxconf
            if fup>=feccob
               aAdd(aDatos,{titular,mae_cli->nombre,feccob,if(xjub,"J",dta),fecinfo,fecinfot,fup,.t.})
            endif	    
         endif
      endif      
      infocob->(dbskip())
      work()
   enddo    
   h:= 1
   for xpos:= 1 to len(aDatos)
   if aDatos[xpos,8]
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Listado de pendientes de cargar el informe de cobrador        ",mydate()
         ? "que tienen pagos efectuados posterior al envio al cobrador    Hoja",str(h++,3)
         ? "Periodo:",xfec1,xfec2
         setcomp(.t.)
         ? "---------------------------------------------------------------------------------------"
         ? "DNI      NOMBRE                                   FEC.COB TIP INF.DOM INF.TRAB ULT.PAGO"
         ? "---------------------------------------------------------------------------------------"
         setcomp(.f.)
      endif
      setcomp(.t.)
      ? str(aDatos[xpos,1],8),;
         aDatos[xpos,2],;
         aDatos[xpos,3],;
         aDatos[xpos,4],;
         aDatos[xpos,5],;
         aDatos[xpos,6],;
         aDatos[xpos,7]
      setcomp(.f.)	
   endif	
   endfor
   eject
   endprn()
   set filter to
   enddo
Return

Function LstCobrador()
   local Scr:= SaveScreen(),xCobrador:= 0,xFec1:= xFec2:= myDate(),xCancela:= xInfoT:= xinfo:= xInfoPost:= " "
   if !n_Login()
      Return
   endif
   xInfoPost:= "S"
   xsuper:= .f.
   if Autorizado("EXTRASUP")
      xsuper:= .t.
   endif
   while .t.
      h:= 1
      nRecu(5,5,13,70)
      @ 6,6 Say "Fecha desde:" color nGetColor(6) get xfec1
      @ 7,6 Say "Fecha hasta:" color nGetColor(6) get xfec2
      @ 8,6 Say "Cobrador: (-1 Todos)" color nGetColor(6) Get xCobrador Picture "999" valid {|| xxx:= xCobrador==-1 .or. AyuCobrador(@xCobrador),Say(if(xcobrador==-1,"Todos        ",Cobrador->Nombre)),xxx}
      @ 9,6 Say "Con Informe (S/N/T)" color nGetColor(6) Get xInfo Picture "!" valid xinfo$"SNT"
      /*
   @10,6 Say "Con Inf.Lab.(S/N/T)" color nGetColor(6) Get xInfoT Picture "!" valid xinfoT$"SNT"
   */
      @11,6 Say "Incluye Cancelados (S/N/T)" color nGetColor(6) Get xCancela Picture "!" valid xCancela$"SNT"
      @12,6 Say "Incluye Con Pedidos de Cobrador Posterior (S/N)" color nGetColor(6) Get xInfoPost Picture "!" valid xInfoPost$"SN" when xsuper
      Read
      if lastkey()==27
         exit
      endif
      StartPrn(,1)
      if !PrDev()
         xdeta:= ""
         if xCobrador==-1
            xDeta+= "TODOS LOS COBRADORES-"
         else
            xDeta+= cobrador->(CMPRETURN(XCOBRADOR,{|| NOMBRE},1,.F.))+"-"
         endif
         do case 
            case xInfo=="S"
               xDeta+= "CON INFORME.-"
            case xInfo=="N"
               xDeta+= "SIN INFORME.-"
         endcase
         do case 
            case xCancela=="S"
               xDeta+= "INCLUYE CANCELADOS.-"
            case xCancela=="N"
               xDeta+= "NO INCLUYE CANCELADOS.-"
         endcase
         do case 
            case xInfoPost=="S"
               xDeta+= "INCLUYE PEDIDOS COBRADOR POSTERIOR.-"
            case xInfoPost=="N"
               xDeta+= "NO INCLUYE PEDIDOS COBRADOR POSTERIOR.-"
         endcase
         addproceso("INFORME COBADOR",xdeta)
         _xp:= procesos->(recno())
      else
         _xp:= 0
      endif
      infoCob->(dbSetOrder(2))
      infoCob->(dbSeek(dtos(xfec1),.t.))
      while infoCob->(!Eof() .and. fecCob<=xfec2)
         if xCobrador==-1 .or. infoCob->CodCob==xCobrador
            xok:= .f.
            xokT:= .f.
            xokc:= .f.
            do Case
               case xCancela=="T"
                  xokc:= .t.
               case xCancela=="S"
                  //ver si el credito o tarjeta estan cancelados
                  xokcc:= .f.
                  if !empty(infocob->codop)
                     //hay un credito
                     if en_ajc(infocob->codop,infocob->nrocred)
                        xokcc:= !empty(caj_cred->cancela)
                     else
                        if mae_cred->(cmpreturn(infocob->(codop+str(nrocred)),,3,.f.))
                           xokcc:= mae_cred->cuotadeu==0
                        else
                           xokcc:= .t.
                        endif
                     endif
                  else
                     xokcc:= .t.
                  endif
                  xokct:= .f.
                  if !empty(infocob->ntarj)
                     //hay una tarjeta
                     if tarjetas->(cmpreturn(infocob->titular,,1,.f.))
                        if en_ajt(tarjetas->titular)
                           xokct:= !empty(caj_tarj->cancela)
                        else
                           _s:= 0
                           cta_tarj->(dbsetorder(1))
                           cta_tarj->(dbseek(str(tarjetas->titular),.f.))
                           while cta_tarj->(!eof() .and. titular==tarjetas->titular)
                              _s+= cta_tarj->(debe-haber)
                              cta_Tarj->(dbskip())
                           enddo
                           xokct:= _s<=0.01
                        endif
                     else
                        xokct:= .t.
                     endif
                  else
                     xokct:= .t.
                  endif
                  xokc:= xokcc .and. xokct
               case xCancela=="N"
                  xsinct:= .t.
                  //ver si el credito o tarjeta NO estan cancelados
                  if !empty(infocob->codop)
                     //hay un credito
                     xsinct:= .f.
                     if en_ajc(infocob->codop,infocob->nrocred)
                        xokc:= empty(caj_cred->cancela)
                     else
                        if mae_cred->(cmpreturn(infocob->(codop+str(nrocred)),,3,.f.))
                           xokc:= mae_cred->cuotadeu>0
                        endif
                     endif
                  endif
                  if !empty(infocob->ntarj)
                     //hay una tarjeta
                     //buscar quien es el titular
                     if tarjetas->(cmpreturn(infocob->titular,,1,.f.))
                        xsinct:= .f.
                        if en_ajt(tarjetas->titular)
                           xokc:= empty(caj_tarj->cancela)
                        else
                           _s:= 0
                           cta_tarj->(dbsetorder(1))
                           cta_tarj->(dbseek(str(tarjetas->titular),.f.))
                           while cta_tarj->(!eof() .and. titular==tarjetas->titular)
                              _s+= cta_tarj->(debe-haber)
                              cta_Tarj->(dbskip())
                           enddo
                           xokc:= _s>0.01
                        endif
                     endif
                  endif	    
                  if xsinct
                     xokc:= .t.
                  endif
            endcase
            if xinfo=="T"
               xok:= .t.
            else
               do case
                  case infocob->dta=="D"
                     do case
                        case xinfo=="S"
                           if !empty(infoCob->(Informe1+Informe2+Informe3))
                              xok:= .t.
                           endif
                        case xinfo=="N"
                           if empty(infoCob->(Informe1+Informe2+Informe3))
                              xok:= .t.
                           endif
                     endcase
                  case infocob->dta=="T"
                     do case
                        case xinfo=="S"
                           if !empty(infoCob->(Informe1t+Informe2t+Informe3t))
                              xok:= .t.
                           endif
                        case xinfo=="N"
                           if empty(infoCob->(Informe1t+Informe2t+Informe3t))
                              xok:= .t.
                           endif
                     endcase
                     otherwise
                     do case
                        case xinfo=="S"
                           if !empty(infoCob->(Informe1t+Informe2t+Informe3t)) .and. !empty(infoCob->(Informe1+Informe2+Informe3))
                              xok:= .t.
                           endif
                        case xinfo=="N"
                           if empty(infoCob->(Informe1t+Informe2t+Informe3t)) .and. empty(infoCob->(Informe1+Informe2+Informe3))
                              xok:= .t.
                           endif
                     endcase
               endcase
            endif
            auxok:= .f.
            if xok .and. xokc
               do case
                  case xInfoPost=="S"
                     auxok:= .t.
                  case xInfoPost=="N"
                     __rn:= infocob->(recno())
                     infocob->(dbsetorder(1))
                     xtit:= infocob->titular
                     infocob->(dbskip())
                     auxok:= infocob->titular<>xtit
                     infocob->(dbsetorder(2))
                     infocob->(dbgoto(__rn))
               endcase
            endif
            if auxok
               if h==1 .or. prow()>55
                  if h>1
                     eject
                  endif
                  if xcobrador==-1
                     ? "CLIENTES EN COBRADOR"
                  else
                     ? "CLIENTES EN COBRADOR:",COBRADOR->(CMPRETURN(XCOBRADOR,{|| NOMBRE},1,.F.))
                  endif
                  ?
                  ? "FECHA",myDate(),"       PERIODO:",XFEC1,XFEC2,"     HOJA N§",Str(h,3)
                  do case
                     case xinfo=="S"
                        ? "CON INFORMES CARGADOS"
                     case xinfo=="N"
                        ? "SIN INFORMES CARGADOS"
                  endcase
                  do case
                     case xinfot=="S"
                        ?? " CON INFORMES LABORALES CARGADOS"
                     case xinfot=="N"
                        ?? " SIN INFORMES LABORALES CARGADOS"
                  endcase
                  do case
                     case xCancela=="S"
                        ?? " INCLUYE CANCELADOS"
                     case xCancela=="N"
                        ?? " NO INCLUYE CANCELADOS"
                  endcase
                  do case
                     case xInfoPost=="N"
                        ? " NO INCLUYE LOS QUE TIENEN NUEVOS PEDIDOS DE COBRADOR"
                  endcase
                  ?
                  h++
               endif
               ? infoCob->fecCob,infoCob->titular
               mae_cli->(cmpReturn(infocob->titular,,1,.f.))
               ?? '',mae_cli->codigo,mae_cli->nombre
               if infocob->DTA=="D"
                  ?? ' Info.Dom.'
               endif
               if infocob->DTA=="T"
                  ?? ' Info.Lab.'
               endif
               if xcobrador==-1
                  ?? "",COBRADOR->(CMPRETURN(infocob->codcob,{|| NOMBRE},1,.F.))
               endif
               if !empty(infoCob->porque)
                  ? "      motivo:",infoCob->porque
               endif
               senInfo:= .f.
               if !empty(infoCob->Informe1)
                  ? "      D",infoCob->Informe1
                  seninfo:= .t.
               endif
               if !empty(infoCob->Informe2)
                  ? "      D",infoCob->Informe2
                  senInfo:= .t.
               endif
               if !empty(infoCob->Informe3)
                  ? "      D",infoCob->Informe3
                  senInfo:= .t.
               endif
               if senInfo
                  ? "      D",infoCob->fecInfo
               endif
               senInfo:= .f.
               if !empty(infoCob->Informe1t)
                  ? "      T",infoCob->Informe1t
                  seninfo:= .t.
               endif
               if !empty(infoCob->Informe2t)
                  ? "      T",infoCob->Informe2t
                  senInfo:= .t.
               endif
               if !empty(infoCob->Informe3t)
                  ? "      T",infoCob->Informe3t
                  senInfo:= .t.
               endif
               if senInfo
                  ? "      T",infoCob->fecInfot
               endif
            endif
         endif
         infoCob->(dbSkip())
      endDo
      Eject
      EndPrn()
      if _xp>0
         endproceso(,_xp)
      endif
   EndDo
   Restore Screen From Scr
Return

Function ctrldesde(titu,desde)
   local up:= ctod("")
   local uc:= ctod("")
   local dCierreAct
   local dCierreAnt
   local dCierreNext
   local xmora
   /*
CUPONES1.NTX  >>>>  STR(TITULAR)
CTA_TAR1.NTX  >>>>  STR(TITULAR)+DTOS(FECMOV)
CUP_ITE2.NTX  >>>>  STR(NROCUPON)+STR(ANO)+STR(MES)
LIQUIDA2.NTX  >>>>  STR(TITULAR)+STR(ANO)+STR(MES)
*/
   /*
cup_item->(dbSetOrder(2))
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbSeek(str(titu+1,8),.t.))
cta_tarj->(dbSkip(-1))
while cta_tarj->(!bof() .and. titular==titu)
   if cta_tarj->codint==2 .and. empty(up)
      up:= cta_tarj->fecmov
   endif
   if cta_tarj->codint==1 .and. empty(uc)
      cup_item->(dbSeek(str(cta_tarj->cupon),.f.))
      uc:= cup_item->(atod({01,mes,ano}))
      exit
   endif
   cta_tarj->(dbSkip(-1))
   work()
enddo
if up>uc
   desde:= strzero(month(up),2)+"/"+strzero(year(up),4)
else
   desde:= strzero(month(uc),2)+"/"+strzero(year(uc),4)
endif
*/
   GetCAnt()
   if cierres->(!bof())
      dCierreAct:= cierres->feccierre
      dCierreAnt:= nCierre(dCierreAct,-1)
      dCierreNext:= nCierre(dCierreAct,1)
   else
      Error("Error en archivo de cierres")
      Return
   endif
   xmora:= GetMoraTarj(titu,dCierreNext,dCierreAct,.t.)
   desde:= strzero(month(incmonth(myDate(),-xmora)),2)+"/"+strzero(year(incmonth(myDate(),-xmora)),4)
return .t.


Function getTasaTar(fecha)
   if fecha==nil
      rta:= param->tasa_tar
   else
      if fecha<ctod('21/05/97')
         rta:= 0.10
      else
         rta:= param->tasa_tar
      endif
   endif
Return rta

Function xTituRes(h,forzado,xsaldo,xvenc,xfecjuicio,xfeccierre,xdsaldo,imprime)
   if h==1 .or. prow()>50 .or. forzado
      if xfeccierre < xfecjuicio
         if imprime
            /*
         if h>1 .or. forzado
            eject
         endif
         ?
         ?
         ? nExpande("Facil S.A."),nComprime("                                       Av. Olmos 20 2§ Subsuelo Local A,B y C - Cordoba - Argentina")
         ? Space(30),                                                nComprime("          Tel.: 351-5551330 - Email: facil@powernet.net.ar")
         ? "---------------------------------------------------------------------------"
         ? nNegrita("Pr‚stamos personales")
         ?
         ?
         mae_cli->(cmpReturn(tarjetas->titular,,1,.f.))
         ? "CLIENTE:",mae_cli->nombre
         ?? "  VENCIMIENTO:",xvenc
         ? "DNI....:",tarjetas->titular
         ? "TARJETA:",tarjetas->ntarj
         ? "DOMICILIO:",mae_cli->domicilio
         ? "BARRIO   :",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
         ? "LOCALIDAD:",mae_cli->localidad
         ? "C.POSTAL :",mae_cli->codpost
         ?
         ? "-------------------------------------------------------------------------"
         ? "  FECHA    DESCRIPCION           MONTO $  MONTO U$S    SALDO $  SALDO U$S"
         ? "-------------------------------------------------------------------------"
              //                          1234567890 1234567890 1234567890 1234567890
         ? "          SALDO ANTERIOR                           ",str(xsaldo,10,2),str(xdsaldo,10,2)
         h++
         */
         endif
      else
         claus:= .t.
      endif
   endif
Return

Function Filtro(fec,desde,hasta)
   Local ok:= .f.
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fec,.t.))
   if desde<>nil
      ok:= rangos(cierres->(atod({01,mes,ano})),desde,hasta)
   else
      ok:= .t.
   endif
Return ok

Function codint(x)
   local rta
   do case
      case x==3
         rta:= 200
      case x==4
         rta:= 100
         otherwise
         rta:= x
   endCase
Return rta

Function DescCodint(x,narea)
   rta:= space(20)
   do case
      case x==50
         rta:= "Pago en Legales"
      case x==99
         rta:= "Cupon "+Str((nArea)->nrocupon)+"("+AllTrim(Str((nArea)->cuota))+"/"+AllTrim(Str((nArea)->ncuota))+")"
      case x==10
         rta:= "Rec.Gastos"
      case x==2
         rta:= "Pago en C.A."
      case x==9
         rta:= "Saldo Inicial"
      case x==3
         rta:= "Sellados"
      case x==4
         rta:= "Exceso"
      case x==5
         rta:= "Int. Punitorios"
      case x==7
         rta:= "Deb.Automaticos"
      case x==6
         rta:= "Int. Punitorios"
      case x==8
         rta:= "Gastos"
   endCase
Return PadR(rta,20,'.')

Function enqueAbo(xAbo,xfec,xcodop,xnrocred,xtitu)
   local rta:= 0
   if xtitu==nil
      if xabo==nil
         xabo:= 0
         if en_ajc(xcodop,xnrocred)
            xabo:= caj_cred->abogado
         endif    	
      endif
      //credito
      cam_abo->(dbSetOrder(2))
      if cam_abo->(dbSeek(xcodop+str(xnrocred,10),.f.))
         rta:= cam_abo->abogant
         while cam_abo->(!Eof() .and. codop==xcodop .and. nrocred==xnrocred .and. fecha<=xfec)
            rta:= cam_abo->abognue
            cam_abo->(dbSkip())
         enddo
      endif
   else
      //tarjeta
      if xabo==nil
         xabo:= 0
         if en_ajt(xtitu)
            xabo:= caj_tarj->abogado
         endif    	
      endif
      cam_abo->(dbSetOrder(1))
      if cam_abo->(dbSeek(str(xtitu,8),.f.))
         rta:= cam_abo->abogant
         while cam_abo->(!Eof() .and. titular==xtitu .and. fecha<=xfec)
            rta:= cam_abo->abognue
            cam_abo->(dbSkip())
         enddo
      endif
   endif
   if rta==0
      rta:= xabo
   endif
Return rta
