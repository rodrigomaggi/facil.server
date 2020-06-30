Function CalcuTarj(fCierre,xDeuda,fecjuicio,resdesde,reshasta)
// para calcular los pagos a cuenta
// y para calcular la fecha de cierre del ultimo mov. cupon o pago
local fultpagoe:=fultpago:= fultcupon:= xFec:= ctod(''),xSaldo:= 0,fv,fc,ccav:= .f.,aStru:= {},tmp,nArea,ca:= select()
   claus:= .f.
   sencl:= .t.
   aStru:={}
   aAdd(aStru,{"fecha","D",8,0})
   aAdd(aStru,{"codint","N",2,0})
   aAdd(aStru,{"debe","N",12,2})
   aAdd(aStru,{"haber","N",12,2})
   aAdd(aStru,{"saldo","N",12,2})
   aAdd(aStru,{"nrocupon","N",7,0})
   aAdd(aStru,{"cuota","N",2,0})
   aAdd(aStru,{"ncuota","N",2,0})
   tmp:= GetNomDbfAux("cta")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.,.t.)
   nArea:= select()
   index on dtos(fecha)+str(codint)+str(nrocupon)+str(cuota) to (left(tmp,8))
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
         case cta_tarj->codint==11
            exit
         case cta_tarj->codint!=11
            (nArea)->(ndbAppend())
            replace (narea)->fecha  with cta_Tarj->fecalt
            replace (narea)->codint with cta_Tarj->codint
            replace (narea)->haber  with cta_tarj->haber
            replace (narea)->debe  with cta_tarj->debe
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   ful:= cierres->feccierre
   cierres->(dbSetOrder(1))
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(3))
   cup_item->(dbSeek(str(tarjetas->titular),.f.))
   while cup_item->(!Eof() .and. titular==tarjetas->titular)
      cupones->(dbSeek(cup_item->nrocupon,.f.))
      if cierres->(dbSeek(cup_item->(str(ano)+str(mes)),.f.))
         cierres->(dbSkip(-1))
         fc:= cierres->feccierre
         if fc>min(ful,FecJuicio)
            fc:= min(ful,FecJuicio) // ctod('31/12/99')
         endif
      else
         fc:= min(ful,FecJuicio) // ctod('31/12/99')
      endif
      (nArea)->(ndbAppend())
      replace (narea)->fecha    with fc
      replace (narea)->codint   with 99
      replace (narea)->debe     with cupones->impCuota
      replace (narea)->nrocupon with cupones->nrocupon
      replace (narea)->cuota    with cup_item->cuota
      replace (narea)->ncuota   with cupones->cuotas
      cup_item->(dbskip())
   endDo
   xsaldo:= 0
   fultliq:= ctod('')
   //busco ultima liquidacion
   select (narea)
   go top
   while !eof()
      if str(codint)$"^ 3^ 4^ 5^ 7^"
         if fecha>fultliq
            fultliq:= fecha
         endif
      endif
      skip
   endDo
   go top
   while !eof() .and. fecha<=fultliq
      xsaldo+= debe-haber
      skip
   endDo
   ///// en este punto xsaldo tiene el saldo del ultimo resumen que sale por sistema de fama
   ///// ahora tengo que incorporar los resumenes hasta el pase a judiciales
   fliq:= fultliq
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fliq,.f.))
   cierres->(dbSkip())
   While cierres->(!Eof() .and. feccierre<=ful)
      // sumar intereses, sellados
      dfeccierre:= min(cierres->feccierre,FecJuicio)
      cierres->(dbSkip(-1))
      if cierres->(!bof())
         xCierreAnt:= cierres->FECCIERRE
         xVencAnt:=   cierres->FECVENC
         cierres->(dbSkip())
      else
         xCierreAnt:= ctod('')
         xVencAnt:=   ctod('')
      endif
      xPagosAnt:= 0
      xSald_ant:= xSaldo
      xIntCob:= 0
      xOtrosGastos:= 0
      xDescuTarj:= 0
      xAjuste:= 0
      xCompras:= 0
      xInter:= 0
      Select (nArea)
      dbSeek(dtos(xCierreAnt+1),.t.)
      fultpago:= xCierreAnt
      aDat:= {}
      While (nArea)->(!Eof() .and. fecha<=dFecCierre)
         do case
            case codint==2 .or. codint==10 .or. codint==50 //pagos
               Inter:= 0
               if fecha>xVencAnt .and. Round(xSaldo,2)>0
                  xdias:= fecha-fUltPago
                  Inter:=Round(xSaldo*(getTasaTar(fecha)/30*xDias),2)
                  xSaldo+=Inter
                  fUltPago:= Fecha
                  xInter+= Inter
               endif
               xSaldo-= Round(Haber-Debe,2)
               if Inter<>0
                  aAdd(aDat,{fecha,Inter,6})
               EndIf
            case CodInt==8 //gastos
               xOtrosGastos+=Round(Debe-Haber,2)
               xSaldo+= Round(Debe-Haber,2)
            case codint==99
               xCompras+= Round(Debe-Haber,2)
               xSaldo+= Round(Debe-Haber,2)
            OtherWise
               xSaldo+= Round(Debe-Haber,2)
         endcase
         Skip
      EndDo
      Inter:= 0
      if Round(xSaldo,2)>0 .and. xVencAnt<=date()
         xdias:= min(dFecCierre,date())-fUltPago
         Inter:= Round(xSaldo*(getTasaTar(min(dFecCierre,date()))/30*xdias),2)
         xInter+= Inter
         xSaldo+= Inter
      endif
      hSellados:= Round((xCompras+xInter+xOtrosGastos)*param->sellado,2)
      xSaldo+= hSellados
      //agregar los datos en la cuenta corriente
      For I:= 1 to len(aDat)
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with aDat[i,1]
         replace (narea)->codint with aDat[i,3]
         replace (narea)->debe   with aDat[i,2]
      EndFor
      if hSellados<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 3
         replace (narea)->debe   with hSellados
      endif
      if Inter<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 7
         replace (narea)->debe   with Inter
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
      if codint==99
         //compras
         fultcupon:= fecha
      endif
      if codint==2 .or. codint==50 .or. codint==10
         fultpago:= fecha
      endif
      if str(codint)$"^ 3^ 4^ 5^ 7^"
         fultliq:= fecha
      endif
      dbskip()
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   cierres->(dbSkip(-1))
   ultres:= cierres->fecCierre
   if fultcupon==ctod('31/12/99')
      //significa que hay cupones que no entraron aun
      //incorporar estos cupones en la ultima liquidacion
      fultop:= ctod('31/12/99')
   else
      cierres->(dbSetOrder(2))
      cierres->(dbSeek(fultcupon+1,.t.))
      fultcupon:= cierres->feccierre
      fultop:= max(fultcupon,fultpago)
      cierres->(dbSeek(fultop,.t.))
      cierres->(dbSkip(2))
      if ultres>cierres->fecCierre
         ultres:= cierres->fecCierre
      else
         ultres:= FecJuicio
      endif
      fultop:= ultRes
   endif
   xSaldo:= 0
   Select (nArea)
   dbgoTop()
   While !Eof() .and. fecha<=fultop
      xSaldo+= debe-haber
      dbskip()
   EndDo
   fCierre:= ultres
   xDeuda:= xSaldo
   startPrint(,1)
   (nArea)->(dbGoTop())
   h:= 1
   xultsaldo:= 0
   xxxsaldo:= 0
   ppp:= .t.
   qqq:= .t.
   pvez:= .t.
   while (nArea)->(!Eof())
      if filtro(fecha,resdesde,reshasta)
         if pvez
            cierres->(dbSetOrder(2))
            ffff:= (nArea)->fecha
            cierres->(dbSeek(ffff,.t.))
            ffff:= cierres->fecCierre
            pvez:= .f.
         endif
         if (narea)->fecha>ffff
            qqq:= .f.
            ?? "",xxxsaldo
            ppp2:= .f.
            ffff:= (nArea)->fecha
            cierres->(dbSeek(ffff,.t.))
            ffff:= cierres->fecCierre
            ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
            xTituRes(@h,.t.,xxxsaldo,cierres->fecvenc,fecjuicio)
         endif
         if (narea)->fecha>fultop .and. ppp
            qqq:= .f.
            ?? "",xxxsaldo
            ? "袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴袴"
            ppp:= .f.
            exit
         endif
         qqq:= .t.
         xTituRes(@h,.f.,xxxsaldo,cierres->fecvenc,fecjuicio)
         xxxsaldo+= (narea)->(debe-haber)
         xultsaldo:= xxxsaldo
         if claus
            if (narea)->codint==99
               if sencl
                  sencl:= .f.
                  ? nNegrita("     CUOTAS VENCIDAS POR APLICAR CLAUSULA NUMERO DECIMOQUINTA")
               endif
               ? Space(8),DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
            else
               ? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
            endif
         else
            ? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
         endif
      else
         xxxsaldo+= (narea)->(debe-haber)
      endif
      (nArea)->(dbSkip())
   endDo
   if qqq
      ?? "",xultsaldo
   endif
   eject
   endprint()
   (nArea)->(nUse())
   fErase(tmp)
   fErase(left(tmp,8)+'.ntx')
   select (ca)
Return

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

Function xTituRes(h,forzado,xsaldo,xvenc,xfecjuicio)
if h==1 .or. prow()>50 .or. forzado
   if xvenc < xfecjuicio
      if h>1 .or. forzado
         eject
      endif
      ?
      ?
      ?
      ?
      ?
      ?
      mae_cli->(cmpReturn(tarjetas->titular,,1,.f.))
      ? "CLIENTE:",mae_cli->nombre
      /*
      if xvenc > xfecjuicio
         claus:= .t.
         if day(xfecjuicio)>10
            ?? "  VENCIMIENTO:",lstday(xfecjuicio)+10
         else
            ?? "  VENCIMIENTO:",fstday(xfecjuicio)+9
         endif
      else
      */
      ?? "  VENCIMIENTO:",xvenc
      *endif
      ? "DNI....:",tarjetas->titular
      ? "TARJETA:",tarjetas->ntarj
      ? "DOMICILIO:",mae_cli->domicilio
      ? "BARRIO   :",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "C.POSTAL :",mae_cli->codpost
      ?
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
      ? "  FECHA    DESCRIPCION              IMPORTE        SALDO              "
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
      ? "          SALDO ANTERIOR                     ",str(xsaldo,10,2)
      h++
   else
      claus:= .t.
   endif
endif
Return
