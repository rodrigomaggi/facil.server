carred(.f.)

Select Cupones
dbSetOrder(2)

Select Cup_Item
dbSetOrder(3)  //STR(TITULAR)+STR(ANO)+STR(MES)

Select caj_tarj
dbGoTop()

While !Eof()
   //dividir el monto del pase en capital interes
   xtitu:= titular
   /*
   ej el iva se saca el 10 de Noviembre sobre el mes de octubre
   es decir que una persona que paso a EJ el 14 de Noviembre
   las cuotas que vencen desde octubre para adelante no salen en el libro
   se tienen que dejar a cuenta de futuros pagos en B3
   si paso el 15 de noviembre la cuota de octubre entro y la que no sale es la
   de noviembre en adelante
   es decir la fecha de corte es el 14 de cada mes
   */
   xFecIva:= fstday(caj_tarj->fecha)
   if day(caj_tarj->FECHA)<=14
      xFecIva:= fstday(xFecIva-1)
   endif
   tInt:= 0
   tIva:= 0
   Cup_Item->(dbSeek(str(xtitu,8)+str(year(xFecIva),4)+str(month(xFecIva),2),.t.))
   While Cup_Item->(!Eof() .and. titular==xtitu)
      if cupones->(dbSeek(cup_item->nrocupon,.f.))
         if (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^99^100^106^")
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
   Caj_tarj->(nrlock())
   Caj_tarj->IntNoDev:= tInt
   Caj_tarj->(dbunlock())
   Caj_tarj->(dbSkip())
   work()
EndDo

Select aj_tarj
dbSetOrder(1) //STR(TITULAR)+DTOS(FECMOV)
Select cta_tarj
dbSetOrder(1) // STR(TITULAR)+DTOS(FECMOV)
Select Caj_tarj
dbGoTop()
While !Eof()
   if Caj_tarj->IntNoDev>0
      tAImpu:= Caj_tarj->IntNoDev
      //restar los montos cobrados en recibos B3
      cta_tarj->(dbSeek(str(caj_tarj->titular)+'20001001',.t.))
      While cta_tarj->(!Eof() .and. titular==caj_tarj->titular)
         if (cta_tarj->codint==2 .or. cta_tarj->codint==10) .and. left(cta_tarj->nrorec,2)=="B3"
            if cta_tarj->(haber-debe)>tAImpu
               //imputo solo lo que queda
               impuinte->(ndbAppend())
               impuinte->fecha:= cta_tarj->fecmov
               impuinte->recibo:= cta_tarj->nrorec
               impuinte->titular:= cta_tarj->titular
               impuinte->monto:= tAImpu
               tAImpu:= 0
               exit
            else
               //imputo el total del recibo
               impuinte->(ndbAppend())
               impuinte->fecha:= cta_tarj->fecmov
               impuinte->recibo:= cta_tarj->nrorec
               impuinte->titular:= cta_tarj->titular
               impuinte->monto:= cta_tarj->(haber-debe)
               tAImpu-= cta_tarj->(haber-debe)
               if tAImpu<=0
                  exit
               endif
            endif
         endif
         cta_tarj->(dbSkip())
      Enddo
      if tAImpu>0
         //restar los montos cobrados en recibos B3
         aReci:= {}
         aj_tarj->(dbSeek(str(caj_tarj->titular)+'20001001',.t.))
         While aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
            if aj_tarj->recibo>0
               xpos:= aScan(aReci,{|x| x[1]==aj_tarj->recibo})
               if xpos==0
                  aAdd(aReci,{aj_tarj->recibo,0,0,aj_tarj->fecmov})
                  xpos:= len(aReci)
               endif
               do case
                  case aj_tarj->codint==2
                     // pagos
                     aReci[xpos,3]+= aj_tarj->(haber-debe)
                  case aj_tarj->codint==3 .and. (empty(caj_tarj->fec2) .or. caj_tarj->fec2>aj_tarj->FecMov)
                     // gastos judi
                     aReci[xpos,2]+= abs(aj_tarj->(debe-haber))
                  case aj_tarj->codint==4
                     // descuentos
                     aReci[xpos,2]-= abs(aj_tarj->(debe-haber))
                  case aj_tarj->codint==5 .and. (empty(caj_tarj->fec2) .or. caj_tarj->fec2>aj_tarj->FecMov)
                     // recargos
                     aReci[xpos,2]+= abs(aj_tarj->(debe-haber))
                  case aj_tarj->codint==7
                     // intereses
                     aReci[xpos,2]+= abs(aj_tarj->(debe-haber))
                  case aj_tarj->codint==9 .and. (empty(caj_tarj->fec2) .or. caj_tarj->fec2>aj_tarj->FecMov)
                     // gastos
                     aReci[xpos,2]+= abs(aj_tarj->(debe-haber))
               endcase
            endif
            aj_tarj->(dbSkip())
         EndDo
         For i:= 1 to len(aReci)
            tCap:= aReci[i,3]-aReci[i,2]
            if tCap>0
               if tCap>tAImpu
                  //imputo solo lo que queda
                  impuinte->(ndbAppend())
                  impuinte->fecha:= aReci[i,4]
                  impuinte->recibo:= "B3-"+alltrim(str(aReci[i,1]))
                  impuinte->titular:= caj_tarj->titular
                  impuinte->monto:= tAImpu
                  tAImpu:= 0
                  exit
               else
                  //imputo el total del recibo
                  impuinte->(ndbAppend())
                  impuinte->fecha:= aReci[i,4]
                  impuinte->recibo:= "B3-"+alltrim(str(aReci[i,1]))
                  impuinte->titular:= caj_tarj->titular
                  impuinte->monto:= tCap
                  tAImpu-= tCap
                  if tAImpu<=0
                     exit
                  endif
               endif
            endif
         EndFor
      endif
   endif
   dbSkip()
EndDo

