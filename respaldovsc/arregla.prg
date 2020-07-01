carred(.f.)

Select Aj_Tarj
dbSetOrder(1) //STR(TITULAR)+DTOS(FECMOV)

Select CTA_TARJ
dbSetOrder(1)  //STR(TITULAR)+DTOS(FECMOV)

Select caj_tarj
dbGoTop()

While !Eof()
   xtitu:= titular
   tpagos:= 0
   tinteres:= 0
   tintliq:= 0
   tDescu:= 0
   if Caj_tarj->IntNoDev>0
      Tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
      fHasta:= fstday(caj_tarj->fecha)

      xxPagos:= PagosTarj(Tarjetas->TITULAR,fHasta,fDesde-1)
      if xxPagos>0
         liquida->(ordSetFocus(2))
         liquida->(dbseek(str(tarjetas->titular)+Str(year(fDesde),4)+Str(month(fDesde),2),.f.))
         liquida->(ordSetFocus(1))
         if liquida->titular==tarjetas->titular
            if xmodo==1
               SetComp(.t.)
               ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                 Str(liquida->(INTERESCOB+INTERESES)/1.21,10,2),;
                 Str(liquida->GASTOS/1.21,10,2),;
                 Str(liquida->EXCESO/1.21,10,2),;
                 Str(liquida->(INTERESCOB+INTERESES+GASTOS+EXCESO)/1.21*.21,10,2),;
                 Str(liquida->(INTERESCOB+INTERESES+GASTOS+EXCESO),10,2)
               SetComp(.f.)
            else
               SetComp(.t.)
               ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                 Str(liquida->COMPRAS,10,2),;
                 Str(liquida->SELLADOS,10,2),;
                 Str(liquida->(INTERESCOB+INTERESES),10,2),;
                 Str(liquida->GASTOS,10,2),;
                 Str(liquida->EXCESO,10,2)
               SetComp(.f.)
            endif
            xCANT_TARJ++
            xEXCESO+=liquida->EXCESO
            xCOMPRAS+=liquida->COMPRAS
            xSELLADOS+=liquida->SELLADOS
            xINTERESCOB+=liquida->INTERESCOB
            xINTERESES+=liquida->INTERESES
            xSALD_ACT+=liquida->SALD_ACT
            xGASTOS+=liquida->GASTOS
            tPagos+= xxPagos
         endif
      endif
   EndIf
   Caj_tarj->(dbSkip())
   work()
EndDo
