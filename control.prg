carred(.f.)
   dFecPres1:= ctod('22/10/98')
   dFecPres2:= ctod('21/11/98')
   dComercio := 99999
   cup_item->(dbSetOrder(2))
   //CUP_ITE2.NTX  >>>>  STR(NROCUPON)+STR(ANO)+STR(MES)
   cupones->(ordSetFocus(4))
   cupones->(cmpreturn(dtos(dfecpres1),,4,.t.))
   while cupones->(!Eof() .and. FecPres<=dFecPres2)
      //buscar si tiene algun vencimiento en 12/98
      if caj_tarj->(dbSeek(cupones->titular,.f.))
         Error(cupones->(STR(NROCUPON)))
      endif
      if !cup_item->(dbSeek(cupones->(STR(NROCUPON))+STR(1998,4)+STR(12,2),.f.))
         Error(cupones->(STR(NROCUPON)))
      endif
      cupones->(dbSkip())
      work()
   endDo
   select cupones
   set order to 2
   //CUPONES2.NTX  >>>>  NROCUPON
   select cup_item
   set order to 1
   //CUP_ITE1.NTX  >>>>  STR(ANO)+STR(MES)
   dbSeek('199812',.f.)
   while !Eof() .and. ano==1998 .and. mes==12
      if cup_item->cuota==1
         if !cupones->(dbseek(cup_item->nrocupon,.f.))
            Error(cup_item->(STR(NROCUPON)))
         else
            if !Rangos(cupones->fecPres,dFecPres1,dFecPres2)
               Error(cup_item->(STR(NROCUPON)))
            endif
         endif
      endif
      dbskip()
   enddo
