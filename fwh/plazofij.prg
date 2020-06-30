#include "print.ch"

Procedure CargaPlazoFijo()
Local scr:= SaveScreen()
Local nPF:= 0
Local cCodBan:= space(3)
Local dVencim:= myDate()
Local nImpo:= 0
Local nIntGan:= 0
Local nEfec:= 0

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   cCH:= space(10)
   aChProp:= {}
   nChProp:= 0
   cCta:= "810       "
   nRecu(5,5,20,70)
   @ 6,06 Say "        Banco:" Get cCodBan  Picture "@!" valid ayuBco2(@cCodBan)
   @ 7,06 Say "Nº Plazo Fijo:" Get nPF      Picture "9999999999" Valid !Empty(nPF) .and. !plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.))
   @ 8,06 Say "  Vencimiento:" Get dVencim  Valid dVencim>myDate()
   @ 9,06 Say "Importe Depo.:" Get nImpo    Picture "9999999.99" Valid nImpo>0
   @10,06 Say "  Int.Ganados:" Get nIntGan  Picture "9999999.99" Valid nIntGan>=0
   Read
   if lastkey()==27
      exit
   endif
   @11,06 Say "        Total: "+str(nImpo+nIntGan,10,2)
   if Confirm("Confirma Datos",{"Si","No"})==1
      //volver a confirmar numero de plazo fijo
      if !plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.))
         plazofij->(ndbAppend())
         plazofij->fecha:= myDate()
         plazofij->id := npf
         plazofij->bco:= cCodBan
         plazofij->vto:= dVencim
         plazofij->Importe:= nImpo
         plazofij->IntGan:= nIntGan
         plazofij->userid:= n_userid()
         plazofij->(dbunlock())
         plazofij->(dbcommit())
      else
         Error("Plazo Fijo ya Registrado")
      endif
   endif
enddo
Restore Screen From Scr
Return

Procedure CobrPlazoFijo()
Local scr:= SaveScreen()
Local nPF:= 0
Local cCodBan:= space(3)
Local dVencim:= myDate()
Local nImpo:= 0
Local nIntGan:= 0
Local nRetGan:= 0
Local nCobrado:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,20,70)
   @ 6,06 Say "        Banco:" Get cCodBan  Picture "@!" valid ayuBco2(@cCodBan)
   @ 7,06 Say "Nº Plazo Fijo:" Get nPF      Picture "9999999999" Valid !Empty(nPF) .and. plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.)) .and. empty(plazofij->feccob)
   @ 8,06 Say "  Vencimiento:" Get dVencim  when {|| dVencim:= plazofij->vto,.f.}
   @ 9,06 Say "      Importe:" Get nImpo    Picture "9999999.99" when {|| nImpo:= plazofij->importe,.f.}
   @10,06 Say "  Int.Ganados:" Get nIntGan  Picture "9999999.99" when {|| nIntGan:= plazofij->intgan,.f.}
   @11,06 Say " Ret.G.P.Fijo:" Get nRetGan  Picture "9999999.99" Valid nRetGan>=0 .and. nRetGan<=nImpo+nIntGan
   @12,06 Say "      Cobrado:" Get nCobrado Picture "9999999.99" when {|| nCobrado:= nImpo+nIntGan-nRetGan,.f.}
   Read
   if lastkey()==27
      exit
   endif
   if dVencim<myDate()
      Error("Plazo Fijo no vencido")
   endif
   if nRetGan>nIntGan
      Error("Retencion de Ganancias P.F.","Mayor que interes ganado")
   endif
   if Confirm("Confirma Datos",{"Si","No"})==1
      //volver a confirmar numero de plazo fijo
      if plazofij->(cmpreturn(cCodBan+Str(nPF,10),,1,.f.))
         if empty(plazofij->feccob)
            plazofij->(nRLock())
            plazofij->feccob := myDate()
            plazofij->retgan := nRetGan
            plazofij->cobuserid:= n_userid()
            plazofij->(dbunlock())
            plazofij->(dbcommit())
         else
            Error("Plazo Fijo ya Cobrado")
         endif
      else
         Error("Plazo Fijo no encontrado")
      endif
   endif
enddo
Restore Screen From Scr
Return

Procedure lstPlazoFijo()
Local scr:= saveScreen()
xfec1:= xfec2:= myDate()
While .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1 Valid !empty(xfec1)
   @ 7,6 Say "      hasta:" get xfec2 Valid xfec2>=xfec1
   read
   if lastkey()==27
      exit
   endif
   h:= 1
   StartPrn(,1)
   titPF(@h)
   ?
   ? nNegrita("DEPOSITOS PLAZO FIJO")
   ?
   xtot1:= xtot2:= 0
   plazofij->(dbSetOrder(2))
   plazofij->(dbSeek(dtos(xfec1),.t.))
   while plazofij->(!eof() .and. fecha<=xfec2)
      titPF(@h)
      setcomp(.t.)
      ? plazofij->fecha,;
        BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
        plazofij->bco,;
        plazofij->id,;
        plazofij->vto,;
        plazofij->importe,;
        plazofij->intgan,;
        space(19),;
        str(plazofij->(importe+intgan),10,2)
      setcomp(.f.)
      xtot1+= plazofij->importe
      xtot2+= plazofij->intgan
      plazofij->(dbSkip())
   enddo
   setComp(.t.)
   ? "                          Total de depositos    ",str(xtot1,10,2),str(xtot2,10,2),space(19),str(xtot1+xtot2,10,2)
   setComp(.f.)
   ?
   ? nNegrita("COBRANZA DE PLAZO FIJO")
   ?
   xtot1:= xtot2:= xtot3:= 0
   plazofij->(dbSetOrder(3))
   plazofij->(dbSeek(dtos(xfec1),.t.))
   while plazofij->(!eof() .and. feccob<=xfec2)
      titPF(@h)
      setcomp(.t.)
      ? plazofij->fecha,;
        BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
        plazofij->bco,;
        plazofij->id,;
        plazofij->vto,;
        plazofij->importe,;
        plazofij->intgan,;
        plazofij->feccob,;
        plazofij->retgan,;
        str(plazofij->(importe+intgan-retgan),10,2)
      setcomp(.f.)
      xtot1+= plazofij->importe
      xtot2+= plazofij->intgan
      xtot3+= plazofij->retgan
      plazofij->(dbSkip())
   enddo
   setComp(.t.)
   ? "                          Total de cobranzas    ",str(xtot1,10,2),str(xtot2,10,2),space(8),str(xtot3,10,2),str(xtot1+xtot2-xtot3,10,2)
   setComp(.f.)
   ?
   ? nNegrita("VENCIMIENTOS DE PLAZO FIJO DIA:"+dtoc(myDate()))
   ?
   xtot1:= xtot2:= 0
   plazofij->(dbSetOrder(4))
   plazofij->(dbSeek(dtos(myDate()),.t.))
   while plazofij->(!eof() .and. vto<=myDate())
      titPF(@h)
      setcomp(.t.)
      ? plazofij->fecha,;
        BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
        plazofij->bco,;
        plazofij->id,;
        plazofij->vto,;
        plazofij->importe,;
        plazofij->intgan,;
        space(19),;
        str(plazofij->(importe+intgan),10,2)
      setcomp(.f.)
      xtot1+= plazofij->importe
      xtot2+= plazofij->intgan
      plazofij->(dbSkip())
   enddo
   setComp(.t.)
   ? "                          Total de vencimientos ",str(xtot1,10,2),str(xtot2,10,2),space(19),str(xtot1+xtot2,10,2)
   setComp(.f.)
   eject
   EndPrn()
enddo
restore screen from scr
Return

Procedure titPF(h,st)
ifnil(@st,"PLAZOS FIJOS")
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(EMPRESA)
   ?
   ? "INFORME DE "+st+"  PERIODO:",xfec1,xfec2,"FECHA DE EMISION:",myDate(),"Hoja:",str(h++,3)
   ?
   if st=="PLAZOS FIJOS"
      setComp(.t.)
      ? "  FECHA  BANCO           COD  Nº P.FIJO   VTO       IMPORTE   INT.GAN. FEC.COB.    RETENC.      TOTAL"
      ? "-----------------------------------------------------------------------------------------------------"
       //12345678 123456789012345 123 1234567890 12345678 1234567890 1234567890 12345678 1234567890 1234567890
      setComp(.f.)
   endif      
endif
