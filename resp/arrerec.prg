
carred()
nUse("Rec_Fac",{},.f.,.f.)
dbGoTop()
While !Eof()
   xRec:= Rec_Fac->Recibo
   if "B"$Left(xRec,2)
      if left(xRec,1)=="B"
         xRec:= "F"+substr(xRec,2)
      else
         xRec:= left(xRec,1)+"F"+substr(xRec,3)
      endif
      Rec_Fac->Recibo := xRec
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("cta_cte",{},.f.,.f.)
dbGoTop()
While !Eof()
   xRec:= Cta_Cte->Recibo
   if "B"$Left(xRec,2)
      if left(xRec,1)=="B"
         xRec:= "F"+substr(xRec,2)
      else
         xRec:= left(xRec,1)+"F"+substr(xRec,3)
      endif
      Cta_Cte->Recibo := xRec
   endif
   xFac:= Cta_Cte->Factura
   if "B"$Left(xFac,2)
      if left(xFac,1)=="B"
         xFac:= "F"+substr(xFac,2)
      else
         xFac:= left(xFac,1)+"F"+substr(xFac,3)
      endif
      Cta_Cte->Factura := xFac
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo


nUse("cta_tarj",{},.f.,.f.)
dbGoTop()
While !Eof()
   xRec:= Cta_tarj->NROREC
   if "B"$Left(xRec,2)
      if left(xRec,1)=="B"
         xRec:= "F"+substr(xRec,2)
      else
         xRec:= left(xRec,1)+"F"+substr(xRec,3)
      endif
      Cta_tarj->NROREC := xRec
   endif
   xFac:= Cta_tarj->NROLIQ
   if "B"$Left(xFac,2)
      if left(xFac,1)=="B"
         xFac:= "F"+substr(xFac,2)
      else
         xFac:= left(xFac,1)+"F"+substr(xFac,3)
      endif
      Cta_tarj->NROLIQ := xFac
   endif
   if cta_tarj->cupon>0
      cta_tarj->cupon:= -cta_tarj->cupon
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("ImpuPago",{},.f.,.f.)
dbGoTop()
While !Eof()
   xRec:= ImpuPago->Recibo
   if "B"$Left(xRec,2)
      if left(xRec,1)=="B"
         xRec:= "F"+substr(xRec,2)
      else
         xRec:= left(xRec,1)+"F"+substr(xRec,3)
      endif
      ImpuPago->Recibo := xRec
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo


nUse("Reci_anu",{},.f.,.f.)
dbGoTop()
While !Eof()
   xRec:= Reci_anu->Recibo
   if "B"$Left(xRec,2)
      if left(xRec,1)=="B"
         xRec:= "F"+substr(xRec,2)
      else
         xRec:= left(xRec,1)+"F"+substr(xRec,3)
      endif
      Reci_anu->Recibo := xRec
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("moracpag",{},.f.,.f.)
dbGoTop()
While !Eof()
   xRec:= moracpag->Recibo
   if "B"$Left(xRec,2)
      if left(xRec,1)=="B"
         xRec:= "F"+substr(xRec,2)
      else
         xRec:= left(xRec,1)+"F"+substr(xRec,3)
      endif
      moracpag->Recibo := xRec
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("morapag",{},.f.,.f.)
dbGoTop()
While !Eof()
   xRec:= morapag->Recibo
   if "B"$Left(xRec,2)
      if left(xRec,1)=="B"
         xRec:= "F"+substr(xRec,2)
      else
         xRec:= left(xRec,1)+"F"+substr(xRec,3)
      endif
      morapag->Recibo := xRec
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("mae_cred",{},.f.,.f.)
dbGoTop()
While !Eof()
   xFac:= mae_cred->Factura
   if "B"$Left(xFac,2)
      if left(xFac,1)=="B"
         xFac:= "F"+substr(xFac,2)
      else
         xFac:= left(xFac,1)+"F"+substr(xFac,3)
      endif
      mae_cred->Factura := xFac
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("fact_anu",{},.f.,.f.)
dbGoTop()
While !Eof()
   xFac:= fact_anu->Factura
   if "B"$Left(xFac,2)
      if left(xFac,1)=="B"
         xFac:= "F"+substr(xFac,2)
      else
         xFac:= left(xFac,1)+"F"+substr(xFac,3)
      endif
      fact_anu->Factura := xFac
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("liquida",{},.f.,.f.)
dbGoTop()
While !Eof()
   xFac:= liquida->nroliq
   if "B"$Left(xFac,2)
      if left(xFac,1)=="B"
         xFac:= "F"+substr(xFac,2)
      else
         xFac:= left(xFac,1)+"F"+substr(xFac,3)
      endif
      liquida->nroliq := xFac
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo


nUse("cup_item",{},.f.,.f.)
dbGoTop()
While !Eof()
   xFac:= cup_item->nroliq
   if "B"$Left(xFac,2)
      if left(xFac,1)=="B"
         xFac:= "F"+substr(xFac,2)
      else
         xFac:= left(xFac,1)+"F"+substr(xFac,3)
      endif
      cup_item->nroliq := xFac
   endif
   if cup_item->nrocupon>0
      cup_item->nrocupon:= -cup_item->nrocupon
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("cupones",{},.f.,.f.)
dbGoTop()
While !Eof()
   if cupones->nrocupon>0
      cupones->nrocupon:= -cupones->nrocupon
   endif
   if cupones->nropago>0
      cupones->nropago:= -cupones->nropago
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

nUse("pagos",{},.f.,.f.)
dbGoTop()
While !Eof()
   if pagos->nropago>0
      pagos->nropago:= -pagos->nropago
   endif
   if pagos->nrofact>0
      pagos->nrofact:= -pagos->nrofact
   endif
   dbSkip()
   say(str(recno()),10,10)
EndDo

