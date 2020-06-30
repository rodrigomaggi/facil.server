cls
carred()
fecvenc:= date()
importe:= 0
tasa:= 0
gastos:= 0
While .t.
   nrecu(5,5,14,70,"COTIZACION DE CHEQUES")
   @ 8,6 Say "Fecha de Vencimiento:" Get fecvenc
   @ 9,6 Say "Importe del cheque..:" Get Importe Picture "999999999.99"
   @10,6 Say "Tasa de interes men.:" Get tasa    Picture "99999.999999"
   @11,6 Say "Gastos..............:" Get gastos  Picture "999999999.99"
   Read
   if lastkey()==27
      exit
   endif
   @12,6 Say "Dias................: "+Str(fecvenc-date(),5)
   @13,6 Say "Neto................: "+Str(Importe/(1+((tasa/100/30) * (fecvenc-date()))),10,2)
   ninkey(50)
endDo

