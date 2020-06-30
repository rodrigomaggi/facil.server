
Function chtStatus()
Local rta:= 0
/*  1 -> en cartera
    2 -> en transito
    3 -> egresado
    4 -> devuelto
    5 -> recuperado
*/
if empty(cheq_ter->egreso_che)
   /* solo puede estar en cartera */
   if cheq_Ter->dev_che
      rta:= 4
   else
      rta:= 1
   endif
else
   if !cheq_Ter->dev_che
      //opciones validas 2 o 3
      //busco la orden de pago y me fijo si esta confirmada
      if opago->(dbSeek(cheq_Ter->nro_op,.f.))
         if empty(opago->fecegr)
            rta:= 2
         else
            rta:= 3
         endif
      else
         rta:= 3
      endif
   else
      if cheq_ter->nrodeop==1
         rta:= 5
      else
         //opciones validas 4 o 5
         if empty(dev_nroop)
            rta:= 4
         else
            rta:= 5
         endif
      endif
   endif
endif
Return RTA

