carred(.f.)
select tab_banc
set order to 2
select car_caja
set order to 3
dbGoTop()
While !Eof()
   xcod:= codigo
   esbanco:= tab_banc->(dbseek(str(xcod,3),.f.))
   xsaldo:= 0
   while !Eof() .and. xcod==codigo .and. fecha<=ctod("30/06/2005")
      if esbanco
         xok:= concilia=="S"
      else
         xok:= .t.
      endif
      if xok
         xsaldo+= debe-haber
         nrlock()
         dbDelete()
      endif
      dbskip()
   enddo
   xinterno:= 1
   if xsaldo > 0
      xActuCaja(xcod,ctod("30/06/2005"),xsaldo,0  ,"ASIENTO RESUMEN",0,0,.F.,,,xInterno)
   else
      xActuCaja(xcod,ctod("30/06/2005"),0,-xsaldo  ,"ASIENTO RESUMEN",0,0,.F.,,,xInterno)
   endif
   select car_caja
   set order to 3
   dbSeek(str(xcod+1,3),.t.)
enddo
return

FUNCTION xActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
local ca:= select()
if !(codi==0 .or. de+ha==0)
   ActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
   select (ca)
endif
return xInterno
