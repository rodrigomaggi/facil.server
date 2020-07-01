procedure main()
buff:= memoread('info.html')
xpos:= at('<Table id="DivBcra" name="DivBcra">',buff)
if xpos>0
   buff:= substr(buff,1,xpos-1)
endif
xpos:= at('NO REGISTRA MOROSIDAD HISTORICA',buff)
if xpos>0
   xpos1:= at('<br><LI><FONT color=black size=3><STRONG><FONT face="Arial">ANTECEDENTES HISTORICOS DE MOROSIDAD',buff)
   xpos2:= at('</TABLE>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+8)
endif
xpos:= at('SIN REGISTROS PENDIENTES DE VERIFICACION',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black size=3><STRONG><FONT face="Arial">PENDIENTES DE VERIFICACION',buff)
   xpos2:= at('</TABLE>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+8)
endif

xpos:= at('NO REGISTRA CHEQUES RECHAZADOS BCRA',buff)
if xpos>0
   xpos1:= at('CHEQUES RECHAZADOS BCRA',buff)-58
   xpos2:= at('<BR>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

xpos:= at('NO REGISTRA MOROSIDAD VIGENTE',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black><STRONG><FONT face="Arial" size=3>MOROSIDAD VIGENTE',buff)
   xpos2:= at('<br>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

xpos:= at('NO REGISTRA DATOS ACTUALES EN LA CENTRAL DE DEUDORES DEL SISTEMA FINANCIERO BCRA',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black size=3><STRONG><FONT face="Arial">DATOS ACTUALES EN LA CENTRAL DE DEUDORES DEL SISTEMA FINANCIERO BCRA',buff)
   xpos2:= at('<BR>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

xpos:= at('NO REGISTRA DATOS HISTORICOS EN LA CENTRAL DE DEUDORES DEL SISTEMA FINANCIERO BCRA',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black size=3><STRONG><FONT face="Arial">DATOS HISTORICOS EN CENTRAL DE DEUDORES DEL SISTEMA FINANCIERO BCRA',buff)
   xpos2:= at('</BLOCKQUOTE>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+21)
endif

xpos:= at('NO REGISTRA DATOS ACTUALES ENTIDADES EN LIQUIDACION (BCRA)',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black size=3><STRONG><FONT face="Arial">DATOS ACTUALES ENTIDADES EN LIQUIDACION (BCRA)',buff)
   xpos2:= at('<BR>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

xpos:= at('NO REGISTRA DATOS ACTUALES EN DEUDORES MOROSOS DE EX-ENTIDADES FINANCIERA (BCRA)',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black size=3><STRONG><FONT face="Arial">DEUDORES MOROSOS DE EX-ENTIDADES FINANCIERA (BCRA)',buff)
   xpos2:= at('<BR>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

memowrit('info2.html',buff)
inkey(5)
return

