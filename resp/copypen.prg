procedure main()
aDir:= directory("/mnt/pd/sistema/*.dbf")
for j:= 1 to len(aDir)
   base:= aDir[j,1]
   base1:= strtran(base,".dbf",".db1")
   base2:= strtran(base,".dbf",".db2")
   use ("/mnt/pd/sistema/"+base) shared
   lr:= lastrec()
   use
   if !file('/mnt/ppp/sistema/'+base)
      copy file ('/mnt/pd/sistema/'+base) to ('/mnt/ppp/sistema/'+base)
      wlog('creando copia en /mnt/ppp/sistema de '+base)
   endif
   use ("/mnt/ppp/sistema/"+base) shared
   lr2:= lastrec()
   use
   if lr>lr2
      //copiar el archivo
      if file('/mnt/ppp/sistema/'+base1)
         copy file ('/mnt/ppp/sistema/'+base1) to ('/mnt/ppp/sistema/'+base2)
	 wlog("copiando "+base1+" en "+base2)
      endif
      if file('/mnt/ppp/sistema/'+base)
         copy file ('/mnt/ppp/sistema/'+base) to ('/mnt/ppp/sistema/'+base1)
	 wlog("copiando "+base+" en "+base1)
      endif	 
      copy file ('/mnt/pd/sistema/'+base) to ('/mnt/ppp/sistema/'+base)
      wlog("copiando /mnt/pd/sistema/"+base+" en /mnt/ppp/sistema/"+base)      
   else
      if lr<lr2
         wlog("Error en base "+base+" registros "+alltrim(str(lr))+"/"+alltrim(str(lr2)))      
	 errorlevel(1)
      endif
   endif
endfor
return

Function wlog(x)
fhl:= 0
while fhl==0
   if !File("/datos/sistema/pen.log")
      fhl:= FCreate("/datos/sistema/pen.log")
   else
      fhl:= FOpen("/datos/sistema/pen.log",66)
   endif
enddo

FSeek(fhl,0,2)
fWrite(fhl,dtoc(date())+" "+time()+"->"+x+chr(13)+chr(10))
fClose(fhl)
return