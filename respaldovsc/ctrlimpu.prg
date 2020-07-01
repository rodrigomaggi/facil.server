carred(.f.)

procedure ctrlimpu()
aSaldos:= {}
select cta_tarj
set order to 1
xtit:= 12559907
dbseek(str(xtit,8),.f.)
While !Eof() .and. titular==xtit
   xtitu:= titular
   xsaldo:= 0
   xfec:= fecmov
   while !Eof() .and. titular==xtitu .and. fecmov==xfec
      if codint<>11
         xsaldo+= debe-haber
      endif
      dbSkip()
   enddo
   aAdd(aSaldos,{xsaldo,xfec,.f.})
enddo
select imputarj
set order to 1
dbseek(str(xtit,8),.f.)
While !Eof() .and. titular==xtit
   xtitu:= titular
   xsaldo:= 0
   xfec:= fecha
   while !Eof() .and. titular==xtitu .and. fecha==xfec
      xsaldo+= capital+interes+gastos+punitorios+sellados-acuenta-ajustes
      dbSkip()
   enddo
   xpos:= aScan(aSaldos,{|x| x[1]==xtitu} .and. x[2]==xfec)
   if xpos==0
      Error(dtoc(xfec),str(xsaldo,10,4),"*****")
   else
      aSaldos[xpos,3]:= .t.
      if xsaldo<>aSaldos[xpos,1]
         Error(dtoc(xfec),str(xsaldo,10,4),str(asaldos[xpos,1],10,4))
      endif
   endif
enddo
for xpos:= 1 to len(aSaldos)
   if !aSaldos[xpos,3]
      Error(dtoc(xfec),str(asaldos[xpos,1],10,4),"wwwww")
   endif
endfor
return