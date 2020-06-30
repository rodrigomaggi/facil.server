#include "print.ch"

carred(.f.)
aPEJ:= {}
aPJU:= {}
aPJU2:= {}
Fec1:= date()
@ 5,5 Say "Fecha:" Get Fec1
read
if lastkey()==27
   return
endif
aMovDia:= {}
FecAnt:= Fec1-1
StartPrn(,1)
aSaldos:= {}
select cta_tarj
set order to 1
While !Eof()
   xtitu:= titular
   xaj:= En_ajt(titular,nil,tarjetas->(cmpreturn(xtitu,{|| ntarj},1,.f.)))
   xpase:= .f.
   xjuicio:= .f.
   xjpase:= .f.
   if xaj
      if !empty(caj_Tarj->fec2)
         if caj_tarj->Fec2 <= fec1
            xjuicio:= .t.
         endif
         if caj_tarj->fec2==fec1
            xjpase:= .t.
         endif
      endif
      if caj_tarj->fecha>fec1
         xaj:= .f.
      endif
      if caj_tarj->fecha==fec1
         xpase:= .t.
         if xjpase
            aAdd(aPJU,{xtitu,caj_tarj->deuda})
         else
            aAdd(aPEJ,{xtitu,caj_tarj->deuda})
         endif
      else
         if xjpase
            aAdd(aPJU2,{xtitu,caj_tarj->deuda})
         endif
      endif
   endif
   xsaldo:= 0
   xsaldo11:= 0
   xsaldoant:= 0
   xsaldo11ant:= 0
   while !Eof() .and. titular==xtitu
      if FecMov==Fec1
         xxxppp:= ascan(amovdia,{|x| x[1]==codint .and. x[3]==xaj})
         if xxxppp==0
            aAdd(aMovDia,{codint,debe-haber,xaj})
         else
            aMovDia[xxxppp,2]+= debe-haber
         endif
      endif
      if FecMov<=Fec1
         if codint<>11
            xsaldo+= debe-haber
         else
            xsaldo11+= debe-haber
         endif
      endif
      if FecMov<=FecAnt
         if codint<>11
            xsaldoant+= debe-haber
         else
            xsaldo11ant+= debe-haber
         endif
      endif
      work()
      dbSkip()
   enddo
   //               1     2   3  4     5      6     7             8         9     10    ...   16    17        18      19         25 26
   aAdd(aSaldos,{xtitu,xsaldo,0,xaj,xjuicio,xpase,xjpase,caj_tarj->deuda,xsaldo11,0,0,0,0,0,0,0,xsaldoant,xsaldo11ant,0,0,0,0,0,0,0,0})
enddo
select imputarj
set order to 1
While !Eof()
   xtitu:= titular
   xpos:= aScan(aSaldos,{|x| x[1]==xtitu})
   if xpos==0
      //error en xtitu
      Error("Error en tarjeta",str(xtitu,8))
   else
      xsaldo:= 0
      xsaldoant:= 0
      while !Eof() .and. titular==xtitu
         if Fecha<=Fec1
            xsaldo+= capital+interes+gastos+punitorios+sellados-acuenta-ajustes
            aSaldos[xpos,10]+= capital
            aSaldos[xpos,11]+= interes
            aSaldos[xpos,12]+= gastos
            aSaldos[xpos,13]+= punitorios
            aSaldos[xpos,14]+= sellados
            aSaldos[xpos,15]+= acuenta
            aSaldos[xpos,16]+= ajustes
         endif
         if Fecha<=FecAnt
            xsaldoant+= capital+interes+gastos+punitorios+sellados-acuenta-ajustes
            aSaldos[xpos,19]+= capital
            aSaldos[xpos,20]+= interes
            aSaldos[xpos,21]+= gastos
            aSaldos[xpos,22]+= punitorios
            aSaldos[xpos,23]+= sellados
            aSaldos[xpos,24]+= acuenta
            aSaldos[xpos,25]+= ajustes
         endif
         dbSkip()
         work()
      enddo
      aSaldos[xpos,3]:= xsaldo
      aSaldos[xpos,26]:= xsaldoant
   endif
enddo

//activos
xcapi:= xinteres:= xgastos:= xpunitorios:= xsellados:= xacuenta:= xajustes:= xsaldo:= 0
xsaldoant:= xpaseej:= xpaseju:= 0

for i:= 1 to len(aSaldos)
   if !aSaldos[i,4]
      if round(aSaldos[i,2],2)<>round(aSaldos[i,3],2)
         ? aSaldos[i,1],aSaldos[i,2],aSaldos[i,3]
      endif
      xcapi+= aSaldos[i,10]
      xinteres+= aSaldos[i,11]
      xgastos+= aSaldos[i,12]
      xpunitorios+= aSaldos[i,13]
      xsellados+= aSaldos[i,14]
      xacuenta+= aSaldos[i,15]
      xajustes+= aSaldos[i,16]
      xsaldo+= aSaldos[i,2]
      xsaldoant+= aSaldos[i,17]
   else
      //esta en ex judic. o judic
      //si fue un pase sumar el saldo anterior
      if aSaldos[i,7]
         //es un pase a juicio
         if aSaldos[i,6]
            //ayer estaba en activos
            xsaldoant+= aSaldos[i,17]
            xpaseju+= aSaldos[i,17]
         endif
      else
         if aSaldos[i,6]
            //es un pase a ex judi
            xsaldoant+= aSaldos[i,17]
            xpaseej+= aSaldos[i,17]
         endif
      endif
   endif
   work()
endfor
? "Saldos de Tarjetas de Credito:               Fecha:",fec1
? "Saldos de Activos:"
? "Saldos Anterior",str(xsaldoant,12,2)
? "Pases a EX.JUD.",str(-xpaseej,12,2)
? "Pases a JUDIC..",str(-xpaseju,12,2)
//poner los movimientos del dia
For iii:= 1 to len(aMovDia)
   if aMovDia[iii,1]<>11
      if !aMovDia[iii,3]
         ? padr(alltrim(con_Tarj->(cmpreturn(aMovDia[iii,1],{|| descrip},1,.f.))),15,'.'),str(aMovDia[iii,2],12,2)
      endif
   endif
endfor
? "Saldos.........",str(xsaldo,12,2)
?
? "Capital........",str(xcapi,12,2)
? "Interes........",str(xinteres,12,2)
? "Gastos.........",str(xgastos,12,2)
? "Punitorios.....",str(xpunitorios,12,2)
? "Sellados.......",str(xsellados,12,2)
? "A Cuenta.......",str(xacuenta,12,2)
? "Ajustes........",str(xajustes,12,2)
? "Total..........",str(xcapi+xinteres+xgastos+xpunitorios+xsellados-xacuenta-xajustes,12,2)
?

//extra judic
xcapi:= xinteres:= xgastos:= xpunitorios:= xsellados:= xacuenta:= xajustes:= xsaldo:= 0
xsaldoant:= xpaseej:= xpaseju:= 0

for i:= 1 to len(aSaldos)
   if aSaldos[i,4]
      if !aSaldos[i,5]
         if round(aSaldos[i,2],2)<>round(aSaldos[i,3],2)
            ? aSaldos[i,1],aSaldos[i,2],aSaldos[i,3]
         endif
         xcapi+= aSaldos[i,10]
         xinteres+= aSaldos[i,11]
         xgastos+= aSaldos[i,12]
         xpunitorios+= aSaldos[i,13]
         xsellados+= aSaldos[i,14]
         xacuenta+= aSaldos[i,15]
         xajustes+= aSaldos[i,16]
         xsaldo+= aSaldos[i,2]
         //si fue un pase
         if aSaldos[i,6]
            //es un pase a ej
            xpaseej+= aSaldos[i,17]
         else
            //esta en ex jud y ayer tambien (no fue un pase)
            xsaldoant+= aSaldos[i,17]
         endif
      else
         //esta en judic.
         //si fue un pase sumar el saldo anterior
         if aSaldos[i,6]
            //ayer estaba en activos
            //y paso directamente a juicio
         else
            if aSaldos[i,7]
               //ayer estaba en extra jud
               //es un pase a juicio
               xsaldoant+= aSaldos[i,17]
               xpaseju+= aSaldos[i,17]
            endif
         endif
      endif
   endif
   work()
endfor

? "Saldos de ExtraJudiciales:"
? "Saldos Anterior",str(xsaldoant,12,2)
? "Pases a JUDIC..",str(-xpaseju,12,2)
? "Pases de ACTIV.",str(xpaseej,12,2)
//poner los movimientos del dia
For iii:= 1 to len(aMovDia)
   if aMovDia[iii,1]<>11
      if aMovDia[iii,3]
         ? padr(alltrim(con_Tarj->(cmpreturn(aMovDia[iii,1],{|| descrip},1,.f.))),15,'.'),str(aMovDia[iii,2],12,2)
      endif
   endif
endfor
? "Saldos.........",str(xsaldo,12,2)
?
? "Capital........",str(xcapi,12,2)
? "Interes........",str(xinteres,12,2)
? "Gastos.........",str(xgastos,12,2)
? "Punitorios.....",str(xpunitorios,12,2)
? "Sellados.......",str(xsellados,12,2)
? "A Cuenta.......",str(xacuenta,12,2)
? "Ajustes........",str(xajustes,12,2)
? "Total..........",str(xcapi+xinteres+xgastos+xpunitorios+xsellados-xacuenta-xajustes,12,2)
?
xtej:= 0
? "DETALLE DE SALDOS DE CART.ACT. BAJADOS EN EL DIA POR PASE A EX.JUD."
For xPEJ:= 1 to len(aPEJ)
   ? aPej[xPej,1],Mae_cli->(cmpreturn(aPej[xPej,1],{|| nombre},1,.f.))  //,Str(aPej[xPej,2],10,2)
   xxxppp:= aScan(aSaldos,{|x| x[1]==aPej[xPej,1]})
   if xxxppp>0
      ?? "",Str(aSaldos[xxxppp,17],10,2)
      xtej+= aSaldos[xxxppp,17]
   endif
endfor
? "Total:                                              ",str(xtej,10,2)
?
xtej:= 0
? "DETALLE DE SALDOS DE CART.ACT. BAJADOS EN EL DIA POR PASE A LEGALES"
For xPEJ:= 1 to len(aPJU)
   ? aPJU[xPej,1],Mae_cli->(cmpreturn(aPJU[xPej,1],{|| nombre},1,.f.)) //,Str(aPJU[xPej,2],10,2)
   xxxppp:= aScan(aSaldos,{|x| x[1]==aPJU[xPej,1]})
   if xxxppp>0
      ?? "",Str(aSaldos[xxxppp,17],10,2)
      xtej+= aSaldos[xxxppp,17]
   endif
endfor
? "Total:                                              ",str(xtej,10,2)
?
xtej:= 0
? "DETALLE DE SALDOS DE EX.JUD. BAJADOS EN EL DIA POR PASE A LEGALES"
For xPEJ:= 1 to len(aPJU2)
   ? aPJU2[xPej,1],Mae_cli->(cmpreturn(aPJU2[xPej,1],{|| nombre},1,.f.)) //,Str(aPJU2[xPej,2],10,2)
   xxxppp:= aScan(aSaldos,{|x| x[1]==aPJU2[xPej,1]})
   if xxxppp>0
      ?? "",Str(aSaldos[xxxppp,17],10,2)
      xtej+= aSaldos[xxxppp,17]
   endif
endfor
? "Total:                                              ",str(xtej,10,2)
eject
EndPrn()
return

Function en_AJT(titu,fec,xtarj)
local rta:= .f.
local btarj
btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@fec,date())
CAJ_Tarj->(ordSetFocus(1))
CAJ_Tarj->(cmpReturn(titu+1,,1,.t.))
CAJ_Tarj->(dbSkip(-1))
if CAJ_Tarj->titular==titu
   ifnil(@xTarj,caj_tarj->ntarj)
   rta:= .t.
   if !empty(caj_Tarj->cancela)
      rta:= .f.
      if caj_tarj->ntarj==xTarj
         rta:=.t.
      endif
   endif
else
   //mando al eof()
   caj_tarj->(dbGoto(lastrec()+1))
endif
Return rta
