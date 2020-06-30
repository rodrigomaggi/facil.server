#include "print.ch"
#include "inkey.ch"

Procedure EncaPlOp1(xMSG)
?nExpande("Resumen Diario de Operaciones - "+xMSG)
?empresa,"",direcc,"",telef,'     Fecha:',fec,'           Hoja:'+str(hoja,2)
if getprinter()=0
   setComp(.t.)
  else
   setCourier(.t.,20)
   setlpi(12)
endif
?"+"+replicate("-",233)+"+"
?"¦   Código de Operación   ¦Altas¦Acum.¦   Capital   ¦  Cap. Acum. ¦ Total Prest.¦Acum.Préstamo¦"
?"+"+replicate("-",233)+"+"
if getprinter()=0
   setComp(.f.)
  else
   setCourier(.f.)
   setlpi(6)
endif
return

Procedure EncaPlOp2(xMSG)
?nExpande("Resumen Diario de Operaciones - "+xMSG)
?empresa,"",direcc,"",telef,'     Fecha:',fec,'           Hoja:'+str(hoja,2)
if getprinter()=0
   setComp(.t.)
  else
   setCourier(.t.,20)
   setlpi(12)
endif
?"+"+replicate("-",233)+"+"
?"¦   Código de Operación   ¦ Cobro Cuotas¦ Acum.Cobros ¦  Punitorios ¦ Acum. Punit ¦"
??"    Gastos   ¦ Acum.Gastos ¦  Descuentos ¦ Acum. Desc. ¦ Total Perc. ¦ Acum. Perc. ¦"
?"+"+replicate("-",233)+"+"
if getprinter()=0
   setComp(.f.)
  else
   setCourier(.f.)
   setlpi(6)
endif
return

***************************____________________________________________
PROCEDURE lPlanOper(print) //planilla de resumen diario de operaciones
local sl:=select(),scr:=savescreen()
local rx:=24,ry:=17,i,j,n_codi,d,h,xcod,impor
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
private fec
private m_cod:={},m_desc:={}
FEC:=myDate()
cajas(ry-1,rx-2,ry+4,rx+52)
print:= "L"
xModo:= " "
@ry,rx say " Emitir para día:" Color nGetColor(6) Get fec;
        valid fec<=myDate()
@ry+1,rx say " [F]acil/[J]udicial/[A]mbos:" Color nGetColor(6) Get xModo Picture "!" Valid xModo$"FJA"
read
if (lastkey()=27)
   rest scre from scr
   return
endif
//determinar numero de codigo de resultados
anmat:=0 // ancho de las matrices de acumulacion
CON_RES->(ordSetFocus(1))
CON_RES->(dbgotop())
do while CON_RES->(!eof())
  if CON_RES->(!deleted())
      anmat++
  endif
  work()
  CON_RES->(dbskip())
enddo
//llenar las matrices
mae_oper->(ordSetFocus(1))
n_codi:=0
mae_oper->(dbgotop())
do while mae_oper->(!eof())
  if mae_oper->(!deleted())
      mae_oper->(aadd(m_cod,codop))
      mae_oper->(aadd(m_desc,descrip))
      n_codi++
  endif
  work()
  mae_oper->(dbskip())
enddo
private m_acu[n_codi,anmat],m_dia[n_codi,anmat]
private naltas[n_codi],naltasdia[n_codi],tota[anmat+1],totadia[anmat+1]
private acMaeCred[n_codi,6]
colcapi=anmat+1 // columna en tota y totadia conteniendo el capital
AFill(tota,0)
AFill(totadia,0)
totaltas=0
dtotaltas=0
for i=1 to n_codi
   for j=1 to anmat
      m_acu[i,j]:=0
      m_dia[i,j]:=0
   next
   acMaeCred[i]:={0,0,0,0,0,0}
next
cta_cte->(ordSetFocus(2))
firstday:=fec-day(fec)+1
if firstday < feciniact
   firstday := feciniact
endif
cta_cte->(CmpReturn(DTOS(firstday),,2,.T.))
if cta_cte->(eof() .OR. FECALT>FEC)
   error("No se tiene ningún movimiento a listar")
   select (sl)
   rest scre from scr
   return
endif
Afill(naltas,0)   // numero de altas
Afill(naltasdia,0)
if xModo!="J"
   do while cta_cte->(!eof() .and. (fecalt<=fec))
      numenmat:=Ascan(m_cod,cta_cte->codop)
      if numenmat=0
         error("Se tiene un movimiento en cta corriente",;
                "para un código de operación INEXISTENTE:"+str(cta_cte->codop,2),;
                "Movimiento con código:"+str(cta_cte->codigo))
         cta_cte->(dbskip())
         loop
      endif
      ZCOD=cta_cte->codint
      if zcod!=1
         cta_cte->(dbskip())
         loop
      endif
      naltas[numenmat]++
      totaltas++
      m_acu[numenmat,1]+=cta_cte->debe
      tota[1]+=cta_cte->debe
      if cta_cte->fecalt=fec //acumulac. movim del día
         m_dia[numenmat,1]+=cta_cte->debe
         totadia[1]+=cta_cte->debe
         naltasdia[numenmat]++
         dtotaltas++
      endif
      cta_cte->(dbskip())
      if lastkey()=27
         if confirm("Cancelar la Impresión?"," NO "," SI ",30,10,"M")=2
            select (sl)
            rest scre from scr
            return
         endif
      endif
      work()
   enddo
endif
/////////////
impupago->(ordSetFocus(2))
firstday:=fec-day(fec)+1
if firstday < feciniact
   firstday := feciniact
endif
impupago->(CmpReturn(DTOS(firstday),,2,.T.))
do while impupago->(!eof() .and. (fecha<=fec))
   numenmat:=Ascan(m_cod,impupago->codop)
   if numenmat=0
      error("Se tiene un movimiento en imputacion de pagos",;
             "para un código de operación INEXISTENTE:"+str(impupago->codop,2))
      impupago->(dbskip())
      loop
   endif
   if left(impupago->Recibo,1)=='X'
      xrecibo:= subStr(impupago->Recibo,2)
   else
      xrecibo:= impupago->Recibo
   endif
   if xModo=="J" .and. subStr(xrecibo,2,1)!="3"
      impupago->(dbSkip())
      Loop
   endif
   if xModo=="F" .and. subStr(xrecibo,2,1)=="3"
      impupago->(dbSkip())
      Loop
   endif
   m_acu[numenmat,2]+= impupago->(capital+interes+punitorios+gastosRec-descuentos)
   m_acu[numenmat,3]+= impupago->punitorios
   m_acu[numenmat,4]+= impupago->descuentos
   m_acu[numenmat,5]+= impupago->gastosRec
   tota[2]+=impupago->(capital+interes+punitorios+gastosRec-descuentos)
   tota[3]+= impupago->punitorios
   tota[4]+= impupago->descuentos
   tota[5]+= impupago->gastosRec
   if impupago->fecha=fec //acumulac. movim del día
      m_dia[numenmat,2]+= impupago->(capital+interes+punitorios+gastosRec-descuentos)
      m_dia[numenmat,3]+= impupago->punitorios
      m_dia[numenmat,4]+= impupago->descuentos
      m_dia[numenmat,5]+= impupago->gastosRec
      totadia[2]+= impupago->(capital+interes+punitorios+gastosRec-descuentos)
      totadia[3]+= impupago->punitorios
      totadia[4]+= impupago->descuentos
      totadia[5]+= impupago->gastosRec
   endif
   impupago->(dbskip())
   if lastkey()=27
      if confirm("Cancelar la Impresión?"," NO "," SI ",30,10,"M")=2
         select (sl)
         rest scre from scr
         return
      endif
   endif
   work()
enddo

// verificacion contra mae_cred
mae_cred->(ordSetFocus(4))
mae_cred->(CmpReturn(DTOS(firstday),,4,.T.))
do while mae_cred->(!eof() .and. (fecalta<=fec))
   numenmat:=Ascan(m_cod,mae_cred->codop)
   if numenmat=0
      error("Se tiene un movimiento en Maestro de Creditos",;
            "para un código de operación INEXISTENTE:"+str(mae_cred->codop,2),;
            "Número de Crédito:"+str(mae_cred->nrocred))
      mae_cred->(dbskip())
      loop
   endif
   elcapital:=mae_cred->(capital)
   acMaeCred[numenmat,2]++
   acMaeCred[numenmat,4]+=mae_cred->(impcuota*cuotas)
   acMaeCred[numenmat,6]+=elcapital  //columna capital
   tota[colcapi]+=elcapital
   if mae_cred->fecalta=fec
      acMaeCred[numenmat,3]+=mae_cred->(impcuota*cuotas)
      acMaeCred[numenmat,5]+=elcapital  //columna capital
      totadia[colcapi]+=elcapital
      acMaeCred[numenmat,1]++
   endif
   work()
   mae_cred->(dbskip())
   if lastkey()=27
      if confirm("Cancelar la Impresión?"," NO "," SI ",30,10,"M")=2
         select (sl)
         rest scre from scr
         return
      endif
   endif
   work()
enddo

// Impresion de la planilla
startprn(,1)
if lastkey()=27
   closeprn()
   select (sl)
   rest scre from scr
   return
endif
setOrientation(1)
hubodife:=.f.
firstcod=.t.
hoja:=1
do case
   case xModo=="F"
      xMSG:= "ACT."
   case xModo=="J"
      xMSG:= "LEGALES"
   case xModo=="A"
      xMSG:= "ACT. + LEGALES"
endCase
if xModo!="J"
   for i:=1 to n_codi
       if naltas[i] > 0
          if firstcod .or. prow()>60
             if !firstcod
                eject
             endif
             encaplop1(xMSG)
             firstcod=.f.
             hoja++
          endif
          if getprinter()=0
             setComp(.t.)
          else
             setCourier(.t.,20)
             setlpi(12)
          endif
          ?m_desc[i],"¦"
          ??str(naltasdia[i],5)+"¦"+str(naltas[i],5)+"¦"
          ??transform(acMaeCred[i,5],"@E 99,999,999.99")+"¦"
          ??transform(acMaeCred[i,6],"@E 99,999,999.99")+"¦"
          ??transform(m_dia[i,1],"@E 99,999,999.99")+"¦"
          ??transform(m_acu[i,1],"@E 99,999,999.99")+"¦"
          ?replicate("-",235)
          if getprinter()=0
             setComp(.f.)
          else
             setCourier(.f.)
             setlpi(6)
          endif
       endif
   next i
   if getprinter()=0
      setComp(.t.)
   else
      setCourier(.t.,20)
      setlpi(12)
   endif
   ?"+"+replicate("-",233)+"+"
   ?"¦ T  O  T  A  L  E  S -->","¦"+str(dtotaltas,5)+"¦"+str(totaltas,5)+"¦"
     ??transform(totadia[colcapi],"@E 99,999,999.99")+"¦"
     ??transform(tota[colcapi],"@E 99,999,999.99")+"¦"
     ??transform(totadia[1],"@E 99,999,999.99")+"¦"
     ??transform(tota[1],"@E 99,999,999.99")+"¦"
   ?"+"+replicate("-",233)+"+"
   if getprinter()=0
      setComp(.f.)
   else
      setCourier(.f.)
      setlpi(6)
   endif
endif
///
firstcod:= .t.
for i:=1 to n_codi
    if m_acu[i,2] <> 0 .or. m_acu[i,5] <> 0 .or. m_acu[i,4] <> 0 .or. m_acu[i,3] <> 0
       if firstcod .or. prow()>60
          if !firstcod
             eject
          endif
          encaplop2(xMSG)
          firstcod=.f.
          hoja++
       endif
       if getprinter()=0
         setComp(.t.)
       else
         setCourier(.t.,20)
         setlpi(12)
       endif
       ?m_desc[i],"¦"
       diacobros= m_dia[i,2] - m_dia[i,5] + m_dia[i,4] - m_dia[i,3]
       acucobros= m_acu[i,2] - m_acu[i,5] + m_acu[i,4] - m_acu[i,3]
       ??transform(diacobros, "@E 99,999,999.99")+"¦"
       ??transform(acucobros, "@E 99,999,999.99")+"¦"
       ??transform(m_dia[i,3],"@E 99,999,999.99")+"¦"
       ??transform(m_acu[i,3],"@E 99,999,999.99")+"¦"
       ??transform(m_dia[i,5],"@E 99,999,999.99")+"¦"
       ??transform(m_acu[i,5],"@E 99,999,999.99")+"¦"
       ??transform(m_dia[i,4],"@E 99,999,999.99")+"¦"
       ??transform(m_acu[i,4],"@E 99,999,999.99")+"¦"
       ??transform(m_dia[i,2],"@E 99,999,999.99")+"¦"
       ??transform(m_acu[i,2],"@E 99,999,999.99")+"¦"
       ?replicate("-",235)
       if getprinter()=0
          setComp(.f.)
       else
          setCourier(.f.)
          setlpi(6)
       endif
    endif
next i
if getprinter()=0
   setComp(.t.)
else
   setCourier(.t.,20)
   setlpi(12)
endif
?"+"+replicate("-",233)+"+"
?"¦ T  O  T  A  L  E  S -->","¦"
    diacobros= totadia[2] - totadia[5] + totadia[4] - totadia[3]
    acucobros= tota[2] - tota[5] + tota[4] - tota[3]
    ??transform(diacobros, "@E 99,999,999.99")+"¦"
    ??transform(acucobros, "@E 99,999,999.99")+"¦"
    ??transform(totadia[3],"@E 99,999,999.99")+"¦"
    ??transform(tota[3],"@E 99,999,999.99")+"¦"
    ??transform(totadia[5],"@E 99,999,999.99")+"¦"
    ??transform(tota[5],"@E 99,999,999.99")+"¦"
    ??transform(totadia[4],"@E 99,999,999.99")+"¦"
    ??transform(tota[4],"@E 99,999,999.99")+"¦"
    ??transform(totadia[2],"@E 99,999,999.99")+"¦"
    ??transform(tota[2],"@E 99,999,999.99")+"¦"
?"+"+replicate("-",233)+"+"
if getprinter()=0
   setComp(.f.)
else
   setCourier(.f.)
   setlpi(6)
endif
eject
endprn(,,6,3,27)
select (sl)
rest scre from scr
return

Procedure EncaReci(nomsuc)
?nExpande("Listado de Recibos Emitidos"),"Sucursal "+nomsuc
setcomp(.t.)
?empresa,"",direcc,"",telef,'    Período:',fec1,'-',fec2,'       Hoja:'+str(hoja,2)
?replicate("-",116)
?"Num.Crédito   Recibo         Fecha     Imp. Cuota     Gastos     Punitor.   Descuentos   Total   Cuotas"
?"  Tarjeta "
?replicate("-",116)
setcomp(.f.)
return

static Function Obtresuc(rec)
return left(rec,2)

static Function Obtnsuc(rec)
return substr(rec,2,1)

static Function ObtnRec(rec)
return val(substr(rec,4,11))

Procedure SALTREC(final)
   setcomp(.t.)
   ?replicate("-",116)
   ?" Subtotal Créditos ->                      "
   ??Transform(tscap,"@E 9,999,999.99")
   ??Transform(tsgas,"@E 9,999,999.99")
   ??Transform(tspun,"@E 9,999,999.99")
   ??Transform(tsdes,"@E 9,999,999.99")
   ??Transform(tstot,"@E 9,999,999.99")
   ?" Subtotal Tarjetas ->                      "
   ??Transform(tsttot-tstpun-tstgas,"@E 9,999,999.99")
   ??Transform(tstgas,"@E 9,999,999.99")
   ??Transform(tstpun,"@E 9,999,999.99")
   ??Transform(tstdes,"@E 9,999,999.99")
   ??Transform(tsttot,"@E 9,999,999.99")
   ?" Subtotal Sucursal ->                      "
   ??Transform(tscap+tsttot-tstpun-tstgas,"@E 9,999,999.99")
   ??Transform(tstgas+tsgas,"@E 9,999,999.99")
   ??Transform(tstpun+tspun,"@E 9,999,999.99")
   ??Transform(tsdes+tstdes,"@E 9,999,999.99")
   ??Transform(tsttot+tstot,"@E 9,999,999.99")
   ?replicate("-",116)
   setcomp(.f.)
   if prdev()
      ?
      ?
      ?
   endif
   if final==nil
      eject
      encareci(ObtnSuc(recibo))
      hoja++
   endif
return

**********************
Function Cob_Blue()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nRecu(10,10,20,70)
fec1:= fec2:= myDate()
@ 11,11 Say "Fecha desde:" Get fec1 valid !empty(fec1)
@ 12,11 Say "Fecha desde:" Get fec2 valid fec2>=fec1
read
if lastkey()==27
   Restore Screen From Scr
   Return
endif
fff:= fec1
StartPrn(,1)
h:= 1
TPagos1:= 0
TPagos2:= 0
eTPagos1:= 0
eTPagos2:= 0
totPases:= 0
totPasesA:= 0
xtotcobjud:= 0
While fff<=fec2
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nNegrita("CONTROL DE COBRANZAS DE FACIL CARD   Hoja Nº"+Str(h,3))
      ?
      ? nNegrita("Fecha de Emisión:"+dtoc(myDate())+"   Periodo:"+dtoc(fec1)+" - "+dtoc(fec2))
      ? "--------------------------------------------------------------"
      ? "  FECHA  COB.ACTIV. COB.CARTAS COB.E.JUD. COB.CARTAS  COB.JUD."
      ? "--------------------------------------------------------------"
      h++
   endif

   xPagos1:= 0
   xPagos2:= 0
   xePagos1:= 0
   xePagos2:= 0
   cta_tarj->(ordSetFocus(4))
   cta_tarj->(dbSeek(dtos(fff),.f.))
   While cta_tarj->(!Eof() .and. fecalt==fff)
      aj:= .f.
      if en_ajt(cta_tarj->titular)
         aj:= caj_tarj->fecha<=fec2
      endif
      if left(cta_tarj->nroRec,2)$"B3^B5"
         if !aj
            ? "error 1",cta_tarj->titular,Round(Cta_Tarj->(Haber-Debe),2)
         endif
	 xsen:= .f.
         if cta_tarj->codint==2
            xePagos1+= Round(Cta_Tarj->(Haber-Debe),2)
	    xsen:= .t.
         Endif
         if cta_tarj->codint==10
            xePagos2+= Round(Cta_Tarj->(Haber-Debe),2)
	    xsen:= .t.
         Endif
         if xsen
            if !aj
               TotPasesA+= Round(Cta_Tarj->(Haber-Debe),2)
            endif
         endif
      else
         xsen:= .f.
         if cta_tarj->codint==2
            if aj
               ? "error 2",cta_tarj->titular,Round(Cta_Tarj->(Haber-Debe),2)
            endif
            xPagos1+= Round(Cta_Tarj->(Haber-Debe),2)
            xsen:= .t.
         Endif
         if cta_tarj->codint==10
            if aj
               ? "error 2",cta_tarj->titular,Round(Cta_Tarj->(Haber-Debe),2)
            endif
            xPagos2+= Round(Cta_Tarj->(Haber-Debe),2)
            xsen:= .t.
         Endif
         if xsen
            if en_ajt(cta_tarj->titular)
               TotPases+= Round(Cta_Tarj->(Haber-Debe),2)
            endif
         endif
      endif
      Cta_Tarj->(dbSkip())
   enddo
   totcobjud:= 0
   aj_tarj->(dbSetOrder(2))
   aj_tarj->(dbSeek(dtos(fff),.f.))
   while aj_Tarj->(!Eof() .and. fecmov==fff)
      if aj_tarj->codint==2
         totcobjud+= aj_tarj->(haber-debe)
	 if !en_ajt(aj_tarj->titular)
	    ? "Error 3",aj_tarj->titular,aj_tarj->(haber-debe)
	 endif
      endif
      aj_Tarj->(dbSkip())
      work()
   enddo
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nNegrita("CONTROL DE COBRANZAS DE FACIL CARD   Hoja Nº"+Str(h,3))
      ?
      ? nNegrita("Fecha de Emisión:"+dtoc(myDate())+"   Periodo:"+dtoc(fec1)+" - "+dtoc(fec2))
      ? "--------------------------------------------------------------"
      ? "  FECHA  COB.ACTIV. COB.CARTAS COB.E.JUD. COB.CARTAS  COB.JUD."
      ? "--------------------------------------------------------------"
      h++
   endif
   ? fff,Str(xPagos1,10,2),Str(xPagos2,10,2),Str(xePagos1,10,2),Str(xePagos2,10,2),Str(totcobjud,10,2)
   TPagos1+= xPagos1
   TPagos2+= xPagos2
   eTPagos1+= xePagos1
   eTPagos2+= xePagos2
   xtotcobjud+= totcobjud
   fff++
   cta_tarj->(ordSetFocus(1))
enddo
? "TOTAL ->",Str(TPagos1,10,2),Str(TPagos2,10,2),Str(eTPagos1,10,2),Str(eTPagos2,10,2),Str(xtotcobjud,10,2)
?
? "PAGOS EN ACTIVOS DE TARJ. EN LEG.Y/O EX.JUD.:",str(totpases,10,2),"  (*1)"
? "PAGOS EN EX.JUD DE TARJETAS EN ACTIVOS......:",str(totpasesA,10,2),"  (*2)"
?
? "Ctrl.Activos:",Str(TPagos1,10,2)
? "            +",Str(TPagos2,10,2)
? "   (*1)     -",Str(totpases,10,2)
? "   (*2)     +",Str(totpasesA,10,2)
? "             ","----------"
? "             ",Str(TPagos1+TPagos2-totpases+totPasesA,10,2)
?
? "Ctrl.Ex.Jud.:",Str(eTPagos1,10,2)
? "            +",Str(eTPagos2,10,2)
? "   (*1)     +",Str(totpases,10,2)
? "   (*2)     -",Str(totpasesA,10,2)
? "             ","----------"
? "             ",Str(eTPagos1+eTPagos2+totpases-totPasesA,10,2)
Eject
EndPrn()
Restore Screen From Scr
Return nil



Procedure ListaAnu()
local scr:= saveScreen()
fec1:= fec2:= myDate()
nRecu(5,5,10,50)
@ 6,6 Say "Fecha desde:" Get fec1 valid !empty(fec1)
@ 7,6 Say "      hasta:" Get fec2 valid fec2>=fec1
Read
if lastkey()==27
   restore screen from scr
   return
endif
reci_anu->(dbSetOrder(2))
reci_anu->(dbSeek(dtos(fec1),.t.))
startprn(,1)
h:= 1
while reci_anu->(!eof() .and. fecha<=fec2)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "LISTADO DE RECIBOS ANULADOS",myDate(),"           HOJA:",Str(h,3)
      ? "PERIODO",fec1,fec2
      ? "TITULAR     CREDITO     RECIBO          TARJETA    CREDITO    USUARIO"
      ? "---------------------------------------------------------------------"
      h++
   endif
   ? reci_anu->TITULAR,reci_anu->CODOP,reci_anu->NROCRED,reci_anu->RECIBO,reci_anu->TPAGOS,reci_anu->CPAGOS,reci_anu->USERID
   reci_anu->(dbskip())
endDo
eject
endprn()
reci_anu->(dbSetOrder(1))
restore Screen From Scr
Return

Function CredPorCodigo()
local scr:= saveScreen(),or
xfec:= myDate()
cop:= "   "
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha:" get xfec valid !empty(xfec)
   @ 7,6 Say "Codigo:" get cop Picture "@!" valid ayuCodOper(COP)
   read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   select mae_cred
   h:= 1
   totcap:= 0
   or=indexord()
   set order to 4
   DBSeek(Dtos(xfec),.t.)
   while !EOF() .and. fecalta==xfec
      if codop==cop
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? nExpande(empresa)
            ?
            ? nNegrita("LISTADO DE PRESTAMOS OTORGADOS EN EL DIA "+DTOC(XFEC)+"  HOJA Nº"+Str(h,3))
            ?
            ? "TIPO DE OPERACION:",nNegrita(mae_oper->Descrip)
            ?
            SetComp(.t.)
            ? "---------------------------------------------------------------------------------------------------------"
            ? "COD    CREDITO DOCUMENT APELLIDO Y NOMBRE(S)                        CAPITAL MONTO CTA. CT     GARANTIA   "
            ? "---------------------------------------------------------------------------------------------------------"
            SetComp(.f.)
            h++
         endif
         SetComp(.t.)
         ? codop,nrocred,codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{||nombre},1,,.f.)),;
           Str(capital,10,2),Str(impcuota,10,2),Str(cuotas,2)
         if mutugaran=="S"
            ?? "MUTUAL GARANTE"
         endif
         SetComp(.f.)
         totcap+= capital
      endif
      skip
   enddo
   ? "Total de capital:",str(totcap,10,2)
   Eject
   EndPrn()
   dbsetorder(or)
endDo
restore Screen From Scr
Return

//listado de comercios por tipo
Function dskComerxTip()
if confirm("Confirma Emision",{"Si","No"})==1
   h:= 1
   startprint("a:\comercio.txt")
   com_deta->(dbSetOrder(2))
   com_deta->(dbgoTop())
   While com_deta->(!Eof())
      xtip:= com_deta->cod_tip
      com_tipo->(cmpreturn(xtip,,1,.f.))
      ? com_tipo->descrip
      While com_deta->(!Eof() .and. cod_tip==xtip)
         comercio->(dbSeek(com_deta->comercio,.f.))
         if comercio->habilitado<>"N"
            if Empty(com_Deta->sucursal) .or. ",0,"$","+alltrim(com_Deta->sucursal)+","
               ? comercio->nombre,comercio->domicilio
            endif
            if com_sucu->(dbSeek(str(comercio->comercio),.f.))
               while com_sucu->(!eof() .and. comercio==comercio->comercio)
                  if Empty(com_Deta->sucursal) .or. ","+alltrim(str(com_sucu->nrosuc))+","$","+alltrim(com_Deta->sucursal)+","
                     ? com_sucu->fantasia,com_sucu->domicilio
                  endif
                  com_sucu->(dbSkip())
                  work()
               enddo
            endif
         endif
         com_deta->(dbskip())
      enddo
      ?
   enddo
   endprint()
endif
Return

function sacocomilla(s)
return strtran(s,'"',"'")

//listado de comercios por tipo
Function lstComerxTip()
local aReng:= {}
local xmodo
local rpp:= 39
local hpp:= 3
local ar:= 43
local cancol:= 3
xmodo:= confirm("Seleccione",{"2 Col","3 Col","Pagina WEB","Comercios Alfabetico","Exportar"})
if xmodo>0 
 if xmodo==5
    Set Console Off
    Set Print On
    Set Print to comerc.sql
    Set Device To Printer
    /*
    select comercio
    dbgotop()
    while !eof()
        auxiloc:= alltrim(comercio->localidad)
        if !empty(auxiloc)
           if auxiloc=="CORDOBA" .or. auxiloc=="CBA" .or. auxiloc=="CBA."
  	      auxiloc:= ""
	   else
	      auxiloc:= " - "+auxiloc     
	   endif
	endif
        if com_sucu->(dbSeek(str(comercio->comercio),.f.))
           while com_sucu->(!eof() .and. comercio==comercio->comercio)
              auxiloc:= alltrim(com_sucu->localidad)
              if !empty(auxiloc)
                 if auxiloc=="CORDOBA" .or. auxiloc=="CBA" .or. auxiloc=="CBA."
  	            auxiloc:= ""
		 else
		    auxiloc:= " - "+auxiloc     
		 endif
	      endif
              ?? 'insert into sucursales (codigosucursal,codigocomercio,habilitado,nombre,domicilio,telefono) values (';
   	         +str(com_sucu->nrosuc)+',';
   	         +str(comercio->comercio)+',';
                 +if(comercio->habilitado=='S','1','0')+',';
	         +'"'+sacocomilla(com_sucu->fantasia)+'",';
	         +'"'+sacocomilla(com_sucu->domicilio+auxiloc)+'",';
	         +'"'+sacocomilla(com_sucu->telefono)+'");'
	      ?	 
	      com_sucu->(dbSkip())
           enddo
        endif
	comercio->(dbskip())
    enddo    
    */
    /*
    select com_deta
    dbgotop()
    while !eof()
       ?? 'insert into rubroscomercios (CodigoRubro,CodigoComercio) values (';
          +str(cod_tip)+',';
	  +str(comercio)+');'
       ?
       dbskip()
    enddo
    */
    select com_tipo
    dbgotop()
    while !eof()
       //solo insertar si existe en los comercios habilitados
       com_deta->(dbsetorder(2))
       if com_deta->(dbseek(str(com_tipo->cod_tip,5),.f.))
          while com_deta->(!eof() .and. cod_tip==com_tipo->cod_tip)
	     if comercio->(cmpreturn(com_deta->comercio,,1,.f.)) .and. comercio->habilitado=="S"
                ?? 'insert into rubros (RubroCodigo,Rubro) values (';
                    +str(cod_tip)+',';
                    +'"'+descrip+'");'
                ?
		exit
	     endif
	     com_deta->(dbskip())
          enddo
       endif
       dbskip()
    enddo
    /*
    select comercio
    dbsetorder(2)
    dbgotop()
    while !eof()
          ? 'insert into comercios (CodigoComercio,Habilitado,Nombre,Domicilio,Telefono) values (';
	    +str(comercio)+',';
	    +if(habilitado=='S','1','0')+',';
	    +'"'+nombre+'",';
	    +'"'+domicilio+'",';
	    +'"'+telefono+'");'
	    //+'on duplicate key update ';
	    //+'Nombre="'+nombre+'", Habilitado="
       dbskip()
    enddo
    */
    Set Console On
    Set Print Off
    Set Print to
    Set Device To Screen
    return
 endif
 if xmodo==4
    startprn(,1)
    ? "CODIGO COMERCIO                    RESPONSABLE"
    select comercio
    dbsetorder(2)
    dbgotop()
    while !eof()
       if habilitado=="S"
          ? comercio,nombre,responsab
       endif
       dbskip()
    enddo
    eject
    endprn()
 else
   
   do case
   case xmodo==1
      cancol:= 2
   case xmodo==2
      cancol:= 3
   endcase
   h:= 1
   do case
   case cancol==1

   case cancol==2
      rpp:= 100
      hpp:= 1
      ar:= 43
   case cancol==3
      rpp:= 39
      hpp:= 3
      ar:= 43
   endcase
   if xmodo<=2
      startprn(,1)
   endif
   com_deta->(dbSetOrder(2))
   com_deta->(dbgoTop())
   While com_deta->(!Eof())
      xtip:= com_deta->cod_tip
      com_tipo->(cmpreturn(xtip,,1,.f.))
      While com_deta->(!Eof() .and. cod_tip==xtip)
         comercio->(dbSeek(com_deta->comercio,.f.))
         if comercio->habilitado<>"N"
            if Empty(com_Deta->sucursal) .or. ",0,"$","+alltrim(com_Deta->sucursal)+","
	       auxiloc:= alltrim(comercio->localidad)
	       if !empty(auxiloc)
	          if auxiloc=="CORDOBA" .or. auxiloc=="CBA" .or. auxiloc=="CBA."
		     auxiloc:= ""
		  else
		     auxiloc:= " - "+auxiloc     
		  endif
	       endif
               aAdd(aReng,{"* "+com_tipo->descrip,com_deta->comercio,0,comercio->nombre,alltrim(comercio->domicilio)+auxiloc})
            endif
            xsuc:= 1
            if com_sucu->(dbSeek(str(comercio->comercio),.f.))
               while com_sucu->(!eof() .and. comercio==comercio->comercio)
                  if Empty(com_Deta->sucursal) .or. ","+alltrim(str(com_sucu->nrosuc))+","$","+alltrim(com_Deta->sucursal)+","
                     auxiloc:= alltrim(com_sucu->localidad)
	             if !empty(auxiloc)
	                if auxiloc=="CORDOBA" .or. auxiloc=="CBA" .or. auxiloc=="CBA."
		           auxiloc:= ""
		        else
		           auxiloc:= " - "+auxiloc     
		        endif
	             endif
                     aAdd(aReng,{"* "+com_tipo->descrip,com_deta->comercio,xsuc,com_sucu->fantasia,alltrim(com_sucu->domicilio)+auxiloc})
                  endif
                  com_sucu->(dbSkip())
                  xsuc++
                  work()
               enddo
            endif
         endif
         com_deta->(dbskip())
         work()
      enddo
   enddo

   aReng:= aSort(aReng,,,{|x,y| x[1]+str(x[2],10)+str(x[3],10) < y[1]+str(y[2],10)+str(y[3],10)})

   if xmodo<=2
      aCol1:= {}
      aCol2:= {}
      aCol3:= {}
      nreng:= 1
      nCol:= 1
      ultTipo:= nil
      ultcome:= nil
      For i:= 1 to len(aReng)
         if nReng>=rpp
            if nCol==CanCol
               //imprimo hoja
               impri(aCol1,aCol2,aCol3,@h,hpp,ar,rpp,CanCol)
               aCol1:= {}
               aCol2:= {}
               aCol3:= {}
               nReng:= 1
               nCol:= 1
               ultTipo:= nil
               ultcome:= nil
            else
               ncol++
               nReng:= 1
               ultTipo:= nil
               ultcome:= nil
            endif
         endif
         do case
         case nCol==1
            if ultTipo==nil
               ultTipo:= aReng[i,1]
               ultcome:= nil
               if len(alltrim(aReng[i,1]))>ar
                  aAdd(aCol1,{1,left(aReng[i,1],ar)})
                  nReng++
                  aAdd(aCol1,{1,substr(aReng[i,1],ar+1)})
                  nReng++
               else
                  aAdd(aCol1,{1,aReng[i,1]})
                  nReng++
               endif
            else
               if ultTipo<>aReng[i,1]
                  ultcome:= nil
                  ultTipo:= aReng[i,1]
                  if len(alltrim(aReng[i,1]))>ar
                     aAdd(aCol1,{1,left(aReng[i,1],ar)})
                     nReng++
                     aAdd(aCol1,{1,substr(aReng[i,1],ar+1)})
                     nReng++
                  else
                     aAdd(aCol1,{1,aReng[i,1]})
                     nReng++
                  endif
               endif
            endif
            if ultcome==nil
               ultcome:= aReng[i,4]
               aAdd(aCol1,{2,aReng[i,4]})
               nReng++
            else
               if ultcome<>aReng[i,4]
                  ultcome:= aReng[i,4]
                  aAdd(aCol1,{2,aReng[i,4]})
                  nReng++
               endif
            endif
            aAdd(aCol1,{3,aReng[i,5]})
            nReng++
         case nCol==2
            if ultTipo==nil
               ultTipo:= aReng[i,1]
               ultcome:= nil
               if len(alltrim(aReng[i,1]))>ar
                  aAdd(aCol2,{1,left(aReng[i,1],ar)})
                  nReng++
                  aAdd(aCol2,{1,substr(aReng[i,1],ar+1)})
                  nReng++
               else
                  aAdd(aCol2,{1,aReng[i,1]})
                  nReng++
               endif
            else
               if ultTipo<>aReng[i,1]
                  ultcome:= nil
                  ultTipo:= aReng[i,1]
                  if len(alltrim(aReng[i,1]))>ar
                     aAdd(aCol2,{1,left(aReng[i,1],ar)})
                     nReng++
                     aAdd(aCol2,{1,substr(aReng[i,1],ar+1)})
                     nReng++
                  else
                     aAdd(aCol2,{1,aReng[i,1]})
                     nReng++
                  endif
               endif
            endif
            if ultcome==nil
               ultcome:= aReng[i,4]
               aAdd(aCol2,{2,aReng[i,4]})
               nReng++
            else
               if ultcome<>aReng[i,4]
                  ultcome:= aReng[i,4]
                  aAdd(aCol2,{2,aReng[i,4]})
                  nReng++
               endif
            endif
            aAdd(aCol2,{3,aReng[i,5]})
            nReng++
         case nCol==3
            if ultTipo==nil
               ultTipo:= aReng[i,1]
               ultcome:= nil
               if len(alltrim(aReng[i,1]))>ar
                  aAdd(aCol3,{1,left(aReng[i,1],ar)})
                  nReng++
                  aAdd(aCol3,{1,substr(aReng[i,1],ar+1)})
                  nReng++
               else
                  aAdd(aCol3,{1,aReng[i,1]})
                  nReng++
               endif
            else
               if ultTipo<>aReng[i,1]
                  ultcome:= nil
                  ultTipo:= aReng[i,1]
                  if len(alltrim(aReng[i,1]))>ar
                     aAdd(aCol3,{1,left(aReng[i,1],ar)})
                     nReng++
                     aAdd(aCol3,{1,substr(aReng[i,1],ar+1)})
                     nReng++
                  else
                     aAdd(aCol3,{1,aReng[i,1]})
                     nReng++
                  endif
               endif
            endif
            if ultcome==nil
               ultcome:= aReng[i,4]
               aAdd(aCol3,{2,aReng[i,4]})
               nReng++
            else
               if ultcome<>aReng[i,4]
                  ultcome:= aReng[i,4]
                  aAdd(aCol3,{2,aReng[i,4]})
                  nReng++
               endif
            endif
            aAdd(aCol3,{3,aReng[i,5]})
            nReng++
         endcase
      Endfor

      impri(aCol1,aCol2,aCol3,@h,hpp,ar,rpp,CanCol)

      endprn()
   else
      //por pagina web
      Set Console Off
      Set Print On
      Set Print to comerc.htm
      Set Device To Printer
      ///////////////////////////////////
? '<html>'
? ''
? '<head>'
? '<meta http-equiv="Content-Type"'
? 'content="text/html; charset=iso-8859-1">'
? '<meta name="GENERATOR" content="Microsoft FrontPage Express 2.0">'
? '<title>Comercios adheridos</title>'
? '</head>'
? ''
? '<body bgcolor="#FFFFFF" text="#000080" link="#0000FF"'
? 'vlink="#551A8B" alink="#FF0000">'
? ''
? '<p align="center"><img src="pic505.jpg" width="214" height="56"></p>'
? ''
? '<p align="center"><a name="Comercios adheridos"><font'
? 'color="#FF0000" size="5"><strong>Comercios adheridos</strong></font></a></p>'
? ''
i:= 1
While i<=len(aReng)
   xtipo := alltrim(aReng[i,1])
   ? '<p align="center"><font color="#FF8040" size="5"><strong><u>'+xtipo+'</u></strong></font></p>'
   ? ''
   ? '<table border="1" cellspacing="1" width="957">'
   ? '    <tr>'
   ? '        <td valign="top" width="398"><font face="Times New Roman">COMERCIO</font></td>'
   ? '        <td valign="top" width="392"><font face="Times New Roman">DOMICILIO</font></td>'
   ? '    </tr>'
   while i<=len(aReng) .and. xtipo==alltrim(aReng[i,1])
      xcomer:= alltrim(aReng[i,4])
      xcomer2:= xcomer
      while i<=len(aReng) .and. xtipo==alltrim(aReng[i,1]) .and. xcomer==alltrim(aReng[i,4])
         xdomi := alltrim(aReng[i,5])
         ? '    <tr>'
         ? '        <td valign="top"><font color="#FF0000" size="4" face="Times New Roman">'+xcomer2+'</font></td>'
         ? '        <td valign="top"><font face="Times New Roman">'+xdomi +'</font></td>'
         ? '    </tr>'
         xcomer2:= ""
         i++
      enddo
   enddo
   ? '</table>'
enddo
? '</body>'
? '</html>'
      Set Console On
      Set Print Off
      Set Print to
      Set Device To Screen
      //fin pagina web
   endif
 endif   
endif
Return

Function impri(aCol1,aCol2,aCol3,h,hpp,ar,rpp,CanCol)
   local xReng
   if len(aCol1)>0 .or. len(aCol2)>0 .or. len(aCol3)>0
      setlpi(12)
      setCourier(.t.,18)
      For xReng:= 1 to max(max(len(aCol1),len(aCol2)),len(aCol3))
         if len(aCol1)>=xReng
            do case
            case aCol1[xReng,1]==1
               ?? "  ¦"+nNegrita(nSubraya(alltrim(aCol1[xReng,2])))+space(ar-len(alltrim(aCol1[xReng,2])))+"¦"
            case aCol1[xReng,1]==2
               ?? "  ¦"+nNegrita(alltrim(aCol1[xReng,2]))+space(ar-len(alltrim(aCol1[xReng,2])))+"¦"
            case aCol1[xReng,1]==3
               ?? "  ¦"+nItalico(nNegrita(padr(aCol1[xReng,2],ar)))+"¦"
            endcase
         else
            ?? "  ¦"+space(ar)+"¦"
         endif
         if len(aCol2)>=xReng
            do case
            case aCol2[xReng,1]==1
               ?? nNegrita(nSubraya(alltrim(aCol2[xReng,2])))+space(ar-len(alltrim(aCol2[xReng,2])))+"¦"
            case aCol2[xReng,1]==2
               ?? nNegrita(alltrim(aCol2[xReng,2]))+space(ar-len(alltrim(aCol2[xReng,2])))+"¦"
            case aCol2[xReng,1]==3
               ?? nItalico(nNegrita(padr(aCol2[xReng,2],ar)))+"¦"
            endcase
         else
            ?? space(ar)+"¦"
         endif
         if CanCol>=3
            if len(aCol3)>=xReng
               do case
               case aCol3[xReng,1]==1
                  ?? nNegrita(nSubraya(alltrim(aCol3[xReng,2])))+space(ar-len(alltrim(aCol3[xReng,2])))+"¦"
               case aCol3[xReng,1]==2
                  ?? nNegrita(alltrim(aCol3[xReng,2]))+space(ar-len(alltrim(aCol3[xReng,2])))+"¦"
               case aCol3[xReng,1]==3
                  ?? nItalico(nNegrita(padr(aCol3[xReng,2],ar)))+"¦"
               endcase
            else
               ?? space(ar)+"¦"
            endif
         endif
         ?
      endfor
      if str(h/hpp,10,2)<>str(int(h/hpp),10,2)
         while xreng<=rpp+1
            xreng++
            ?
         enddo
         ? "   "+replicate(".",(ar+1)*CanCol)
         ?
      endif
      setCourier(.f.)
      setlpi(6)
      if str(h/hpp,10,2)==str(int(h/hpp),10,2)
         eject
      endif
      h++
   endif
return


Function titComtipo(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(empresa)
   ?
   ? nNegrita("     Listado de comercios adheridos al "+dtoc(myDate())+"         Hoja:"+Str(h++,4))
   ?
   ? "      -------------------------------------------------------------"
   ? "      Tipo de Comercio"
   ? "      Comercio                       Domicilio"
   ? "      -------------------------------------------------------------"
   return .t.
endif
return .f.


Function LstConfDat()
xfec1:= xfec2:= myDate()
xnomb:= space(30)
xSP:= "T"
xSxT:= "T"
while .t.
   xnomb:= space(30)
   nRecu(5,5,11,70)
   @ 6,6 Say "Nombre:" get xnomb Picture "@!"
   @ 7,6 Say "Fecha Desde:" get xfec1 when empty(xnomb)
   @ 8,6 Say "      Hasta:" get xfec2 when empty(xnomb)
   @ 9,6 Say " Solo Pend.: (S/N/T)" get xSP Picture "!" valid xSP$"SNT"
   @10,6 Say " Solo X Te.: (S/N/T)" get xSxT Picture "!" valid xSxT$"SNT"
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   if empty(xnomb)
      confdat->(dbSetOrder(3))
      confdat->(dbSeek(dtos(xfec1),.t.))
      bbloq:= {|| !eof() .and. fecha<=xfec2 }
   else
      confdat->(dbSetOrder(1))
      select confdat
      xnomb:= alltrim(xnomb)
      set filter to xnomb$nombre
      dbGoTop()
      bbloq:= {|| !eof() }
   endif
   while confdat->(eval(bBloq))
      xxok:= .t.
      xxok1:= .f.
      xxok2:= .f.
      if xSP=="S"
         xxok1:= empty(confdat->codop)
      endif	 
      if xSP=="N"
         xxok1:= !empty(confdat->codop)
      endif	 
      if xSxT=="S"
         xxok2:= confdat->portel=="S"   
      endif
      if xSxT=="N"
         xxok2:= confdat->portel<>"S"   
      endif
      if xxok1 .and. xxok2
      ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
      ? "FECHA:",confdat->fecha,confdat->hora,"DOC.",confdat->dni,"NOMBRE:",confdat->nombre
      if confdat->portel=="S"
         ? "POR TELEFONO",confdat->pendiente
      endif
      if !empty(confdat->pedUserID)
         ? "PEDIDO POR:",n_whoami(confdat->PedUserID)
      endif
      ? "ESTADO:",confdat->(VerOpcion())
      setComp(.t.)
      if !(confdat->opcion==3 .or. confdat->opcion==6 .or. confdat->opcion==9)
         ? "DOMI.:",confdat->domicilio,"BARRIO:",confdat->barrio,"LOC.:",confdat->localidad
         ? "TELE.:",confdat->telefono
         if confdat->datosok$"NS"
            if !empty(confdat->obs1)
               ? "OBS:",confdat->obs1
            endif
            if !empty(confdat->obs2)
               ? "    ",confdat->obs2
            endif
            if !empty(confdat->obs3)
               ? "    ",confdat->obs3
            endif
            if confdat->datosok=="S"
               ?? " OK"
            else
               ?? " ERROR"
            endif
            ? "USUARIO:",n_whoami(confdat->userid),"FECHA:",confdat->fecconf,confdat->horaconf
         endif
      endif
      if !(confdat->opcion==2 .or. confdat->opcion==5 .or. confdat->opcion==8)
         ?
         ? "EMPRESA:",confdat->empresa
         ? "DOMI.:",confdat->domiemp,"BARRIO:",confdat->barrioemp,"LOC.:",confdat->locaemp
         ? "TELE.:",confdat->teleemp

         if confdat->datosokemp$"NS"
            if !empty(confdat->obs1emp)
               ? "OBS:",confdat->obs1emp
            endif
            if !empty(confdat->obs2emp)
               ? "    ",confdat->obs2emp
            endif
            if !empty(confdat->obs3emp)
               ? "    ",confdat->obs3emp
            endif
            if confdat->datosokemp=="S"
               ?? " OK"
            else
               ?? " ERROR"
            endif
            ? "USUARIO:",n_whoami(confdat->useridemp),"FECHA:",confdat->fecconfemp,confdat->horaconfem
         endif
      endif
      setComp(.f.)
      endif
      confdat->(dbSkip())
   enddo
   ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
   if !empty(xnomb)
      select confdat
      set filter to
   endif
   eject
   endprn()
enddo
Return
