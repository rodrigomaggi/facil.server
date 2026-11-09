#include "print.ch"
#include "inkey.ch"

function pcaja(conacum,lmodo)
//es para reimprimir o rearmar planilla de caja
local xop,error:= 0
ifnil(@lmodo,.f.)
if lmodo
   if !getclave("R9?")
      return
   endif
   pFecha:= fstday(date())-1
   nRecu(5,5,7,70)
   @ 6,6 Say "Planilla Acumulada Hasta:" Get pFecha
   read
   if lastkey()==27
      return
   endif
endif
arqueos->(dbSetOrder(2))
if !arqueos->(dbSeek(dtos(pfecha)+str(_caja,10),.f.))
   Error("Arqueo no realizado por cajero")
   error:= 1
endif
if empty(arqueos->supervisor)
   error("Arqueo no confirmado por controlador")
   error:= 2
endif
if lmodo
   if error==0
      if mcdeta->(dbSeek(arqueos->id,.f.))
         xop:= 1
      else
         xop:= 2
      endif
   else
      xop:= 3
   endif
else
   if error==0
      if mcdeta->(dbSeek(arqueos->id,.f.))
         xop:= Confirm("Seleccione:",{"Reimprimir","Recalcular"})
      else
         xop:= 2
      endif
   else
      xop:= 3
   endif
endif
do case
case xop==1
   reImpreDeta(arqueos->id,conacum)
case xop==2
   if arqueos->fecha>param->utras
      PlaniCaja(arqueos->id,,conacum,.f.) //antes .t.
   else
      Error("No se puede recalcular cajas traspasadas")
   endif
case xop==3
   if lmodo
      PlaniCaja(arqueos->id,.f.,conacum)
   else
      if getclave("R9?")
         PlaniCaja(arqueos->id,.f.,conacum)
      endif
   endif
endcase
return

function planiCaja(xarq,xmodo,conacum,vistaprevia)

ifnil(@vistaprevia,.f.)
ai_p:= 0
ai_d:= 0
ai_e:= 0
ai_b:= 0
ai_bn:= 0
ae_p:= 0
ae_d:= 0
ae_e:= 0
ae_b:= 0
ae_bn:= 0

if xmodo==nil
   xmodo:= .t.
endif
if conacum==nil
   conacum:= .f.
endif
if xmodo
   arqueos->(dbSetOrder(1))
   if !arqueos->(dbSeek(xarq,.f.))
      Error("Arqueo no realizado por cajero",str(xarq,10),arqueos->(indexkey()))
      return
   endif
   if empty(arqueos->supervisor)
      error("Arqueo no confirmado por controlador")
      return
   endif
   fec1:= arqueos->fecha
   mcdeta->(dbSeek(xarq,.f.))
   while mcdeta->(!Eof() .and. id==xarq)
      mcdeta->(nrlock())
      mcdeta->(dbDelete())
      mcdeta->(dbSkip())
      work()
   enddo
   __TotArq:= totArq(fec1)
else
   fec1:= pFecha
   __TotArq:= {0,0,0,0,0}
endif
__SaldoAcum:= 0
__PSaldoAcum:= 0
__DSaldoAcum:= 0
__BSaldoAcum:= 0
__NSaldoAcum:= 0
__ESaldoAcum:= 0
__Saldo:= 0
__PSaldo:= 0
__DSaldo:= 0
__BSaldo:= 0
__NSaldo:= 0
__ESaldo:= 0
__Ingr:= 0
__Egre:= 0
__PIngr:= 0
__PEgre:= 0
__DIngr:= 0
__DEgre:= 0
__BIngr:= 0
__BEgre:= 0
__NIngr:= 0
__NEgre:= 0
__EIngr:= 0
__EEgre:= 0
//if vistaprevia
//    startprn(,1)
//else
startprn(.f.,1)
//endif
SetOrientation(1)
? nExpande(empresa)
?
? nNegrita("Planilla de Caja:"+str(_caja,3)),nExpande(dtoc(fec1))
?
if conacum
   setcomp(.t.)
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   ? "MOVIMIENTOS                                    ACUM.TOTAL   ACUM.PESOS ACUM.DOLAR ACUM.EUROS"
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   setcomp(.f.)
else
   setcomp(.t.)
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴TOTAL컴컴컴컴컴컴컴컴횾ESOS컴컴컴컴컴컴컴컴횯OLARES컴컴컴컴컴컴컴EUROS컴컴컴컴컴"
   ? "MOVIMIENTOS                                       INGRESO       EGRESO      INGRESO       EGRESO    INGRESO     EGRESO    INGRESO     EGRESO"
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   setcomp(.f.)
endif
    //12345678901234567890123456789012345678901234 123456789012 123456789012 123456789012 123456789012 1234567890 1234567890 1234567890 1234567890

if fec1>=ctod("28/01/2002")
   select salAdm
   dbSetOrder(1)
   dbSeek(dtos(fec1),.t.)
   dbSkip(-1)
   __AdmSaldo:= Saldo
   __AdmPSaldo:= PSaldo
   __AdmDSaldo:= DSaldo
   __AdmBSaldo:= BSaldo
   __AdmBNSaldo:= BNSaldo
   __AdmESaldo:= ESaldo
else
   __AdmSaldo:= 0
   __AdmPSaldo:= 0
   __AdmDSaldo:= 0
   __AdmBSaldo:= 0
   __AdmBNSaldo:= 0
   __AdmESaldo:= 0
endif

select arqueos
dbsetorder(1)
select salCaj
dbSetOrder(1)
set relation to id into arqueos
set filter to arqueos->caja==_caja
dbSeek(dtos(fec1),.t.)
dbSkip(-1)
__SaldoAcum:= 0
__PSaldoAcum:= 0
__DSaldoAcum:= 0
__BSaldoAcum:= 0
__NSaldoAcum:= 0
__ESaldoAcum:= 0
__Saldo:= Saldo
__SaldoAnt:= Saldo
__PSaldo:= PSaldo
__PSaldoAnt:= PSaldo
__DSaldo:= DSaldo
__DSaldoAnt:= DSaldo
__BSaldo:= BSaldo
__BSaldoAnt:= BSaldo
__NSaldo:= BNSaldo
__NSaldoAnt:= BNSaldo
__ESaldo:= ESaldo
__ESaldoAnt:= ESaldo

aCodInt:= {}
ximptot:= 0
if _caja==1
   Select plazofij
   set order to 2
   DBSeek(Dtos(fec1),.t.)
   while !EOF() .and. fecha==fec1
	if plazofij->interno==0
      if fec1<=ctod("29/01/2004")
         ximptot+= plazofij->importe
      else
         if plazofij->moneda=="D"
            ae_d+= plazofij->importe
	 else
            ae_p+= plazofij->importe
	 endif
      endif
	endif
      dbSkip()
   enddo
   movCaja(35,xarq,fec1,0,ximptot ,"PLAZOS FIJOS ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif

ximptot:= 0
ximpb:= 0
ximpbn:= 0
ximpd:= 0
xhono2:= 0
if _caja==1
   honocred->(dbSetOrder(2))
   honocred->(DBSeek(Dtos(fec1),.t.))
   while honocred->(!EOF() .and. fecpago==fec1)
      ximptot+= honocred->monto
      ximpb+= honocred->bonos
      ximpbn+= honocred->lecop
      ximpd+= honocred->dolar
      xhono2+= honocred->hono2
      honocred->(dbSkip())
   enddo
   movCaja(38,xarq,fec1,ximptot,0 ,"HONORARIOS A PAGAR ",xmodo,@aCodInt,ximpd,0,ximpb,0,ximpbn,0,0,0,conacum)
   if xhono2 > 0
      movCaja(49,xarq,fec1,0,xhono2 ,"COMISION ABOGADO ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
   endif
endif

ximptot:= 0
xtotret:= 0
if _caja==1
   Select plazofij
   set order to 3
   DBSeek(Dtos(fec1),.t.)
   while !EOF() .and. feccob==fec1
	if plazofij->interno==0
      if fec1<=ctod("29/01/2004")
         ximptot+= plazofij->(importe+intgan)
         xtotret+= plazofij->retgan
      else
         if plazofij->moneda=="D"
            ai_d+= plazofij->(importe+intgan-retgan)
	 else
            ai_p+= plazofij->(importe+intgan-retgan)
	 endif
      endif
	endif
      dbSkip()
   enddo
   movCaja(36,xarq,fec1,ximptot,0 ,"COBRANZA PLAZOS FIJOS ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
   movCaja(37,xarq,fec1,0,xtotret ,"RET.GAN. POR PLAZOS FIJOS ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif
select mae_cred
set order to 4
DBSeek(Dtos(fec1),.t.)
xint:= 0
xcapicc:= xcapisuc:=0
xsellacc:= xsellasuc:= 0
xcargocc:= xcargosuc:= 0
xsegurocc:= xsegurosuc:= 0
xcapicomer:= 0
xcheques:= 0
xbonos1:= 0
xbonos2:= 0
x1capiDolar:= 0
x2capiDolar:= 0
x1capiBonos:= 0
x2capiBonos:= 0
stbonos:= 0
stdolar:= 0
totdebitos:= 0
while !EOF() .and. fecalta==fec1
   mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
    auxsuc:= val(substr(mae_cred->factura,2,1))
    if auxsuc==9
	auxsuc:= 2
    endif
    totdebitos+= mae_cred->debitos
   if auxsuc==suc //mae_oper->sucursal==suc
      if mae_cred->ppagado<>0 .or. mae_cred->dpagado<>0 .or. mae_cred->bpagado<>0
         if mae_cred->comercio<>0 .and. mae_cred->comercio<>213
            xcapicomer+= capital
         endif
         xcapisuc+= capital
         xsellasuc += sellado
	 xcargosuc += cargos
         xsegurosuc+= seguro
         if !empty(mae_cred->cheque) .and. !("^"+alltrim(mae_cred->cheque)+"^"$"^BONOS^EFE^")
            xcheques+= ppagado
            x2capidolar+= dpagado+ddescontar
            x2capibonos+= bpagado+bdescontar
         else
            x2capidolar+= dpagado+ddescontar
            x2capibonos+= bpagado+bdescontar
         endif
      else
         if mae_cred->comercio<>0 .and. mae_cred->comercio<>213
            xcapicomer+= capital
         endif
         if substr(factura,2,1)=="1"
            xcapicc += capital
            xsellacc += sellado
	    xcargocc += cargos
	    xsegurocc+= seguro
         else
            xcapisuc+= capital
            xsellasuc += sellado
	    xcargosuc += cargos
	    xsegurosuc+= seguro
         endif
         //if pagado>0 .and. !empty(cheque)
         if !empty(cheque)
            if alltrim(cheque)=="BONOS"
               if substr(factura,2,1)=="1"
                  xbonos1+= bonos
               else
                  xbonos2+= bonos
               endif
            else
               xcheques+= pagado
            endif
         endif
         xint+= (impcuota*cuotas)-capital
         if mae_oper->moneda==1
            if bdescontar>0
               stbonos+= bdescontar
            endif
            if ddescontar>0
               stdolar+= ddescontar
            endif
         endif
         if mae_oper->moneda==2
            if ddescontar>0
               if substr(factura,2,1)=="1"
                  x1capidolar+= min((capital-sellado),ddescontar)
               else
                  x2capidolar+= min((capital-sellado),ddescontar)
               endif
            endif
         endif
         if mae_oper->moneda==3
            if bdescontar>0
               if substr(factura,2,1)=="1"
                  x1capibonos+= min((capital-sellado),bdescontar)
               else
                  x2capibonos+= min((capital-sellado),bdescontar)
               endif
            endif
         endif
      endif
   endif
   skip
enddo
movCaja(1,xarq,fec1,0,xcapicc  ,"CREDITOS OTORGADOS SUC 1 ",xmodo,@aCodInt,0,x1capidolar,0,xbonos1+x1capibonos,0,0,0,0,conacum)
movCaja(1,xarq,fec1,0,xcapisuc-xcapicomer,"CREDITOS OTORGADOS",xmodo,@aCodInt,0,x2capidolar+stdolar,0,xbonos2+x2capibonos+stbonos,0,0,0,0,conacum)
movCaja(34,xarq,fec1,xcheques,0,"CREDITOS OTORGADOS POR BANCO",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
movCaja(25,xarq,fec1,xsellacc, 0,"SELLADO CREDITOS SUC 1 ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
movCaja(25,xarq,fec1,xsellasuc,0,"SELLADO CREDITOS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
movCaja(41,xarq,fec1,xcargocc, 0,"CARGOS CREDITOS SUC 1 ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
movCaja(41,xarq,fec1,xcargosuc,0,"CARGOS CREDITOS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
if fec1>=ctod("13/03/2013")
   movCaja(46,xarq,fec1,xsegurocc, 0,"SEGURO CREDITOS SUC 1 ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
   movCaja(46,xarq,fec1,xsegurosuc,0,"SEGURO CREDITOS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif
movCaja(61,xarq,fec1,totdebitos,0,"CREDITOS EXPRESS IMPUESTOS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
select impupago
dbSetOrder(2)
ttotcob:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
t5totcob:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
xtotcob:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
x5totcob:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
xcuotb1:= xcuotb2:= xcuotee:= xcuotbs:= xcuotba:= xcuotbn:= xcuotbe:= xcuotbm:= xcuotbo:= 0
xgastb1:= xgastb2:= xgastee:= xgastbs:= xgastba:= xgastbn:= xgastbe:= xgastbm:= xgastbo:= 0
xpunib1:= xpunib2:= xpuniee:= xpunibs:= xpuniba:= xpunibn:= xpunibe:= xpunibm:= xpunibo:= 0
xdescb1:= xdescb2:= xdescee:= xdescbs:= xdescba:= xdescbn:= xdescbe:= xdescbm:= xdescbo:= 0
aRecibos:= {} //{recibo,suc,abog,pesos,dolar,bonos,t/c,lecop}
DBSeek(Dtos(fec1),.t.)
While !eof() .and. Fecha<=Fec1
   if left(recibo,1)=="X"
      xrecibo:= substr(recibo,2)
   else
      xrecibo:= recibo
   endif
   do case
   case substr(xrecibo,2,1)=="4"
      if _caja==2
         xpos:= aScan(aRecibos,{|x| x[1]==recibo})
         if xpos==0
            aMon:= GetMoneda(recibo,fecha)
            aAdd(aRecibos,{recibo,4,0,aMon[4],aMon[5],aMon[6],"A",aMon[9]})
         endif
         xcuotb1+= capital+interes
         xgastb1+= gastosrec
         xpunib1+= punitorios
         xdescb1+= descuentos
      endif
   case substr(xrecibo,2,1)=="2"
      if _caja==1
         xpos:= aScan(aRecibos,{|x| x[1]==recibo})
         if xpos==0
            aMon:= GetMoneda(recibo,fecha)
            aAdd(aRecibos,{recibo,2,0,aMon[4],aMon[5],aMon[6],"A",aMon[9]})
         endif
         xcuotb2+= capital+interes
         xgastb2+= gastosrec
         xpunib2+= punitorios
         xdescb2+= descuentos
      endif
   case substr(xrecibo,2,1)$"35"
         if (substr(xrecibo,2,1)=="3" .and. _caja==1) .or. (substr(xrecibo,2,1)=="5" .and. _caja==2)
            caj_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
            xabo:= caj_cred->abogado
            if xabo==0
               xabo:= 4
            endif
            fecrec:= impupago->Fecha
            num_rec:= impupago->recibo
            if moracpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.))
               if !rangos(xabo,20,40)
                  xabo:= 5
               endif
            else
               if xabo==5
                  xabo:= 4
               endif
            endif
            xAbo:= enqueAbo(xAbo,fecrec,impupago->codop,impupago->nrocred)
/////
            if Caj_cred->Abogado>0 .and. !str(Caj_Cred->Abogado,1)$"45" .and. empty(caj_cred->fec3)
               xAbo:= Caj_Cred->Abogado
               if rangos(xAbo,20,40)
                  if !empty(caj_cred->cobrojud)
                     xAbo:= 4
                  endif
               endif
	    else
	       if !empty(caj_cred->fec3)
	          xabo:= 6
	       else
	          if xabo==6
		     xabo:= 4
		  endif	  
	       endif
	    endif
/////	    
	    
	    
            xpos:= aScan(aRecibos,{|x| x[1]==recibo})
            if xpos==0
               aMon:= GetMoneda(recibo,fecha)
               aAdd(aRecibos,{recibo,val(substr(xrecibo,2,1)),xabo,aMon[4],aMon[5],aMon[6],"C",aMon[9]})
            endif
            if _caja==1	 
               xtotcob[xabo]+= capital+interes+gastosrec+punitorios-descuentos
            else	 
               x5totcob[xabo]+= capital+interes+gastosrec+punitorios-descuentos
            endif
         endif	    
   otherwise
      if _caja==1
         xcuotee+= capital+interes
         xgastee+= gastosrec
         xpuniee+= punitorios
         xdescee+= descuentos
      endif
   endcase
   skip
enddo
//tarjetas
ttotal:= 0
tpunit:= 0
tgastos:= 0
tdescuen:= 0
scttotal:= 0
sctpunit:= 0
sctgastos:= 0
sctdescuen:= 0
swttotal:= 0
swtpunit:= 0
asttotal:= 0
astpunit:= 0
nuttotal:= 0
nutpunit:= 0
efttotal:= 0
eftpunit:= 0
mattotal:= 0
matpunit:= 0
otttotal:= 0
ottpunit:= 0
Select Cta_Tarj
dbSetOrder(4)
dbSeek(dtos(Fec1),.t.)
While !eof() .and. FecAlt<=Fec1
   if !Empty(cta_tarj->nroRec)
      if _caja==2
         if subStr(cta_Tarj->nroRec,2,1)=="4"
            xpos:= aScan(aRecibos,{|x| x[1]==cta_Tarj->nroRec})
            if xpos==0
               aMon:= GetMoneda(cta_Tarj->nroRec,cta_Tarj->FecAlt)
               aAdd(aRecibos,{cta_Tarj->nroRec,4,0,aMon[4],aMon[5],aMon[6],"A",aMon[9]})
            endif
            do case
               case cta_tarj->codint==2
                    ttotal   += cta_tarj->haber
               case cta_Tarj->codint==6
                    tpunit   += cta_tarj->debe
               case cta_tarj->codint==10
                    tgastos  += cta_tarj->haber
                    ttotal   += cta_tarj->haber
               case cta_tarj->codint==12
                    tdescuen += cta_tarj->haber
            endCase
         endif
         if subStr(cta_Tarj->nroRec,2,1)="5"
            caj_tarj->(dbSeek(cta_tarj->titular,.f.))
            xabo:= caj_tarj->abogado
            if cta_tarj->codint==2 .or. cta_tarj->codint==10
               if xabo==0
                  xabo:= 4
               endif
               fecrec:= cta_Tarj->FecAlt
               num_rec:= cta_tarj->nrorec
               if moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.))
                  xabo:= 5
               else
                  if xabo==5
                     xabo:= 4
                  endif
               endif
               xpos:= aScan(aRecibos,{|x| x[1]==cta_Tarj->nroRec})
               if xpos==0
                  aMon:= GetMoneda(cta_Tarj->nroRec,cta_Tarj->FecAlt)
                  aAdd(aRecibos,{cta_Tarj->nroRec,5,xabo,aMon[4],aMon[5],aMon[6],"T",aMon[9]})
               endif
               t5totcob[xabo]+= cta_tarj->haber
            endif
	 
         endif	    
      endif
      if _caja==1
         if subStr(cta_Tarj->nroRec,2,1)=="2"
            xpos:= aScan(aRecibos,{|x| x[1]==cta_Tarj->nroRec})
            if xpos==0
               aMon:= GetMoneda(cta_Tarj->nroRec,cta_Tarj->FecAlt)
               aAdd(aRecibos,{cta_Tarj->nroRec,2,0,aMon[4],aMon[5],aMon[6],"A",aMon[9]})
            endif
            do case
               case cta_tarj->codint==2
                    scttotal   += cta_tarj->haber
               case cta_Tarj->codint==6
                    sctpunit   += cta_tarj->debe
               case cta_tarj->codint==10
                    sctgastos  += cta_tarj->haber
                    scttotal   += cta_tarj->haber
               case cta_tarj->codint==12
                    sctdescuen += cta_tarj->haber
            endCase
         endif
         if subStr(cta_Tarj->nroRec,2,1)="3"
            caj_tarj->(dbSeek(cta_tarj->titular,.f.))
            xabo:= caj_tarj->abogado
            xabo:= enqueAbo(xabo,cta_tarj->fecalt,,,cta_tarj->titular)
            if cta_tarj->codint==2 .or. cta_tarj->codint==10
               if xabo==0
                  xabo:= 4
               endif
               fecrec:= cta_Tarj->FecAlt
               num_rec:= cta_tarj->nrorec
               if moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.))
                  xabo:= 5
               else
                  if xabo==5
                     xabo:= 4
                  endif
               endif
               xpos:= aScan(aRecibos,{|x| x[1]==cta_Tarj->nroRec})
               if xpos==0
                  aMon:= GetMoneda(cta_Tarj->nroRec,cta_Tarj->FecAlt)
                  aAdd(aRecibos,{cta_Tarj->nroRec,3,xabo,aMon[4],aMon[5],aMon[6],"T",aMon[9]})
               endif
               ttotcob[xabo]+= cta_tarj->haber
            endif
         endif
      endif
   endif
   skip
endDo
dbSetOrder(1)
Select Aj_Tarj
dbSetOrder(2)
dbSeek(dtos(Fec1),.t.)
While !eof() .and. FecMov<=Fec1
   if !Empty(aj_tarj->Recibo) .and. aj_tarj->sucursal==if(_caja==1,3,5)
      caj_tarj->(dbSeek(aj_tarj->titular,.f.))
      xabo:= caj_tarj->abogado
      if aj_tarj->codint==2
         if xabo==0
            xabo:= 4
         endif
         xpos:= aScan(aRecibos,{|x| x[1]==PadR(__B3+Alltrim(str(aj_Tarj->Recibo)),14)})
         if xpos==0
            aMon:= GetMoneda(PadR(__B3+Alltrim(str(aj_Tarj->Recibo)),14),aj_Tarj->FecMov)
            aAdd(aRecibos,{PadR(__B3+Alltrim(str(aj_Tarj->Recibo)),14),3,xabo,aMon[4],aMon[5],aMon[6],"T",aMon[9]})
         endif
	 if _caja==1
            ttotcob[xabo]+= aj_tarj->haber
	 else
            t5totcob[xabo]+= aj_tarj->haber
	 endif    
      endif
   endif
   skip
endDo
xcob1dolar:= 0
xcob1bonos:= 0
xcob1lecop:= 0
xcob2dolar:= 0
xcob2bonos:= 0
xcob2lecop:= 0
for jj:= 1 to len(aRecibos)
   if aRecibos[jj,2]==4
       xcob1dolar+= aRecibos[jj,5]
       xcob1bonos+= aRecibos[jj,6]
       xcob1lecop+= aRecibos[jj,8]
   endif
   if aRecibos[jj,2]==2
       xcob2dolar+= aRecibos[jj,5]
       xcob2bonos+= aRecibos[jj,6]
       xcob2lecop+= aRecibos[jj,8]
   endif
endfor
if _caja==2
   movCaja(2,xarq,fec1,xcuotb1+xgastb1+xpunib1-xdescb1, 0 ,"COBRANZA CRED. SUC 4",xmodo,@aCodInt,xcob1dolar,0,xcob1bonos,0,xcob1lecop,0,0,0,conacum)
endif
if _caja==1
   movCaja(2,xarq,fec1,xcuotb2+xgastb2+xpunib2-xdescb2, 0 ,"COBRANZA CRED.",xmodo,@aCodInt,xcob2dolar,0,xcob2bonos,0,xcob2lecop,0,0,0,conacum)
endif
if _caja==2
   movCaja(4,xarq,fec1,ttotal, 0 ,"COBRANZA TARJ. SUC 4",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif
if _caja==1
   movCaja(4,xarq,fec1,scttotal, 0 ,"COBRANZA TARJ.",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif
for jj:= 1 to len(xtotcob)
    xcobdolar:= 0
    xcobbonos:= 0
    xcoblecop:= 0
    for qq:= 1 to len(aRecibos)
       if aRecibos[qq,3]==jj .and. aRecibos[qq,2]==3 .and. aRecibos[qq,7]=="C"
           xcobdolar+= aRecibos[qq,5]
           xcobbonos+= aRecibos[qq,6]
           xcoblecop+= aRecibos[qq,8]
       endif
    endfor
    if _caja==1
       movCaja(3,xarq,fec1,xtotcob[jj], 0 ,"COBRANZA DE CRED. "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),xmodo,@aCodInt,xcobdolar,0,xcobbonos,0,xcoblecop,0,0,0,conacum)
    endif
endfor
for jj:= 1 to len(x5totcob)
    xcobdolar:= 0
    xcobbonos:= 0
    xcoblecop:= 0
    for qq:= 1 to len(aRecibos)
       if aRecibos[qq,3]==jj .and. aRecibos[qq,2]==5 .and. aRecibos[qq,7]=="C"
           xcobdolar+= aRecibos[qq,5]
           xcobbonos+= aRecibos[qq,6]
           xcoblecop+= aRecibos[qq,8]
       endif
    endfor
    if _caja==2
       movCaja(3,xarq,fec1,x5totcob[jj], 0 ,"COBRANZA DE CRED. "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),xmodo,@aCodInt,xcobdolar,0,xcobbonos,0,xcoblecop,0,0,0,conacum)
    endif
endfor

for jj:= 1 to len(ttotcob)
    xcobdolar:= 0
    xcobbonos:= 0
    xcoblecop:= 0
    for qq:= 1 to len(aRecibos)
       if aRecibos[qq,3]==jj .and. aRecibos[qq,2]==3 .and. aRecibos[qq,7]=="T"
           xcobdolar+= aRecibos[qq,5]
           xcobbonos+= aRecibos[qq,6]
           xcoblecop+= aRecibos[qq,8]
       endif
    endfor
    if _caja==1
       movCaja(5,xarq,fec1,ttotcob[jj], 0 ,"COBRANZA DE TARJ. "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),xmodo,@aCodInt,xcobdolar,0,xcobbonos,0,xcoblecop,0,0,0,conacum)
    endif
endfor

for jj:= 1 to len(t5totcob)
    xcobdolar:= 0
    xcobbonos:= 0
    xcoblecop:= 0
    for qq:= 1 to len(aRecibos)
       if aRecibos[qq,3]==jj .and. aRecibos[qq,2]==5 .and. aRecibos[qq,7]=="T"
           xcobdolar+= aRecibos[qq,5]
           xcobbonos+= aRecibos[qq,6]
           xcoblecop+= aRecibos[qq,8]
       endif
    endfor
    if _caja==2
       movCaja(5,xarq,fec1,t5totcob[jj], 0 ,"COBRANZA DE TARJ. "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),xmodo,@aCodInt,xcobdolar,0,xcobbonos,0,xcoblecop,0,0,0,conacum)
    endif
endfor

//ver ingresos por cobranzas en dolares y en bonos

//
//tarjetas
//impuestos y servicios, prestamos FC 99,100,103,106 y 3000
//ventas en efectivo
tneto:= 0
tiva:= 0
tdneto:= 0
tdiva:= 0
ventas->(dbSetOrder(1))
ventas->(dbSeek(dtos(fec1),.f.))
while ventas->(!Eof() .and. fecha==fec1)
   if empty(ventas->cupon)
      tneto+= ventas->neto
      tiva+= ventas->iva
      if ventas->moneda=="D"
         tdneto+= ventas->neto
         tdiva+= ventas->iva
      endif
   endif
   ventas->(dbSkip())
enddo
movCaja(33,xarq,fec1,tneto+tiva,0,"PROMOCION EN EFECTIVO",xmodo,@aCodInt,tdneto+tdiva,0,0,0,0,0,0,0,conacum)

xcheques:= 0
xbonos:= 0

descdolar:= 0
ntanticli:= 0
ntcomis:= ntsubtot:= 0
totanti:= 0
totantid:= 0
totantib:= 0
totantibn:= 0
select cupones
set order to 4
dbSeek(dtos(fec1),.f.)
While !Eof() .and. fecpres==fec1
   if cupones->anticipo>0
      if (_caja==1 .and. cupones->sucursal<>4) .or. (_caja==2 .and. cupones->sucursal==4)
         totanti+= cupones->anticipo
         aMon:= GetMoneda(cupones->RecAnti,cupones->Fecpres)
         totantid+= aMon[5]
         totantib+= aMon[6]
         totantibn+= aMon[9]
      endif
   endif
   skip
endDo

movCaja(45,xarq,fec1,totanti,0,"ANTICIPOS DE IMP Y SERVICIOS ",xmodo,@aCodInt,totantid,0,totantib,0,totantibn,0,0,0,conacum)

aComercio:= {3000}
for i:= 1 to len(aComercio)
   select cupones
   set order to 4
   dbSeek(dtos(fec1)+Str(aComercio[i],5),.f.)
   While !Eof() .and. fecpres==fec1 .and. comercio==aComercio[i]
      if (_caja==1 .and. cupones->sucursal<>4) .or. (_caja==2 .and. cupones->sucursal==4)
         manticli:= 0
         if cupones->plan=="MAR"
            msubtot=total
            mtotal=0
            mcomision=total
         else
            if cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
               msubtot=total
               mtotal=msubtot/(1+comision)
               mcomision=round((msubtot-mtotal),2)
               manticli:= mcomision
               if cupones->fecalt>ctod("12/11/2007")
                  mtotal:= int(cupones->total-(mcomision*0.70))
   	       else   
                  mtotal:= int(cupones->total-(mcomision/2))
	       endif   
               if cupones->fecalt>=ctod("26/09/2006")
                  //redondear el capital de 5 en 5
                  auxi:= val(substr(str(mtotal,10,2),7,1))
                  do case
                  case auxi==0
                     xsuma:= 0
                  case auxi==1
                     xsuma:= -1
                  case auxi==2
                     xsuma:= -2
                  case auxi==3
                     xsuma:= 2
                  case auxi==4
                     xsuma:= 1
                  case auxi==5
                     xsuma:= 0
                  case auxi==6
                     xsuma:= -1
                  case auxi==7
                     xsuma:= -2
                  case auxi==8
                     xsuma:= 2
                  case auxi==9
                     xsuma:= 1
                  endcase
	       else
	          xsuma:= 0
	       endif  
	       mtotal+= xsuma      
               mcomision= round(msubtot-mtotal,2)
               manticli:= round(manticli-mcomision,2)
            else
               msubtot=total
               mtotal=msubtot/(1+comision)
               mcomision=msubtot-mtotal
            endif
         endif
         ntanticli+= round(manticli,2)
         ntcomis+=round(mcomision,2)
         ntsubtot+=round(msubtot,2)
         if !empty(cupones->cheque)
            if alltrim(cupones->cheque)=="BONOS"
               xbonos+= cupones->(bonos+bdescontar)
            else
               if alltrim(cupones->cheque)<>"EFE"
                  xcheques+= mtotal-cupones->descontar
               endif
            endif
         else
            xbonos+= cupones->(bonos+bdescontar)
         endif
         if moneda=="D"
            if ddescontar>0
               descdolar+= min(ddescontar,round(msubtot,2)-round(mcomision,2))
            endif
         endif
      endif
      skip
   endDo
endfor
movCaja(10,xarq,fec1,ntanticli,0,"ANTICIPO DE ABOGADOS ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
movCaja(6,xarq,fec1,0,ntsubtot-ntcomis,"ADELANTOS FACIL CARD ",xmodo,@aCodInt,0,descdolar,0,xbonos,0,0,0,0,conacum)
movCaja(43,xarq,fec1,xcheques,0,"ADELANTOS FACIL CARD X BANCO ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
///
/// pagos a comercios
ximpo:= 0
ximpoef:= 0
ximplecop:= 0
ximpbonos:= 0
ximpdolar:= 0
ximpoch:= 0
select pagos
set order to 2
dbseek(dtos(fec1),.f.)
while !Eof() .and. fpago==fec1
   if !anulado
      if tipo=="1"
         ximpoef+= impabona
         if numtira<>0
            ximplecop+= lecop
            ximpbonos+= bonos
            ximpdolar+= dolar
         endif
      else
         ximpoch+= impabona
      endif
   endif
   skip
enddo
if _caja==1
   movCaja(26,xarq,fec1,0,ximpoef,"PAGOS A COMERCIOS EF.",xmodo,@aCodInt,0,ximpdolar,0,ximpbonos,0,ximplecop,0,0,conacum)
endif
//////alquileres
if _caja==1 .and. fec1>=ctod("01/08/2011")
   xalq:= 0
   nuse("ALQ/RECIBOS",{"ALQ/RECIBOS1","ALQ/RECIBOS2","ALQ/RECIBOS3"},.T.,.T.)
   recibos->(dbSetOrder(3))
   recibos->(dbSeek(dtos(fec1),.f.))
   while recibos->(!eof() .and. fecha<=fec1)
      if recibos->contrato==318
         _bn:= .f.
      else
         _bn:= recibos->bn
      endif
      if !(recibos->anulado .or. _bn)
	      if fec1<ctod("29/04/2015") .or. recibos->contrato==318
            xalq+= recibos->(alquiler+impuestos+expensas+agua+luz+punitorios+gastos+acuenta-descuento)
	      else
            xalq+= recibos->(alquiler+acuentaalq-desc_alq)
	      endif
      endif
      recibos->(dbSkip())
   enddo
   recibos->(ndbclosearea())
   movCaja(11,xarq,fec1,xalq,0,"ALQUILERES           ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif
//////fin de alquileres
//transferencias de moneda
xing:= xegr:= 0
xding:= xdegr:= 0
xbing:= xbegr:= 0
xbning:= xbnegr:= 0
select transf
dbSetOrder(1)
dbSeek(dtos(fec1),.T.)
while !Eof() .and. Fecha<=fec1
   xing+= ipesos+idolar+ibonos+ilecop
   xding+= idolar
   xbing+= ibonos
   xbning+= ilecop
   xegr+= epesos+edolar+ebonos+elecop
   xdegr+= edolar
   xbegr+= ebonos
   xbnegr+= elecop
   dbSkip()
   work()
Enddo
if _caja==1
   movCaja(42,xarq,fec1,xIng,xEgr,"TRANSF MONEDA",xmodo,@aCodInt,xdIng,xdEgr,xbIng,xbEgr,xbnIng,xbnEgr,0,0,conacum)
endif
//////cambio de moneda
totip:= totib:= totibn:= totid:= totie:= 0
totep:= toteb:= totebn:= toted:= totee:= 0
select cam_mon
dbSetOrder(1)
dbSeek(dtos(fec1),.T.)
while !Eof() .and. Fecha<=fec1
   if sucursal==suc
      if CV==1 //compra
         do case
         case MONEDA==1     //1-dolar
            do case
            case MONPOR==1    //dolar
               totid+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totid+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totid+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totid+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totid+= IMPOR1
               totee+= IMPOR2
            endcase
         case MONEDA==2     //2-lecor
            do case
            case MONPOR==1    //dolar
               totib+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totib+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totib+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totib+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totib+= IMPOR1
               totee+= IMPOR2
            endcase
         case MONEDA==3     //3-lecop
            do case
            case MONPOR==1    //dolar
               totibn+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totibn+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totibn+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totibn+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totibn+= IMPOR1
               totee+= IMPOR2
            endcase
         case MONEDA==5     //3-euros
            do case
            case MONPOR==1    //dolar
               totie+= IMPOR1
               toted+= IMPOR2
            case MONPOR==2    //lecor
               totie+= IMPOR1
               toteb+= IMPOR2
            case MONPOR==3    //lecop
               totie+= IMPOR1
               totebn+= IMPOR2
            case MONPOR==4    //pesos
               totie+= IMPOR1
               totep+= IMPOR2
            case MONPOR==5    //euros
               totie+= IMPOR1
               totee+= IMPOR2
            endcase
         endcase
      else
         do case
         case MONEDA==1     //1-dolar
            do case
            case MONPOR==1    //dolar
               toted+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               toted+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               toted+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               toted+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               toted+= IMPOR1
               totie+= IMPOR2
            endcase
         case MONEDA==2     //2-lecor
            do case
            case MONPOR==1    //dolar
               toteb+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               toteb+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               toteb+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               toteb+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               toteb+= IMPOR1
               totie+= IMPOR2
            endcase
         case MONEDA==3     //3-lecop
            do case
            case MONPOR==1    //dolar
               totebn+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               totebn+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               totebn+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               totebn+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               totebn+= IMPOR1
               totie+= IMPOR2
            endcase
         case MONEDA==5     //5-euros
            do case
            case MONPOR==1    //dolar
               totee+= IMPOR1
               totid+= IMPOR2
            case MONPOR==2    //lecor
               totee+= IMPOR1
               totib+= IMPOR2
            case MONPOR==3    //lecop
               totee+= IMPOR1
               totibn+= IMPOR2
            case MONPOR==4    //pesos
               totee+= IMPOR1
               totip+= IMPOR2
            case MONPOR==5    //euros
               totee+= IMPOR1
               totie+= IMPOR2
            endcase
         endcase
      endif
   endif      
   dbSkip()
   work()
Enddo
//if _caja==1
   movCaja(47,xarq,fec1,totip+totib+totibn+totid+totie,totep+toteb+totebn+toted+totee,"CAMBIO DE MONEDA",xmodo,@aCodInt,totid,toted,totib,toteb,totibn,totebn,totie,totee,conacum)
//endif
//////pases
xing:= xegr:= 0
xding:= xdegr:= 0
xbing:= xbegr:= 0
xbning:= xbnegr:= 0
xeing:= xeegr:= 0
xssing:= xssegr:= 0
xssding:= xssdegr:= 0
xssbing:= xssbegr:= 0
xssbning:= xssbnegr:= 0
xsseing:= xsseegr:= 0
select transval
dbSetOrder(1)
dbSeek(dtos(fec1),.T.)
while !Eof() .and. Fecha<=fec1
 if ingegr$"CRA"
    if pesos>0
       ai_p+= pesos
    else
       ae_p+= -pesos
    endif
    if dolar>0
       ai_d+= dolar
    else
       ae_d+= -dolar
    endif
    if euros>0
       ai_e+= euros
    else
       ae_e+= -euros
    endif
 else
  if destino==0 
   if (suc==4 .and. sucursal==4) .or. (suc==2 .and. sucursal<>4)
      if ingegr=="I"
         xing+= pesos+dolar+euros+bonos+valep+valed+valeb+cheques+lecop
         xding+= dolar+valed
         xbing+= bonos+valeb
         xbning+= lecop
	 xeing+= euros
      else
         xegr+= pesos+dolar+euros+bonos+valep+valed+valeb+cheques+lecop
         xdegr+= dolar+valed
         xbegr+= bonos+valeb
         xbnegr+= lecop
	 xeegr+= euros
      endif
   endif
   if ingegr=="I"
      ae_p+= pesos+valep+cheques
      ae_d+= dolar+valed
      ae_b+= bonos+valeb
      ae_bn+= lecop
      ae_e+= euros
   else
      ai_p+= pesos+valep+cheques
      ai_d+= dolar+valed
      ai_b+= bonos+valeb
      ai_bn+= lecop
      ai_e+= euros
   endif
  else
   if suc<>destino
      xingegr:= ingegr
   else
      if ingegr=="I"      
         xingegr:= "E"
      else
         xingegr:= "I"
      endif      
   endif
   //pases entre suc
   xxsuc:= sucursal
   if xxsuc==0
      xxsuc:=2
   endif     
   if (suc==xxsuc .or. suc==destino)
      if xingegr=="I"
         xssing+= pesos+dolar+euros+bonos+valep+valed+valeb+cheques+lecop
         xssding+= dolar+valed
         xssbing+= bonos+valeb
         xssbning+= lecop
	 xsseing+= euros
      else
         xssegr+= pesos+dolar+bonos+valep+valed+valeb+cheques+lecop
         xssdegr+= dolar+valed
         xssbegr+= bonos+valeb
         xssbnegr+= lecop
	 xsseegr+= euros
      endif
   endif
  endif
 endif 
 dbSkip()
 work()
Enddo
movCaja(44,xarq,fec1,xIng,xEgr,"PASES",xmodo,@aCodInt,xdIng,xdEgr,xbIng,xbEgr,xbnIng,xbnEgr,xeIng,xeEgr,conacum)
movCaja(44,xarq,fec1,xSSIng,xSSEgr,"PASES ENTRE SUC",xmodo,@aCodInt,xSSdIng,xSSdEgr,xSSbIng,xSSbEgr,xSSbnIng,xSSbnEgr,xSSeIng,xSSeEgr,conacum)
xdifcot:= 0 //round(xing-xegr,2)
xtotgca:= 0
//diferencias de cotizacion
if rec_Fac->(cmpreturn(dtos(fec1),,1,.f.))
   while rec_fac->(!Eof() .and. fecha==fec1)
      if rec_fac->totp<>0 .or. rec_fac->totd<>0 .or. rec_fac->totb<>0
         xdifcot+= rec_fac->((bonos+lecop+pesos+dolar)-(totp+totd+totb))
      endif
      if (_caja==1 .and. left(rec_fac->recibo,2)$"B2B3") .or. (_caja==2 .and. left(rec_fac->recibo,2)$"B4B5")
         xtotgca+= rec_fac->gca
      endif
      rec_fac->(dbSkip())
   enddo
endif

movCaja(60,xarq,fec1,xtotgca,0,"ANTICIPO DE CREDITOS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)

if cobdolar->(cmpreturn(dtos(fec1),,2,.f.))
   xtotal:= 0
   xp:= 0
   xb:= 0
   xl:= 0
   xd:= 0
   cobdolar->(dbSetOrder(2))
   while cobdolar->(!Eof() .and. fecha==fec1)
      if cobdolar->sucursal==suc
         xtotal+= cobdolar->total
         xp+= cobdolar->pesos
         xb+= cobdolar->bonos
         xl+= cobdolar->lecop
         xd+= cobdolar->dolar
      endif	 
      cobdolar->(dbSkip())
   enddo
   movCaja(48,xarq,fec1,xp+xb+xl+xd,0,"DIFERENCIA CAMBIO X ACTAS",xmodo,@aCodInt,xd,0,xb,0,xl,0,0,0,conacum)
endif

if rec_DOL->(cmpreturn(dtos(fec1),,1,.f.))
   xp:= 0
   xd:= 0
   xb:= 0
   xbn:= 0
   xtotcta:= 0
   while rec_dol->(!Eof() .and. fecha==fec1)
      if (_caja==1 .and. left(rec_dol->recibo,2)$"B2B3") .or. (_caja==2 .and. left(rec_dol->recibo,2)$"B4B5")
         xp+= rec_dol->pesos
         xd+= rec_dol->dolar
         xb+= rec_dol->bonos
         xbn+= rec_dol->lecop
         xtotcta+= rec_dol->total
      endif	 
      rec_dol->(dbSkip())
   enddo
   movCaja(46,xarq,fec1,xtotcta,0,"RECIBOS DOLARES ",xmodo,@aCodInt,xd,0,xb,0,xbn,0,0,0,conacum)
   xdifcot+= (xp+xd+xb+xbn)-xtotcta
endif
if round(xdifcot,2)<>0
   movCaja(26,xarq,fec1,xdifcot,0,"DIFERENCIA CAMBIO ",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif
//operaciones A3

xtotop:= 0
xtotopa3:= 0
xtotopa3_pd:= 0
pxtotopa3_pd:= 0
xtot3:= 0
xtot4:= 0
opcheq1:= 0
opcheq2:= 0
opcheq3:= 0
opcheq4:= 0
opchp1:= 0
opchp2:= 0
opchp3:= 0
opchp4:= 0
opgas1:= 0
opgas2:= 0
opgas3:= 0
opgas4:= 0
opgas5:= 0
opcheq5:= 0
tgast:=  {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
tdgast:=  {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
tbgast:=  {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
tbngast:=  {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}

echtefec:= 0
echtbono:= 0
echtbanco:= 0
echtotros:= 0
echtchqdev:= 0

xtotop6:= 0
opcheq6:= 0
opchp6 := 0
opgas6 := 0

aTipoGas:= {}

xpag1dolar:= 0
xpag1bonos:= 0
xpag1lecop:= 0
xpag2dolar:= 0
xpag2bonos:= 0
xpag2lecop:= 0
xpag3dolar:= 0
xpag3bonos:= 0
xpag3lecop:= 0
xpag4dolar:= 0
xpag4bonos:= 0
xpag4lecop:= 0
xpag5dolar:= 0
xpag5bonos:= 0
xpag5lecop:= 0
xpag6dolar:= 0
xpag6bonos:= 0
xpag6lecop:= 0

opcheq9:= 0
opchp9:= 0
opgas9:= 0
xpag9dolar:= 0
xpag9bonos:= 0
xpag9lecop:= 0

popcheq9:= 0
popchp9:= 0
popgas9:= 0
pxpag9dolar:= 0
pxpag9bonos:= 0
pxpag9lecop:= 0


if _caja==1
	select opago
	dbSetOrder(3)
	dbSeek(dtos(fec1),.f.)
	while !eof() .and. fecegr<=fec1
		if !anulada
			if tipogas<>0
				if codint==8
					auxGto:= {}
					_xtot:= 0
					ctaprov->(dbsetorder(2))
					ctaprov->(dbseek(str(opago->id),.f.))
					while ctaprov->(!eof() .and. nroop==opago->id)
						if ctaprov->codint==2
							if ctaprov->(haber-debe)<>0
								_xletra:= left(ctaprov->nrocomp,1)
								_xsuc:= val(substr(ctaprov->nrocomp,3,4))
								_xnro:= val(substr(ctaprov->nrocomp,8,8))
								if existefac(ctaprov->prov_id,_xletra,_xsuc,_xnro)
									_xpos:= ascan(auxGto,{|x| x[1]==compras->tipogas})
									if _xpos==0
										aAdd(auxGto,{compras->tipogas,0})
										_xpos:= len(auxgto)
									endif
									auxgto[_xpos,2]+= ctaprov->(haber-debe)
									_xtot+= ctaprov->(haber-debe)
								else
									_xpos:= ascan(auxGto,{|x| x[1]==opago->tipogas})
									if _xpos==0
										aAdd(auxGto,{opago->tipogas,0})
										_xpos:= len(auxgto)
									endif
									auxgto[_xpos,2]+= ctaprov->(haber-debe)
									_xtot+= ctaprov->(haber-debe)
								endif
							endif
						endif
						ctaprov->(dbskip())
					enddo
					ctaprov->(dbsetorder(1))
					xm1:= opago->(efectivo+chterc+chprop+recgas)
					xm2:= opago->dolar
					xm3:= opago->bonos
					xm4:= opago->lecop
					for jjj:= 1 to len(auxgto)
						xtg:= auxgto[jjj,1]
						if jjj==len(auxgto)
							xpos:= ascan(aTipoGas,{|x| x[1]==xtg})
							if xpos==0
								aAdd(aTipoGas,{xtg,xm1,xm2,xm3,xm4})
							else
								aTipoGas[xpos,2]+= xm1
								aTipoGas[xpos,3]+= xm2
								aTipoGas[xpos,4]+= xm3
								aTipoGas[xpos,5]+= xm4
							endif	 
						else
							xcoef:= auxgto[jjj,2]/_xtot
							xpos:= ascan(aTipoGas,{|x| x[1]==xtg})
							if xpos==0
								aAdd(aTipoGas,{xtg,round(opago->(efectivo+chterc+chprop+recgas)*xcoef,2),round(opago->dolar*xcoef,2),round(opago->bonos*xcoef,2),round(opago->lecop*xcoef,2)})
							else
								aTipoGas[xpos,2]+= round(opago->(efectivo+chterc+chprop+recgas)*xcoef,2)
								aTipoGas[xpos,3]+= round(opago->dolar*xcoef,2)
								aTipoGas[xpos,4]+= round(opago->bonos*xcoef,2)
								aTipoGas[xpos,5]+= round(opago->lecop*xcoef,2)
							endif
							xm1-= round(opago->(efectivo+chterc+chprop+recgas)*xcoef,2)
							xm2-= round(opago->dolar*xcoef,2)
							xm3-= round(opago->bonos*xcoef,2)
							xm4-= round(opago->lecop*xcoef,2)
						endif
					endfor
				else
					xpos:= ascan(aTipoGas,{|x| x[1]==tipogas})
					if xpos==0
						aAdd(aTipoGas,{tipogas,opago->(efectivo+chterc+chprop+recgas),opago->dolar,opago->bonos,opago->lecop})
					else
						aTipoGas[xpos,2]+= opago->(efectivo+chterc+chprop+recgas)
						aTipoGas[xpos,3]+= opago->dolar
						aTipoGas[xpos,4]+= opago->bonos
						aTipoGas[xpos,5]+= opago->lecop
					endif
				endif
				opcheq2+= opago->chterc
				opchp2+= opago->chprop
				opgas2+= opago->recgas
			else
				do case
				case codint==1
					//operaciones a3
					xtotopa3+= opago->efectivo
					opcheq1+= opago->chterc
					opchp1+= opago->chprop
					opgas1+= opago->recgas
					xpag1dolar+= opago->dolar
					xpag1bonos+= opago->bonos
					xpag1lecop+= opago->lecop
				case codint==9
					//operaciones a3 pd
					xtotopa3_pd+= opago->efectivo
					opcheq9+= opago->chterc
					opchp9+= opago->chprop
					opgas9+= opago->recgas
					xpag9dolar+= opago->dolar
					xpag9bonos+= opago->bonos
					xpag9lecop+= opago->lecop
				case codint==2
					//gastos varios
					xtotop+= opago->(efectivo+chterc+chprop+recgas)
					opcheq2+= opago->chterc
					opchp2+= opago->chprop
					opgas2+= opago->recgas
					xpag2dolar+= opago->dolar
					xpag2bonos+= opago->bonos
					xpag2lecop+= opago->lecop
				case codint==3
					xtot3+= opago->efectivo
					opcheq3+= opago->chterc
					opchp3+= opago->chprop
					opgas3+= opago->recgas
					xpag3dolar+= opago->dolar
					xpag3bonos+= opago->bonos
					xpag3lecop+= opago->lecop
				case codint==4
					//orden de pago a abogado
					tgast[opago->abogado]+= opago->(efectivo+chterc+chprop+recgas)
					tdgast[opago->abogado]+= opago->dolar
					tbgast[opago->abogado]+= opago->bonos
					tbngast[opago->abogado]+= opago->lecop
					xtot4+= opago->efectivo
					opcheq4+= opago->chterc
					opchp4+= opago->chprop
					opgas4+= opago->recgas
				case codint==5
					//egreso de ch.terc.
					opgas5+= opago->recgas
					opcheq5+= opago->chterc
					echtefec+= opago->ingefec
					echtbono+= opago->ingbono
					echtbanco+= opago->ingbanco
					echtotros+= opago->ingotros
					echtchqdev+= opago->ingchqdev
				case codint==6
					//cambio de cheque propio
					xtotop6+= opago->efectivo
					opcheq6+= opago->chterc
					opchp6+= opago->chprop
					opgas6+= opago->recgas
					xpag6dolar+= opago->dolar
					xpag6bonos+= opago->bonos
					xpag6lecop+= opago->lecop
				endcase
			endif
		endif
		dbSkip()
	enddo
	
	opago->(dbsetorder(1))
	cambioch->(dbsetorder(2)) 
	if cambioch->(dbseek(dtos(fec1),.f.))
		while cambioch->(!eof() .and. fecha==fec1)
			if cambioch->fecha>cambioch->date
				opago->(dbseek(cambioch->nroop,.f.))
				if opago->codint==9 .and. !opago->anulada .and. !empty(opago->fecegr)
					//operaciones a3 pd
					pxtotopa3_pd+= opago->efectivo
					popcheq9+= opago->chterc
					popchp9+= opago->chprop
					popgas9+= opago->recgas
					pxpag9dolar+= opago->dolar
					pxpag9bonos+= opago->bonos
					pxpag9lecop+= opago->lecop
				endif
			endif
			cambioch->(dbskip())
		enddo
	endif
	
	movCaja(9,xarq,fec1,0,xtotopa3+opcheq1+opchp1+opgas1,"OPERACIONES A3",xmodo,@aCodInt,0,xpag1dolar,0,xpag1bonos,0,xpag1lecop,0,0,conacum)
	movCaja(62,xarq,fec1,0,xtotopa3_pd+opcheq9+opchp9+opgas9,"PASE A CAJA 2",xmodo,@aCodInt,0,xpag9dolar,0,xpag9bonos,0,xpag9lecop,0,0,conacum)

	movCaja(63,xarq,fec1,0,pxtotopa3_pd+popcheq9+popchp9+popgas9,"OPERACIONES A3 PD",xmodo,@aCodInt,0,pxpag9dolar,0,pxpag9bonos,0,pxpag9lecop,0,0,conacum)
	movCaja(62,xarq,fec1,pxtotopa3_pd+popcheq9+popchp9+popgas9,0,"PASE DE CAJA 2",xmodo,@aCodInt,pxpag9dolar,0,pxpag9bonos,0,pxpag9lecop,0,0,0,conacum)

	movCaja(14,xarq,fec1,0,xtotop,"GASTOS VARIOS",xmodo,@aCodInt,0,xpag2dolar,0,xpag2bonos,0,xpag2lecop,0,0,conacum)
	for ggg:= 1 to len(aTipoGas)
		xdescr:= str(aTipoGas[ggg,1],5)+'-'+tipogas->(cmpreturn(aTipoGas[ggg,1],{|| descrip},1,.f.))
		if empty(xdescr)
			xdescr:= str(aTipoGas[ggg,1],5)+'-'+"GASTOS VARIOS"
		endif
		movCaja(14,xarq,fec1,0,aTipoGas[ggg,2],xdescr,xmodo,@aCodInt,0,aTipoGas[ggg,3],0,aTipoGas[ggg,4],0,aTipoGas[ggg,5],0,0,conacum)
	endfor
	movCaja(17,xarq,fec1,0,xtot3+opcheq3+opchp3+opgas3,"PAGO DE CHEQUES DEVUELTOS Y GASTOS",xmodo,@aCodInt,0,xpag3dolar,0,xpag3bonos,0,xpag3lecop,0,0,conacum)
	movCaja(22,xarq,fec1,0,echtbanco+echtotros,"EGRESO DE CHEQUES DE TERCEROS X BANCO",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
	for ggg:= 1 to len(tgast)
		xabog:= ABOGADO->(cmpreturn(ggg,{|| nombre },1,.f.))
		movCaja(15,xarq,fec1,0,tgast[ggg],"GASTOS ABOG."+xabog,xmodo,@aCodInt,0,tdgast[ggg],0,tbgast[ggg],0,tbngast[ggg],0,0,conacum)
	endfor

	movCaja(32,xarq,fec1,0,xtotop6+opcheq6+opchp6+opgas6,"CAMBIOS DE CH.PROP",xmodo,@aCodInt,0,xpag6dolar,0,xpag6bonos,0,xpag6lecop,0,0,conacum)

	movCaja(18,xarq,fec1,opcheq1+opcheq2+opcheq3+opcheq4+opcheq6+opcheq9,0,"PAGO C/CHEQUES DE TERCEROS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
	movCaja(27,xarq,fec1,opchp1+opchp2+opchp3+opchp4+opchp6+opchp9,0,"PAGO C/CHEQUES PROPIOS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
	movCaja(20,xarq,fec1,opgas1+opgas2+opgas3+opgas4+opgas5+opgas6+opgas9,0,"RECUPERO DE GASTOS P/CH.DEV.",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)

	movCaja(23,xarq,fec1,echtefec+echtbono  ,0,"COBRO CH.TERC EN EFECTIVO",xmodo,@aCodInt,0,0,0,0,0,echtbono,0,0,conacum)
	movCaja(19,xarq,fec1,echtchqdev,0,"RECUPERO P/CH.DEV.",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
	movCaja(24,xarq,fec1,echtbanco ,0,"DEPOSITOS CH.TERC. EN BANCO",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
	movCaja(28,xarq,fec1,echtotros ,0,"DEPOSITOS CH.TERC. EN VARIOS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif

   aIngr:= {}
   aEgre:= {}
   xding:= xdegr:= 0
   xbing:= xbegr:= 0
   xbning:= xbnegr:= 0
   xing:= xegr:= 0
   select movcaja
   dbSetOrder(1)
   dbSeek(dtos(fec1),.f.)
   while !Eof() .and. Fecha<=fec1
     if caja==_caja
      if tipogas<>0
         if ingegr=="I"
            xpos:= ascan(aIngr,{|x| x[1]==tipogas})
            if xpos==0
               aAdd(aIngr,{tipogas,monto,dolar,bonos,lecop})
            else
               aIngr[xpos,2]+= monto
               aIngr[xpos,3]+= dolar
               aIngr[xpos,4]+= bonos
               aIngr[xpos,5]+= lecop
            endif
         else
            xpos:= ascan(aEgre,{|x| x[1]==tipogas})
            if xpos==0
               aAdd(aEgre,{tipogas,monto,dolar,bonos,lecop})
            else
               aEgre[xpos,2]+= monto
               aEgre[xpos,3]+= dolar
               aEgre[xpos,4]+= bonos
               aEgre[xpos,5]+= lecop
            endif
         endif
      else
         if ingegr=="I"
            xing+= monto
            xding+= dolar
            xbing+= bonos
            xbning+= lecop
         else
            xegr+= monto
            xdegr+= dolar
            xbegr+= bonos
            xbnegr+= lecop
         endif
      endif
     endif 
     dbSkip()
     work()
   Enddo
   movCaja(7,xarq,fec1,xing,0,"INGRESOS VARIOS ",xmodo,@aCodInt,xding,0,xbing,0,xbning,0,0,0,conacum)
   for ggg:= 1 to len(aIngr)
      xdescr:= str(aIngr[ggg,1],5)+'-'+tipogas->(cmpreturn(aIngr[ggg,1],{|| descrip},1,.f.))
      if empty(xdescr)
         xdescr:= str(aIngr[ggg,1],5)+'-'+"INGRESOS VARIOS"
      endif
      movCaja(7,xarq,fec1,aIngr[ggg,2],0,xdescr,xmodo,@aCodInt,aIngr[ggg,3],0,aIngr[ggg,4],0,aIngr[ggg,5],0,0,0,conacum)
   endfor
   movCaja(8,xarq,fec1,0,xegr,"EGRESOS VARIOS ",xmodo,@aCodInt,0,xdegr,0,xbegr,0,xbnegr,0,0,conacum)
   for ggg:= 1 to len(aEgre)
      xdescr:= str(aEgre[ggg,1],5)+'-'+tipogas->(cmpreturn(aEgre[ggg,1],{|| descrip},1,.f.))
      if empty(xdescr)
         xdescr:= str(aEgre[ggg,1],5)+'-'+"EGRESOS VARIOS"
      endif
      movCaja(8,xarq,fec1,0,aEgre[ggg,2],xdescr,xmodo,@aCodInt,0,aEgre[ggg,3],0,aEgre[ggg,4],0,aEgre[ggg,5],0,0,conacum)
   endfor
   
if _caja==1
   if fec1<ctod("28/01/2002")
      xdepo:= 0
      xextr:= 0
      select depobco
      dbSetOrder(1)
      dbSeek(dtos(fec1),.f.)
      while !Eof() .and. Fecha<=fec1
         if depext=="D"
            xdepo+= monto
         else
            xextr+= monto
         endif
         dbSkip()
         work()
      Enddo
      movCaja(12,xarq,fec1,0,xdepo,"DEPOSITOS EN EFECTIVO",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
      movCaja(13,xarq,fec1,xextr,0,"EXTRACCIONES BANCARIAS",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
   else
      select depobco
      dbSetOrder(1)
      dbSeek(dtos(fec1),.f.)
      while !Eof() .and. Fecha<=fec1
         if depext=="D"
            do case
            case moneda=="D"
               ae_d+= monto
            case moneda=="B"
               ae_b+= monto
            case moneda=="N"
               ae_bn+= monto
            case moneda=="E"
               ae_e+= monto
            otherwise
               ae_p+= monto
            endcase
         else
            do case
            case moneda=="D"
               ai_d+= monto
            case moneda=="B"
               ai_b+= monto
            case moneda=="N"
               ai_bn+= monto
            case moneda=="E"
               ai_e+= monto
            otherwise
               ai_p+= monto
            endcase
         endif
         dbSkip()
         work()
      Enddo
   endif
   xdifmon:= 0
   select difmon
   dbSetOrder(1)
   dbSeek(dtos(fec1),.f.)
   while !Eof() .and. Fecha<=fec1
      xdifmon+= monto
      dbSkip()
      work()
   Enddo
   movCaja(16,xarq,fec1,xdifmon,0,"DIFERENCIA MONEDA EXTRANJERA.",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
   xpremioamigo:= 0
   select amigo
   dbSetOrder(1)
   dbSeek(dtos(fec1),.f.)
   while !Eof() .and. Fecha<=fec1
      xpremioamigo+= importe //pesos monto fijo
      dbSkip()
      work()
   Enddo
   movCaja(29,xarq,fec1,0,xpremioamigo,"PAGOS DE PREMIOS.",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
endif
//pago de debitos.
xtotEfe:= 0
xTotDolar:= 0
xTotBonos:= 0
xTotLecop:= 0
xtotBco:= 0
select cupones
dbSetOrder(7)
dbSeek(dtos(fec1),.f.)
While cupones->(!Eof() .and. FechaConf==Fec1)
   if (_caja==1 .and. cupones->caja==0) .or. cupones->caja==_caja
      xsubtot:= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
      if AllTrim(cupones->CuentaDeb)=="EFE"
         xtotEfe+= xsubtot
         xTotDolar+= cupones->dolar
         xTotBonos+= cupones->bonos
         xTotLecop+= cupones->lecop
      else
         xtotBco+= xsubtot
      endif
   endif
   cupones->(dbSkip())
EndDo
select detadeb
dbSetOrder(3) //dtos(fechaconf)
dbSeek(dtos(fec1),.f.)
While detadeb->(!Eof() .and. FechaConf==Fec1)
   if (_caja==1 .and. detadeb->caja==0) .or. detadeb->caja==_caja
      if AllTrim(detadeb->CuentaDeb)=="EFE"
         xtotEfe+= detadeb->total
         xTotDolar+= detadeb->dolar
         xTotBonos+= detadeb->bonos
         xTotLecop+= detadeb->lecop
      else
         xtotBco+= detadeb->total
      endif
   endif
   detadeb->(dbSkip())
EndDo
movCaja(30,xarq,fec1,0,xtotEFE+xtotBCO,"PAGO DE IMPUESTOS Y SERVICIOS.",xmodo,@aCodInt,0,xtotDolar,0,xtotBonos,0,xtotlecop,0,0,conacum)
movCaja(31,xarq,fec1,xtotBCO,0,"DEBITO BCO DE IMPUESTOS Y SERVICIOS.",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)

if _caja==1
   xcheques:= 0
   xtotcp:= 0
   xtotcpd:= 0
   if fec1>=ctod("07/02/2006")
      atotleg:= {}
      select recibocp
      dbSetOrder(2)
      dbSeek(dtos(fec1),.t.)
      While recibocp->(!Eof() .and. Fecha<=Fec1)
         if recibocp->moneda==2
            xtotcpd+= round(recibocp->(interes+capital-((pinteres+pcapital)/dolar)),2)
            xtotcp+= round(recibocp->(pinteres+pcapital)+recibocp->(interes+capital-((pinteres+pcapital)/dolar)),2) //va el total
	 else
            xtotcp+= round(recibocp->(interes+capital),2)
	 endif
	 if !empty(recibocp->cheque)
            if recibocp->moneda<>2
               xcheques+= round(recibocp->(interes+capital),2)
            endif
	 endif
         if recibocp->legales<>0
            apos:= ascan(atotleg,{|x| x[1]==recibocp->abogado})
            if apos==0
               aAdd(atotleg,{recibocp->abogado,recibocp->legales})
            else
               atotleg[apos,2]+= recibocp->legales
            endif	       
         endif   
         recibocp->(dbSkip())
         work()
      EndDo
      for jj:= 1 to len(atotleg)
         if atotleg[jj,2]<>0
            movCaja(3,xarq,fec1,atotleg[jj,2], 0 ,"COBRANZA DE MUTUOS. "+ABOGADO->(cmpreturn(atotleg[jj,1],{|| nombre },1,.f.)),xmodo,@aCodInt,xcobdolar,0,xcobbonos,0,xcoblecop,0,0,0,conacum)
         endif
      endfor	 
   else
      select ctactecp
      dbSetOrder(2)
      dbSeek(dtos(fec1),.t.)
      While ctactecp->(!Eof() .and. Fecha<=Fec1)
         if ctactecp->codint$"^PAGOG^PAGOI^PAGOP^PAGOC^"
            xtotcp+= ctactecp->(haber-debe)
         endif
         ctactecp->(dbSkip())
         work()
      EndDo
   endif     
   movCaja(39,xarq,fec1,xtotcp,0,"COBRANZA CREDITOS PRENDARIOS.",xmodo,@aCodInt,xtotcpd,0,0,0,0,0,0,0,conacum)
   if xcheques<>0
      movCaja(40,xarq,fec1,0,xcheques,"COBRANZA CRED.PREN.C/CHEQUES.",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
   endif      
endif

if xmodo
   if Abs(__ESaldo-__TotArq[6])>=0.001
      if __ESaldo-__TotArq[6]>0
         movCaja(58,xarq,fec1,0,abs(__ESaldo-__TotArq[6]),"20-FALTANTE DE CAJA",xmodo,@aCodInt,0,0,0,0,0,0,0,abs(__ESaldo-__TotArq[6]),conacum)
      else
         movCaja(59,xarq,fec1,abs(__ESaldo-__TotArq[6]),0,"21-SOBRANTE DE CAJA",xmodo,@aCodInt,0,0,0,0,0,0,abs(__ESaldo-__TotArq[6]),0,conacum)
      endif
   endif
   if Abs(__DSaldo-__TotArq[3])>=0.001
      if __DSaldo-__TotArq[3]>0
         movCaja(52,xarq,fec1,0,abs(__DSaldo-__TotArq[3]),"20-FALTANTE DE CAJA",xmodo,@aCodInt,0,abs(__DSaldo-__TotArq[3]),0,0,0,0,0,0,conacum)
      else
         movCaja(53,xarq,fec1,abs(__DSaldo-__TotArq[3]),0,"21-SOBRANTE DE CAJA",xmodo,@aCodInt,abs(__DSaldo-__TotArq[3]),0,0,0,0,0,0,0,conacum)
      endif
   endif
   if Abs(__BSaldo-__TotArq[4])>=0.001
      if __BSaldo-__TotArq[4]>0
         movCaja(54,xarq,fec1,0,abs(__BSaldo-__TotArq[4]),"20-FALTANTE DE CAJA",xmodo,@aCodInt,0,0,0,abs(__BSaldo-__TotArq[4]),0,0,0,0,conacum)
      else
         movCaja(55,xarq,fec1,abs(__BSaldo-__TotArq[4]),0,"21-SOBRANTE DE CAJA",xmodo,@aCodInt,0,0,abs(__BSaldo-__TotArq[4]),0,0,0,0,0,conacum)
      endif
   endif
   if Abs(__NSaldo-__TotArq[5])>=0.001
      if __NSaldo-__TotArq[5]>0
         movCaja(56,xarq,fec1,0,abs(__NSaldo-__TotArq[5]),"20-FALTANTE DE CAJA",xmodo,@aCodInt,0,0,0,0,0,abs(__NSaldo-__TotArq[5]),0,0,conacum)
      else
         movCaja(57,xarq,fec1,abs(__NSaldo-__TotArq[5]),0,"21-SOBRANTE DE CAJA",xmodo,@aCodInt,0,0,0,0,abs(__NSaldo-__TotArq[5]),0,0,0,conacum)
      endif
   endif
   if Abs(__PSaldo-__TotArq[2])>=0.001
      if __PSaldo-__TotArq[2]>0
         movCaja(50,xarq,fec1,0,abs(__PSaldo-__TotArq[2]),"20-FALTANTE DE CAJA",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
      else
         movCaja(51,xarq,fec1,abs(__PSaldo-__TotArq[2]),0,"21-SOBRANTE DE CAJA",xmodo,@aCodInt,0,0,0,0,0,0,0,0,conacum)
      endif
   endif
endif
//mostrar los acumulados de las cuentas que no tuvieron movimientos en el dia
if conacum
   aNotas:= getCodInt(xarq,fec1)
   for i := 1 to len(aNotas)
      if ascan(aCodint,{|x| alltrim(x) == alltrim(aNotas[i])})==0
         xsaldo:= getSaldoAnt(nil,xarq,fec1,aNotas[i])
         __SaldoAcum+= xsaldo[1]
         __PSaldoAcum+= xsaldo[2]
         __DSaldoAcum+= xsaldo[3]
         __BSaldoAcum+= xsaldo[4]
         __NSaldoAcum+= xsaldo[5]
         __ESaldoAcum+= xsaldo[6]
         if xsaldo[2]<>0 .or. xsaldo[3]<>0 .or. xsaldo[4]<>0 .or. xsaldo[5]<>0 .or. xsaldo[6]<>0
            setcomp(.t.)
            ? padr(alltrim(aNotas[i]),44,'.'),space(12),space(12),sstr(xsaldo[2],12,2),space(12),space(12),sstr(xsaldo[3],12,2),space(10),space(10),sstr(xsaldo[4],10,2),space(10),space(10),sstr(xsaldo[5],10,2),space(10),space(10),sstr(xsaldo[6],10,2)
            setcomp(.f.)
         endif
      endif
   endfor
endif
if conacum
   setComp(.t.)
   ? padr("TOT.GRAL.    " ,44),str(__Ingr,12,2)    ,str(__Egre,12,2)
   ? padr("TOT.GRAL. $  " ,44),str(__PIngr,12,2)   ,str(__PEgre,12,2)
   ? padr("TOT.GRAL U$D " ,44),str(__DIngr,12,2)   ,str(__DEgre,12,2)
   ? padr("TOT.GRAL EUR " ,44),str(__EIngr,12,2)   ,str(__EEgre,12,2)
   setComp(.f.)
else
   setComp(.t.)
   ? padr("TOT.GRAL.    " ,44),str(__Ingr,12,2)    ,str(__Egre,12,2),str(__PIngr,12,2)    ,str(__PEgre,12,2),str(__DIngr,10,2)    ,str(__DEgre,10,2),str(__EIngr,10,2)    ,str(__EEgre,10,2)
   setComp(.f.)
endif
?
if conacum
   select arqueos
   dbsetorder(1)
   select salCaj
   dbSetOrder(1)
   set relation to id into arqueos
   set filter to arqueos->caja==_caja
   dbSeek(dtos(fstday(fec1)),.t.)
   dbSkip(-1)
   __SaldoAnt:= Saldo
   __PSaldoAnt:= PSaldo
   __DSaldoAnt:= DSaldo
   __BSaldoAnt:= BSaldo
   __NSaldoAnt:= BNSaldo
   __ESaldoAnt:= ESaldo
   set filter to
   set relation to
   ? nExpande("SALDO ANTERIOR: "+str(__SaldoAnt,14,2)+" $"+str(__PSaldoAnt,14,2)+" U$S"+str(__DSaldoAnt,10,2)+" EURO"+str(__ESaldoAnt,10,2))
else
   ? nExpande("SALDO ANTERIOR: "+str(__SaldoAnt,14,2)+" $"+str(__PSaldoAnt,14,2)+" U$S"+str(__DSaldoAnt,10,2)+" EURO"+str(__ESaldoAnt,10,2))
endif
?
? nExpande("SALDO ACTUAL..: "+str(__Saldo,14,2)+" $"+str(__PSaldo,14,2)+" U$S"+str(__DSaldo,10,2)+" EURO"+str(__ESaldo,10,2))
eject
//if vistaprevia
//    endprn(1,.f.,,,,pLaser,.t.)
//else
//    endprn(1,.f.,,,,pLaser) pasado al final
//endif

if xmodo
   select arqueos
   dbsetorder(1)
   select salCaj
   dbSetOrder(1)
   set relation to id into arqueos
   set filter to arqueos->caja==_caja
   if dbSeek(dtos(fec1),.f.)
      nrlock()
   else
      ndbAppend()
      salCaj->Fecha:= fec1
      SalCaj->id:= xarq
   endif
   __SalAux:= SalCaj->Saldo
   SalCaj->Saldo:= __Saldo
   __Dif:= __Saldo-__SalAux

   __SalAux:= SalCaj->PSaldo
   SalCaj->PSaldo:= __PSaldo
   __PDif:= __PSaldo-__SalAux

   __SalAux:= SalCaj->DSaldo
   SalCaj->DSaldo:= __DSaldo
   __DDif:= __DSaldo-__SalAux

   __SalAux:= SalCaj->BSaldo
   SalCaj->BSaldo:= __BSaldo
   __BDif:= __BSaldo-__SalAux

   __SalAux:= SalCaj->BNSaldo
   SalCaj->BNSaldo:= __NSaldo
   __NDif:= __NSaldo-__SalAux

   __SalAux:= SalCaj->ESaldo
   SalCaj->ESaldo:= __ESaldo
   __EDif:= __ESaldo-__SalAux

   if abs(__Dif)>=0.01 .or. abs(__PDif)>=0.01 .or. abs(__DDif)>=0.01 .or. abs(__BDif)>=0.01 .or. abs(__NDif)>=0.01 .or. abs(__EDif)>=0.01
      dbSkip()
      While !Eof()
         nrlock()
         SalCaj->Saldo+= __Dif
         SalCaj->PSaldo+= __PDif
         SalCaj->DSaldo+= __DDif
         SalCaj->BSaldo+= __BDif
         SalCaj->BNSaldo+= __NDif
         SalCaj->ESaldo+= __EDif
         dbSkip()
         work()
      enddo
   endif

   if _caja==1
      if fec1>=ctod("28/01/2002")
         select salAdm
         dbSetOrder(1)
         if dbSeek(dtos(fec1),.f.)
            nrlock()
         else
            ndbAppend()
            salAdm->Fecha:= fec1
            SalAdm->id:= xarq
         endif
         __SalAux:= SalAdm->Saldo
         SalAdm->Saldo:= __AdmSaldo+(ai_p+ai_d+ai_e+ai_b+ai_bn)-(ae_p+ae_d+ae_e+ae_b+ae_bn)
         __Dif:= SalAdm->Saldo-__salAux

         __SalAux:= SalAdm->PSaldo
         SalAdm->PSaldo:= __AdmPSaldo+ai_p-ae_p
         __PDif:= SalAdm->PSaldo-__salAux

         __SalAux:= SalAdm->DSaldo
         SalAdm->DSaldo:= __AdmDSaldo+ai_d-ae_d
         __DDif:= SalAdm->DSaldo-__salAux

         __SalAux:= SalAdm->BSaldo
         SalAdm->BSaldo:= __AdmBSaldo+ai_b-ae_b
         __BDif:= SalAdm->BSaldo-__salAux

         __SalAux:= SalAdm->BNSaldo
         SalAdm->BNSaldo:= __AdmBNSaldo+ai_bn-ae_bn
         __NDif:= SalAdm->BNSaldo-__salAux

         __SalAux:= SalAdm->ESaldo
         SalAdm->ESaldo:= __AdmESaldo+ai_e-ae_e
         __EDif:= SalAdm->ESaldo-__salAux

         if abs(__Dif)>=0.01 .or. abs(__PDif)>=0.01 .or. abs(__DDif)>=0.01 .or. abs(__BDif)>=0.01 .or. abs(__NDif)>=0.01 .or. abs(__EDif)>=0.01
            dbSkip()
            While !Eof()
               nrlock()
               SalAdm->Saldo+= __Dif
               SalAdm->PSaldo+= __PDif
               SalAdm->DSaldo+= __DDif
               SalAdm->BSaldo+= __BDif
               SalAdm->BNSaldo+= __NDif
               SalAdm->ESaldo+= __EDif
               dbSkip()
               work()
            enddo
         endif
      endif
   endif
   dbunlockall()
   dbCommitAll()
endif

endprn(1,.f.,,,,pLaser)

return

Function totArq(fec1)
local xtotg:= 0
local xtotp:= xtotd:= xtotb:= xtotbn:= xtote:= 0
arqueos->(dbSetOrder(2))
if arqueos->(dbSeek(dtos(fec1)+str(_caja,10),.f.))
   xtotg:= 0
   select billete
   billete->(dbSeek(str(arqueos->id),.f.))
   while !Eof() .and. id==arqueos->id
      if cant>0
         xtotg+= unidad*cant
         do case
         case moneda=="P"
            xtotp+= unidad*cant
         case moneda=="D"
            xtotd+= unidad*cant
         case moneda=="B"
            xtotb+= unidad*cant
         case moneda=="L"
            xtotbn+= unidad*cant
         case moneda=="E"
            xtote+= unidad*cant
         otherwise
            xtotp+= unidad*cant
         endcase
      endif
      dbskip()
   enddo
   select vales
   vales->(dbSeek(arqueos->id,.f.))
   while !Eof() .and. id==arqueos->id
      xtotg+= vales->valor
      do case
      case vales->moneda=="D"
         xtotd+= vales->valor
      case vales->moneda=="B"
         xtotb+= vales->valor
      case vales->moneda=="L"
         xtotbn+= vales->valor
      otherwise
         xtotp+= vales->valor
      endcase
      dbSkip()
   enddo
   xtotg-= arqueos->cobexp
   xtotp-= arqueos->cobexp
endif
return {xtotg,xtotp,xtotd,xtotb,xtotbn,xtote}

Function ReImpreDeta(xarq,conacum)

arqueos->(dbSetOrder(1))
if !arqueos->(dbSeek(xarq,.f.))
   Error("Arqueo no realizado por cajero")
   return
endif
if empty(arqueos->supervisor)
   error("Arqueo no confirmado por controlador")
   return
endif
fec1:= arqueos->fecha
__SaldoAcum:= 0
__Saldo:= 0
__Ingr:= 0
__Egre:= 0

__PSaldoAcum:= 0
__PSaldo:= 0
__PIngr:= 0
__PEgre:= 0

__DSaldoAcum:= 0
__DSaldo:= 0
__DIngr:= 0
__DEgre:= 0

__BSaldoAcum:= 0
__BSaldo:= 0
__BIngr:= 0
__BEgre:= 0

__NSaldoAcum:= 0
__NSaldo:= 0
__NIngr:= 0
__NEgre:= 0

__ESaldoAcum:= 0
__ESaldo:= 0
__EIngr:= 0
__EEgre:= 0

startprn(,1)
SetOrientation(1)
? nExpande(empresa)
?
? nNegrita("Planilla de Caja:"+str(_caja,3)),nExpande(dtoc(fec1))
?
if conacum
   setcomp(.t.)
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   ? "MOVIMIENTOS                                          ACUM.TOTAL   ACUM.PESOS ACUM.DOLAR ACUM.EUROS"
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   setcomp(.f.)
else
   setcomp(.t.)
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴TOTAL컴컴컴컴컴컴컴컴횾ESOS컴컴컴컴컴컴컴컴횯OLARES컴컴컴컴컴컴컴EUROS컴컴컴컴컴"
   ? "MOVIMIENTOS                                       INGRESO       EGRESO      INGRESO       EGRESO    INGRESO     EGRESO    INGRESO     EGRESO"
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   setcomp(.f.)
endif
    //12345678901234567890123456789012345678901234 123456789012 123456789012 123456789012 123456789012 1234567890 1234567890 1234567890 1234567890
select arqueos
dbsetorder(1)
select salCaj
dbSetOrder(1)
set relation to id into arqueos
set filter to arqueos->caja==_caja
dbSeek(dtos(fec1),.t.)
dbSkip(-1)
__SaldoAcum:= 0
__Saldo:= Saldo
__SaldoAnt:= Saldo

__PSaldoAcum:= 0
__PSaldo:= PSaldo
__PSaldoAnt:= PSaldo

__DSaldoAcum:= 0
__DSaldo:= DSaldo
__DSaldoAnt:= DSaldo

__ESaldoAcum:= 0
__ESaldo:= ESaldo
__ESaldoAnt:= ESaldo

__BSaldoAcum:= 0
__BSaldo:= BSaldo
__BSaldoAnt:= BSaldo

__NSaldoAcum:= 0
__NSaldo:= BNSaldo
__NSaldoAnt:= BNSaldo

aCodInt:= {}
mcdeta->(dbSeek(xarq,.f.))
while mcdeta->(!Eof() .and. id==xarq)
   if conacum
      aIng:= {0,0,0,0,0,0}
      aEgr:= {0,0,0,0,0,0}
      xsaldo:= getSaldoAnt(mcdeta->codint,xarq,fec1,mcdeta->nota,@aIng,@aEgr)
      xsaldo[1]+= mcdeta->debe-mcdeta->haber
      xsaldo[2]+= (mcdeta->debe-mcdeta->haber)-((mcdeta->ddebe-mcdeta->dhaber)+(mcdeta->bdebe-mcdeta->bhaber)+(mcdeta->bndebe-mcdeta->bnhaber)+(mcdeta->edebe-mcdeta->ehaber))
      xsaldo[3]+= mcdeta->ddebe-mcdeta->dhaber
      xsaldo[4]+= mcdeta->bdebe-mcdeta->bhaber
      xsaldo[5]+= mcdeta->bndebe-mcdeta->bnhaber
      xsaldo[6]+= mcdeta->edebe-mcdeta->ehaber
      __SaldoAcum+= xsaldo[1]
      __PSaldoAcum+= xsaldo[2]
      __DSaldoAcum+= xsaldo[3]
      __BSaldoAcum+= xsaldo[4]
      __NSaldoAcum+= xsaldo[5]
      __ESaldoAcum+= xsaldo[6]
      setComp(.t.)
      ? padr(alltrim(mcdeta->Nota),44,"."),sstr(xsaldo[1],12,2),sstr(xsaldo[2],12,2),sstr(xsaldo[3],12,2),sstr(xsaldo[6],12,2)
      setComp(.f.)
   else
      setComp(.t.)
      ? padr(alltrim(mcdeta->nota),44,"."),sstr(mcdeta->debe,12,2),sstr(mcdeta->haber,12,2),sstr(mcdeta->(debe-(Ddebe+Bdebe+BNdebe+Edebe)),12,2),sstr(mcdeta->(haber-(Dhaber+Bhaber+BNhaber+Ehaber)),12,2),sstr(mcdeta->Ddebe,10,2),sstr(mcdeta->Dhaber,10,2),sstr(mcdeta->Edebe,10,2),sstr(mcdeta->Ehaber,10,2)
      setComp(.f.)
   endif
   aAdd(aCodInt,mcdeta->nota)
   if conacum
      __Ingr+= mcdeta->debe+aIng[1]
      __Egre+= mcdeta->haber+aEgr[1]
      __Saldo+= mcdeta->(debe-haber)

      __PIngr+= mcdeta->(debe-(ddebe+bdebe+bndebe+edebe))+aIng[2]
      __PEgre+= mcdeta->(haber-(dhaber+bhaber+bnhaber+ehaber))+aEgr[2]
      __PSaldo+= mcdeta->((debe-(ddebe+bdebe+bndebe+edebe))-(haber-(dhaber+bhaber+bnhaber+ehaber)))

      __DIngr+= mcdeta->ddebe+aIng[3]
      __DEgre+= mcdeta->dhaber+aEgr[3]
      __DSaldo+= mcdeta->(ddebe-dhaber)

      __BIngr+= mcdeta->bdebe+aIng[4]
      __BEgre+= mcdeta->bhaber+aEgr[4]
      __BSaldo+= mcdeta->(bdebe-bhaber)

      __NIngr+= mcdeta->bNdebe+aIng[5]
      __NEgre+= mcdeta->bNhaber+aEgr[5]
      __NSaldo+= mcdeta->(bNdebe-bNhaber)

      __EIngr+= mcdeta->edebe+aIng[6]
      __EEgre+= mcdeta->ehaber+aEgr[6]
      __ESaldo+= mcdeta->(edebe-ehaber)
   else
      __Ingr+= mcdeta->debe
      __Egre+= mcdeta->haber
      __Saldo+= mcdeta->(debe-haber)

      __PIngr+= mcdeta->(debe-(ddebe+bdebe+bndebe+edebe))
      __PEgre+= mcdeta->(haber-(dhaber+bhaber+bnhaber+ehaber))
      __PSaldo+= mcdeta->((debe-(ddebe+bdebe+bndebe+edebe))-(haber-(dhaber+bhaber+bnhaber+ehaber)))

      __DIngr+= mcdeta->ddebe
      __DEgre+= mcdeta->dhaber
      __DSaldo+= mcdeta->(ddebe-dhaber)

      __BIngr+= mcdeta->bdebe
      __BEgre+= mcdeta->bhaber
      __BSaldo+= mcdeta->(bdebe-bhaber)

      __NIngr+= mcdeta->bNdebe
      __NEgre+= mcdeta->bNhaber
      __NSaldo+= mcdeta->(bNdebe-bNhaber)

      __EIngr+= mcdeta->edebe
      __EEgre+= mcdeta->ehaber
      __ESaldo+= mcdeta->(edebe-ehaber)
   endif
   mcdeta->(dbSkip())
   work()
enddo
//mostrar los acumulados de las cuentas que no tuvieron movimientos en el dia
if conacum
   aNotas:= getCodInt(xarq,fec1)
   for i := 1 to len(aNotas)
      if ascan(aCodint,{|x| alltrim(x) == alltrim(aNotas[i])})==0
         aIng:= {0,0,0,0,0,0}
         aEgr:= {0,0,0,0,0,0}
         xsaldo:= getSaldoAnt(nil,xarq,fec1,aNotas[i],@aIng,@aEgr)
         __SaldoAcum+= xsaldo[1]
         __PSaldoAcum+= xsaldo[2]
         __DSaldoAcum+= xsaldo[3]
         __BSaldoAcum+= xsaldo[4]
         __NSaldoAcum+= xsaldo[5]
         __ESaldoAcum+= xsaldo[6]

         __Ingr+= aIng[1]
         __Egre+= aEgr[1]

         __PIngr+= aIng[2]
         __PEgre+= aEgr[2]

         __DIngr+= aIng[3]
         __DEgre+= aEgr[3]

         __BIngr+= aIng[4]
         __BEgre+= aEgr[4]

         __NIngr+= aIng[5]
         __NEgre+= aEgr[5]

         __EIngr+= aIng[6]
         __EEgre+= aEgr[6]

         if xsaldo[1]<>0 .or. xsaldo[2]<>0 .or. xsaldo[3]<>0 .or. xsaldo[4]<>0 .or. xsaldo[5]<>0 .or. xsaldo[6]<>0
            setcomp(.t.)
            ? padr(alltrim(aNotas[i]),50,'.'),sstr(xsaldo[1],12,2),sstr(xsaldo[2],12,2),sstr(xsaldo[3],10,2),sstr(xsaldo[6],10,2)
            setcomp(.f.)
         endif
      endif
   endfor
endif
if conacum
   setComp(.t.)
   ? padr("TOT.GRAL.    " ,44),str(__Ingr,12,2)    ,str(__Egre,12,2)
   ? padr("TOT.GRAL. $  " ,44),str(__PIngr,12,2)    ,str(__PEgre,12,2)
   ? padr("TOT.GRAL U$D " ,44),str(__DIngr,12,2)    ,str(__DEgre,12,2)
   ? padr("TOT.GRAL EURO" ,44),str(__EIngr,12,2)    ,str(__EEgre,12,2)
   setComp(.f.)
else
   setComp(.t.)
   ? padr("TOT.GRAL.    " ,44),str(__Ingr,12,2)    ,str(__Egre,12,2),str(__PIngr,12,2)    ,str(__PEgre,12,2),str(__DIngr,10,2)    ,str(__DEgre,10,2),str(__EIngr,10,2)    ,str(__EEgre,10,2)
   setComp(.f.)
endif
?
if conacum
   select arqueos
   dbsetorder(1)
   select salCaj
   dbSetOrder(1)
   set relation to id into arqueos
   set filter to arqueos->caja==_caja
   dbSeek(dtos(fstday(fec1)),.t.)
   dbSkip(-1)
   __SaldoAnt:= Saldo
   __PSaldoAnt:= PSaldo
   __DSaldoAnt:= DSaldo
   __BSaldoAnt:= BSaldo
   __NSaldoAnt:= BNSaldo
   __ESaldoAnt:= ESaldo
   ? nExpande("SALDO ANTERIOR: "+str(__SaldoAnt,12,2)+" $"+str(__PSaldoAnt,12,2)+" U$S"+str(__DSaldoAnt,10,2)+" EURO"+str(__ESaldoAnt,10,2))
else
   ? nExpande("SALDO ANTERIOR: "+str(__SaldoAnt,12,2)+" $"+str(__PSaldoAnt,12,2)+" U$S"+str(__DSaldoAnt,10,2)+" EURO"+str(__ESaldoAnt,10,2))
endif
?
? nExpande("SALDO ACTUAL..: "+str(__Saldo,12,2)+" $"+str(__PSaldo,12,2)+" U$S"+str(__DSaldo,10,2)+" EURO"+str(__ESaldo,10,2))
eject
endprn(1,.f.,,,,pLaser,.t.) 

return

Function getCodInt(xarq,fec1)
local arta:= {}
local ca:= select()
select mcdeta
dbSetOrder(1)
select arqueos
dbSetOrder(2)
dbSeek(dtos(fstday(fec1)),.t.)
While !Eof() .and. fecha<fec1
   if id<>xarq
      select mcdeta
      dbSeek(arqueos->id,.f.)
      while !Eof() .and. id==arqueos->id
         if ascan(aRta,{|x| alltrim(x) == alltrim(mcdeta->nota)})==0
            aAdd(aRta,alltrim(mcdeta->nota))
         endif
         dbSkip()
      enddo
      select arqueos
   endif
   dbSkip()
enddo
dbsetorder(1)
select (ca)
Return aRta

Function sStr(n,l,d)
local rta
if n==0
   rta:= space(l)
else
   rta:= str(n,l,d)
endif
Return rta


FUNCTION movCaja(xcodint,xarq,fechas,de,ha,mNota,xmodo,aCodInt,dde,dha,bde,bha,bnde,bnha,ede,eha,conacum)
if (de+ha<>0) .or. (dde+dha<>0) .or. (bde+bha<>0) .or. (bnde+bnha<>0) .or. (ede+eha<>0)
   __Saldo+= de-ha
   __Ingr+= de
   __Egre+= ha

   __PSaldo+= (de-ha)-((Dde-Dha)+(Bde-Bha)+(BNde-BNha)+(Ede-Eha))
   __PIngr+= de-((Dde)+(Bde)+(BNde)+(Ede))
   __PEgre+= ha-((Dha)+(Bha)+(BNha)+(Eha))

   __DSaldo+= Dde-Dha
   __DIngr+= Dde
   __DEgre+= Dha

   __BSaldo+= Bde-Bha
   __BIngr+= Bde
   __BEgre+= Bha

   __NSaldo+= Bnde-Bnha
   __NIngr+= Bnde
   __NEgre+= Bnha

   __ESaldo+= Ede-Eha
   __EIngr+= Ede
   __EEgre+= Eha

   if conacum
      xsaldo:= getSaldoAnt(xcodint,xarq,fechas,mnota)
      xsaldo[1]+= de-ha
      xsaldo[2]+= (de-ha)-((Dde-Dha)+(Bde-Bha)+(BNde-BNha))
      xsaldo[3]+= Dde-Dha
      xsaldo[4]+= Bde-Bha
      xsaldo[5]+= Bnde-Bnha
      xsaldo[6]+= Ede-Eha
      __SaldoAcum+= xsaldo[1]
      __PSaldoAcum+= xsaldo[2]
      __DSaldoAcum+= xsaldo[3]
      __BSaldoAcum+= xsaldo[4]
      __NSaldoAcum+= xsaldo[5]
      __ESaldoAcum+= xsaldo[6]
      setComp(.t.)
      ? padr(alltrim(mNota),42,"."),sstr(xsaldo[1],12,2),sstr(xsaldo[2],12,2),sstr(xsaldo[3],12,2),sstr(xsaldo[6],12,2)
      setComp(.f.)
   else
      setComp(.t.)
      ? padr(alltrim(mNota),44,"."),sstr(de,12,2),sstr(ha,12,2),sstr(de-(Dde+Bde+BNde+Ede),12,2),sstr(ha-(Dha+Bha+BNha+Eha),12,2),sstr(Dde,10,2),sstr(Dha,10,2),sstr(Ede,10,2),sstr(Eha,10,2)
      setComp(.f.)
   endif
   aAdd(aCodInt,mnota)
   if xmodo
      mcdeta->(ndbAppend())
      mcdeta->id:= xarq
      mcdeta->codint:= xcodint
      mcdeta->nota:= alltrim(mNota)
      mcdeta->debe:= de
      mcdeta->haber:= ha
      mcdeta->Ddebe:= Dde
      mcdeta->Dhaber:= Dha
      mcdeta->Bdebe:= Bde
      mcdeta->Bhaber:= Bha
      mcdeta->BNdebe:= Bnde
      mcdeta->BNhaber:= Bnha
      mcdeta->Edebe:= Ede
      mcdeta->Ehaber:= Eha
      mcdeta->(dbunlock())
      mcdeta->(dbcommit())
   endif
endif
return nil

Function getSaldoAnt(xcodint,xarq,fechas,xnota,aIng,aEgr)
local rta:= {0,0,0,0,0,0}
local ca:= select()
local r1,r2
aIng:= {0,0,0,0,0,0}
aEgr:= {0,0,0,0,0,0}
select mcdeta
r1:= recno()
dbSetOrder(1)
select arqueos
r2:= recno()
dbSetOrder(2)
dbSeek(dtos(fstday(fechas)),.t.)
While !Eof() .and. fecha<fechas
   if id<>xarq .and. caja==_caja
      select mcdeta
      dbSeek(arqueos->id,.f.)
      while !Eof() .and. id==arqueos->id
         if alltrim(nota)==alltrim(xnota)
            rta[1]+= debe-haber
            rta[2]+= (debe-haber)-((bdebe-bhaber)+(ddebe-dhaber)+(bndebe-bnhaber))
            rta[3]+= ddebe-dhaber
            rta[4]+= bdebe-bhaber
            rta[5]+= bndebe-bnhaber
            rta[6]+= edebe-ehaber
            aIng[1]+= debe
            aIng[2]+= (debe)-((bdebe)+(ddebe)+(bndebe)+(edebe))
            aIng[3]+= ddebe
            aIng[4]+= bdebe
            aIng[5]+= bndebe
            aIng[6]+= edebe
            aEgr[1]+= haber
            aEgr[2]+= (haber)-((bhaber)+(dhaber)+(bnhaber)+(ehaber))
            aEgr[3]+= dhaber
            aEgr[4]+= bhaber
            aEgr[5]+= bnhaber
            aEgr[6]+= ehaber
         endif
         dbSkip()
      enddo
      select arqueos
   endif
   dbSkip()
enddo
dbsetorder(1)
dbGoto(r2)
select mcdeta
dbgoto(r1)
select (ca)
Return rta

Function GetMoneda(nr,fr)
local rta:= 0
benpun:= 0
tp:= 0
td:= 0
tb:= 0
fpp:= 0
fpd:= 0
fpb:= 0
fpbn:= 0
rec_Fac->(dbSeek(dtos(fr)+nr))
While rec_fac->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   tp+= rec_fac->totp
   td+= rec_fac->totd
   tb+= rec_fac->totb
   fpp+= rec_fac->pesos
   fpd+= rec_fac->dolar
   fpb+= rec_fac->bonos
   fpbn+= rec_fac->lecop
   benpun+= rec_fac->benef
   rec_fac->(dbSkip())
EndDo
Return {benpun,tp,td,fpp,fpd,fpb,tb,0,fpbn}

Function enqueAbo(xAbo,xfec,xcodop,xnrocred,xtitu)
local rta:= 0
if xtitu==nil
   //credito
   cam_abo->(dbSetOrder(2))
   if cam_abo->(dbSeek(xcodop+str(xnrocred,10),.f.))
      rta:= cam_abo->abogant
      while cam_abo->(!Eof() .and. codop==xcodop .and. nrocred==xnrocred .and. fecha<=xfec)
         rta:= cam_abo->abognue
         cam_abo->(dbSkip())
      enddo
   endif
else
   //tarjeta
   cam_abo->(dbSetOrder(1))
   if cam_abo->(dbSeek(str(xtitu,8),.f.))
      rta:= cam_abo->abogant
      while cam_abo->(!Eof() .and. titular==xtitu .and. fecha<=xfec)
         rta:= cam_abo->abognue
         cam_abo->(dbSkip())
      enddo
   endif
endif
if rta==0
   rta:= xabo
endif
Return rta

Function existefac(xprov,xletra,xsuc,xnro)
local rta:= .t.
if compras->(cmpreturn(str(xprov,10)+xletra+str(xsuc,4)+str(xnro,8),,1,.f.))
   rta:= .t.
else
   rta:= .f.
endif
return rta
