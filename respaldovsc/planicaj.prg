#include "print.ch"

function planiCaja(_f)

fec1:= _f
/*
ya viene posisionado
arqueos->(dbSetOrder(2))
if !arqueos->(dbSeek(dtos(fec1)+str(1,10),.f.))
   Error("Arqueo no realizado por cajero")
   return
endif
if empty(arqueos->supervisor)
   error("Arqueo no confirmado por supervisor")
   return
endif
*/
__TotArq:= totArq(fec1)
__Saldo:= 0
__Ingr:= 0
__Egre:= 0
StartPrn(,1)
? nExpande(empresa)
?
? nNegrita("Planilla de Caja:"),nExpande(dtoc(fec1))
?
? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
? "MOVIMIENTOS                                           INGRESO     EGRESO"
? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
 //12345678901234567890123456789012345678901234567890 1234567890 1234567890
select salCaj
dbSetOrder(1)
dbSeek(dtos(fec1),.t.)
dbSkip(-1)
__Saldo:= Saldo
__SaldoAnt:= Saldo
select mae_cred
set order to 4
DBSeek(Dtos(fec1),.t.)
xint:= 0
xcapicc:= xcapisuc:=0
xsellacc:= xsellasuc:= 0
xcapicomer:= 0
while !EOF() .and. fecalta==fec1
   if mae_cred->comercio<>0
      xcapicomer+= capital
   endif
   if substr(factura,2,1)=="1"
      xcapicc += capital
      xsellacc += sellado
   else
      xcapisuc+= capital
      xsellasuc += sellado
   endif
   xint+= (impcuota*cuotas)-capital
   skip
enddo
movCaja(,fec1,0,xcapicc  ,"CREDITOS OTORGADOS SUC 1 ",0,0,.F.)
movCaja(,fec1,0,xcapisuc-xcapicomer ,"CREDITOS OTORGADOS SUC 2 ",0,0,.F.)
movCaja(,fec1,xsellacc, 0,"SELLADO CREDITOS SUC 1 ",0,0,.F.)
movCaja(,fec1,xsellasuc,0,"SELLADO CREDITOS SUC 2 ",0,0,.F.)
select impupago
dbSetOrder(2)
ttotcob:= {0,0,0,0,0,0,0,0,0,0,0,0}
xtotcob:= {0,0,0,0,0,0,0,0,0,0,0,0}
xcuotb1:= xcuotb2:= xcuotee:= xcuotbs:= xcuotba:= xcuotbn:= xcuotbe:= xcuotbm:= xcuotbo:= 0
xgastb1:= xgastb2:= xgastee:= xgastbs:= xgastba:= xgastbn:= xgastbe:= xgastbm:= xgastbo:= 0
xpunib1:= xpunib2:= xpuniee:= xpunibs:= xpuniba:= xpunibn:= xpunibe:= xpunibm:= xpunibo:= 0
xdescb1:= xdescb2:= xdescee:= xdescbs:= xdescba:= xdescbn:= xdescbe:= xdescbm:= xdescbo:= 0
DBSeek(Dtos(fec1),.t.)
While !eof() .and. Fecha<=Fec1
   if left(recibo,1)=="X"
      xrecibo:= substr(recibo,2)
   else
      xrecibo:= recibo
   endif
   do case
   case substr(xrecibo,2,1)=="1"
      xcuotb1+= capital+interes
      xgastb1+= gastosrec
      xpunib1+= punitorios
      xdescb1+= descuentos
   case substr(xrecibo,2,1)=="2"
      xcuotb2+= capital+interes
      xgastb2+= gastosrec
      xpunib2+= punitorios
      xdescb2+= descuentos
   case substr(xrecibo,2,1)=="3"
      caj_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
      xabo:= caj_cred->abogado
      if xabo==0
         xabo:= 4
      endif
      xtotcob[xabo]+= capital+interes+gastosrec+punitorios-descuentos
      do case
         case xabo==1 //swar
            xcuotbs+= capital+interes
            xgastbs+= gastosrec
            xpunibs+= punitorios
            xdescbs+= descuentos
         case xabo==2 //nudel
            xcuotbn+= capital+interes
            xgastbn+= gastosrec
            xpunibn+= punitorios
            xdescbn+= descuentos
         case xabo==4 .or. xabo==5 //e.fama
            xcuotbe+= capital+interes
            xgastbe+= gastosrec
            xpunibe+= punitorios
            xdescbe+= descuentos
         case xabo==3 //alberto swar cata
            xcuotba+= capital+interes
            xgastba+= gastosrec
            xpuniba+= punitorios
            xdescba+= descuentos
         otherwise //otro abogado
            xcuotbo+= capital+interes
            xgastbo+= gastosrec
            xpunibo+= punitorios
            xdescbo+= descuentos
      endcase
   otherwise
      xcuotee+= capital+interes
      xgastee+= gastosrec
      xpuniee+= punitorios
      xdescee+= descuentos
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
      if subStr(cta_Tarj->nroRec,2,1)=="1"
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
      if subStr(cta_Tarj->nroRec,2,1)=="2"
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
      if subStr(cta_Tarj->nroRec,2,1)=="3"
         caj_tarj->(dbSeek(cta_tarj->titular,.f.))
         xabo:= caj_tarj->abogado
         if cta_tarj->codint==2 .or. cta_tarj->codint==10
            if xabo==0
               xabo:= 4
            endif
            ttotcob[xabo]+= cta_tarj->haber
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
   if !Empty(aj_tarj->Recibo)
      caj_tarj->(dbSeek(aj_tarj->titular,.f.))
      xabo:= caj_tarj->abogado
      if aj_tarj->codint==2
         if xabo==0
            xabo:= 4
         endif
         ttotcob[xabo]+= cta_tarj->haber
      endif
   endif
   skip
endDo
movCaja(,fec1,xcuotb1+xgastb1+xpunib1-xdescb1, 0 ,"COBRANZA CRED. SUC 1 ",0,0,.F.)
movCaja(,fec1,xcuotb2+xgastb2+xpunib2-xdescb2, 0 ,"COBRANZA CRED. SUC 2",0,0,.F.)
movCaja(,fec1,ttotal, 0 ,"COBRANZA TARJ. SUC 1 ",0,0,.F.)
movCaja(,fec1,scttotal, 0 ,"COBRANZA TARJ. SUC 2",0,0,.F.)
for jj:= 1 to len(xtotcob)
    movCaja(,fec1,xtotcob[jj], 0 ,"COBRANZA DE CRED. "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),0,0,.F.)
endfor
for jj:= 1 to len(ttotcob)
    movCaja(,fec1,ttotcob[jj], 0 ,"COBRANZA DE TARJ. "+ABOGADO->(cmpreturn(jj,{|| nombre },1,.f.)),0,0,.F.)
endfor
//tarjetas
//impuestos y servicios, prestamos FC 99,100,106 y 3000
ntcomis:= ntsubtot:= 0
aComercio:= {99,100}
for i:= 1 to len(aComercio)
   select cupones
   set order to 4
   dbSeek(dtos(fec1)+Str(aComercio[i],5),.f.)
   While !Eof() .and. fecpres==fec1 .and. comercio==aComercio[i]
      msubtot=total
      mtotal=msubtot/(1+(comision/100))
      mcomision=msubtot-mtotal
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      skip
   endDo
endfor
ntcomis:= ntsubtot:= 0
aComercio:= {106}
for i:= 1 to len(aComercio)
   select cupones
   set order to 4
   dbSeek(dtos(fec1)+Str(aComercio[i],5),.f.)
   While !Eof() .and. fecpres==fec1 .and. comercio==aComercio[i]
      msubtot=total
      mtotal=msubtot/(1+(comision/100))
      mcomision=msubtot-mtotal
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      skip
   endDo
endfor
aComercio:= {3000}
for i:= 1 to len(aComercio)
   select cupones
   set order to 4
   dbSeek(dtos(fec1)+Str(aComercio[i],5),.f.)
   While !Eof() .and. fecpres==fec1 .and. comercio==aComercio[i]
      if plan=="MAR"
         msubtot=total
         mtotal=0
      else
         msubtot=total
         mtotal=msubtot/(1+comision)
      endif
      mcomision=msubtot-mtotal
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      skip
   endDo
endfor
movCaja(,fec1,0,ntsubtot-ntcomis,"ADELANTOS FACIL CARD ",0,0,.F.)
///
//////// cupones de comercios
ntcomis:= ntsubtot:= ntinteres:= 0
aComercio:= {99,100,3000,106}
select cupones
set order to 4
dbSeek(dtos(fec1)+Str(aComercio[i],5),.f.)
While !Eof() .and. fecpres==fec1
   if aScan(aComercio,comercio)==0
      ntinteres+= total-montobase
      ntsubtot+= montobase
   endif
   skip
endDo

///
/// pagos a comercios
ximpo:= 0
ximpoef:= 0
ximpoch:= 0
select pagos
set order to 2
dbseek(dtos(fec1),.f.)
while !Eof() .and. fpago==fec1
   if tipo=="1"
      ximpoef+= impabona
   else
      ximpoch+= impabona
   endif
   skip
enddo
movCaja(,fec1,0,ximpoef,"PAGOS A COMERCIOS EF. ",0,0,.F.)
///
/// pago de gastos
tgastsw:= 0
tgastnu:= 0
tgast:=  {0,0,0,0,0,0,0,0,0,0,0,0,0}
gastoscr->(dbSetOrder(1))
gastoscr->(dbSeek(dtos(fec1),.f.))
while gastoscr->(!Eof() .and. fecha==fec1)
   if gastoscr->codigo<>5
      caj_cred->(dbSeek(gastoscr->(CODOP+STR(NROCRED)),.f.))
      xabog:= caj_Cred->abogado
      if xabog==0
         xabog:= 4
      endif
      tgast[xabog]+= gastoscr->monto
   endif
   gastoscr->(dbSkip())
endDo
gastostr->(dbSetOrder(1))
gastostr->(dbSeek(dtos(fec1),.f.))
while gastostr->(!Eof() .and. fecha==fec1)
   if gastostr->codigo<>5
      caj_tarj->(dbSeek(gastostr->titular,.f.))
      xabog:= caj_tarj->abogado
      if xabog==0
         xabog:= 4
      endif
      tgast[xabog]+= gastostr->monto
   endif
   gastostr->(dbSkip())
endDo
for ggg:= 1 to len(tgast)
   xabog:= ABOGADO->(cmpreturn(ggg,{|| nombre },1,.f.))
   movCaja(,fec1,0,tgast[ggg],"GASTOS ABOG."+xabog,0,0,.F.)
endfor
//diferencias de cotizacion
if rec_Fac->(cmpreturn(dtos(fec1),,1,.f.))
   xdifcot:= 0
   while rec_fac->(!Eof() .and. fecha==fec1)
      xdifcot+= rec_Fac->(difmoneda+difmonedab)
      rec_fac->(dbSkip())
   enddo
   movCaja(,fec1,xdifcot,0,"DIFERENCIA CAMBIO CECOR. ",0,0,.F.)
endif
//operaciones A3
xtotch:= 0
select cambioch
dbSetOrder(2)
dbSeek(dtos(fec1),.f.)
while !eof() .and. fecha<=fec1
   if !anulada
      xtotch+= cambioch->(capital-total)
   endif
   dbSkip()
enddo
movCaja(,fec1,0,xtotch,"OPERACIONES A3 ",0,0,.F.)
xing:= xegr:= 0
select movcaja
dbSetOrder(1)
dbSeek(dtos(fec1),.f.)
while !Eof() .and. Fecha<=fec1
   if ingegr=="I"
      xing+= monto
   else
      xegr+= monto
   endif
   dbSkip()
   work()
Enddo
movCaja(,fec1,xing,0,"INGRESOS VARIOS ",0,0,.F.)
movCaja(,fec1,0,xegr,"EGRESOS VARIOS ",0,0,.F.)
if xValores
xefe:= 0
x300:= 0
x400:= 0
select cheq_ter
dbSetOrder("EGRESOCH") //EGRESOCH.NTX  >>>>  DTOS(EGRESO_CHE)
dbSeek(dtos(fec1),.f.)
While !Eof() .and. egreso_che<=fec1
   do case
   case alltrim(depos_cta)=="EFE"
      xefe+= importe_ch
   case alltrim(depos_cta)=="300"
      x300+= importe_ch
   case alltrim(depos_cta)=="400"
      x400+= importe_ch
   endcase
   dbSkip()
enddo
movCaja(,fec1,xefe,0,"CH.TERCEROS X EFECTIVO",0,0,.F.)
movCaja(,fec1,x300,0,"CH.TERCEROS A PROVEEDORES",0,0,.F.)
movCaja(,fec1,x400,0,"CH.TERCEROS X RENOVACION",0,0,.F.)
xdepo:= 0
select depobco
dbSetOrder(1)
dbSeek(dtos(fec1),.f.)
while !Eof() .and. Fecha<=fec1
   xdepo+= monto
   dbSkip()
   work()
Enddo
movCaja(,fec1,0,xdepo,"DEPOSITOS EN EFECTIVO ",0,0,.F.)
xdifmon:= 0
select difmon
dbSetOrder(1)
dbSeek(dtos(fec1),.f.)
while !Eof() .and. Fecha<=fec1
   xdifmon+= monto
   dbSkip()
   work()
Enddo
movCaja(,fec1,xdifmon,0,"DIFERENCIA MONEDA EXTRANJERA.",0,0,.F.)
if Abs(__Saldo-__TotArq)>=0.001
   if __Saldo-__TotArq>0
      movCaja(,fec1,0,abs(__Saldo-__TotArq),"FALTANTE DE CAJA.",0,0,.F.)
   else
      movCaja(,fec1,abs(__Saldo-__TotArq),0,"SOBRANTE DE CAJA.",0,0,.F.)
   endif
endif
? padr("TOTAL GENERAL" ,50),str(__Ingr,10,2)    ,str(__Egre,10,2)
?
? "INGRESOS.......:",str(__Ingr,10,2)           ,"   EGRESOS........:",str(__Egre,10,2)
? "SALDO ANTERIOR.:",str(__SaldoAnt,10,2)       ,"   SALDO ACTUAL...:",str(__Saldo,10,2)
? "SUMAS IGUALES..:",str(__Ingr+__SaldoAnt,10,2),"   SUMAS IGUALES..:",str(__Egre+__Saldo,10,2)
?
? nExpande("SALDO ANTERIOR: "+str(__SaldoAnt,10,2))
?
? nExpande("SALDO ACTUAL..: "+str(__Saldo,10,2))
eject
endPrn()
select salCaj
dbSetOrder(1)
if dbSeek(dtos(fec1),.f.)
   nrlock()
else
   ndbAppend()
   salCaj->Fecha:= fec1
endif
__SalAux:= SalCaj->Saldo
SalCaj->Saldo:= __Saldo
__Dif:= __Saldo-__SalAux
if abs(__Dif)>=0.01
   dbSkip()
   While !Eof()
      nrlock()
      SalCaj->Saldo+= __Dif
      dbSkip()
      work()
   enddo
endif
return

FUNCTION movCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA)
if !(codi==0 .or. de+ha==0)
   __Saldo+= de-ha
   __Ingr+= de
   __Egre+= ha
   ? padr(mNota,50),str(de,10,2),str(ha,10,2)
endif
return nil

Function totArq(fec1)
local xtotg:= 0
arqueos->(dbSetOrder(2))
if arqueos->(dbSeek(dtos(fec1)+str(1,10),.f.))
   xtotg:= 0
   select billete
   billete->(dbSeek(str(arqueos->id),.f.))
   while !Eof() .and. id==arqueos->id
      if cant>0
         xtotg+= unidad*cant
      endif
      dbskip()
   enddo
   select vales
   vales->(dbSeek(arqueos->id,.f.))
   while !Eof() .and. id==arqueos->id
      xtotg+= vales->valor
      dbSkip()
   enddo
endif
return xtotg
