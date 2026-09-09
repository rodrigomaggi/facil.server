#include "print.ch"

function reimprimeplanilla()
fec1:= date()
while .t.
    nRecu(5,5,8,50)
    @ 6,6 Say "Fecha:" Get fec1 valid !empty(fec1)
    read
    if lastkey()==27
	   exit
    endif
    lstcaja2(fec1)
enddo
return

function arreglo_saldo(fec1)
   local xid
   local aParam:= {}
   aAdd(aParam,{"FECHA",fec1})
   xid:= qpr("ARREGLO_SALDO",aParam)
return xid

function anulatrasp()
local aparam:= {}
fec1:= date()
nrotrasp:= 0
while .t.
    nRecu(5,5,8,50)
    @ 6,6 Say "Fecha:" Get fec1 valid !empty(fec1)
    read
    if lastkey()==27
	   exit
    endif
    aParam:= {}
    aAdd(aParam,{"FECHA",fec1})
    XXX:= 0
    select compras
    dbSetOrder(3)
    dbSeek(dtos(fec1),.f.)
    while !Eof() .and. date<=fec1
	   if compras->interno>0 
	      XXX++
	      aAdd(aParam,{"COMPRAS"+STRZERO(XXX,5),compras->(recno()),compras->interno,compras->periodo,compras->date})
	   endif
	   dbskip()
    enddo
    aAdd(aParam,{"CANTIDADCOMPRAS",XXX})
    xid:= qpr("ANUTRASP",aParam)
    //esperar la respuesta.
    mendesde("aguarde hasta recibir respuesta del servidor",time())
    while !file("rta/"+strzero(xid,8)+".txt.rta")
    enddo
    menhasta()
    aRta:= leerrta("rta/"+strzero(xid,8)+".txt.rta")
    cantcpas:= val(respuesta(aRta,"CANTIDADCOMPRAS")[2])
    for c:= 1 to cantcpas
	   cpa:= respuesta(aRta,"COMPRAS"+STRZERO(C,5))
	   compras->(dbgoto(val(cpa[2])))
	   compras->(nrlock())
      compras->interno:= 0		   
    end for
    arqueos->(dbsetorder(2))
    if arqueos->(dbseek(dtos(fec1),.f.))
       if arqueos->traspaso<>0
         arqueos->(nrlock())
	      arqueos->traspaso:= 0
       endif
    endif    
    dbunlockall()
    dbcommitall()
    close data
    hb_idlesleep(10)
    arreglo_saldo(fec1)
    close data
    Error("Anulacion Remota realizada")
    Error("Presione Enter para volver a volver a traspasar")
    trcred(fec1)
    close data
    Error("Nuevo traspaso realizado")
    /*
    lstcaja2(fec1)
    Error("Traspaso impreso")
    */
    exit
enddo

return

function trcred(ff)
local _coti_ant:= 0 //cotizacion del dolar al dia xx //siempre se busca el dia anterior
local _coti_hoy:= 0 //cotizacion del dolar al dia xx //siempre se busca el dia anterior


if ff<>nil
   fec1:= ff
else
   fec1:= date()
   nRecu(5,5,7,50)
   @ 6,6 Say "Fecha a traspasar" Get fec1 valid !empty(fec1)
   read
   if lastkey()==27
      return
   endif
endif  
//buscar si hay algun credito traspasado en esa fecha
//verificar si hay un arqueo realizado en esa fecha
arqueos->(dbsetorder(2))
if !arqueos->(dbseek(dtos(fec1),.f.))
   if ff==nil
      Error("Arqueo sin realizar","Verifique")
   endif
   return
else
   if arqueos->traspaso<>0
      if ff==nil
         Error("Traspaso ya realizado","Verifique")
      endif      
      return
   endif
endif
__traspaso:= ActRecurso(68)
arqueos->(nrlock())
arqueos->traspaso:= __traspaso
arqueos->(dbunlock())
arqueos->(dbcommit())
select mae_cred
set order to 4
DBSeek(Dtos(fec1),.t.)
xint:= 0
xcapicc:= xcapisuc:=0
xsellacc:= xsellasuc:= 0
xcargocc:= xcargosuc:= 0
xsegurocc:= xsegurosuc:= 0
xcapicomer:= 0
xcapidol:= 0
xselladol:= 0
xcargodol:= 0
xsegurodol:= 0
xintdol:= 0
totdebitos:= 0

//busco la fecha
if !cotifec->(dbseek(fec1,.f.)) 
   //sino la encuentro guardo la cotizacion ultima para usarla ma¤ana durante todo el dia
   cotifec->(ndbappend())
   cotifec->fecha:= fec1
   cotifec->cotidol:= coti->vd
   cotifec->(dbunlock())
   cotifec->(dbcommit())
endif
_coti_hoy:= cotifec->cotidol 
cotifec->(dbskip(-1)) //busco la cotizacion anterior a hoy la idea es que el asiento de prestamos en dolares 
                      //y los aportes sean con la misma cotizacion
_coti_ant:= cotifec->cotidol 

while !EOF() .and. fecalta==fec1               
      //comercio al que no se paga con op
      mae_oper->(dbseek(mae_cred->codop,.f.))
      endolares:= mae_oper->moneda==2
      if endolares
         mae_cred->(nrlock())
         mae_cred->cotiza := _coti_ant
         mae_cred->(dbunlock())
         mae_cred->(dbcommit())
         xcapidol+= capital*_coti_ant
         xselladol += sellado*_coti_ant
         xcargodol += cargos*_coti_ant
         xsegurodol += seguro*_coti_ant
         xintdol+= ((impcuota*cuotas)-capital)*_coti_ant
      else
         totdebitos+= mae_cred->debitos
         if mae_cred->comercio<>0 .and. mae_cred->comercio<>213
            xcapicomer+= capital
         endif
         if substr(factura,2,1)=="4"
            xcapicc += capital
            xsellacc += sellado
            xcargocc += cargos
            xsegurocc += seguro
         else
            xcapisuc+= capital
            xsellasuc += sellado
            xcargosuc += cargos
            xsegurosuc += seguro
         endif
         xint+= (impcuota*cuotas)-capital
      endif
      skip
enddo
xiva:= round(xint-(xint/(1+nII(fec1))),2)

xivadol:= round(xintdol-(xintdol/(1+nII(fec1))),2)

xInterno:= ActRecurso(47)
xActuCaja(_comerapagar,fec1,totdebitos,0  ,"(CC) FACT DEL DIA ",0,0,.F.,,,xInterno)
xActuCaja(_comerapagar,fec1,xcapicomer,0  ,"(CC) FACT DEL DIA ",0,0,.F.,,,xInterno)
xActuCaja(_deudfincc ,fec1,0,xcapicc  ,"(RIV) FACT DEL DIA ",0,0,.F.,,,xInterno)
xActuCaja(_deudfinsuc,fec1,0,xcapisuc ,"(SUC) FACT DEL DIA ",0,0,.F.,,,xInterno)
xActuCaja(_selladocc ,fec1,xsellacc, 0,"(RIV) FACT DEL DIA ",0,0,.F.,,,xInterno)
xActuCaja(_selladosuc,fec1,xsellasuc,0,"(SUC) FACT DEL DIA ",0,0,.F.,,,xInterno)
xActuCaja(_cargocc ,fec1,xcargocc, 0,"(RIV) FACT DEL DIA ",0,0,.F.,,,xInterno)
xActuCaja(_cargosuc,fec1,xcargosuc,0,"(SUC) FACT DEL DIA ",0,0,.F.,,,xInterno)


if fec1>=ctod("13/03/2013")
   xActuCaja(_segurocc ,fec1,xsegurocc, 0,"(RIV) FACT DEL DIA ",0,0,.F.,,,xInterno)
   xActuCaja(_segurosuc,fec1,xsegurosuc,0,"(SUC) FACT DEL DIA ",0,0,.F.,,,xInterno)
endif

xActuCaja(_deudfincc ,fec1,0,xint,"INTERESES FACTURADOS DEL DIA",0,0,.F.,,,xInterno)
xActuCaja(_intergan  ,fec1,xint-xiva,0,"INTERESES FACTURADOS DEL DIA",0,0,.F.,,,xInterno)
xActuCaja(_ivadebito ,fec1,xiva,0,"INTERESES FACTURADOS DEL DIA ",0,0,.F.,,,xInterno)


//dolares //crear todas las cuentas
if xcapidol<>0
   xInterno:= ActRecurso(47)
   xActuCaja(_deudfindol ,fec1,0,xcapidol  ,"(DOL) FACT DEL DIA ("+alltrim(str(_coti_ant,10,2))+")",0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
   xActuCaja(_selladodol ,fec1,xselladol, 0,"(DOL) FACT DEL DIA ("+alltrim(str(_coti_ant,10,2))+")",0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
   xActuCaja(_cargodol ,fec1,xcargodol, 0,"(DOL) FACT DEL DIA ("+alltrim(str(_coti_ant,10,2))+")",0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
   xActuCaja(_segurodol ,fec1,xsegurodol, 0,"(DOL) FACT DEL DIA ("+alltrim(str(_coti_ant,10,2))+")",0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
   xActuCaja(_deudfindol ,fec1,0,xintdol,"(DOL) INT FACT DEL DIA ("+alltrim(str(_coti_ant,10,2))+")",0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
   xActuCaja(_intergandol  ,fec1,xintdol-xivadol,0,"(DOL) INT FACT DEL DIA ("+alltrim(str(_coti_ant,10,2))+")",0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
   xActuCaja(_ivadebitodol ,fec1,xivadol,0,"(DOL) INT FACT DEL DIA ("+alltrim(str(_coti_ant,10,2))+")",0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
endif

select impupago
dbSetOrder(2)
xcuotb1:= xcuotb2:= xcuotee:= xcuotbs:= xcuotba:= xcuotbn:= xcuotbe:= xcuotbm:= xcuotbo:= 0
xgastb1:= xgastb2:= xgastee:= xgastbs:= xgastba:= xgastbn:= xgastbe:= xgastbm:= xgastbo:= 0
xpunib1:= xpunib2:= xpuniee:= xpunibs:= xpuniba:= xpunibn:= xpunibe:= xpunibm:= xpunibo:= 0
xdescb1:= xdescb2:= xdescee:= xdescbs:= xdescba:= xdescbn:= xdescbe:= xdescbm:= xdescbo:= 0
xcuotb3:= afill(array(50),0)
xgastb3:= afill(array(50),0)
xpunib3:= afill(array(50),0)
xdescb3:= afill(array(50),0)
xcuotb5:= afill(array(50),0)
xgastb5:= afill(array(50),0)
xpunib5:= afill(array(50),0)
xdescb5:= afill(array(50),0)

xcuotdol:= 0
xgastdol:= 0
xpunidol:= 0
xdescdol:= 0

DBSeek(Dtos(fec1),.t.)
While !eof() .and. Fecha<=Fec1
   if left(recibo,1)=="X"
      xrecibo:= substr(recibo,2)
   else
      xrecibo:= recibo
   endif
   mae_oper->(dbseek(impupago->codop,.f.))
   endolares:= mae_oper->moneda==2
   if endolares
      xcuotdol:= (capital+interes)
      xgastdol:= gastosrec
      xpunidol:= punitorios
      xdescdol:= descuentos
      xInterno:= ActRecurso(47)
      _nota:= alltrim(impupago->recibo)+" USD"+alltrim(str(xcuotdol))+" ("+alltrim(str(_coti_ant,10,2))+")"
      xActuCaja(_deudfindol ,fec1,xcuotdol*_coti_ant, 0 ,_nota,0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
      _nota:= alltrim(impupago->recibo)+" USD"+alltrim(str(xgastdol))+" ("+alltrim(str(_coti_ant,10,2))+")"
      xActuCaja(_recgastdol ,fec1,xgastdol*_coti_ant, 0 ,_nota,0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
      _nota:= alltrim(impupago->recibo)+" USD"+alltrim(str(xpunidol))+" ("+alltrim(str(_coti_ant,10,2))+")"
      xActuCaja(_intpunidol ,fec1,xpunidol*_coti_ant, 0 ,_nota,0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
      _nota:= alltrim(impupago->recibo)+" USD"+alltrim(str(xdescdol))+" ("+alltrim(str(_coti_ant,10,2))+")"
      xActuCaja(_descotordol ,fec1,0,xdescdol*_coti_ant,_nota,0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
   else   
      do case
      case substr(xrecibo,2,1)=="4"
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
         if !empty(caj_cred->fec3)
            xabo:= 6
         else
            if xabo==6
         xabo:= 4
            endif	
         endif
         xcuotb3[xabo]+= capital+interes
         xgastb3[xabo]+= gastosrec
         xpunib3[xabo]+= punitorios
         xdescb3[xabo]+= descuentos
      case substr(xrecibo,2,1)=="5"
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
         if !empty(caj_cred->fec3)
            xabo:= 6
         else
            if xabo==6
         xabo:= 4
            endif	
         endif
         xcuotb5[xabo]+= capital+interes
         xgastb5[xabo]+= gastosrec
         xpunib5[xabo]+= punitorios
         xdescb5[xabo]+= descuentos
      otherwise
         xcuotee+= capital+interes
         xgastee+= gastosrec
         xpuniee+= punitorios
         xdescee+= descuentos
      endcase
   endif
   skip
enddo

xInterno:= ActRecurso(47)
xActuCaja(_deudfincc ,fec1,xcuotb1, 0 ,"(B4) COBRANZA DE CREDITOS ",0,0,.F.,,,xInterno)
xActuCaja(_deudfinsuc ,fec1,xcuotb2, 0 ,"(B2) COBRANZA DE CREDITOS ",0,0,.F.,,,xInterno)
for xabo:= 1 to len(xcuotb3)
   if !empty(xcuotb3[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,xcuotb3[xabo], 0 ,"(B3) COBRANZA DE CREDITOS ",0,0,.F.,,,xInterno)
   endif
endfor
for xabo:= 1 to len(xcuotb5)
   if !empty(xcuotb5[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,xcuotb5[xabo], 0 ,"(B5) COBRANZA DE CREDITOS ",0,0,.F.,,,xInterno)
   endif
endfor
xActuCaja(_deudfincc ,fec1,xcuotee, 0 ,"(EE) COBRANZA DE CREDITOS ",0,0,.F.,,,xInterno)
xActuCaja(_recgastcc ,fec1,xgastb1, 0 ,"(B1) REC DE GASTOS ",0,0,.F.,,,xInterno)
xActuCaja(_recgastsu ,fec1,xgastb2, 0 ,"(B2) REC DE GASTOS ",0,0,.F.,,,xInterno)
for xabo:= 1 to len(xgastb3)
   if !empty(xgastb3[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,xgastb3[xabo], 0 ,"(B3) REC DE GASTOS ",0,0,.F.,,,xInterno)
 endif
endfor
for xabo:= 1 to len(xgastb5)
   if !empty(xgastb5[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,xgastb5[xabo], 0 ,"(B5) REC DE GASTOS ",0,0,.F.,,,xInterno)
 endif
endfor
xActuCaja(_recgastcc ,fec1,xgastee, 0 ,"(EE) REC DE GASTOS ",0,0,.F.,,,xInterno)
xActuCaja(_intpunicc ,fec1,xpunib1, 0 ,"(B1) PUNITORIOS ",0,0,.F.,,,xInterno)
xActuCaja(_intpunisu ,fec1,xpunib2, 0 ,"(B2) PUNITORIOS ",0,0,.F.,,,xInterno)
for xabo:= 1 to len(xpunib3)
   if !empty(xpunib3[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,xpunib3[xabo], 0 ,"(B3) PUNITORIOS ",0,0,.F.,,,xInterno)
   endif
endfor
for xabo:= 1 to len(xpunib5)
   if !empty(xpunib5[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,xpunib5[xabo], 0 ,"(B5) PUNITORIOS ",0,0,.F.,,,xInterno)
   endif
endfor
xActuCaja(_intpunicc ,fec1,xpuniee, 0 ,"(EE) PUNITORIOS ",0,0,.F.,,,xInterno)
xActuCaja(_descotorcc ,fec1,0,xdescb1,"(B1) DESCUENTOS ",0,0,.F.,,,xInterno)
xActuCaja(_descotorsu ,fec1,0,xdescb2,"(B2) DESCUENTOS ",0,0,.F.,,,xInterno)
for xabo:= 1 to len(xdescb3)
   if !empty(xdescb3[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,0,xdescb3[xabo],"(B3) DESCUENTOS ",0,0,.F.,,,xInterno)
   endif
endfor
for xabo:= 1 to len(xdescb5)
   if !empty(xdescb5[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->cta,fec1,0,xdescb5[xabo],"(B5) DESCUENTOS ",0,0,.F.,,,xInterno)
   endif
endfor
xActuCaja(_descotorcc ,fec1,0,xdescee,"(EE) DESCUENTOS ",0,0,.F.,,,xInterno)
//tarjetas
ttotal:= 0
tpunit:= 0
tgastos:= 0
tdescuen:= 0
scttotal:= 0
sctpunit:= 0
sctgastos:= 0
sctdescuen:= 0
attotal:= afill(array(50),0)
a5ttotal:= afill(array(50),0)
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
      if subStr(cta_Tarj->nroRec,2,1)=="4"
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
         if xabo==0
            xabo:= 4
         endif
         fecrec:= cta_Tarj->FecAlt
         num_rec:= cta_tarj->nrorec
         xabo:= enqueAbo(xabo,fecrec,,,cta_tarj->titular)
         if moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.))
            xabo:= 5
         else
            if xabo==5
               xabo:= 4
            endif
         endif
         if cta_tarj->codint==2 .or. cta_tarj->codint==10
            attotal[xabo]+= cta_tarj->haber
         endif
      endif
      if subStr(cta_Tarj->nroRec,2,1)=="5"
         caj_tarj->(dbSeek(cta_tarj->titular,.f.))
         xabo:= caj_tarj->abogado
         if xabo==0
            xabo:= 4
         endif
         fecrec:= cta_Tarj->FecAlt
         num_rec:= cta_tarj->nrorec
         xabo:= enqueAbo(xabo,fecrec,,,cta_tarj->titular)
         if moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.))
            xabo:= 5
         else
            if xabo==5
               xabo:= 4
            endif
         endif
         if cta_tarj->codint==2 .or. cta_tarj->codint==10
            a5ttotal[xabo]+= cta_tarj->haber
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
         attotal[xabo]+= aj_tarj->haber
      endif
   endif
   skip
endDo
xInterno:= ActRecurso(47)
xActuCaja(_descotorcc ,fec1,0,tdescuen+sctdescuen,"(FC) DESCUENTOS ",0,0,.F.,,,xInterno)
xActuCaja(_deudbccc ,fec1,ttotal-(tgastos+tpunit)+tdescuen,0,"(FC) COBRANZA B1 ",0,0,.F.,,,xInterno)
xActuCaja(_deudbcsuc ,fec1,scttotal-(sctgastos+sctpunit)+sctdescuen,0,"(FC) COBRANZA B2 ",0,0,.F.,,,xInterno)
xActuCaja(_rgastbccc ,fec1,tgastos,0,"(FC) GASTOS REC (B1) ",0,0,.F.,,,xInterno)
xActuCaja(_rgastbcsuc ,fec1,sctgastos,0,"(FC) GASTOS REC (B2) ",0,0,.F.,,,xInterno)
xActuCaja(_ipunibccc ,fec1,tpunit,0,"(FC) PUNITORIOS (B1) ",0,0,.F.,,,xInterno)
xActuCaja(_ipunibcsuc ,fec1,sctpunit,0,"(FC) PUNITORIOS (B2) ",0,0,.F.,,,xInterno)
for xabo:= 1 to len(attotal)
   if !empty(attotal[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->ctatarj,fec1,attotal[xabo], 0 ,"(FC) COBRANZA B3 ",0,0,.F.,,,xInterno)
   endif
endfor
for xabo:= 1 to len(a5ttotal)
   if !empty(a5ttotal[xabo])
      abogado->(cmpreturn(xabo,,1,.f.))
      xActuCaja(abogado->ctatarj,fec1,a5ttotal[xabo], 0 ,"(FC) COBRANZA B5 ",0,0,.F.,,,xInterno)
   endif
endfor
//tarjetas
//impuestos y servicios, prestamos FC 99,100,106 y 3000
ntcomis:= ntsubtot:= 0
aComercio:= {99}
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
xInterno:= ActRecurso(47)
xActuCaja(_deudbccc ,fec1,0,ntsubtot,"(FC) PROMOCION. ",0,0,.F.,,,xInterno)
xActuCaja(_vtamp    ,fec1,(ntsubtot-ntcomis)/(1+nII(fec1)),0,"(FC) PROMOCION. ",0,0,.F.,,,xInterno)
xActuCaja(_ivadebito,fec1,(ntsubtot-ntcomis)-((ntsubtot-ntcomis)/(1+nII(fec1))),0,"(FC) PROMOCION. ",0,0,.F.,,,xInterno)
xActuCaja(_intbccc  ,fec1,ntcomis,0,"(FC) PROMOCION. ",0,0,.F.,,,xInterno)
//ventas en efectivo
tneto:= 0
tiva:= 0
ventas->(dbSetOrder(1))
ventas->(dbSeek(dtos(fec1),.f.))
while ventas->(!Eof() .and. fecha==fec1)
   if empty(ventas->cupon)
      tneto+= ventas->neto
      tiva+= ventas->iva
   endif
   ventas->(dbSkip())
enddo
xInterno:= ActRecurso(47)
xActuCaja(_vtamp    ,fec1,tneto,0,"(FC) PROMOCION. ",0,0,.F.,,,xInterno)
xActuCaja(_ivadebito,fec1,tiva,0,"(FC) PROMOCION. ",0,0,.F.,,,xInterno)
totanti:= 0
totantid:= 0
totantib:= 0
ntcomis:= ntsubtot:= 0
aComercio:= {98,100,101,103,106}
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
      totanti+= anticipo
      skip
   endDo
endfor
xInterno:= ActRecurso(47)
xActuCaja(_deudbccc ,fec1,0,ntsubtot,"(FC) IMP./SERV. ",0,0,.F.,,,xInterno)
xActuCaja(_impu_bc  ,fec1,ntsubtot-ntcomis+totanti,0,"(FC) IMP./SERV. ",0,0,.F.,,,xInterno)
xActuCaja(_intbccc  ,fec1,ntcomis,0,"(FC) IMP./SERV. ",0,0,.F.,,,xInterno)
ntcomis:= ntsubtot:= 0
ntanticli:= 0
aComercio:= {3000}
for i:= 1 to len(aComercio)
   select cupones
   set order to 4
   dbSeek(dtos(fec1)+Str(aComercio[i],5),.f.)
   While !Eof() .and. fecpres==fec1 .and. comercio==aComercio[i]
      manticli:= 0
      if plan=="MAR"
         msubtot=total
         mtotal=0
      else
         if cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
            msubtot=total
            mtotal=msubtot/(1+comision)
            mcomision=round((msubtot-mtotal),2)
            manticli:= mcomision
            if cupones->fecalt>ctod("12/11/2007")
               mtotal:= int(total-(mcomision*0.70))
	         else   
               mtotal:= int(total-(mcomision/2))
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
         endif
      endif
      mcomision=msubtot-mtotal
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      ntanticli+= manticli
      skip
   endDo
endfor
xInterno:= ActRecurso(47)
xActuCaja(_antiabog ,fec1,ntanticli,0,"ANTICIPO DE ABOGADOS ",0,0,.F.,,,xInterno)
xInterno:= ActRecurso(47)
xActuCaja(_deudbccc ,fec1,0,ntsubtot,"(FC) ADELANTOS FACIL CARD ",0,0,.F.,,,xInterno)
xActuCaja(_intbccc  ,fec1,ntcomis,0,"(FC) ADELANTOS FACIL CARD ",0,0,.F.,,,xInterno)
//// cupones celulares
ntcomis:= ntsubtot:= 0
ntanticli:= 0
aComercio:= {3001}
for i:= 1 to len(aComercio)
   select cupones
   set order to 4
   dbSeek(dtos(fec1)+Str(aComercio[i],5),.f.)
   While !Eof() .and. fecpres==fec1 .and. comercio==aComercio[i]
      manticli:= 0
            msubtot=total
            mtotal=msubtot/(1+comision)
            mcomision=round((msubtot-mtotal),2)
            manticli:= mcomision
            mtotal:= int(total-(mcomision/2))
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
            mtotal+= xsuma
            mcomision= round(msubtot-mtotal,2)
            manticli:= round(manticli-mcomision,2)
      mcomision=msubtot-mtotal
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      ntanticli+= manticli
      skip
   endDo
endfor
xInterno:= ActRecurso(47)
xActuCaja(_antiabog ,fec1,ntanticli,0,"ANTICIPO DE ABOGADOS ",0,0,.F.,,,xInterno)

xInterno:= ActRecurso(47)
xActuCaja(_deudbccc ,fec1,0,ntsubtot,"(FC) CELULARES ",0,0,.F.,,,xInterno)
xActuCaja(_intfccom ,fec1,ntcomis,0,"(FC) CELULARES ",0,0,.F.,,,xInterno)
xActuCaja(_comerapagar ,fec1,ntsubtot-(ntcomis+ntanticli),0,"(FC) CELULARES ",0,0,.F.,,,xInterno)


///
//////// cupones de comercios
ntcomis:= ntsubtot:= ntinteres:= 0
aComercio:= {98,99,100,101,103,106,3000,3001} //comercio 103 agregado el 15/05/2007
select cupones
set order to 4
dbSeek(dtos(fec1),.f.)
While !Eof() .and. fecpres==fec1
   if aScan(aComercio,comercio)==0
      ntinteres+= total-montobase
      ntsubtot+= montobase
   endif
   skip
endDo

xInterno:= ActRecurso(47)
xActuCaja(_deudbccc ,fec1,0,ntsubtot+ntinteres,"COMPRAS A COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_comerapagar ,fec1,ntsubtot,0       ,"COMPRAS A COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_intfccom    ,fec1,ntinteres,0      ,"COMPRAS A COMERCIOS. ",0,0,.F.,,,xInterno)

/// comisiones a comercios fc y cred
/*
acre cr
   comis
   iva
   ret iva
   ret gan */

ximpo:= 0
civa:= 0
cretgan:= 0
cretiva:= 0
cretibr:= 0
cimpucheq:= 0
select pagos
set order to 5  //3 cambiado el 12/09/2007
dbseek(dtos(fec1),.f.)
while !Eof() .and. fecemision==fec1 //fecpres==fec1
   if !anulado .and. fecpres>ctod("10/09/2007") //fecha de ultimo traspaso con modalidad anterior
      ximpo+= comision
      civa+= ivainsc+ivanoinsc
      cretgan+= Reten_gan
      cretiva+= Reten_iva
      cretibr+= Reten_ibr
      cimpucheq+= ImpuCheq
   endif
   skip
enddo
xInterno:= ActRecurso(47)
xActuCaja(_comerapagar ,fec1,0,round(ximpo+civa+cretgan+cretiva+cretibr+cimpucheq,2)  ,"COMISION GANADA COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_comganadacom,fec1,ximpo,0  ,"COMISION GANADA COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_ivadebito   ,fec1,civa,0   ,"COMISION GANADA COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_retgan      ,fec1,cretgan,0,"COMISION GANADA COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_retiva      ,fec1,cretiva,0,"COMISION GANADA COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_retibr      ,fec1,cretibr,0,"COMISION GANADA COMERCIOS. ",0,0,.F.,,,xInterno)
xActuCaja(_impucheq    ,fec1,cimpucheq,0,"COMISION GANADA COMERCIOS. ",0,0,.F.,,,xInterno)

///
/// pagos a comercios
aCheq:= {}
ximpo:= 0
ximpocr:= 0
select pagos
set order to 2
dbseek(dtos(fec1),.f.)
while !Eof() .and. fpago==fec1
   if !anulado
      ximpocr+= impabona
      if !empty(nrocheque)
         xpos:= aScan(aCheq,{|x| x[1]==nrocheque})
         if xpos==0
            aAdd(aCheq,{nrocheque,impabona})
         else
            aCheq[xpos,2]+= impabona
         endif
      endif
   endif
   skip
enddo
xInterno:= ActRecurso(47)
xActuCaja(_comerapagar ,fec1,0,ximpocr,"PAGOS A COMERCIOS. ",0,0,.F.,,,xInterno)
for xpos:= 1 to len(aCheq)
   xActuCaja(_chtr,fec1,aCheq[xpos,2],0,"PAGO A COM. CH:"+aCheq[xpos,1],0,0,.F.,,,xInterno)
endfor
//registro de los pagos de creditos hipotecarios

xtotcp:= 0
xtotcpc:= 0
xtotcpd:= 0
xtotcpcd:= 0
xdifcot:= 0
xcheques:= 0
if fec1>=ctod("07/02/2006")
   atotleg:= {}
   select recibocp
   dbSetOrder(2)
   dbSeek(dtos(fec1),.f.)
   While recibocp->(!Eof() .and. Fecha<=Fec1)
      if recibocp->moneda==2
         auxid:= recibocp->(interes-(pinteres/dolar))
         xtotcpd+= auxid
	      xdc:= (auxid*dolar)-auxid
	
         auxid:= recibocp->(capital-(pcapital/dolar))	
         xtotcpcd+= auxid
	      xdc+= (auxid*dolar)-auxid
	 	
         xtotcp+= recibocp->pinteres
         xtotcpc+= recibocp->pcapital
	
	      xdifcot+= xdc
      else
         xtotcp+= recibocp->interes
         xtotcpc+= recibocp->capital
	      if !empty(recibocp->cheque)
	         xcheques+= recibocp->(interes+capital)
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
          abogado->(cmpreturn(atotleg[jj,1],,1,.f.))
          xActuCaja(abogado->cta,fec1,atotleg[jj,2], 0 ,"(B3) COBRANZA DE MUTUOS ",0,0,.F.,,,xInterno)
       endif
    endfor	 
else
   select ctactecp
   dbSetOrder(2)
   dbSeek(dtos(fec1),.t.)
   While ctactecp->(!Eof() .and. Fecha<=Fec1)
      if ctactecp->codint$"^PAGOG^PAGOI^PAGOP^"
         xtotcp+= ctactecp->(haber-debe)
      endif
      if ctactecp->codint$"^PAGOC^"
         xtotcpc+= ctactecp->(haber-debe)
      endif
      ctactecp->(dbSkip())
      work()
   EndDo
endif
xActuCaja(_icp,fec1,xtotcp,0,"COBRANZA CREDITOS PRENDARIOS",0,0,.F.,,,xInterno)
xActuCaja(_ccp,fec1,xtotcpc,0,"COBRANZA CREDITOS PRENDARIOS",0,0,.F.,,,xInterno)
xActuCaja(_icp,fec1,xtotcpd,0,"COBRANZA CREDITOS PRENDARIOS U$S",0,0,.F.,,,xInterno)
xActuCaja(_ccp,fec1,xtotcpcd,0,"COBRANZA CREDITOS PRENDARIOS U$S",0,0,.F.,,,xInterno)
//xActuCaja(_difcotiza,fec1,xdifcot,0,"DIFERENCIA CAMBIO X CRED.PREND.",0,0,.F.,,,xInterno)
xActuCaja(_vad,fec1,0,xcheques,"COBRANZA CRED.PREND. C/CHEQUES",0,0,.F.,,,xInterno)

// alquileres
if fec1>=ctod("01/08/2011")
   xalq:= 0
   xiva:= 0
   xnetogr:= 0
   nuse("ALQ/RECIBOS",{"ALQ/RECIBOS1","ALQ/RECIBOS2","ALQ/RECIBOS3"},.T.,.T.)
   recibos->(dbSetOrder(3))
   recibos->(dbSeek(dtos(fec1),.f.))
   while recibos->(!eof() .and. fecha<=fec1)
      if recibos->contrato==318 //galpon alemanes
         _bn:= .f.
      else
         _bn:= recibos->bn 
      endif
      if !(recibos->anulado .or. _bn)
         contrato->(dbSeek(recibos->contrato,.F.))
	      if fec1>=ctod("29/04/2015")
	         xdescgr:= xdescex:= 0
            IF ("LOCAL"$contrato->depto_id .or. "LOCAL"$contrato->tipo_aju) .and. round(recibos->alquiler,2)>1500 .and. recibos->contrato<>318
	            //en los locales el alquiler superior a 1500 pesos
	            //es gravado
	            xalqgr:= round(recibos->(alquiler-desc_alq)/1.21,2)
	            xiva+= round(recibos->(alquiler-desc_alq)-xalqgr,2)
	            xnetogr+= xalqgr
	         else
	            xalq+= recibos->(alquiler-desc_alq)
	         endif
	         if recibos->acuentaalq<>0
		         xalq+= recibos->acuentaalq
	         endif
            if recibos->contrato==318
               //si hay es el galpon los alemanes hay que sumar agua... etc...
	            xalq+= recibos->(impuestos+expensas+agua+luz+punitorios+gastos+acuentaotr-desc_otr) //al alquiler le sumo lo exento
            endif
	      else
            //esto no se usa mas desde 29/04/15
	         xmm:= 0
            xalqgr:= 0
            IF ("LOCAL"$contrato->depto_id .or. "LOCAL"$contrato->tipo_aju) .and. round(recibos->alquiler,2)>1500
	            //en los locales el alquiler superior a 1500 pesos
	            //es gravado
	            xalq+= recibos->(impuestos+expensas+agua+luz+acuenta)
	            xmm+= recibos->(impuestos+expensas+agua+luz+acuenta)
	            xalqgr:= round(recibos->alquiler/1.21,2)
	         else
	            xalq+= recibos->(alquiler+impuestos+expensas+agua+luz+acuenta)
	            xmm+= recibos->(alquiler+impuestos+expensas+agua+luz+acuenta)
	         endif
	         xdescex:= round(max(recibos->descuento - recibos->(punitorios+gastos),0),2)
            xdescgr:= round(recibos->descuento-xdescex,2)
	 
	         xalq-= xdescex
	         xmm-= xdescex
	 
	         xneto:= round((recibos->(punitorios+gastos-xdescgr)/1.21)+xalqgr,2)
	         xnetogr+= xneto
	         xmm+= xneto
	         xiva+= round(xneto*.21,2)
	         xmm+= round(xneto*.21,2)
	 
	         xiva+= round(recibos->(alquiler+impuestos+expensas+agua+luz+acuenta+punitorios+gastos-descuento)-xmm,2)
	      endif
      endif
      recibos->(dbSkip())
   enddo
   recibos->(ndbclosearea())
   if xalq<>0 .or. xnetogr<>0 .or. xiva<>0
      xInterno:= ActRecurso(47)
      xActuCaja(789,fec1,xalq,0,"COBRANZA ALQUILERES",0,0,.F.,,,xInterno)
      xActuCaja(790,fec1,xnetogr,0,"COBRANZA ALQUILERES",0,0,.F.,,,xInterno)
      xActuCaja(_ivadebito,fec1,xiva,0,"COBRANZA DE ALQUILERES",0,0,.F.,,,xInterno)
   endif
endif

// fin de alquileres
//canje de valores en administracion
xxdifcot:= 0
transval->(dbSetOrder(1))
transval->(dbSeek(dtos(fec1),.f.))
while transval->(!Eof() .and. Fecha<=fec1)
	if transval->ingegr=="C"
		xxdifcot+= transval->(pesos+dolar+euros)
	endif
	transval->(dbskip())
enddo
if xxdifcot<>0
	xInterno:= ActRecurso(47)
	if xxdifcot>0
		xActuCaja(93,fec1,xxdifcot,0,"DIFERENCIA DE COTIZACION",0,0,.F.,,,xInterno)
	else
		xActuCaja(93,fec1,0,-xxdifcot,"DIFERENCIA DE COTIZACION",0,0,.F.,,,xInterno)
	endif
endif

//registro de compras
select compras
dbSetOrder(3)
dbSeek(dtos(fec1),.f.)
while !Eof() .and. date<=fec1
   if periodo>ctod('01/01/2000') .and. compras->interno==0
      if fstday(date)<>fstday(periodo)
         //hay que asentar la compra con fecha del periodo del libro iva compras
         xfecha:= lstday(periodo)
      else
         xfecha:= fec1
      endif
      compras->(nrlock())
      xInterno:= ActRecurso(47)
      xnota:= LETRA+"-"+strzero(prefijo)+"-"+strzero(nrocomp)+"/"+razonsoc
      xActuCaja(compras->tipogas,xfecha,0,compras->(neto+neto27+neto105+exento),xnota,0,0,.F.,,,xInterno)
      xActuCaja(17,xfecha,0,compras->(iva+iva27+iva105),xnota,0,0,.F.,,,xInterno)
      xActuCaja(17,xfecha,0,compras->iva_adi,xnota,0,0,.F.,,,xInterno)
      xActuCaja(382,xfecha,0,compras->perc_ret,xnota,0,0,.F.,,,xInterno)
      xActuCaja(925,xfecha,0,compras->perc_ib,xnota,0,0,.F.,,,xInterno)
      xActuCaja(903,xfecha,0,compras->imp_int,xnota,0,0,.F.,,,xInterno)
      xActuCaja(913,xfecha,0,compras->ibmuni,xnota,0,0,.F.,,,xInterno)
      xActuCaja(_cpp,xfecha,compras->(total-saldo),0,xnota,0,0,.F.,,,xInterno)
      //_av
      xActuCaja(compras->ctadev,xfecha,compras->saldo,0,xnota,0,0,.F.,,,xInterno)
      compras->interno:= xinterno
   endif
   dbSkip()
enddo

aTipoGas:= {}
tgast:=  {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
tRecGas:= 0
tCtaCte:= 0
xtotopa3:= 0
xtotopgv:= 0
xtotopdch:= 0
xtotopccp:= 0
xtotegrcht:= 0

aChTerc:= {}
aChProp:= {}

listaopchp:= {}

select opago
dbSetOrder(3)
dbSeek(dtos(fec1),.f.)
while !eof() .and. fecegr<=fec1
	if !anulada
		xInterno:= ActRecurso(47)
		if opago->reten<>0 
			xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
			xActuCaja(_retgan ,fec1,opago->reten,0,xnota,opago->id,0,.F.,,,xInterno)
		endif 
		if opago->retIIBB<>0 
			xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
			xActuCaja(_retibr ,fec1,opago->retIIBB,0,xnota,opago->id,0,.F.,,,xInterno)
		endif 
		if anticipo<>0
			xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
			if opago->codint==7
				xActuCaja(opago->tipogas,fec1,max(opago->anticipo,0),abs(min(opago->anticipo,0)),xnota,opago->id,0,.F.,,,xInterno)
			else
				xActuCaja(_ap,fec1,max(opago->anticipo,0),abs(min(opago->anticipo,0)),xnota,opago->id,0,.F.,,,xInterno)
			endif
		endif
		if chterc<>0
			//agregar el detalle de cheques de terceros.
			aCh:= DetaCh(opago->id,fec1)
			for ggg:= 1 to len(aCh)
				do case
				case aCh[ggg,3]==1
					cheq_ter->(dbGoto(aCh[ggg,1]))
					if cheq_Ter->nrodeop<>1
						xnota:= "CH:"+cheq_Ter->nrocheque+" O.P."+alltrim(str(opago->Id))+"/"+alltrim(cheq_ter->depos_cta)
						xActuCaja(_vad,fec1,aCh[ggg,2],0,xnota,opago->id,0,.F.,,cheq_ter->VTOCHEQUE,xInterno)
					endif
				case aCh[ggg,3]==2
					cheq_ter->(dbGoto(aCh[ggg,1]))
					if cheq_Ter->nrodeop<>1
						xnota:= "REC.CH:"+cheq_Ter->nrocheque+" O.P."+alltrim(str(opago->id))
						xActuCaja(_vad,fec1,aCh[ggg,2],0,xnota,opago->id,0,.F.,,cheq_ter->VTOCHEQUE,xInterno)
					endif
				case aCh[ggg,3]==3
					chtpac->(dbGoto(aCh[ggg,1]))
					cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
					if cheq_Ter->nrodeop<>1
						xnota:= "A CTA.CH:"+chtpac->nrocheque+" O.P."+alltrim(str(opago->id))
						xActuCaja(_vad,fec1,aCh[ggg,2],0,xnota,opago->id,0,.F.,,cheq_ter->VTOCHEQUE,xInterno)
					endif
				endcase
			endfor
		endif
		if chprop>0
			if ascan(listaopchp,opago->id)==0
				aAdd(listaopchp,opago->id)
				//agregar el detalle de cheques propios
				mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
				mae_bank->(dbSeek(str(opago->id,5),.f.))
				while mae_bank->(!Eof() .and. nroop==opago->id)
					xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(opago->Id))+"/"+alltrim(mae_bank->firma)
					xActuCaja(_chtr,fec1,mae_bank->importeche,0,xnota,opago->id,0,.F.,,mae_bank->vtocheque,xInterno)
					mae_bank->(dbSkip())
					work()
				enddo
			endif
		endif
		if tipogas<>0
			do case
			case codint==8
				//facturas en cuenta corriente
				ctaprov->(dbSetOrder(2))
				ctaprov->(dbSeek(str(opago->id,10),.f.))
				while ctaprov->(!Eof() .and. nroop==opago->id)
					if ctaprov->codint<>4 //descuento
						xnota:= "O.P."+alltrim(str(opago->Id))+"/F."+alltrim(ctaprov->nrocomp)+"/"+alltrim(opago->firma)
						//_av
						xActuCaja(opago->ctadev,fec1,0,ctaprov->haber,xnota,opago->id,0,.F.,,,xInterno)
					else
						xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)
						xActuCaja(_DPC,fec1,ctaprov->haber,0,xnota,opago->id,0,.F.,,,xInterno)
					endif
					ctaprov->(dbSkip())
					work()
				enddo
			case codint==7
				//compras con iva pendientes de pago
				xnota:= "O.P."+alltrim(str(opago->Id))+"/F."+alltrim(opago->compr)+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
				xActuCaja(_cpp,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo+reten+retiibb),xnota,opago->id,0,.F.,,,xInterno)
			otherwise
				if tipogas==_fondogar
					dev_fg->(dbsetOrder(1))
					if dev_fg->(dbSeek(opago->id,.f.))
						while dev_fg->(!Eof() .and. op==opago->id)
							xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)+"/"+alltrim(dev_fg->nrocheque)
							xActuCaja(tipogas,fec1,0,dev_fg->importe,xnota,opago->id,0,.F.,,,xInterno)
							dev_fg->(dbSkip())
						enddo
					else
						xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)+"/"+alltrim(opago->compr)
						xActuCaja(tipogas,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno)
					endif
				else
					xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)+"/"+alltrim(opago->compr)
					xActuCaja(tipogas,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno)
				endif
			endcase
		else
			do case
			case codint==1
				//operaciones a3
				cambioch->(cmpreturn(opago->compr,,1,.f.))
				xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->compr)+"/"+alltrim(opago->firma)
				xActuCaja(_vad,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo)+cambioch->(NETO+IVAINS+IVANOINS+FONDOGAR+RETE+RETIB),xnota,opago->id,0,.F.,,,xInterno)
				xActuCaja(_cgm,fec1,cambioch->neto,0,xnota,opago->id,0,.F.,,,xInterno)
				xActuCaja(_ivadebito,fec1,cambioch->(IVAINS+IVANOINS),0,xnota,opago->id,0,.F.,,,xInterno)
				xActuCaja(_fondogar ,fec1,cambioch->(FONDOGAR),0,xnota,opago->id,0,.F.,,,xInterno)
				xActuCaja(_retgan ,fec1,cambioch->(RETE),0,xnota,opago->id,0,.F.,,,xInterno)
				xActuCaja(_retibr ,fec1,cambioch->(RETIB),0,xnota,opago->id,0,.F.,,,xInterno)
			case codint==9
				//operaciones a3 pd
				cambioch->(cmpreturn(opago->compr,,1,.f.))	
										
				xnota:= "PASE A SUC 2 ("+alltrim(str(opago->Id))+")"
				xActuCaja(991,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno,fec1)

				xInterno:= ActRecurso(47)
				xnota:= "PASE A CAJA ("+alltrim(str(opago->Id))+")"
				xActuCaja(991,cambioch->fecha,opago->(efectivo+chterc+chprop+recgas+anticipo),0,xnota,opago->id,0,.F.,,,xInterno,fec1)

				xInterno:= ActRecurso(47)				
				xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->compr)+"/"+alltrim(opago->firma)
				xActuCaja(_vad,cambioch->fecha,0,opago->(efectivo+chterc+chprop+recgas+anticipo)+cambioch->(NETO+IVAINS+IVANOINS+FONDOGAR+RETE+RETIB),xnota,opago->id,0,.F.,,,xInterno,fec1)
				xActuCaja(_cgm,cambioch->fecha,cambioch->neto,0,xnota,opago->id,0,.F.,,,xInterno,fec1)
				xActuCaja(_ivadebito,cambioch->fecha,cambioch->(IVAINS+IVANOINS),0,xnota,opago->id,0,.F.,,,xInterno,fec1)
				xActuCaja(_fondogar ,cambioch->fecha,cambioch->(FONDOGAR),0,xnota,opago->id,0,.F.,,,xInterno,fec1)
				xActuCaja(_retgan ,cambioch->fecha,cambioch->(RETE),0,xnota,opago->id,0,.F.,,,xInterno,fec1)
				xActuCaja(_retibr ,cambioch->fecha,cambioch->(RETIB),0,xnota,opago->id,0,.F.,,,xInterno,fec1)
			case codint==3
				//pagos de devoluciones de cheques
				if cheq_Ter->(cmpreturn(padr(alltrim(substr(opago->compr,4)),10),,2,.f.))
					do case
					case cheq_Ter->nrodeop==0 .or. cheq_Ter->nrodeop==3
						xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->detalle)+"/"+alltrim(opago->firma)
						xActuCaja(_vad,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno)
					case cheq_Ter->nrodeop==2
						xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->detalle)+"/"+alltrim(opago->firma)
						xActuCaja(_vadpend,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno)
					endcase
				endif
			case codint==4
				//orden de pago a abogado
				xabog:= ABOGADO->(cmpreturn(opago->abogado,{|| nombre },1,.f.))
				xNota:= "O.P."+alltrim(str(opago->Id))+"/GTO JUD. "+xabog
				xActuCaja(_gasjud[opago->abogado],fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xNota,0,0,.F.,,,xInterno)
			case codint==5
				//egreso de ch.terc.
				if opago->ingotros<>0
					xnota:= "EGR.CH.TER.  /OP."+alltrim(str(opago->id))
					xActuCaja(_VAD,fec1,0,opago->ingotros,xnota,opago->id,0,.F.,,fec1,xInterno)
				endif
				ctaban->(dbSetOrder(1))
				ctaban->(dbSeek(opago->id,.f.))
				while ctaban->(!Eof() .and. nroop==opago->id)
					if alltrim(ctaban->codmov)=="DCT"
						xnota:= "DEP.CH:"+ctaban->compid+"/OP."+alltrim(str(opago->id))
						xActuCaja(_movbco,fec1,0,ctaban->debe,xnota,opago->id,0,.F.,,fec1,xInterno)
					endif
					ctaban->(dbSkip())
					work()
				enddo

			case codint==6
				//cambio de cheque propio
				ctaban->(dbSetOrder(1))
				ctaban->(dbSeek(opago->id,.f.))
				while ctaban->(!Eof() .and. nroop==opago->id)
					if alltrim(ctaban->codmov)=="CAM"
						xnota:= "CAM.CH:"+ctaban->compid+"/OP."+str(opago->id)
						xActuCaja(_movbco,fec1,0,ctaban->debe,xnota,opago->id,0,.F.,,fec1,xInterno)
					endif
					ctaban->(dbSkip())
					work()
				enddo

			endcase
		endif
		xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
		xActuCaja(_RecGas,fec1,opago->recgas,0,xnota,opago->id,0,.F.,,,xInterno)
	endif
	dbSkip()
enddo

/////////////////////////
xtoti60:= 0
xtoti60valores:= 0
xtote60:= 0
xnota60:= ""
select movcaja
dbSetOrder(1)
dbSeek(dtos(fec1),.f.)
while !Eof() .and. Fecha<=fec1
   xInterno:= ActRecurso(47)
   if movcaja->tipogas == 60
    xnota60:= movcaja->descrip
    if ingegr=="I"
      xtoti60 += monto+valores
      xtoti60valores += valores
    else
      xtote60 += monto
    endif
   else
    if ingegr=="I"
      xnota:= "ING."+alltrim(str(movcaja->Id))+"/"+alltrim(movcaja->descrip)+"/"+alltrim(movcaja->nrocomp)
      xActuCaja(tipogas,fec1,monto+valores,0,xnota,0,0,.F.,,,xInterno)
      if valores<>0
         xActuCaja(_vad,fec1,0,valores,xnota,0,0,.F.,,,xInterno)
      endif
    else
      xnota:= "EGR."+alltrim(str(movcaja->Id))+"/"+alltrim(movcaja->descrip)+"/"+alltrim(movcaja->nrocomp)
      xActuCaja(tipogas,fec1,0,monto,xnota,0,0,.F.,,,xInterno)
    endif
   endif
   dbSkip()
   work()
Enddo
if xtoti60<>0
   xnota:= xnota60 //"A CTA FUTURA RENDICION LEGALES"
   xActuCaja(60,fec1,xtoti60,0,xnota,0,0,.F.,,,xInterno)
   if xtoti60valores<>0
      xActuCaja(_vad,fec1,0,xtoti60valores,xnota,0,0,.F.,,,xInterno)
   endif
endif
if xtote60<>0
   xnota:= xnota60 //"A CTA FUTURA RENDICION LEGALES"
   xActuCaja(60,fec1,0,xtote60,xnota,0,0,.F.,,,xInterno)
endif

select difmon
dbSetOrder(1)
dbSeek(dtos(fec1),.f.)
while !Eof() .and. Fecha<=fec1
   xInterno:= ActRecurso(47)
   xnota:= "DIF.M.EXTR."+alltrim(str(difmon->Id))+"/"+alltrim(difmon->nrocomp)
   xActuCaja(_difm,fec1,monto,0,xnota,0,0,.F.,,,xInterno)
   dbSkip()
   work()
Enddo

select amigo
dbSetOrder(1)
dbSeek(dtos(fec1),.f.)
while !Eof() .and. Fecha<=fec1
   if codint==1
      xInterno:= ActRecurso(47)
      xnota:= "PREMIO AMIGO:"+alltrim(str(amigo->amigo))+"/"+alltrim(str(amigo->solic))
      xActuCaja(_compag,fec1,0,importe,xnota,0,0,.F.,,,xInterno)
   endif
   dbSkip()
   work()
Enddo

//pago de debitos.
xtotEfe:= 0
xtotBco:= 0
select cupones
dbSetOrder(7)
dbSeek(dtos(fec1),.f.)
While cupones->(!Eof() .and. FechaConf==Fec1)
   xsubtot:= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
   xnota:= "DEB.FC."+str(NROCUPON)+"/"+str(TITULAR)+"/"+AllTrim(cupones->CuentaDeb)
   xInterno:= ActRecurso(47)
   if AllTrim(cupones->CuentaDeb)=="EFE"
      xActuCaja(_impu_bc,fec1,0,xSubTot,xnota,0,0,.F.,,,xInterno)
   else
      xActuCaja(_impu_bc,fec1,0,xSubTot,xnota,0,0,.F.,,,xInterno)
   endif
   cupones->(dbSkip())
EndDo


////////////
select detadeb
dbSetOrder(3) //dtos(fechaconf)
dbSeek(dtos(fec1),.f.)
While detadeb->(!Eof() .and. FechaConf==Fec1)
    xsubtot:= detadeb->total
    if detadeb->total>0
	xnota:= "CEI."+str(NROCRED)+"/"+AllTrim(CuentaDeb)
	xInterno:= ActRecurso(47)
	if AllTrim(detadeb->CuentaDeb)=="EFE"
    	    xActuCaja(_impu_bc,fec1,0,xSubTot,xnota,0,0,.F.,,,xInterno)
	else
    	    xActuCaja(_impu_bc,fec1,0,xSubTot,xnota,0,0,.F.,,,xInterno)
	endif
    endif
    detadeb->(dbSkip())
EndDo

///////////


//transferencias
xing:= xegr:= 0
select transf
dbSetOrder(1)
dbSeek(dtos(fec1),.T.)
while !Eof() .and. Fecha<=fec1
   xing+= ipesos+idolar+ibonos+ilecop
   xegr+= epesos+edolar+ebonos+elecop
   dbSkip()
   work()
Enddo
xdifcot:= round(xing-xegr,2)
xInterno:= ActRecurso(47)
xActuCaja(_difcotiza,fec1,xdifcot,0,"DIFERENCIA CAMBIO X TRANSF",0,0,.F.,,,xInterno)
totip:= totib:= totibn:= totid:= totie:= 0
totep:= toteb:= totebn:= toted:= totee:= 0
select cam_mon
dbSeek(dtos(fec1),.t.)
while !Eof() .and. fecha==fec1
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
      case MONEDA==5     //5-euros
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
   dbskip()
enddo

/*
esto es venta
            toted+= IMPOR1 1000
            totip+= IMPOR2 1410000

esto es compra
            totid+= IMPOR1
            totep+= IMPOR2
*/
if toted<>0 .and. totip<>0
   //hubo venta de dolares por pesos
   //asiento
   xInterno:= ActRecurso(47)
   _cot_aux:= alltrim(str(totip/toted))
   xActuCaja(_difcotiza,fec1,totip,0,"VTA DOL "+alltrim(str(toted))+" x $"+alltrim(str(totip))+" ("+_cot_aux+")",0,0,.F.,,,xInterno,ctod(""),val(_cot_aux),"D")
endif
if totid<>0 .and. totep<>0
   //hubo venta de dolares por pesos
   //asiento
   xInterno:= ActRecurso(47)
   _cot_aux:= alltrim(str(totep/totid))
   xActuCaja(_difcotiza,fec1,0,totep,"CPA $"+alltrim(str(totep))+" x DOL "+alltrim(str(totid))+" ("+_cot_aux+")",0,0,.F.,,,xInterno,ctod(""),val(_cot_aux),"D")
endif
/*
xdifcot:= round((totip+totib+totibn+totid+totie)-(totep+toteb+totebn+toted+totee),2)
xInterno:= ActRecurso(47)
xActuCaja(_difcotiza,fec1,xdifcot,0,"DIFERENCIA CAMBIO X CAMBIOS DE MONEDA",0,0,.F.,,,xInterno)
*/
xactas:= 0
if cobdolar->(cmpreturn(dtos(fec1),,2,.f.))
   xactas:= 0
   xp:= 0
   xb:= 0
   xl:= 0
   xd:= 0
   cobdolar->(dbSetOrder(2))
   while cobdolar->(!Eof() .and. fecha==fec1)
      xactas+= cobdolar->total
      xp+= cobdolar->pesos
      xb+= cobdolar->bonos
      xl+= cobdolar->lecop
      xd+= cobdolar->dolar
      cobdolar->(dbSkip())
   enddo
   xInterno:= ActRecurso(47)
   xActuCaja(_difcotiza  ,fec1,(xp+xd+xb+xl)-xactas,0,"DIFERENCIA COTIZACION ACTAS",0,0,.F.,,,xInterno)
   xActuCaja(_actas,fec1,xactas,0,"DIFERENCIA CAMBIO X ACTAS",0,0,.F.,,,xInterno)
endif
xtotgca:= 0
xdifcot:= 0
xnew_difcot:= 0
//diferencias de cotizacion
if rec_Fac->(cmpreturn(dtos(fec1),,1,.f.))
   while rec_fac->(!Eof() .and. fecha==fec1)
      if rec_fac->cotiza<>0
         xnew_difcot:=(rec_fac->total*_coti_ant)-rec_fac->pesos //monto en pesos a cotizacion dia de ayer
         //o bien... registrar en diferencia de cotizacion cada recibo
         //recibo xxx USD 1000 (1420/1410) $1410000
         xInterno:= ActRecurso(47)         
         _por:= ""
         if rec_fac->pesos<>0
            _por:= "$"+alltrim(str(rec_fac->pesos))
         endif
         if rec_fac->dolar<>0
            if rec_fac->pesos<>0
               _por+= "+"
            endif
            _por+= "USD"+alltrim(str(rec_fac->dolar))
         endif
         _nota:= rec_fac->(alltrim(recibo)+" USD"+alltrim(str(total))+"/"+_por)
         if rec_fac->cotiza<>_coti_ant
            _nota+= "("+alltrim(str(rec_fac->cotiza,10,2))+"/"+alltrim(str(_coti_ant,10,2))+")"
         else
            _nota+= "("+alltrim(str(rec_fac->cotiza,10,2))+")"
         endif
         xActuCaja(_difcotiza,fec1,0,xnew_difcot,_nota,0,0,.F.,,,xInterno,ctod(""),_coti_ant,"D")
      else
         if rec_fac->totp<>0 .or. rec_fac->totd<>0 .or. rec_fac->totb<>0
            xdifcot+= rec_fac->((bonos+lecop+pesos+dolar)-(totp+totd+totb))
         endif
      endif
      xtotgca+= rec_fac->gca
      rec_fac->(dbSkip())
   enddo
endif

if xtotgca<>0
   xInterno:= ActRecurso(47)
   xActuCaja(_anticred,fec1,xtotgca,0,"ANTICIPO DE CREDITOS",0,0,.F.,,,xInterno)
endif


xInterno:= ActRecurso(47)
xActuCaja(_difcotiza,fec1,xdifcot,0,"DIFERENCIA CAMBIO X RECIBOS",0,0,.F.,,,xInterno)

if rec_DOL->(cmpreturn(dtos(fec1),,1,.f.))
   xp:= 0
   xd:= 0
   xb:= 0
   xbn:= 0
   xtot:= 0
   while rec_dol->(!Eof() .and. fecha==fec1)
      xp+= rec_dol->pesos
      xd+= rec_dol->dolar
      xb+= rec_dol->bonos
      xbn+= rec_dol->lecop
      xtot+= rec_dol->total
      rec_dol->(dbSkip())
   enddo
   xInterno:= ActRecurso(47)
   xActuCaja(_difcotiza  ,fec1,(xp+xd+xb+xbn)-xtot,0,"DIFERENCIA COTIZACION RECIBOS DOLARES",0,0,.F.,,,xInterno)
   xActuCaja(_cuentadolar,fec1,xtot               ,0,"COBRANZA DOLARES",0,0,.F.,,,xInterno)
endif

//honorarios a cuenta
xdifcot20:= 0
xdifcot23:= 0
xdifcot30:= 0
ximptotp20:= 0
ximptotb20:= 0
ximptotl20:= 0
ximptotd20:= 0
ximptotp30:= 0
ximptotb30:= 0
ximptotl30:= 0
ximptotd30:= 0
ximptotp23:= 0
ximptotb23:= 0
ximptotl23:= 0
ximptotd23:= 0
xhono2:= 0
honocred->(dbSetOrder(2))
if honocred->(DBSeek(Dtos(fec1),.f.))
   while honocred->(!EOF() .and. fecpago==fec1)
      xhono2+= honocred->hono2
      do case
      case honocred->abogado==20
         ximptotp20+= honocred->pesos
         ximptotb20+= honocred->bonos
         ximptotl20+= honocred->lecop
         ximptotd20+= honocred->dolar
         xdifcot20+= honocred->(monto-(pesos+bonos+lecop+dolar))
      case honocred->abogado==23
         ximptotp23+= honocred->pesos
         ximptotb23+= honocred->bonos
         ximptotl23+= honocred->lecop
         ximptotd23+= honocred->dolar
         xdifcot23+= honocred->(monto-(pesos+bonos+lecop+dolar))
      otherwise
         ximptotp30+= honocred->pesos
         ximptotb30+= honocred->bonos
         ximptotl30+= honocred->lecop
         ximptotd30+= honocred->dolar
         xdifcot30+= honocred->(monto-(pesos+bonos+lecop+dolar))
      endcase
      honocred->(dbSkip())
   enddo
   if ximptotp20+ximptotb20+ximptotl20+ximptotd20<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_hono20,fec1,ximptotp20,0  ,"HONORARIOS A PAGAR PESOS",0,0,.F.,,,xInterno)
      xActuCaja(_hono20,fec1,ximptotb20,0  ,"HONORARIOS A PAGAR BONOS",0,0,.F.,,,xInterno)
      xActuCaja(_hono20,fec1,ximptotl20,0  ,"HONORARIOS A PAGAR LECOP",0,0,.F.,,,xInterno)
      xActuCaja(_hono20,fec1,ximptotd20,0  ,"HONORARIOS A PAGAR DOLAR",0,0,.F.,,,xInterno)
      xActuCaja(_difcotiza,fec1,xdifcot20,0,"DIFERENCIA CAMBIO HONO.ELCAR",0,0,.F.,,,xInterno)
   endif
   if ximptotp23+ximptotb23+ximptotl23+ximptotd23<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_hono23,fec1,ximptotp23,0  ,"HONORARIOS A PAGAR PESOS",0,0,.F.,,,xInterno)
      xActuCaja(_hono23,fec1,ximptotb23,0  ,"HONORARIOS A PAGAR BONOS",0,0,.F.,,,xInterno)
      xActuCaja(_hono23,fec1,ximptotl23,0  ,"HONORARIOS A PAGAR LECOP",0,0,.F.,,,xInterno)
      xActuCaja(_hono23,fec1,ximptotd23,0  ,"HONORARIOS A PAGAR DOLAR",0,0,.F.,,,xInterno)
      xActuCaja(_difcotiza,fec1,xdifcot23,0,"DIFERENCIA CAMBIO HONO.EDGARDO",0,0,.F.,,,xInterno)
   endif
   if ximptotp30+ximptotb30+ximptotl30+ximptotd30<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_hono30,fec1,ximptotp30,0  ,"HONORARIOS A PAGAR PESOS",0,0,.F.,,,xInterno)
      xActuCaja(_hono30,fec1,ximptotb30,0  ,"HONORARIOS A PAGAR BONOS",0,0,.F.,,,xInterno)
      xActuCaja(_hono30,fec1,ximptotl30,0  ,"HONORARIOS A PAGAR LECOP",0,0,.F.,,,xInterno)
      xActuCaja(_hono30,fec1,ximptotd30,0  ,"HONORARIOS A PAGAR DOLAR",0,0,.F.,,,xInterno)
      xActuCaja(_difcotiza,fec1,xdifcot30,0,"DIFERENCIA CAMBIO HONO.ABO30",0,0,.F.,,,xInterno)
   endif
   if xhono2<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_comiabo,fec1,0,xhono2  ,"COMISION ABOGADO",0,0,.F.,,,xInterno)
   endif
endif

//plazos fijos
ximptot:= 0
xintgan:= 0
xtotret:= 0
bimptot:= 0
bintgan:= 0
btotret:= 0
bdimptot:= 0
bdintgan:= 0
bdtotret:= 0
cimptot:= 0
cintgan:= 0
dimptot:= 0
dintgan:= 0
dtotret:= 0
plazofij->(dbSetOrder(2))
if plazofij->(DBSeek(Dtos(fec1),.f.))
   while plazofij->(!EOF() .and. fecha==fec1)
	if plazofij->interno==0
	  if plazofij->bco=="200"
      	if plazofij->moneda=="D"
        	bdimptot+= plazofij->importe
	    	bdintgan+= plazofij->intgan
   			bdtotret+= plazofij->retgan
		else
        	bimptot+= plazofij->importe
	    	bintgan+= plazofij->intgan
   			btotret+= plazofij->retgan
		endif
	  else
	      if plazofij->moneda=="D"
    	     dimptot+= plazofij->importe
	         dintgan+= plazofij->intgan
			 dtotret+= plazofij->retgan
	      else
    	     if plazofij->retgan==0
        	    cimptot+= plazofij->importe
	            cintgan+= plazofij->intgan
			 else
        	    ximptot+= plazofij->importe
	            xintgan+= plazofij->intgan
   		    	xtotret+= plazofij->retgan
			 endif
	      endif
	  endif
	endif
	plazofij->(dbSkip())
   enddo
   if ximptot<>0
	   xInterno:= ActRecurso(47)
	   xActuCaja(_pf,fec1,0,ximptot+xintgan-xtotret  ,"DEPOSITO EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_rgpf,fec1,0,xtotret  ,"RET.GAN. POR PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_igpf,fec1,xintgan,0        ,"INTERESES GANADOS EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif

   if bimptot<>0
	   xInterno:= ActRecurso(47)
	   xActuCaja(_bpf,fec1,0,bimptot+bintgan-btotret  ,"DEPOSITO EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_brgpf,fec1,0,btotret  ,"RET.GAN. POR PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_bigpf,fec1,bintgan,0        ,"INTERESES GANADOS EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif

   if bdimptot<>0
	   xInterno:= ActRecurso(47)
	   xActuCaja(_bpfd,fec1,0,bdimptot+bdintgan-bdtotret  ,"DEPOSITO EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_brgpfd,fec1,0,bdtotret  ,"RET.GAN. POR PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_bigpfd,fec1,bdintgan,0        ,"INTERESES GANADOS EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif

   if cimptot<>0
	   xInterno:= ActRecurso(47)
	   xActuCaja(_pfc,fec1,0,cimptot+cintgan  ,"DEPOSITO EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_igpfc,fec1,cintgan,0        ,"INTERESES GANADOS EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif

   if dimptot<>0
	   xInterno:= ActRecurso(47)
	   xActuCaja(_pfd,fec1,0,dimptot+dintgan-dtotret  ,"DEPOSITO EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_rgpf,fec1,0,dtotret  ,"RET.GAN. POR PLAZOS FIJOS",0,0,.F.,,,xInterno)
	   xActuCaja(_igpfd,fec1,dintgan,0        ,"INTERESES GANADOS EN PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif
   
endif
xbimptot:= 0
xbdimptot:= 0
ximptot:= 0
xtotret:= 0
dimptot:= 0
dtotret:= 0
cimptot:= 0
plazofij->(dbSetOrder(3))
if plazofij->(DBSeek(Dtos(fec1),.f.))
   while plazofij->(!EOF() .and. feccob==fec1)
	if plazofij->interno==0
	  if plazofij->bco=="200"
      	if plazofij->moneda=="D"
			xbdimptot+= plazofij->(importe+intgan-retgan)
		else
			xbimptot+= plazofij->(importe+intgan-retgan)
		endif
	  else
      	if plazofij->moneda=="D"
         dimptot+= plazofij->(importe+intgan-retgan)
      	else
         if plazofij->retgan==0
            cimptot+= plazofij->(importe+intgan-retgan)
	 	 else
            ximptot+= plazofij->(importe+intgan-retgan)
	 	 endif
      	endif
	  endif
	endif
    plazofij->(dbSkip())
   enddo

   if xbimptot<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_bpf,fec1,xbimptot,0    ,"COBRANZA DE PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif
   if xbdimptot<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_bpfd,fec1,xbdimptot,0    ,"COBRANZA DE PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif
   if ximptot<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_pf,fec1,ximptot,0    ,"COBRANZA DE PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif
   if dimptot<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_pfd,fec1,dimptot,0    ,"COBRANZA DE PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif     
   if cimptot<>0
      xInterno:= ActRecurso(47)
      xActuCaja(_pfc,fec1,cimptot,0    ,"COBRANZA DE PLAZOS FIJOS",0,0,.F.,,,xInterno)
   endif
endif

///faltantes o sobrantes de caja
tfs:= 0
tfsd:= 0
tfsb:= 0
tfsbn:= 0
select mcdeta
dbSetOrder(1)
select arqueos
dbSetOrder(2)
dbSeek(dtos(fec1),.t.)
While !Eof() .and. fecha<=fec1
   select mcdeta
   dbSeek(arqueos->id,.f.)
   while !Eof() .and. id==arqueos->id
      if codint==50 .or. codint==51
         tfs+= debe-haber
      endif
      if codint==52 .or. codint==53
         tfsd+= debe-haber
      endif
      if codint==54 .or. codint==55
         tfsb+= debe-haber
      endif
      if codint==56 .or. codint==57
         tfsbn+= debe-haber
      endif
      dbSkip()
   enddo
   select arqueos
   dbSkip()
enddo
dbsetorder(1)

if _coti_hoy<>_coti_ant
   //ajustar el saldo de la cuenta 2 Deudores Por Prestmos en Dolares pesificados
   xInterno:= ActRecurso(47)
   //2 es deudores Financieros en Dolares
   AjuDolar(2,_coti_hoy,_coti_ant,fec1,xInterno,__traspaso)
endif

xInterno:= ActRecurso(47)
if tfs>0
   xActuCaja(_Sob,fec1,tfs,0,"SOBRANTE DE CAJA",0,0,.F.,,,xInterno)
else
   xActuCaja(_Fal,fec1,0,abs(tfs),"FALTANTE DE CAJA",0,0,.F.,,,xInterno)
endif
if tfsd>0
   xActuCaja(_Sob,fec1,tfsd,0,"SOBRANTE DE CAJA U$S",0,0,.F.,,,xInterno)
else
   xActuCaja(_Fal,fec1,0,abs(tfsd),"FALTANTE DE CAJA U$S",0,0,.F.,,,xInterno)
endif
if tfsb>0
   xActuCaja(_Sob,fec1,tfsb,0,"SOBRANTE DE CAJA BONOS",0,0,.F.,,,xInterno)
else
   xActuCaja(_Fal,fec1,0,abs(tfsb),"FALTANTE DE CAJA BONOS",0,0,.F.,,,xInterno)
endif
if tfsbn>0
   xActuCaja(_Sob,fec1,tfsbn,0,"SOBRANTE DE CAJA BONOS NAC.",0,0,.F.,,,xInterno)
else
   xActuCaja(_Fal,fec1,0,abs(tfsbn),"FALTANTE DE CAJA BONOS NAC.",0,0,.F.,,,xInterno)
endif


if ff==nil
   cls
   Close Data
   lstcaja2(fec1)
   cls
endif

return

function AjuDolar(_cuenta,_coti_hoy,_coti_ant,_fec,_interno,__traspaso)
local aParam:= {}
aAdd(aParam,{"PARAMETROS", _cuenta, _difcotiza ,_coti_hoy,_coti_ant, _fec, _interno,__traspaso})
qpr("AjuDolar",aParam)
return



FUNCTION xActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno,fecorig,_coti,_moneda)
local ca:= select()
local aParam:= {}
if !(codi==0 .or. de+ha==0)
   ifnil(@fecorig,ctod(""))
   ifnil(@mNro_Op,0)
   ifnil(@mNro_Rec,0)
   if _coti<>nil
      aAdd(aParam,{"PARAMETROS",codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno,__traspaso,fecorig,_coti,_moneda})
   else
      aAdd(aParam,{"PARAMETROS",codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno,__traspaso,fecorig})
   endif
   qpr("tActuCaja",aParam)
   select (ca)
endif
return xInterno

Function DetaCh(xop,fec1)
   local ca:= select()
   local xtot:= 0
   local ximpo:= 0
   local aRec:= {}
   local aCheques:= {}
   local auxcheqdepo:= "^"
   chtpac->(dbSetOrder(1))
   select cheq_ter
   dbSetOrder("OPOP")
   if dbSeek(str(xop,5),.f.)
      While !Eof() .and. nro_op==xop
         if chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
            ximpo:= chtpac->importe
            aAdd(aRec,chtpac->(recno()))
	 else
            ximpo:= cheq_Ter->importe_ch
	 endif
         cheq_ter->(aAdd(aCheques,{recno(),ximpo,1}))
         dbSkip()
      enddo
   endif
   xtot:= 0
   dbSetOrder("CHEQ_TE3")
   if dbSeek(xop,.f.)
      While !Eof() .and. dev_nroop==xop
         if chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
            ximpo:= chtpac->importe
            aAdd(aRec,chtpac->(recno()))
	 else
            ximpo:= cheq_Ter->importe_ch
	 endif
         cheq_ter->(aAdd(aCheques,{recno(),ximpo,2}))
         xtot+= ximpo
         dbSkip()
      enddo
   endif
   if chtpac->(dbSeek(str(xop,10),.f.))
      While chtpac->(!Eof() .and. nroop==xop)
         if aScan(aRec,chtpac->(recno()))==0 
            chtpac->(aAdd(aCheques,{recno(),chtpac->importe,3}))
         endif
         chtpac->(dbSkip())
      enddo
   endif
   select (ca)
return aCheques

*********************
Function ActRecurso(x,lpt,tprn)
Local rta
//rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= ObtPuertoForm(x),tprn:= ObtTparaF(x),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= pLaser,tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta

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

**********
PROCEDURE lstcaja2(fech)
local aParam:= {}
SAVE SCREEN TO caja90
/*
SELE car_caja
SET ORDER TO 2
DBSEEK(DTOS(fech),.F.)
*/
STORE 1 TO hoja

aAdd(aParam,{"FECHA",fech})
qpr("LSTCAJA",aParam)
Error("Planilla enviada al servidor","Espere un momento")
/*
STARTPRN(.f.,1)
aAcu:= {}
tdebe:= thaber:= 0
While !Eof() .and. fecha<=fech
    if hoja==1 .or. prow()>55
       if hoja>1
          eject
       endif
       TitGen(,"PLANILLA DE TESORERIA ")
       ? "Fecha de Caja :"+DTOC(fech)+SPACE(23)+" Hoja:"+STR(hoja++,2)
       ? Replicate("ï¿½",80)
       SetComp(.t.)
       ? "Cod.  D e s c r i p c i o n               INGRESOS       EGRESOS       NOTA EXPLICATIVA   "
       SetComp(.f.)
       ? REplicate("ï¿½",80)
    endif
    Select tab_caja
    Set Order To 1
    IF dbSeek(STR(car_Caja->codigo,3),.f.)
       Acu:= Acu_Dia
    else
       Acu:= .f.
    endif
    xconce:=Concepto
    Select car_Caja
    
    if Acu
       xDebe:= Debe
       xHaber:= Haber
       codAnt:= Codigo
       xacupos:= aScan(aAcu,{|x| x[1]==codant})
       if xacupos==0
          aAdd(aAcu,{codant,xconce,xdebe,xhaber})
       else
          aAcu[xacupos,3]+= xdebe
          aAcu[xacupos,4]+= xhaber
       endif
       Skip       
    Else
    
       xDebe:= Debe
       xHaber:= Haber
       codAnt:= Codigo
       mNota:= Nota
       Skip
    EndIf
    
    if !acu
       If !(xdebe==0.00.AND.xhaber==0.00)
           SetComp(.t.)
           ? STR(codAnt,3)+'-'+xConce+"   "+Str_(xdebe,12,2)+"   "+Str_(xHaber,12,2)+"       ",mNota
           SetComp(.f.)
       endif
    endif
    tDebe+=xDebe
    tHaber+=xHaber
EndDo
For xacupos:= 1 to len(aAcu)
    codant:= aAcu[xacupos,1]
    xconce:= aAcu[xacupos,2]
    xdebe:= aAcu[xacupos,3]
    xhaber:= aAcu[xacupos,4]
    mNota:= "MOVIMENTOS DEL DIA"    
    SetComp(.t.)
    ? STR(codAnt,3)+'-'+xConce+"   "+Str_(xdebe,12,2)+"   "+Str_(xHaber,12,2)+"       ",mNota
    SetComp(.f.)
EndFor
SELE tot_caja
SET ORDER TO 1
dbSEEK(DTOS(fech),.t.)
SKIP-1
salant=ROUND((saldoaldia),2)
saldia=ROUND((salant+tdebe-thaber),2)
suming=ROUND((salant+tdebe),2)
sumegr=ROUND((saldia+thaber),2)
? REplicate("ï¿½",80)
? "Total ingresos del Dia :"+Str_(tdebe,12,2)+"ï¿½ Total Egresos del Dia :"+Str_(tHaber,12,2)
? "Saldo Anterior ........:"+Str_(salant,12,2)+"ï¿½ Saldo del Dia ........:"+Str_(saldia,12,2)
? "Sumas Iguales .........:"+Str_(suming,12,2)+"ï¿½ Sumas Iguales ........:"+Str_(sumegr,12,2)
EJECT
endprn(1,.f.)
Select car_caja
*/

RESTORE SCREEN FROM caja90
RETURN

********************

Function Str_(V,N,D)
IfNil(@D,0)
Return If(Empty(V),Space(N),Str(V,N,D))

*********************
Function titgen(Eject,Subtit)
ifnil(@Eject,.t.)
if Eject
   @0,0 Say ''
EndIf
??Space(10)+nExpande(nNegrita(empresa))
?Space(26)+nExpande(nNegrita(empresa2))
?Replicate('ï¿½',80)
If Subtit<>Nil
  ?Nnegrita(Padc(Subtit,80))
  ?Replicate('ï¿½',80)
Endif
Return
