#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Function IvaAlq2()

dMes:=Month(myDate())-1
dAno:=Year(myDate())

if dMes==0
   dMes:= 12
   dAno--
endif

if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf

dMes2:= dMes
dAno2:= dAno
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese período:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   @ 9,11 Say '  Hasta período:' Get dmes2 Picture '99' Range 1,12
   @ 9,31 Say '/' Get dano2 Picture '9999' Valid dano2>1990
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Return
   EndIf

   nuse("ALQ/RECIBOS",{"ALQ/RECIBOS1","ALQ/RECIBOS2","ALQ/RECIBOS3"},.T.,.T.)
   nuse("ALQ/CONTRATO",{"ALQ/CONTRAT1","ALQ/CONTRAT2","ALQ/CONTRAT3","ALQ/CONTRAT4","ALQ/CONTRAT5"},.T.,.T.)
   StartPrn(,1)
   ? ' FECHA    RECIBO DESDE      RECIBO HASTA     ALQUILERES EXPEN.IMPES. INTER.GASTOS          IVA        TOTAL'
   
   while str(dAno,4)+str(dMes,2)<=str(dAno2,4)+str(dMes2,2)
      
   xfec1:= ctod("01/"+strzero(dmes,2)+"/"+strzero(dano,4))
   xfec2:= lstday(xfec1)

   
   hh:= 1
   
   talq:= 0
   tiva:= 0
   tnetogr:= 0
   tcol1:= 0
   tcol2:= 0
   tcol3:= 0
   

   recibos->(dbSetOrder(3))
   recibos->(dbSeek(dtos(xfec1),.t.))
   while recibos->(!eof() .and. fecha<=xfec2)
      xfecha:= recibos->fecha
      xrec1:= val(substr(recibos->recibo,7))
      xrec2:= xrec1
      xalq:= 0
      xdescgr:= 0
      xdescex:= 0
      xiva:= 0
      xnetogr:= 0
      xcol1:= 0
      xcol2:= 0
      xcol3:= 0
      while recibos->(!eof() .and. fecha==xfecha)
         nrec:= val(substr(recibos->recibo,7))
	 if nrec<xrec1
	    xrec1:= nrec
	 endif
	 if nrec>xrec2
	    xrec2:= nrec
	 endif
	 xmm:= 0
         contrato->(dbSeek(recibos->contrato,.F.))
         if recibos->anulado
            ? recibos->fecha,;
              recibos->recibo,;
   	      " **** ANULADO **** "
	 else
	    xalqgr:= 0
	    IF "LOCAL"$contrato->depto_id .and. round(recibos->alquiler/1.21,2)>1500 
	       //en los locales el alquiler superior a 1500 pesos
	       //es gravado
	       xalq+= recibos->(impuestos+expensas+agua+luz+acuenta)
	       xmm+= recibos->(impuestos+expensas+agua+luz+acuenta)
	       xalqgr:= round(recibos->alquiler/1.21,2)
	       xcol1+= round(recibos->alquiler/1.21,2)
	    else
	       xalq+= recibos->(alquiler+impuestos+expensas+agua+luz+acuenta)
	       xmm+= recibos->(alquiler+impuestos+expensas+agua+luz+acuenta)
	       xcol1+= round(recibos->alquiler,2)
	    endif

	    xdescex:= round(max(recibos->descuento - recibos->(punitorios+gastos),0),2)
            xdescgr:= round(recibos->descuento-xdescex,2)
	    
	 
	    xalq-= xdescex
	    xmm-= xdescex
	    xcol2+= recibos->(impuestos+expensas+agua+luz+acuenta-xdescex)
	 
	    xneto:= round((recibos->(punitorios+gastos-xdescgr)/1.21)+xalqgr,2)
	    xcol3+= round((recibos->(punitorios+gastos-xdescgr)/1.21),2)
	    xnetogr+= xneto
	    xmm+= xneto
	    xiva+= round(xneto*.21,2)
	    xmm+= round(xneto*.21,2)
	    
	    xiva+= round(recibos->(alquiler+impuestos+expensas+agua+luz+acuenta+punitorios+gastos-descuento)-xmm,2)

	 endif
	 recibos->(dbskip())      
      enddo
      
      ? xfecha,"B-0006-"+strzero(xrec1,8)+" - B-0006-"+strzero(xrec2,8)
      ?? "",str(xcol1,12,2) 
      ?? "",str(xcol2,12,2) 
      ?? "",str(xcol3,12,2) 
      ?? "",str(xiva,12,2)
      ?? "",str(xalq+xnetogr+xiva,12,2)
      talq+= xalq
      tnetogr+= xnetogr
      tiva+= xiva
      tcol1+= xcol1
      tcol2+= xcol2
      tcol3+= xcol3
   enddo
   ? "Total General:                            " 
   ?? "",str(tcol1,12,2) 
   ?? "",str(tcol2,12,2) 
   ?? "",str(tcol3,12,2) 
   ?? "",str(tiva,12,2)
   ?? "",str(talq+tnetogr+tiva,12,2)
   dMes++
   if dMes>12
      dMes:= 1
      dAno++
   endif
   Enddo
   EndPrn(,,,,,'./ivaalq.txt') //"LPT2")
   recibos->(ndbclosearea())
   contrato->(ndbclosearea())
EndDo
Restore Screen From Scr
Return

Function IvaAlq()

dMes:=Month(myDate())-1
dAno:=Year(myDate())

if dMes==0
   dMes:= 12
   dAno--
endif

if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf

While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese período:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Return
   EndIf
   
   xfec1:= ctod("01/"+strzero(dmes,2)+"/"+strzero(dano,4))
   xfec2:= lstday(xfec1)

   StartPrn(,1)
   
   hh:= 1
   
   talq:= 0
   tiva:= 0
   tnetogr:= 0
   tcol1:= 0
   tcol2:= 0
   tcol3:= 0
   

   nuse("ALQ/RECIBOS",{"ALQ/RECIBOS1","ALQ/RECIBOS2","ALQ/RECIBOS3"},.T.,.T.)
   nuse("ALQ/CONTRATO",{"ALQ/CONTRAT1","ALQ/CONTRAT2","ALQ/CONTRAT3","ALQ/CONTRAT4","ALQ/CONTRAT5"},.T.,.T.)
    select recibos
    set filter to left(oficial,5)<>"B0010"
    dbgotop()
   recibos->(dbSetOrder(3))
   recibos->(dbSeek(dtos(xfec1),.t.))
   while recibos->(!eof() .and. fecha<=xfec2)
      xfecha:= recibos->fecha
/*
      xrec1:= val(substr(recibos->recibo,7))
      xrec2:= xrec1
*/
      xrec1:= 0
      xrec2:= 0
      xalq:= 0
      xdescgr:= 0
      xdescex:= 0
      xiva:= 0
      xnetogr:= 0
      xcol1:= 0
      xcol2:= 0
      xcol3:= 0
      while recibos->(!eof() .and. fecha==xfecha)
	 nrec:= 0
	 xrecibo:= left(recibos->recibo,1)+"-"+substr(recibos->recibo,2)
	 if recibos->fecha>=ctod("29/04/2015")
	    if !empty(recibos->oficial)
        	nrec:= val(substr(recibos->oficial,7))
		xrecibo:= left(recibos->oficial,1)+"-"+substr(recibos->oficial,2)
	    endif
	 else
            nrec:= val(substr(recibos->recibo,7))
	 endif
	 if nrec>0
	    if xrec1==0
		xrec1:= nrec
		xrec2:= nrec
	    endif
	    if nrec<xrec1
		xrec1:= nrec
	    endif
	    if nrec>xrec2
		xrec2:= nrec
	    endif
	    xmm:= 0
            contrato->(dbSeek(recibos->contrato,.F.))
            if recibos->anulado
        	? recibos->fecha,;
                xrecibo,;
   	        " **** ANULADO **** "
	    else
		if .t. //recibos->fecha>=ctod("29/04/2015")
		    xalqgr:= 0
        	    IF "LOCAL"$contrato->depto_id .and. round(recibos->alquiler,2)>1500
	    		//en los locales el alquiler superior a 1500 pesos
	    		//es gravado
	    		xalqgr:= round(recibos->alquiler/1.21,2)
	    		xiva+= round(xalqgr*.21,2)
	    		xnetogr+= xalqgr
	    		xcol1+= round(recibos->alquiler/1.21,2)
		    else
	    		xalq+= recibos->alquiler
	    		xcol1+= round(recibos->alquiler,2)
		    endif
		    if recibos->acuentaalq<>0
			xalq+= recibos->acuentaalq
	    		xcol1+= round(recibos->acuentaalq,2)
		    endif
		else
		    xalqgr:= 0
		    IF "LOCAL"$contrato->depto_id .and. round(recibos->alquiler,2)>1500 
	    		//en los locales el alquiler superior a 1500 pesos
	    		//es gravado
	    		xalq+= recibos->(impuestos+expensas+agua+luz+acuenta)
	    		xmm+= recibos->(impuestos+expensas+agua+luz+acuenta)
	    		xalqgr:= round(recibos->alquiler/1.21,2)
	    		xcol1+= round(recibos->alquiler/1.21,2)
		    else
	    		xalq+= recibos->(alquiler+impuestos+expensas+agua+luz+acuenta)
	    		xmm+= recibos->(alquiler+impuestos+expensas+agua+luz+acuenta)
	    		xcol1+= round(recibos->alquiler,2)
		    endif
		    xdescex:= round(max(recibos->descuento - recibos->(punitorios+gastos),0),2)
        	    xdescgr:= round(recibos->descuento-xdescex,2)
	 
		    xalq-= xdescex
		    xmm-= xdescex
		    xcol2+= recibos->(impuestos+expensas+agua+luz+acuenta-xdescex)
	 
		    xneto:= round((recibos->(punitorios+gastos-xdescgr)/1.21)+xalqgr,2)
		    xcol3+= round((recibos->(punitorios+gastos-xdescgr)/1.21),2)
		    xnetogr+= xneto
		    xmm+= xneto
		    xiva+= round(xneto*.21,2)
		    xmm+= round(xneto*.21,2)
	    
		    xiva+= round(recibos->(alquiler+impuestos+expensas+agua+luz+acuenta+punitorios+gastos-descuento)-xmm,2)
		endif
	    endif
         endif
	 recibos->(dbskip())      
      enddo
	
      if hh==1 .or. prow()>60
         if hh>1
            eject
         endif
         hh++
         ?nExpande('LIBRO IVA VENTAS (ALQUILERES PUNITORIOS,GASTOS Y DESCUENTOS)')
         ?nNegrita(Empresa)
         ?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
         ?'Correspondiente al mes '+Str(dmes,2)+' del año '+Str(dano,4)+Space(5)+'Hoja:'+Str(Hoja++,8)
         SetComp(.t.)
         ? '-----------------------------------------------------------------------------------------------------------'
         ? ' FECHA    RECIBO DESDE      RECIBO HASTA     ALQUILERES EXPEN.IMPES. INTER.GASTOS          IVA        TOTAL'
         ? '-----------------------------------------------------------------------------------------------------------'
         SetComp(.f.)
      endif
      if xrec1>0
        setcomp(.t.)
        ? xfecha,"B-0006-"+strzero(xrec1,8)+" - B-0006-"+strzero(xrec2,8)
        ?? "",str(xcol1,12,2) 
        ?? "",str(xcol2,12,2) 
        ?? "",str(xcol3,12,2) 
        ?? "",str(xiva,12,2)
        ?? "",str(xalq+xnetogr+xiva,12,2)
        setcomp(.f.)
        talq+= xalq
        tnetogr+= xnetogr
        tiva+= xiva
        tcol1+= xcol1
        tcol2+= xcol2
        tcol3+= xcol3
      endif
   enddo
   setComp(.t.)
   ? '-----------------------------------------------------------------------------------------------------------'
   ? "Total General:                            " 
   ?? "",str(tcol1,12,2) 
   ?? "",str(tcol2,12,2) 
   ?? "",str(tcol3,12,2) 
   ?? "",str(tiva,12,2)
   ?? "",str(talq+tnetogr+tiva,12,2)
   ? '-----------------------------------------------------------------------------------------------------------'
   setComp(.f.)
   eject
    select recibos
    set filter to
   EndPrn()
   recibos->(ndbclosearea())
   contrato->(ndbclosearea())
EndDo
Restore Screen From Scr
Return

Function Iva_Ventas2()
Local Pant:=SaveScreen()
local aTD3419:= {89,90,96,00,94,99}
Local xxop
Local aRecImpu:= {}
Local xi
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
if dMes==0
   dMes:= 12
   dAno--
endif
dMes2:= dMes
dAno2:= dAno
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese período:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   @ 9,11 Say '  Hasta período:' Get dmes2 Picture '99' Range 1,12
   @ 9,31 Say '/' Get dano2 Picture '9999' Valid dano2>1990
   xModo:= "P"
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
   StartPrn(,1)
   ? ' FECHA    RECIBO DESDE      RECIBO HASTA        INTERESES  PUNITORIOS     GASTOS DESCUENTOS        IVA      TOTAL    CAPITAL'
   while strzero(dAno,4)+strzero(dMes,2)<=strzero(dAno2,4)+strzero(dMes2,2)
   xxop:= 1 
   arecImpu:= {}
   xFec1:= CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))
   if xFec1 < FecIniAct
      xFec1:= FecIniAct
   endif
   if xModo$"PA"
      Select ImpuPago
      ordSetFocus(2) // Por fecha de movimiento
      DbSeek(DtoS(xFec1),.t.)
      Tot_Puni:=Tot_Gasto:=0
      aReci:= Array(31,14)
      For i:= 1 to 31
         aReci[i,1]:= 0
         aReci[i,2]:= 0
         aReci[i,3]:= 0
         aReci[i,4]:= 0
         aReci[i,5]:= 0
         aReci[i,6]:= 0
         aReci[i,7]:= 0
         aReci[i,8]:= 0
         aReci[i,9]:= 0
         aReci[i,10]:= 0
         aReci[i,11]:= 0
         aReci[i,12]:= 0
         aReci[i,13]:= 0
         aReci[i,14]:= 0
      Endfor
      While !Eof() .and. Fecha<=lstDay(atod({01,dmes,dano}))
         if left(Recibo,1)=='X'
            xrecibo:= subStr(Recibo,2)
         else
            xrecibo:= Recibo
         endif
         if subStr(xrecibo,2,1)$"42"
            if subStr(xrecibo,2,1)$"2"
               xi:= 2
            else
               xi:= 1
            endif
            if Left(xRecibo,1)=="B" .and. (aReci[day(Fecha),xi]>Val(SubStr(xRecibo,4)) .or. aReci[day(Fecha),xi]==0)
               aReci[day(Fecha),xi]:= Val(SubStr(xRecibo,4))
            endif
            if Left(xRecibo,1)=="B" .and. aReci[day(Fecha),xi+2]<Val(SubStr(xRecibo,4))
               aReci[day(Fecha),xi+2]:= Val(SubStr(xRecibo,4))
            endif
            aReci[day(Fecha),xi+4]+= Punitorios
            _descuento:= Descuentos
            _interes:= 0
            aReci[day(Fecha),xi+6]+= GastosRec
            ///
            if Interes<>0
               mae_cred->(dbSetOrder(3))
               if mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
                  if mae_cred->exento<>"S"
                     //ver si es sobre una cuota que vencio en enero de 2005 o mas
                     xvenccta:= vencimcuot(cuota)
                     if year(xvenccta)>=2005  //>lstDay(atod({01,dmes,dano}))
                        _interes:= Interes
                     endif
                  endif     
               endif
            Endif
            if _descuento>0
               rec_fac->(dbseek(impupago->(dtos(fecha)+recibo),.f.))
               if rec_Fac->gca > 0
                   _Interes -= _Descuento 
                   _Descuento := 0
                   aReci[day(Fecha),xi+8]+= _Descuento
                   aReci[day(Fecha),xi+10]+= _Interes
               else
                  aReci[day(Fecha),xi+10]+= _Interes
                  aReci[day(Fecha),xi+8]+= _Descuento
               endif   
            else
               aReci[day(Fecha),xi+10]+= _Interes
               aReci[day(Fecha),xi+8]+= _Descuento
            endif
            aReci[day(Fecha),xi+12]+= Capital
            
            ///
         endif
         Work()
         DbSkip()
      EndDo

      // esto es para ver si el numero de recibo de tarjetas es menor o mayor
      // que los recibos de creditos
      Select Cta_Tarj
      ordSetFocus(4) // Por fecha de movimiento
      DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
      While !Eof() .and. FecAlt<=lstDay(atod({01,dmes,dano}))
         if left(nroRec,1)=='X'
            xNroRec:= subStr(NroRec,2)
         else
            xNrorec:= NroRec
         endif
         if subStr(xNroRec,2,1)$"24"
            if subStr(xNroRec,2,1)$"2"
               xi:= 2
            else
               xi:= 1
            endif
            if Left(xnroRec,1)=="B" .and. (aReci[day(FecAlt),xi]>Val(SubStr(xnrorec,4)) .or. aReci[day(FecAlt),xi]==0)
               aReci[day(FecAlt),xi]:= Val(SubStr(xnrorec,4))
            endif
            if Left(xnrorec,1)=="B" .and. aReci[day(FecAlt),xi+2]<Val(SubStr(xnrorec,4))
               aReci[day(FecAlt),xi+2]:= Val(SubStr(xnrorec,4))
            endif
         endif
         Work()
         DbSkip()
      EndDo

      //

      xNetoCA1:= xNetop1:= xNetog1:= xNetod1:= xIva1:= xNetoCA2:= xNetop2:= xNetog2:= xNetod2:= xIva2:= 0
      xCapi1:= xCapi2:= 0
      For I:= 1 To Day(LstDay(atod({01,dmes,dano})))
         if aReci[i,5]!=0 .or. aReci[i,7]!=0 .or. aReci[i,9]!=0 .or. aReci[i,11]!=0
            xnetop:= (aReci[i,5])/(1+nII(atod({i,dmes,dano})))
            xnetog:= (aReci[i,7])/(1+nII(atod({i,dmes,dano})))
            xnetod:= (aReci[i,9])/(1+nII(atod({i,dmes,dano})))
            xnetoCA:= (aReci[i,11])/(1+nII(atod({i,dmes,dano})))
            xiva:= (xNetoCA+xNetop+xnetog-xnetod)*nII(atod({i,dmes,dano}))
	    xcapi:= aReci[i,13]
               ? atod({i,dmes,dano}),"B-0004-"+StrTran(Str(aReci[i,1],8),' ','0'),'-',;
                 "B-0004-"+StrTran(Str(aReci[i,3],8),' ','0'),'C.Final',;
                 Transform(xNetoCA,'@E 999,999.99'),;
                 Transform(xNetop,'@E 999,999.99'),;
                 Transform(xNetog,'@E 999,999.99'),;
                 Transform(-xNetod,'@E 999,999.99'),;
                 Transform(xIva,'@E 999,999.99'),;
                 Transform(xNetoCA+xNetop+xNetog-xNetod+xIva,'@E 999,999.99'),;
                 Transform(xCapi,'@E 999,999.99')
            xNetoCA1+= xNetoCA
            xNetop1+= xNetop
            xNetog1+= xNetog
            xNetod1+= xNetod
            xIva1+= xIva
	    xCapi1+= xCapi
         endif
         if aReci[i,6]!=0 .or. aReci[i,8]!=0 .or. aReci[i,10]!=0 .or. aReci[i,12]!=0
            xnetop:= (aReci[i,6])/(1+nII(atod({i,dmes,dano})))
            xnetog:= (aReci[i,8])/(1+nII(atod({i,dmes,dano})))
            xnetod:= (aReci[i,10])/(1+nII(atod({i,dmes,dano})))
            xnetoCA:= (aReci[i,12])/(1+nII(atod({i,dmes,dano})))
            xiva:= (xNetoCA+xNetop+xnetog-xnetod)*nII(atod({i,dmes,dano}))
	    xcapi:= aReci[i,14]
               ? atod({i,dmes,dano}),"B-0002-"+StrTran(Str(aReci[i,2],8),' ','0'),'-',;
                 "B-0002-"+StrTran(Str(aReci[i,4],8),' ','0'),'C.Final',;
                 Transform(xNetoCA,'@E 999,999.99'),;
                 Transform(xNetop,'@E 999,999.99'),;
                 Transform(xNetog,'@E 999,999.99'),;
                 Transform(-xNetod,'@E 999,999.99'),;
                 Transform(xIva,'@E 999,999.99'),;
                 Transform(xNetoCA+xNetop+xNetog-xNetod+xIva,'@E 999,999.99'),;
                 Transform(xCapi,'@E 999,999.99')
            xNetoCA2+= xNetoCA
            xNetop2+= xNetop
            xNetog2+= xNetog
            xNetod2+= xNetod
            xIva2+= xIva
	    xCapi2+= xCapi
         endif
      endfor
         ? 'TOTALES ->                                         '
         ?? Transform(xNetoCA1+xNetoCA2,'@E 999,999.99'),;
            Transform(xNetop1+xNetop2,'@E 999,999.99'),;
            Transform(xNetog1+xNetog2,'@E 999,999.99'),;
            Transform(-(xNetod1+xNetod2),'@E 999,999.99'),;
            Transform(xIva1+xIva2,'@E 999,999.99'),;
            Transform(xNetoCA1+xNetoCA2+xNetop1+xNetop2+xNetog1+xNetog2-(xNetod1+xNetod2)+xIva1+xIva2,'@E 999,999.99'),;
            Transform(xCapi1+xCapi2,'@E 999,999.99')
   EndIf
   dMes++
   if dMes>12
      dMes:= 1
      dAno++
   endif
   Enddo

      EndPrn(,,,,,'./ivacreditos.txt') //"LPT2")
   
EndDo
Return

Function Iva_Ventas()
Local Pant:=SaveScreen()
local aTD3419:= {89,90,96,00,94,99}
Local xxop
Local aRecImpu:= {}
Local xi
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
if dMes==0
   dMes:= 12
   dAno--
endif
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese período:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   xModo:= "P"
   //@ 9,11 Say '[C]réditos/[P]unitorios/[A]mbos:' Get xModo Picture "!" valid xModo$"CPA"
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   //@11,11 Say 'Fecha tope A.J.:' Get fAj when {|| fAJ:= lstday(aTod({01,dmes,dano}))+14,.t.}
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
   xxop:= Confirm("Formato ASCII Resol.3419?",{"No","Si"})
   if xxop==0
      Loop
   endif
   arecImpu:= {}
   if xxop==1
      StartPrn(,1)
   endif
   xFec1:= CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))
   if xFec1 < FecIniAct
      xFec1:= FecIniAct
   endif
   if xModo$"PA"
      if xxOp==2
         xcanreg:= 0
         Set Console Off
         Set Print On
         Set Print to ("IV"+right(str(dAno,4),2)+left(tmes(dMes),3)+".COB")
         Set Device To Printer
         ?? '001';
            +right(str(dAno,4),2)+strzero(dMes,2);
            +right(str(dAno,4),2)+strzero(dMes,2);
            +'30694291674';
            +'FACIL S.A.                    ';
            +'0002';
            +SPACE(164)
      EndIf
      Select ImpuPago
      ordSetFocus(2) // Por fecha de movimiento
      DbSeek(DtoS(xFec1),.t.)
      Tot_Puni:=Tot_Gasto:=0
      aReci:= Array(31,14)
      For i:= 1 to 31
         aReci[i,1]:= 0
         aReci[i,2]:= 0
         aReci[i,3]:= 0
         aReci[i,4]:= 0
         aReci[i,5]:= 0
         aReci[i,6]:= 0
         aReci[i,7]:= 0
         aReci[i,8]:= 0
         aReci[i,9]:= 0
         aReci[i,10]:= 0
         aReci[i,11]:= 0
         aReci[i,12]:= 0
         aReci[i,13]:= 0
         aReci[i,14]:= 0
      Endfor
      While !Eof() .and. Fecha<=lstDay(atod({01,dmes,dano}))
         if left(Recibo,1)=='X'
            xrecibo:= subStr(Recibo,2)
         else
            xrecibo:= Recibo
         endif
         if subStr(xrecibo,2,1)$"42"
            if subStr(xrecibo,2,1)$"2"
               xi:= 2
            else
               xi:= 1
            endif
            if Left(xRecibo,1)=="B" .and. (aReci[day(Fecha),xi]>Val(SubStr(xRecibo,4)) .or. aReci[day(Fecha),xi]==0)
               aReci[day(Fecha),xi]:= Val(SubStr(xRecibo,4))
            endif
            if Left(xRecibo,1)=="B" .and. aReci[day(Fecha),xi+2]<Val(SubStr(xRecibo,4))
               aReci[day(Fecha),xi+2]:= Val(SubStr(xRecibo,4))
            endif
            aReci[day(Fecha),xi+4]+= Punitorios
            _descuento:= Descuentos
            _interes:= 0
            aReci[day(Fecha),xi+6]+= GastosRec
            ///
            if Interes<>0
               mae_cred->(dbSetOrder(3))
               if mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
                  if mae_cred->exento<>"S"
                     //ver si es sobre una cuota que vencio en enero de 2005 o mas
                     xvenccta:= vencimcuot(cuota)
                     if year(xvenccta)>=2005  //>lstDay(atod({01,dmes,dano}))
                        _interes:= Interes
                     endif
                  endif     
               endif
            Endif
            if _descuento>0
               rec_fac->(dbseek(impupago->(dtos(fecha)+recibo),.f.))
               if rec_Fac->gca > 0
                   _Interes -= _Descuento 
                   _Descuento := 0
                   aReci[day(Fecha),xi+8]+= _Descuento
                   aReci[day(Fecha),xi+10]+= _Interes
               else
                  aReci[day(Fecha),xi+10]+= _Interes
                  aReci[day(Fecha),xi+8]+= _Descuento
               endif   
            else
               aReci[day(Fecha),xi+10]+= _Interes
               aReci[day(Fecha),xi+8]+= _Descuento
            endif
            aReci[day(Fecha),xi+12]+= Capital
            
            ///
         endif
         Work()
         DbSkip()
      EndDo

      // esto es para ver si el numero de recibo de tarjetas es menor o mayor
      // que los recibos de creditos
      Select Cta_Tarj
      ordSetFocus(4) // Por fecha de movimiento
      DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
      While !Eof() .and. FecAlt<=lstDay(atod({01,dmes,dano}))
         if left(nroRec,1)=='X'
            xNroRec:= subStr(NroRec,2)
         else
            xNrorec:= NroRec
         endif
         if subStr(xNroRec,2,1)$"24"
            if subStr(xNroRec,2,1)$"2"
               xi:= 2
            else
               xi:= 1
            endif
            if Left(xnroRec,1)=="B" .and. (aReci[day(FecAlt),xi]>Val(SubStr(xnrorec,4)) .or. aReci[day(FecAlt),xi]==0)
               aReci[day(FecAlt),xi]:= Val(SubStr(xnrorec,4))
            endif
            if Left(xnrorec,1)=="B" .and. aReci[day(FecAlt),xi+2]<Val(SubStr(xnrorec,4))
               aReci[day(FecAlt),xi+2]:= Val(SubStr(xnrorec,4))
            endif
         endif
         Work()
         DbSkip()
      EndDo

      //

      if xxop==1
         ?nExpande('LIBRO IVA VENTAS (INTERESES, PUNITORIOS,GASTOS Y DESCUENTOS)')
         ?nNegrita(Empresa)
         ?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
         ?'Correspondiente al mes '+Str(dmes,2)+' del año '+Str(dano,4)+Space(5)+'Hoja:'+Str(Hoja++,8)
         ?Replicate('-',80)
         SetComp(.t.)
         ? ' FECHA    RECIBO DESDE      RECIBO HASTA              CAPITAL  INTERESES  PUNITORIOS    GASTOS DESCUENTOS        IVA      TOTAL'
         SetComp(.f.)
         ?Replicate('-',80)
      endif
      xNetoCA1:= xNetop1:= xNetog1:= xNetod1:= xIva1:= xNetoCA2:= xNetop2:= xNetog2:= xNetod2:= xIva2:= 0
      xCapi1:= xCapi2:= 0
      For I:= 1 To Day(LstDay(atod({01,dmes,dano})))
         if aReci[i,5]!=0 .or. aReci[i,7]!=0 .or. aReci[i,9]!=0 .or. aReci[i,11]!=0
            xnetop:= (aReci[i,5])/(1+nII(atod({i,dmes,dano})))
            xnetog:= (aReci[i,7])/(1+nII(atod({i,dmes,dano})))
            xnetod:= (aReci[i,9])/(1+nII(atod({i,dmes,dano})))
            xnetoCA:= (aReci[i,11])/(1+nII(atod({i,dmes,dano})))
            xiva:= (xNetoCA+xNetop+xnetog-xnetod)*nII(atod({i,dmes,dano}))
	    xcapi:= aReci[i,13]
            if xxop==1
               SetComp(.t.)
               ? atod({i,dmes,dano}),"B-0004-"+StrTran(Str(aReci[i,1],8),' ','0'),'-',;
                 "B-0004-"+StrTran(Str(aReci[i,3],8),' ','0'),'C.Final',;
                 Transform(xCapi,'@E 999,999.99'),;
                 Transform(xNetoCA,'@E 999,999.99'),;
                 Transform(xNetop,'@E 999,999.99'),;
                 Transform(xNetog,'@E 999,999.99'),;
                 Transform(-xNetod,'@E 999,999.99'),;
                 Transform(xIva,'@E 999,999.99'),;
                 Transform(xCapi+xNetoCA+xNetop+xNetog-xNetod+xIva,'@E 999,999.99')
               SetComp(.f.)
            else
               xCanReg++
               ? '002';
                +Right(dtos(atod({i,dmes,dano})),6);
                +'88';
                +'0004'+StrZero(aReci[i,3],8);
                +'001';
                +Space(30);
                +'99';
                +'00000000000';
                +StrZero((xNetoCA+xNetop+xNetog-xNetod+xIva)*100,18);
                +StrZero(0,18);
                +StrZero((xNetoCA+xNetop+xNetog-xNetod)*100,18);
                +StrZero((nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))*100)*100,4);
                +StrZero(xIva*100,18);
                +StrZero(0,18);
                +StrZero(0,18);
                +StrZero(0,18);
                +'05';
                +'01';
                +StrZero(10000,10);
                +' ';
                +Iif(xIva==0,'E',' ');
                +Space(5)
            endif
            xNetoCA1+= xNetoCA
            xNetop1+= xNetop
            xNetog1+= xNetog
            xNetod1+= xNetod
            xIva1+= xIva
	    xCapi1+= xCapi
         endif
         if aReci[i,6]!=0 .or. aReci[i,8]!=0 .or. aReci[i,10]!=0 .or. aReci[i,12]!=0
            xnetop:= (aReci[i,6])/(1+nII(atod({i,dmes,dano})))
            xnetog:= (aReci[i,8])/(1+nII(atod({i,dmes,dano})))
            xnetod:= (aReci[i,10])/(1+nII(atod({i,dmes,dano})))
            xnetoCA:= (aReci[i,12])/(1+nII(atod({i,dmes,dano})))
            xiva:= (xNetoCA+xNetop+xnetog-xnetod)*nII(atod({i,dmes,dano}))
	    xcapi:= aReci[i,14]
            if xxop==1
               SetComp(.t.)
               ? atod({i,dmes,dano}),"B-0002-"+StrTran(Str(aReci[i,2],8),' ','0'),'-',;
                 "B-0002-"+StrTran(Str(aReci[i,4],8),' ','0'),'C.Final',;
                 Transform(xCapi,'@E 999,999.99'),;
                 Transform(xNetoCA,'@E 999,999.99'),;
                 Transform(xNetop,'@E 999,999.99'),;
                 Transform(xNetog,'@E 999,999.99'),;
                 Transform(-xNetod,'@E 999,999.99'),;
                 Transform(xIva,'@E 999,999.99'),;
                 Transform(xCapi+xNetoCA+xNetop+xNetog-xNetod+xIva,'@E 999,999.99')
               SetComp(.f.)
            else
               xCanReg++
               ? '002';
                +Right(dtos(atod({i,dmes,dano})),6);
                +'88';
                +'0002'+StrZero(aReci[i,4],8);
                +'001';
                +Space(30);
                +'99';
                +'00000000000';
                +StrZero((xNetoCA+xNetop+xNetog-xNetod+xIva)*100,18);
                +StrZero(0,18);
                +StrZero((xNetoCA+xNetop+xNetog-xNetod)*100,18);
                +StrZero((nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))*100)*100,4);
                +StrZero(xIva*100,18);
                +StrZero(0,18);
                +StrZero(0,18);
                +StrZero(0,18);
                +'05';
                +'01';
                +StrZero(10000,10);
                +' ';
                +Iif(xIva==0,'E',' ');
                +Space(5)
            endif
            xNetoCA2+= xNetoCA
            xNetop2+= xNetop
            xNetog2+= xNetog
            xNetod2+= xNetod
            xIva2+= xIva
	    xCapi2+= xCapi
         endif
      endfor
      if xxOp==1
         ?Replicate('-',80)
         SetComp(.t.)
         ? 'TOTALES ->                                         '
         ?? Transform(xCapi1+xCapi2,'@E 999,999.99'),;
            Transform(xNetoCA1+xNetoCA2,'@E 999,999.99'),;
            Transform(xNetop1+xNetop2,'@E 999,999.99'),;
            Transform(xNetog1+xNetog2,'@E 999,999.99'),;
            Transform(-(xNetod1+xNetod2),'@E 999,999.99'),;
            Transform(xIva1+xIva2,'@E 999,999.99'),;
            Transform(xCapi1+xCapi2+xNetoCA1+xNetoCA2+xNetop1+xNetop2+xNetog1+xNetog2-(xNetod1+xNetod2)+xIva1+xIva2,'@E 999,999.99')
         SetComp(.f.)
         ?Replicate('-',80)
         Eject
      else
         ? '003';
           +right(str(dAno,4),2)+strzero(dMes,2);
           +right(str(dAno,4),2)+strzero(dMes,2);
           +strzero(xcanreg,18);
           +space(191)
         ?
         Set Print Off
         Set Printer To
         Set Console On
         Set Device To Screen
         //EndPrint()
         Set Console Off
         Set Print On
         Set Print to ("TO"+right(str(dAno,4),2)+left(tmes(dMes),3)+".COB")
         Set Device To Printer
         ?Replicate('-',80)
         ? 'TOTALES ->                                         '
         ?? Transform(xNetoCA1+xNetoCA2+xNetop1+xNetop2+xNetog1+xNetog2-(xNetod1+xNetod2),'@E 999,999.99'),;
            Transform(xIva1+xIva2,'@E 999,999.99'),;
            Transform(0,'@E 999,999.99'),;
            Transform(xNetoCA1+xNetoCA2+xNetop1+xNetop2+xNetog1+xNetog2-(xNetod1+xNetod2)+xIva1+xIva2,'@E 999,999.99')
         ?Replicate('-',80)
         Set Print Off
         Set Printer To
         Set Console On
         Set Device To Screen
      endif
   EndIf
   if xxop==1
      //Captura("CONTINUOS","2")
      EndPrn(,,,,,pContinuos) //"LPT2")
      //EndCap("2")
      //graba asiento
      /* falta hacer proc_remoto
      if confirm("graba asiento en tesoreria",{"No","Si"})==2
         xInterno:= ActRecurso(47)
         xActuCaja(65 ,LstDay(atod({01,dmes,dano})),0,xIva1+xIva2,"ASIENTO DE IVA VENTAS DEL MES",0,0,.F.,,,xInterno)
         xActuCaja(222 ,LstDay(atod({01,dmes,dano})),xIva1+xIva2,0,"ASIENTO DE IVA VENTAS DEL MES",0,0,.F.,,,xInterno)
      endif
      */
      //fin asiento
   endif
   
EndDo
Return

**********

Procedure Tit_LibIva()
?nExpande('LIBRO IVA VENTAS (CREDITOS)')
?nNegrita(Empresa)
?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
?'Correspondiente al mes '+Str(dmes,2)+' del año '+Str(dano,4)+Space(5)+'Hoja:'+Str(Hoja++,8)
SetComp(.t.)
?Replicate('-',130)
?'Cód Crédito    Cliente                             Factura      Cuota Vence  Monto Cuot Int.Grav. Int.Exen. Iva Int. Tot.Cuota'
//123 1234567890 12345678901234567890123401 C.Final a-1234-12341234 12 12345678 999999.99 999999.99 999999.99 99999.99 999999.99

?Replicate('-',130)
SetComp(.f.)
Return

*********

Function LIva_Ventas2()
Local Pant:=SaveScreen()
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
dAno2:= dAno
dMes2:= dMes
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese período:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   @ 9,11 Say '  Hasta período:' Get dmes2 Picture '99' Range 1,12
   @ 9,31 Say '/' Get dano2 Picture '9999' Valid dano2>1990
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
      StartPrn(,1)
      ? ' FECHA    RECIBO DESDE      RECIBO HASTA         NETO CUP.  NETO INT.  NETO PUN.  NETO GAS.  NETO DES.    IVA INSCR.    TOTAL'
   While strzero(dano,4)+strzero(dmes,2)<=strzero(dano2,4)+strzero(dmes2,2)
   if CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))<ctod("01/09/2007")
      __id:= 1
   else
      __id:= _id
   endif
   
   xxop:= 1 //Confirm("Formato ASCII Resol.3419?",{"No","Si"})
   gastosnotif:= 0
   gastosjudi:= 0
   Select ImpuPago
   ordSetFocus(2) // Por fecha de movimiento
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   Tot_Puni:=Tot_Gasto:=0
   aReci:= Array(31,10)
   For i:= 1 to 31
      aReci[i,1]:= 0
      aReci[i,2]:= 0
      aReci[i,3]:= 0
      aReci[i,4]:= 0
      aReci[i,5]:= 0
      aReci[i,6]:= 0
      aReci[i,7]:= 0
      aReci[i,8]:= 0
      aReci[i,9]:= 0
      aReci[i,10]:= 0
   Endfor
   a5Reci:= Array(31,10)
   For i:= 1 to 31
      a5Reci[i,1]:= 0
      a5Reci[i,2]:= 0
      a5Reci[i,3]:= 0
      a5Reci[i,4]:= 0
      a5Reci[i,5]:= 0
      a5Reci[i,6]:= 0
      a5Reci[i,7]:= 0
      a5Reci[i,8]:= 0
      a5Reci[i,9]:= 0
      a5Reci[i,10]:= 0
   Endfor
   mae_Cred->(dbSetOrder(3))
   While !Eof() .and. Fecha<=lstDay(atod({01,dmes,dano}))
      if left(Recibo,1)=='X'
         xrecibo:= subStr(Recibo,2)
      else
         xrecibo:= Recibo
      endif
      if subStr(xrecibo,2,1)$"3"
         mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
         CAJ_Cred->(cmpReturn(impupago->(codop+str(nrocred)),,1,.f.))
         if Left(xRecibo,1)=="B" .and. (aReci[day(Fecha),1]>Val(SubStr(xRecibo,4)) .or. aReci[day(Fecha),1]==0)
            aReci[day(Fecha),1]:= Val(SubStr(xRecibo,4))
         endif
         if Left(xRecibo,1)=="B" .and. aReci[day(Fecha),2]<Val(SubStr(xRecibo,4))
            aReci[day(Fecha),2]:= Val(SubStr(xRecibo,4))
         endif
         //ver si esta en juicio
         aReci[day(Fecha),3]+= Punitorios
         aReci[day(Fecha),4]+= Descuentos
         if Str(dano,4)+Str(dmes,2)>=xPuniMax
            gastosjudi+= GastosRec
         else
            if empty(caj_cred->fec2) .or. caj_cred->fec2>Fecha
               aReci[day(Fecha),5]+= GastosRec
            else
               gastosjudi+= GastosRec
            endif
         endif
         // falta ver si no entro en libro iva normal
         if Interes<>0 //.and. !cuotanti->(dbSeek(impupago->(codop+str(nrocred)+str(cuota)),.f.))
            xvtocta:=VencimCuot(Cuota)
	    if mae_cred->exento<>"S"
               if lstDay(xvtocta)+14 > CAj_Cred->Fecha .OR. year(xvtocta)>=2005
	          _ab:= enqueabo(caj_cred->abogado,lstDay(atod({01,dmes,dano})),impupago->codop,impupago->nrocred)
 	          if str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
	             ___id:= 1
	          else
	             ___id:= __id
	          endif	
                  aReci[day(Fecha),6]+= Interes*___id
               endif
	    endif   
         endif
      endif
      if subStr(xrecibo,2,1)$"5"
         mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
         CAJ_Cred->(cmpReturn(impupago->(codop+str(nrocred)),,1,.f.))
         if Left(xRecibo,1)=="B" .and. (a5Reci[day(Fecha),1]>Val(SubStr(xRecibo,4)) .or. a5Reci[day(Fecha),1]==0)
            a5Reci[day(Fecha),1]:= Val(SubStr(xRecibo,4))
         endif
         if Left(xRecibo,1)=="B" .and. a5Reci[day(Fecha),2]<Val(SubStr(xRecibo,4))
            a5Reci[day(Fecha),2]:= Val(SubStr(xRecibo,4))
         endif
         //ver si esta en juicio
         a5Reci[day(Fecha),3]+= Punitorios
         a5Reci[day(Fecha),4]+= Descuentos
         if Str(dano,4)+Str(dmes,2)>=xPuniMax
            gastosjudi+= GastosRec
         else
            if empty(caj_cred->fec2) .or. caj_cred->fec2>Fecha
               a5Reci[day(Fecha),5]+= GastosRec
            else
               gastosjudi+= GastosRec
            endif
         endif
         // falta ver si no entro en libro iva normal
         if Interes<>0 //.and. !cuotanti->(dbSeek(impupago->(codop+str(nrocred)+str(cuota)),.f.))
            xvtocta:=VencimCuot(Cuota)
	    if mae_cred->exento<>"S"
               if lstDay(xvtocta)+14 > CAj_Cred->Fecha .OR. year(xvtocta)>=2005
	          _ab:= enqueabo(caj_cred->abogado,lstDay(atod({01,dmes,dano})),impupago->codop,impupago->nrocred)
 	          if str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
	             ___id:= 1
	          else
	             ___id:= __id
	          endif	
                  a5Reci[day(Fecha),6]+= Interes*___id
               endif
	    endif   
         endif
      endif
      Work()
      DbSkip()
   EndDo

   // esto es para ver si el numero de recibo de tarjetas es menor o mayor
   // que los recibos de creditos
   Select aj_Tarj
   ordSetFocus(3) // Por fecha de movimiento + recibo
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   While !Eof() .and. FecMov<=lstDay(atod({01,dmes,dano}))
      if recibo>0 //solo sumo lo que sale por recibo
         en_ajt(aj_tarj->titular)
	if aj_tarj->sucursal==3
         if (aReci[day(FecMov),1]>recibo .or. aReci[day(FecMov),1]==0)
            aReci[day(FecMov),1]:= recibo
         endif
         if (aReci[day(FecMov),2]<recibo .or. aReci[day(FecMov),2]==0)
            aReci[day(FecMov),2]:= recibo
         endif
         //sumar punitorios,descuentos y/o gastos
         do case
            case aj_tarj->codint==2
               // pagos
            case aj_tarj->codint==3
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos judi
                     aReci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==4
               // descuentos
               aReci[day(FecMov),4]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==5
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // recargos
                     aReci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==7
               // intereses
               aReci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==9
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos
                     aReci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
         endcase
	endif
	if aj_tarj->sucursal==5	 
         if (a5Reci[day(FecMov),1]>recibo .or. a5Reci[day(FecMov),1]==0)
            a5Reci[day(FecMov),1]:= recibo
         endif
         if (a5Reci[day(FecMov),2]<recibo .or. a5Reci[day(FecMov),2]==0)
            a5Reci[day(FecMov),2]:= recibo
         endif
         //sumar punitorios,descuentos y/o gastos
         do case
            case aj_tarj->codint==2
               // pagos
            case aj_tarj->codint==3
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos judi
                     a5Reci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==4
               // descuentos
               a5Reci[day(FecMov),4]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==5
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // recargos
                     a5Reci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==7
               // intereses
               a5Reci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==9
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos
                     a5Reci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
         endcase
        endif
      endif
      Work()
      DbSkip()
   EndDo

   Select impuinte
   ordSetFocus(2) // Por fecha de movimiento + recibo
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   While !Eof() .and. Fecha<=lstDay(atod({01,dmes,dano}))
     if substr(recibo,2,1)="3"
      if (aReci[day(Fecha),1]>val(substr(recibo,4)) .or. aReci[day(Fecha),1]==0)
         aReci[day(Fecha),1]:= val(substr(recibo,4))
      endif
      if (aReci[day(Fecha),2]<val(substr(recibo,4)) .or. aReci[day(Fecha),2]==0)
         aReci[day(Fecha),2]:= val(substr(recibo,4))
      endif
      // intereses
      en_ajt(impuinte->titular)
      _ab:= enqueabo(caj_tarj->abogado,lstDay(atod({01,dmes,dano})),,,impuinte->titular)
      if str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
         ___id:= 1
      else
         ___id:= __id
      endif	
      aReci[day(Fecha),7]+= impuinte->monto*___id
     endif 
     if substr(recibo,2,1)="5"
      if (a5Reci[day(Fecha),1]>val(substr(recibo,4)) .or. a5Reci[day(Fecha),1]==0)
         a5Reci[day(Fecha),1]:= val(substr(recibo,4))
      endif
      if (a5Reci[day(Fecha),2]<val(substr(recibo,4)) .or. a5Reci[day(Fecha),2]==0)
         a5Reci[day(Fecha),2]:= val(substr(recibo,4))
      endif
      // intereses
      en_ajt(impuinte->titular)
      _ab:= enqueabo(caj_tarj->abogado,lstDay(atod({01,dmes,dano})),,,impuinte->titular)
      if str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
         ___id:= 1
      else
         ___id:= __id
      endif	
      a5Reci[day(Fecha),7]+= impuinte->monto*___id
     endif 
      Work()
      DbSkip()
   EndDo
   //
   xNeto1:= xIva1:= xNeto2:= xIva2:= 0
   xNetop1:= xNetog1:= xNetoi1:= xNetot1:= xNetod1:= 0
   For I:= 1 To Day(LstDay(atod({01,dmes,dano})))
      if aReci[i,3]!=0 .or. aReci[i,4]!=0 .or. aReci[i,5]!=0 .or. aReci[i,6]!=0 .or. aReci[i,7]!=0
         xnetop:= ((aReci[i,3])/(1+nII(atod({i,dmes,dano}))))
         xnetog:= ((aReci[i,5])/(1+nII(atod({i,dmes,dano}))))
         xnetod:= ((aReci[i,4])/(1+nII(atod({i,dmes,dano}))))
         xnetoi:= ((aReci[i,6])/(1+nII(atod({i,dmes,dano}))))
         xnetot:= ((aReci[i,7])/(1+nII(atod({i,dmes,dano}))))
         xiva:= (xNetop+xNetog+xNetoi+xNetot-xNetod)*nII(atod({i,dmes,dano}))
            ? atod({i,dmes,dano}),"B-0003-"+StrTran(Str(aReci[i,1],8),' ','0'),'-',;
              "B-0003-"+StrTran(Str(aReci[i,2],8),' ','0'),'C.Final',;
              Transform(xNetot,'@E 999,999.99'),;
              Transform(xNetoi,'@E 999,999.99'),;
              Transform(xNetop,'@E 999,999.99'),;
              Transform(xNetog,'@E 999,999.99'),;
              Transform(-xNetod,'@E 999,999.99'),;
              Transform(xIva,'@E 999,999.99'),;
              Transform(xNetop+xNetog+xNetoi+xNetot-xNetod+xIva,'@E 999,999.99')
         xNetop1+= xNetop
         xNetog1+= xNetog
         xNetoi1+= xNetoi
         xNetot1+= xNetot
         xNetod1+= xNetod
         xIva1+= xIva
      endif
      if a5Reci[i,3]!=0 .or. a5Reci[i,4]!=0 .or. a5Reci[i,5]!=0 .or. a5Reci[i,6]!=0 .or. a5Reci[i,7]!=0
         xnetop:= ((a5Reci[i,3])/(1+nII(atod({i,dmes,dano}))))
         xnetog:= ((a5Reci[i,5])/(1+nII(atod({i,dmes,dano}))))
         xnetod:= ((a5Reci[i,4])/(1+nII(atod({i,dmes,dano}))))
         xnetoi:= ((a5Reci[i,6])/(1+nII(atod({i,dmes,dano}))))
         xnetot:= ((a5Reci[i,7])/(1+nII(atod({i,dmes,dano}))))
         xiva:= (xNetop+xNetog+xNetoi+xNetot-xNetod)*nII(atod({i,dmes,dano}))
            ? atod({i,dmes,dano}),"B-0005-"+StrTran(Str(a5Reci[i,1],8),' ','0'),'-',;
              "B-0005-"+StrTran(Str(a5Reci[i,2],8),' ','0'),'C.Final',;
              Transform(xNetot,'@E 999,999.99'),;
              Transform(xNetoi,'@E 999,999.99'),;
              Transform(xNetop,'@E 999,999.99'),;
              Transform(xNetog,'@E 999,999.99'),;
              Transform(-xNetod,'@E 999,999.99'),;
              Transform(xIva,'@E 999,999.99'),;
              Transform(xNetop+xNetog+xNetoi+xNetot-xNetod+xIva,'@E 999,999.99')
         xNetop1+= xNetop
         xNetog1+= xNetog
         xNetoi1+= xNetoi
         xNetot1+= xNetot
         xNetod1+= xNetod
         xIva1+= xIva
      endif
   endfor
      ? 'TOTALES ->                                         '
      ?? Transform(xNetot1,'@E 999,999.99'),;
         Transform(xNetoi1,'@E 999,999.99'),;
         Transform(xNetop1,'@E 999,999.99'),;
         Transform(xNetog1,'@E 999,999.99'),;
         Transform(-xNetod1,'@E 999,999.99'),;
         Transform(xIva1,'@E 999,999.99'),;
         Transform(xNetop1+xNetog1+xNetoi1+xNetot1-xNetod1+xIva1,'@E 999,999.99')
      dMes++
      if dMes>12
         dMes:= 1
	 dAno++
      endif
   Enddo
   EndPrn(,,,,,'./ivalegales.txt') //"LPT2")
EndDo
Return

Function id2(xper,xfa)
local rta:= 1
xfa:= .f.
coef->(dbseek(dtos(xper),.t.))
rta:= coef->id
xfa:= coef->fa
Return rta

Function id2ej(xper,xfa)
local rta:= 1
xfa:= .f.
coef->(dbseek(dtos(xper),.t.))
rta:= coef->idej
xfa:= coef->fa
Return rta

*********

Function LIva_Ventas()
Local Pant:=SaveScreen()
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese período:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   @10,11 Say 'Hoja Inicial:' Get Hoja Picture "99999999"
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
   xfa:= .t.
   __id:= id2(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)),@xfa)

   xxop:= Confirm("Formato ASCII Resol.3419?",{"No","Si"})
   if xxop==0
      Loop
   endif
   if xxop==1
      StartPrn(,1)
   endif
   gastosnotif:= 0
   gastosjudi:= 0
   Select ImpuPago
   ordSetFocus(2) // Por fecha de movimiento
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   Tot_Puni:=Tot_Gasto:=0
   aReci:= Array(31,10)
   For i:= 1 to 31
      aReci[i,1]:= 0
      aReci[i,2]:= 0
      aReci[i,3]:= 0
      aReci[i,4]:= 0
      aReci[i,5]:= 0
      aReci[i,6]:= 0
      aReci[i,7]:= 0
      aReci[i,8]:= 0
      aReci[i,9]:= 0
      aReci[i,10]:= 0
   Endfor
   a5Reci:= Array(31,10)
   For i:= 1 to 31
      a5Reci[i,1]:= 0
      a5Reci[i,2]:= 0
      a5Reci[i,3]:= 0
      a5Reci[i,4]:= 0
      a5Reci[i,5]:= 0
      a5Reci[i,6]:= 0
      a5Reci[i,7]:= 0
      a5Reci[i,8]:= 0
      a5Reci[i,9]:= 0
      a5Reci[i,10]:= 0
   Endfor
   mae_Cred->(dbSetOrder(3))
   While !Eof() .and. Fecha<=lstDay(atod({01,dmes,dano}))
      if left(Recibo,1)=='X'
         xrecibo:= subStr(Recibo,2)
      else
         xrecibo:= Recibo
      endif
      if subStr(xrecibo,2,1)$"3"
         mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
         CAJ_Cred->(cmpReturn(impupago->(codop+str(nrocred)),,1,.f.))
         if Left(xRecibo,1)=="B" .and. (aReci[day(Fecha),1]>Val(SubStr(xRecibo,4)) .or. aReci[day(Fecha),1]==0)
            aReci[day(Fecha),1]:= Val(SubStr(xRecibo,4))
         endif
         if Left(xRecibo,1)=="B" .and. aReci[day(Fecha),2]<Val(SubStr(xRecibo,4))
            aReci[day(Fecha),2]:= Val(SubStr(xRecibo,4))
         endif
         //ver si esta en juicio
         if xfa 
            ___id:= 1
         else
            ___id:= __id
         endif	
         aReci[day(Fecha),3]+= Punitorios*___id
         aReci[day(Fecha),4]+= Descuentos
         if Str(dano,4)+Str(dmes,2)>=xPuniMax
            gastosjudi+= GastosRec
         else
            if empty(caj_cred->fec2) .or. caj_cred->fec2>Fecha
               aReci[day(Fecha),5]+= GastosRec
            else
               gastosjudi+= GastosRec
            endif
         endif
         // falta ver si no entro en libro iva normal
         if Interes<>0 //.and. !cuotanti->(dbSeek(impupago->(codop+str(nrocred)+str(cuota)),.f.))
            xvtocta:=VencimCuot(Cuota)
	    if mae_cred->exento<>"S"
               if lstDay(xvtocta)+14 > CAj_Cred->Fecha .OR. year(xvtocta)>=2005
	          _ab:= enqueabo(caj_cred->abogado,lstDay(atod({01,dmes,dano})),impupago->codop,impupago->nrocred)
		  if !xfa
                     ___id:= __id
		  else
    	             if str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
	                ___id:= 1
  	             else
	                ___id:= __id
	             endif	
		  endif
                  aReci[day(Fecha),6]+= Interes*___id
               endif
	    endif   
         endif
      endif
      if subStr(xrecibo,2,1)$"5"
         mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
         CAJ_Cred->(cmpReturn(impupago->(codop+str(nrocred)),,1,.f.))
         if Left(xRecibo,1)=="B" .and. (a5Reci[day(Fecha),1]>Val(SubStr(xRecibo,4)) .or. a5Reci[day(Fecha),1]==0)
            a5Reci[day(Fecha),1]:= Val(SubStr(xRecibo,4))
         endif
         if Left(xRecibo,1)=="B" .and. a5Reci[day(Fecha),2]<Val(SubStr(xRecibo,4))
            a5Reci[day(Fecha),2]:= Val(SubStr(xRecibo,4))
         endif
         //ver si esta en juicio
         if xfa 
            ___id:= 1
         else
            ___id:= __id
         endif	
         a5Reci[day(Fecha),3]+= Punitorios*___id
         a5Reci[day(Fecha),4]+= Descuentos
         if Str(dano,4)+Str(dmes,2)>=xPuniMax
            gastosjudi+= GastosRec
         else
            if empty(caj_cred->fec2) .or. caj_cred->fec2>Fecha
               a5Reci[day(Fecha),5]+= GastosRec
            else
               gastosjudi+= GastosRec
            endif
         endif
         // falta ver si no entro en libro iva normal
         if Interes<>0 //.and. !cuotanti->(dbSeek(impupago->(codop+str(nrocred)+str(cuota)),.f.))
            xvtocta:=VencimCuot(Cuota)
	    if mae_cred->exento<>"S"
               if lstDay(xvtocta)+14 > CAj_Cred->Fecha .OR. year(xvtocta)>=2005
	          _ab:= enqueabo(caj_cred->abogado,lstDay(atod({01,dmes,dano})),impupago->codop,impupago->nrocred)
		  if !xfa
	             ___id:= __id
		  else
 	          if str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
	             ___id:= 1
	          else
	             ___id:= __id
	          endif	
		  endif
                  a5Reci[day(Fecha),6]+= Interes*___id
               endif
	    endif   
         endif
      endif
      Work()
      DbSkip()
   EndDo

   // esto es para ver si el numero de recibo de tarjetas es menor o mayor
   // que los recibos de creditos
   Select aj_Tarj
   ordSetFocus(3) // Por fecha de movimiento + recibo
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   While !Eof() .and. FecMov<=lstDay(atod({01,dmes,dano}))
      if recibo>0 //solo sumo lo que sale por recibo
         en_ajt(aj_tarj->titular)
	if aj_tarj->sucursal==3
         if (aReci[day(FecMov),1]>recibo .or. aReci[day(FecMov),1]==0)
            aReci[day(FecMov),1]:= recibo
         endif
         if (aReci[day(FecMov),2]<recibo .or. aReci[day(FecMov),2]==0)
            aReci[day(FecMov),2]:= recibo
         endif
         //sumar punitorios,descuentos y/o gastos
         do case
            case aj_tarj->codint==2
               // pagos
            case aj_tarj->codint==3
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos judi
                     aReci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==4
               // descuentos
               aReci[day(FecMov),4]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==5
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // recargos
                     aReci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==7
               // intereses
               aReci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==9
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos
                     aReci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
         endcase
	endif
	if aj_tarj->sucursal==5	 
         if (a5Reci[day(FecMov),1]>recibo .or. a5Reci[day(FecMov),1]==0)
            a5Reci[day(FecMov),1]:= recibo
         endif
         if (a5Reci[day(FecMov),2]<recibo .or. a5Reci[day(FecMov),2]==0)
            a5Reci[day(FecMov),2]:= recibo
         endif
         //sumar punitorios,descuentos y/o gastos
         do case
            case aj_tarj->codint==2
               // pagos
            case aj_tarj->codint==3
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos judi
                     a5Reci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==4
               // descuentos
               a5Reci[day(FecMov),4]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==5
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // recargos
                     a5Reci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
            case aj_tarj->codint==7
               // intereses
               a5Reci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
            case aj_tarj->codint==9
               if Str(dano,4)+Str(dmes,2)>=xPuniMax
                  gastosjudi+= abs(aj_tarj->(debe-haber))
               else
                  if (empty(caj_tarj->fec2) .or. caj_tarj->fec2>FecMov)
                     // gastos
                     a5Reci[day(FecMov),5]+= abs(aj_tarj->(debe-haber))
                  else
                     gastosjudi+= abs(aj_tarj->(debe-haber))
                  endif
               endif
         endcase
        endif
      endif
      Work()
      DbSkip()
   EndDo

   Select impuinte
   ordSetFocus(2) // Por fecha de movimiento + recibo
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   While !Eof() .and. Fecha<=lstDay(atod({01,dmes,dano}))
     if substr(recibo,2,1)="3"
      if (aReci[day(Fecha),1]>val(substr(recibo,4)) .or. aReci[day(Fecha),1]==0)
         aReci[day(Fecha),1]:= val(substr(recibo,4))
      endif
      if (aReci[day(Fecha),2]<val(substr(recibo,4)) .or. aReci[day(Fecha),2]==0)
         aReci[day(Fecha),2]:= val(substr(recibo,4))
      endif
      // intereses
      en_ajt(impuinte->titular)
      _ab:= enqueabo(caj_tarj->abogado,lstDay(atod({01,dmes,dano})),,,impuinte->titular)
      if xfa .and. str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
         ___id:= 1
      else
         ___id:= __id
      endif	
      aReci[day(Fecha),7]+= impuinte->monto*___id
     endif 
     if substr(recibo,2,1)="5"
      if (a5Reci[day(Fecha),1]>val(substr(recibo,4)) .or. a5Reci[day(Fecha),1]==0)
         a5Reci[day(Fecha),1]:= val(substr(recibo,4))
      endif
      if (a5Reci[day(Fecha),2]<val(substr(recibo,4)) .or. a5Reci[day(Fecha),2]==0)
         a5Reci[day(Fecha),2]:= val(substr(recibo,4))
      endif
      // intereses
      en_ajt(impuinte->titular)
      _ab:= enqueabo(caj_tarj->abogado,lstDay(atod({01,dmes,dano})),,,impuinte->titular)
      if xfa .and. str(_ab,2)$"^ 0^ 4^ 5^ 6^ 7^16^11^30^"
         ___id:= 1
      else
         ___id:= __id
      endif	
      a5Reci[day(Fecha),7]+= impuinte->monto*___id
     endif 
      Work()
      DbSkip()
   EndDo
   //
   if xxop==1
      ?nNegrita('LIBRO IVA VENTAS LEGALES (INTERESES,PUNITORIOS,GASTOS Y DESCUENTOS)')
      ?nNegrita(Empresa)
      ?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
      ?'Correspondiente al mes '+Str(dmes,2)+' del año '+Str(dano,4)+Space(5)+'Hoja:'+Str(Hoja++,8)
      ?Replicate('-',80)
      SetComp(.t.)
      ? ' FECHA    RECIBO DESDE      RECIBO HASTA         NETO CUP.  NETO INT.  NETO PUN.  NETO GAS.  NETO DES.    IVA INSCR.    TOTAL'
      SetComp(.f.)
      ?Replicate('-',80)
   else
      xcanreg:= 0
      Set Console Off
      Set Print On
      Set Print to ("IV"+right(str(dAno,4),2)+left(tmes(dMes),3)+".JUD")
      Set Device To Printer
      ?? '001';
         +right(str(dAno,4),2)+strzero(dMes,2);
         +right(str(dAno,4),2)+strzero(dMes,2);
         +'30694291674';
         +'FACIL S.A.                    ';
         +'0003';
         +SPACE(164)
   endif
   xNeto1:= xIva1:= xNeto2:= xIva2:= 0
   xNetop1:= xNetog1:= xNetoi1:= xNetot1:= xNetod1:= 0
   For I:= 1 To Day(LstDay(atod({01,dmes,dano})))
      if aReci[i,3]!=0 .or. aReci[i,4]!=0 .or. aReci[i,5]!=0 .or. aReci[i,6]!=0 .or. aReci[i,7]!=0
         xnetop:= ((aReci[i,3])/(1+nII(atod({i,dmes,dano}))))
         xnetog:= ((aReci[i,5])/(1+nII(atod({i,dmes,dano}))))
         xnetod:= ((aReci[i,4])/(1+nII(atod({i,dmes,dano}))))
         xnetoi:= ((aReci[i,6])/(1+nII(atod({i,dmes,dano}))))
         xnetot:= ((aReci[i,7])/(1+nII(atod({i,dmes,dano}))))
         xiva:= (xNetop+xNetog+xNetoi+xNetot-xNetod)*nII(atod({i,dmes,dano}))
         if xxop==1
            SetComp(.t.)
            ? atod({i,dmes,dano}),"B-0003-"+StrTran(Str(aReci[i,1],8),' ','0'),'-',;
              "B-0003-"+StrTran(Str(aReci[i,2],8),' ','0'),'C.Final',;
              Transform(xNetot,'@E 999,999.99'),;
              Transform(xNetoi,'@E 999,999.99'),;
              Transform(xNetop,'@E 999,999.99'),;
              Transform(xNetog,'@E 999,999.99'),;
              Transform(-xNetod,'@E 999,999.99'),;
              Transform(xIva,'@E 999,999.99'),;
              Transform(xNetop+xNetog+xNetoi+xNetot-xNetod+xIva,'@E 999,999.99')
            SetComp(.f.)
         else
            xCanReg++
            ? '002';
             +Right(dtos(atod({i,dmes,dano})),6);
             +'88';
             +'0003'+StrZero(aReci[i,2],8);
             +'001';
             +Space(30);
             +'99';
             +'00000000000';
             +StrZero((xNetop+xNetog+xNetoi+xNetot-xNetod+xIva)*100,18);
             +StrZero(0,18);
             +StrZero((xNetop+xNetog+xNetoi+xNetot-xNetod)*100,18);
             +StrZero((nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))*100)*100,4);
             +StrZero(xIva*100,18);
             +StrZero(0,18);
             +StrZero(0,18);
             +StrZero(0,18);
             +'05';
             +'01';
             +StrZero(10000,10);
             +' ';
             +Iif(xIva==0,'E',' ');
             +Space(5)
         endif
         xNetop1+= xNetop
         xNetog1+= xNetog
         xNetoi1+= xNetoi
         xNetot1+= xNetot
         xNetod1+= xNetod
         xIva1+= xIva
      endif
      if a5Reci[i,3]!=0 .or. a5Reci[i,4]!=0 .or. a5Reci[i,5]!=0 .or. a5Reci[i,6]!=0 .or. a5Reci[i,7]!=0
         xnetop:= ((a5Reci[i,3])/(1+nII(atod({i,dmes,dano}))))
         xnetog:= ((a5Reci[i,5])/(1+nII(atod({i,dmes,dano}))))
         xnetod:= ((a5Reci[i,4])/(1+nII(atod({i,dmes,dano}))))
         xnetoi:= ((a5Reci[i,6])/(1+nII(atod({i,dmes,dano}))))
         xnetot:= ((a5Reci[i,7])/(1+nII(atod({i,dmes,dano}))))
         xiva:= (xNetop+xNetog+xNetoi+xNetot-xNetod)*nII(atod({i,dmes,dano}))
         if xxop==1
            SetComp(.t.)
            ? atod({i,dmes,dano}),"B-0005-"+StrTran(Str(a5Reci[i,1],8),' ','0'),'-',;
              "B-0005-"+StrTran(Str(a5Reci[i,2],8),' ','0'),'C.Final',;
              Transform(xNetot,'@E 999,999.99'),;
              Transform(xNetoi,'@E 999,999.99'),;
              Transform(xNetop,'@E 999,999.99'),;
              Transform(xNetog,'@E 999,999.99'),;
              Transform(-xNetod,'@E 999,999.99'),;
              Transform(xIva,'@E 999,999.99'),;
              Transform(xNetop+xNetog+xNetoi+xNetot-xNetod+xIva,'@E 999,999.99')
            SetComp(.f.)
         else
            xCanReg++
            ? '002';
             +Right(dtos(atod({i,dmes,dano})),6);
             +'88';
             +'0005'+StrZero(a5Reci[i,2],8);
             +'001';
             +Space(30);
             +'99';
             +'00000000000';
             +StrZero((xNetop+xNetog+xNetoi+xNetot-xNetod+xIva)*100,18);
             +StrZero(0,18);
             +StrZero((xNetop+xNetog+xNetoi+xNetot-xNetod)*100,18);
             +StrZero((nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))*100)*100,4);
             +StrZero(xIva*100,18);
             +StrZero(0,18);
             +StrZero(0,18);
             +StrZero(0,18);
             +'05';
             +'01';
             +StrZero(10000,10);
             +' ';
             +Iif(xIva==0,'E',' ');
             +Space(5)
         endif
         xNetop1+= xNetop
         xNetog1+= xNetog
         xNetoi1+= xNetoi
         xNetot1+= xNetot
         xNetod1+= xNetod
         xIva1+= xIva
      endif
   endfor
   if xxop==1
      ?Replicate('-',80)
      SetComp(.t.)
      ? 'TOTALES ->                                         '
      ?? Transform(xNetot1,'@E 999,999.99'),;
         Transform(xNetoi1,'@E 999,999.99'),;
         Transform(xNetop1,'@E 999,999.99'),;
         Transform(xNetog1,'@E 999,999.99'),;
         Transform(-xNetod1,'@E 999,999.99'),;
         Transform(xIva1,'@E 999,999.99'),;
         Transform(xNetop1+xNetog1+xNetoi1+xNetot1-xNetod1+xIva1,'@E 999,999.99')
      SetComp(.f.)
      ?Replicate('-',80)
      Eject
      //Captura("CONTINUOS","2")
      EndPrn(,,,,,pContinuos) //"LPT2")
      //EndCap("2")
   else
      ? '003';
        +right(str(dAno,4),2)+strzero(dMes,2);
        +right(str(dAno,4),2)+strzero(dMes,2);
        +strzero(xcanreg,18);
        +space(191)
      ?
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
      //EndPrint()
      Set Console Off
      Set Print On
      Set Print to ("TO"+right(str(dAno,4),2)+left(tmes(dMes),3)+".JUD")
      Set Device To Printer
      ?Replicate('-',80)
      ? 'TOTALES ->                                         '
      ?? Transform(xNetot1,'@E 999,999.99'),;
         Transform(xNetoi1,'@E 999,999.99'),;
         Transform(xNetop1,'@E 999,999.99'),;
         Transform(xNetog1,'@E 999,999.99'),;
         Transform(-xNetod1,'@E 999,999.99'),;
         Transform(xIva1,'@E 999,999.99'),;
         Transform(0,'@E 999,999.99'),;
         Transform(xNetop1+xNetog1+xNetoi1+xNetot1-xNetod1+xIva1,'@E 999,999.99')
      ?Replicate('-',80)
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
   endif
EndDo
Return

Function LIva_VentasIIBB()
Local Pant:=SaveScreen()
Private dMes:=Month(myDate())-1,dAno:=Year(myDate()),Hoja
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
EndIf
While .t.
   Hoja:= 1
   xModo:= " "
   fAJ:= myDate()
   Cajas(7,10,12,50)
   @ 8,11 Say 'Ingrese per¡odo:' Get dmes Picture '99' Range 1,12
   @ 8,31 Say '/' Get dano Picture '9999' Valid dano>1990
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
   xxop:= 1
   StartPrn(,1)
   gastosnotif:= 0
   gastosjudi:= 0
   Select ImpuPago
   ordSetFocus(2) // Por fecha de movimiento
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   Tot_Puni:=Tot_Gasto:=0
   aReci:= Array(31,10)
   For i:= 1 to 31
      aReci[i,1]:= 0
      aReci[i,2]:= 0
      aReci[i,3]:= 0
      aReci[i,4]:= 0
      aReci[i,5]:= 0
      aReci[i,6]:= 0
      aReci[i,7]:= 0
      aReci[i,8]:= 0
      aReci[i,9]:= 0
      aReci[i,10]:= 0
   Endfor
   a5Reci:= Array(31,10)
   For i:= 1 to 31
      a5Reci[i,1]:= 0
      a5Reci[i,2]:= 0
      a5Reci[i,3]:= 0
      a5Reci[i,4]:= 0
      a5Reci[i,5]:= 0
      a5Reci[i,6]:= 0
      a5Reci[i,7]:= 0
      a5Reci[i,8]:= 0
      a5Reci[i,9]:= 0
      a5Reci[i,10]:= 0
   Endfor
   mae_Cred->(dbSetOrder(3))
   While !Eof() .and. Fecha<=lstDay(atod({01,dmes,dano}))
      if left(Recibo,1)=='X'
         xrecibo:= subStr(Recibo,2)
      else
         xrecibo:= Recibo
      endif
      if subStr(xrecibo,2,1)$"3"
         mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
         CAJ_Cred->(cmpReturn(impupago->(codop+str(nrocred)),,1,.f.))
         if Left(xRecibo,1)=="B" .and. (aReci[day(Fecha),1]>Val(SubStr(xRecibo,4)) .or. aReci[day(Fecha),1]==0)
            aReci[day(Fecha),1]:= Val(SubStr(xRecibo,4))
         endif
         if Left(xRecibo,1)=="B" .and. aReci[day(Fecha),2]<Val(SubStr(xRecibo,4))
            aReci[day(Fecha),2]:= Val(SubStr(xRecibo,4))
         endif
         //ver si esta en juicio
         aReci[day(Fecha),3]+= CAPITAL+INTERES+PUNITORIOS+GASTOSREC-DESCUENTOS
      endif
      if subStr(xrecibo,2,1)$"5"
         mae_cred->(dbSeek(impupago->(codop+str(nrocred)),.f.))
         CAJ_Cred->(cmpReturn(impupago->(codop+str(nrocred)),,1,.f.))
         if Left(xRecibo,1)=="B" .and. (a5Reci[day(Fecha),1]>Val(SubStr(xRecibo,4)) .or. a5Reci[day(Fecha),1]==0)
            a5Reci[day(Fecha),1]:= Val(SubStr(xRecibo,4))
         endif
         if Left(xRecibo,1)=="B" .and. a5Reci[day(Fecha),2]<Val(SubStr(xRecibo,4))
            a5Reci[day(Fecha),2]:= Val(SubStr(xRecibo,4))
         endif
         //ver si esta en juicio
         a5Reci[day(Fecha),3]+= CAPITAL+INTERES+PUNITORIOS+GASTOSREC-DESCUENTOS
      endif
      Work()
      DbSkip()
   EndDo

   // esto es para ver si el numero de recibo de tarjetas es menor o mayor
   // que los recibos de creditos
   Select aj_Tarj
   ordSetFocus(3) // Por fecha de movimiento + recibo
   DbSeek(DtoS(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4))),.t.)
   While !Eof() .and. FecMov<=lstDay(atod({01,dmes,dano}))
      if recibo>0 //solo sumo lo que sale por recibo
        en_ajt(aj_tarj->titular)
	if aj_tarj->sucursal==3
         if (aReci[day(FecMov),1]>recibo .or. aReci[day(FecMov),1]==0)
            aReci[day(FecMov),1]:= recibo
         endif
         if (aReci[day(FecMov),2]<recibo .or. aReci[day(FecMov),2]==0)
            aReci[day(FecMov),2]:= recibo
         endif
         //sumar punitorios,descuentos y/o gastos
         do case
            case aj_tarj->codint==2
               // pagos
               aReci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
         endcase
	endif
	if aj_tarj->sucursal==5	 
         if (a5Reci[day(FecMov),1]>recibo .or. a5Reci[day(FecMov),1]==0)
            a5Reci[day(FecMov),1]:= recibo
         endif
         if (a5Reci[day(FecMov),2]<recibo .or. a5Reci[day(FecMov),2]==0)
            a5Reci[day(FecMov),2]:= recibo
         endif
         //sumar punitorios,descuentos y/o gastos
         do case
            case aj_tarj->codint==2
               // pagos
               a5Reci[day(FecMov),3]+= abs(aj_tarj->(debe-haber))
         endcase
        endif
      endif
      Work()
      DbSkip()
   EndDo

   //
      ?nNegrita('LIBRO LEGALES')
      ?nNegrita(Empresa)
      ?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
      ?'Correspondiente al mes '+Str(dmes,2)+' del año '+Str(dano,4)+Space(5)+'Hoja:'+Str(Hoja++,8)
      ?Replicate('-',80)
      SetComp(.t.)
      ? ' FECHA    RECIBO DESDE      RECIBO HASTA         TOTAL'
      SetComp(.f.)
      ?Replicate('-',80)
   xNeto1:= xIva1:= xNeto2:= xIva2:= 0
   xNetop1:= xNetog1:= xNetoi1:= xNetot1:= xNetod1:= 0
   For I:= 1 To Day(LstDay(atod({01,dmes,dano})))
      if aReci[i,3]!=0 
            ? atod({i,dmes,dano}),"B-0003-"+StrTran(Str(aReci[i,1],8),' ','0'),'-',;
              "B-0003-"+StrTran(Str(aReci[i,2],8),' ','0'),;
              Transform(aReci[i,3],'@E 999,999,999.99')
         xNetop1+= aReci[i,3]
      endif
   endfor
      ?Replicate('-',80)
      ? 'TOTALES ->                                         '
      ?? Transform(xNetop1,'@E 999,999.99')
      ?Replicate('-',80)
      Eject
      EndPrn(,,,,,pContinuos) //"LPT2")
EndDo
Return



Procedure CuotAnti()
Local scr:= saveScreen()
Local xPer:= "  /    "
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Periodo:" Get xPer Picture "99/9999" valid !empty(ctod("01/"+xper))
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   tneto:= 0
   tiva:= 0
   cuotanti->(dbsetorder(2))
   cuotanti->(dbSeek(ctod("01/"+xper),.t.))
   while cuotanti->(!eof() .and. fecha<=lstday(ctod("01/"+xper)))
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ?nNegrita(Empresa)
         ?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
         ?'Correspondiente al mes '+xper+Space(5)+'Hoja:'+Str(H++,3)
         ?Replicate('-',80)
         ?'  Fecha  Recibo         Cód Crédito    Ct. Venc.         NETO        IVA      TOTAL'
        // 12345678 12345678901234 123 1234567890 12 12345678 1234567890 1234567890 1234567890
         ?Replicate('-',80)
      endif
      xneto:= round(cuotanti->interes/1.21,2)
      xiva:= round(cuotanti->interes-xneto,2)
      ? cuotanti->fecha,;
        cuotanti->recibo,;
        cuotanti->codop,;
        cuotanti->nrocred,;
        cuotanti->cuota,;
        cuotanti->venc,;
        str(xneto,10,2),;
        str(xiva,10,2),;
        str(xneto+xiva,10,2)
        tneto+= xneto
        tiva+= xiva
      cuotanti->(dbskip())
   enddo
   ? "Total General ->                                  ",str(tneto,10,2),str(tiva,10,2),str(tneto+tiva,10,2)
   eject
   endprn()
enddo
restore Screen from scr
Return

