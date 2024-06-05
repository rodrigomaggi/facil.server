#include "inkey.ch"

_ivains:= 21

CondicionIva:={"1-RESP. INSC.",;
               "2-RESP. NO INSC.",;
               "3-EXENTO",;
               "4-MONOTRIBUTO",;
               "5-CONS.FINAL"}

aCIva:={"R.I.",;
        "N.I.",;
        "EXE.",;
        "MONO",;
        "C.F."}

aTipoComp:={"1-FACTURA",;
            "2-N.CR.",;
            "3-N.DEB.",;
            "4-TCK.",;
            "5-P.CAJA",;
            "6-RECIBO",;
            "7-LIQUIDACION"}

aTComp:={{"FACT.",1},;
         {"N.CR.",-1},;
         {"N.DB.",1},;
         {"TCK. ",1},;
         {"P.CAJ",1},;
         {"RECI.",1},;
         {"LIQ. ",1}}

Function CargaCompras()
local scr:= saveScreen()
xprov:= 0
xperi:= strtran(str(month(fstday(date())-1),2)+"/"+str(year(fstday(date())-1),4)," ","0")
While .t.
   nRecu(5,5,22,75)
   @ 6,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= ayuprov(@xprov),say(proveed->proveedor,7,15),x}
   @ 7,6 Say "Nombre:" color "W+/B"
   @ 8,6 Say "Periodo:" color "W+/B" get xperi  Picture "99/9999" valid !empty(ctod("01/"+xperi))
   read
   if lastkey()==27
      exit
   endif
   xcli2:= 0
   xletra:= "A"
   xsuc:= 0
   xnro:= 0
   xfecha:= ctod('')
   xtc:= 0
   xtotalb:= 0
   xneto:= 0
   xiva:= 0
   xivaadi:= 0
   xperc:= 0
   xreten:= 0
   ximpint:= 0
   xexento:= 0
   xtotal:= 0
   while .t.
      @10,6 Say "Fecha:" color "W+/B" get xfecha valid !empty(xfecha)
      @11,6 Say "Tipo Comp.:" color "W+/B" get xtc Picture "99" valid {||x:= ayutc(@xtc),say(vertc(xtc),13,21),x}
      @12,6 Say "Comprobante:" color "W+/B" get xletra Picture "!" valid xletra$"ABC"
      @12,21 Get xsuc Picture "99999" valid xsuc>=0
      @12,26 Get xnro Picture "99999999" valid lastkey()==K_UP .or. (xnro>0 .and. valifac(xprov,xfecha,xtc,xletra,xsuc,xnro))
      @13,40 Say "Total Comp. B:" color "W+/B" get xtotalb Picture "9999999.99" valid {||xneto:= round(xtotalb/(1+(_ivains/100)),2),xiva:= xtotalb-xneto, xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), xtotalb>=0} when xletra$"BC"
      @13,6 Say "Neto......:" color "W+/B" get xneto   Picture "9999999.99" valid {|| xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), xneto>=0} when xtotalb==0
      @14,6 Say "IVA.......:" color "W+/B" get xiva    Picture "9999999.99" valid {|| xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), xiva>=0} when wiva(xtotalb,@xneto,@xiva,@xivaadi,@xperc,@xreten,@ximpint,@xexento,@xtotal)
      @15,6 Say "IVA.Adic..:" color "W+/B" get xivaadi Picture "9999999.99" valid {|| xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), xivaadi>=0} when xtotalb==0
      @16,6 Say "Retenc....:" color "W+/B" get xreten  Picture "9999999.99" valid {|| xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), xreten>=0} when xtotalb==0
      @17,6 Say "Percepc...:" color "W+/B" get xperc   Picture "9999999.99" valid {|| xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), xperc>=0} when xtotalb==0
      @18,6 Say "Imp.Int...:" color "W+/B" get ximpint Picture "9999999.99" valid {|| xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), ximpint>=0} when xtotalb==0
      @19,6 Say "Exento....:" color "W+/B" get xexento Picture "9999999.99" valid {|| xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento,say(str(xtotal,10,2),21,18), xexento>=0} when xtotalb==0
      @20,6 Say "Total.....:" color "W+/B"
      @10,50 Say "F5: Modificacion/Bajas"  color "R/B"
      xopcion:= 1
      xrecord:= 0
      ok5:= setkey(K_F5,{|| BuscaComp()})
      __lista:= getlist
      read
      setkey(K_F5,ok5)
      if lastkey()==27
         exit
      endif
      if confirm("Confirma datos",{"Si","No"})==1
         xsigno:= aTComp[xtc,2]
         if xopcion==1
            compras->(ndbAppend())
         else
            compras->(nrlock())
         endif
         if xopcion==3
            compras->(dbDelete())
         else
            compras->PROVID:=xprov
            compras->FECIVA:= ctod("01/"+xperi)
            compras->FECHA:= date()
            compras->FECCOMP:= xfecha
            compras->TIPOCOMP:= xtc
            compras->NROCOMP:= xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8)
            compras->NETO:= xneto*xsigno
            compras->IVA:= xiva*xsigno
            compras->IVADIF:= xivaadi*xsigno
            compras->PERCEP:= xperc*xsigno
            compras->RETEN:= xreten*xsigno
            compras->IMPINT:= ximpint*xsigno
            compras->EXENTO:= xexento*xsigno
            compras->TOTAL:= xtotal*xsigno
         endif
         compras->(dbunlock())
         compras->(dbCommit())
      endif
   enddo
enddo
restore Screen From Scr
return

Function wiva(xtotalb,xneto,xiva,xivaadi,xperc,xreten,ximpint,xexento,xtotal)
if xtotalb==0
   xiva:= xneto*(_ivains/100)
   xtotal:= xneto+xiva+xivaadi+xperc+xreten+ximpint+xexento
   say(str(xtotal,10,2),21,18)
endif
return xtotalb==0

Function ayuprov(x)
local ca:= select()
local rta:= .f.
if x==0
   if ayuda2("ID ENTIDAD        CUIT","STR(ID)+'³'+PROVEEDOR+'³'+CUIT",,"PROVEED",{{"Nombre:",2},{"CUIT..:",3},{"C¢digo:",1}})
      x:= proveed->id
      rta:= .t.
   else
      rta:= .f.
   endif
else
   if PROVEED->(cmpreturn(x,,1,.f.))
      rta:= .t.
   else
      rta:= .f.
   endif
endif
return rta

Function valifac(xprov,xfecha,xtc,xletra,xsuc,xnro)
local rta:= .t.
local rn:= compras->(recno())
if compras->(cmpreturn(str(xprov,5)+xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8),,1,.f.))
   While compras->(!Eof() .and. provid==xprov .and. nrocomp==xletra+'-'+strzero(xsuc,5)+'-'+strzero(xnro,8))
      if compras->(recno())<>xrecord
         error("Comprobante ya registrado","con fecha "+dtoc(compras->feccomp))
         if compras->feccomp==xfecha
            rta:= .f.
         endif
      endif
      compras->(dbSkip())
   enddo
endif
compras->(dbGoto(rn))
return rta

Function ayutc(x)
if x>=1 .and. x<=len(aTipoComp)
   Return .t.
else
   x:= Confirm("Seleccione",aTipoComp,5,50,"M")
   Return x>0
endif
return .t.

Function vertc(x)
local rta:= "     "
if x>0 .and. x<=len(aTComp)
   rta:= aTComp[x,1]
endif
Return rta

Function BuscaComp()
local ca:= select()
local xop
select compras
Set Filter to provid==xprov .and. FECIVA==ctod("01/"+xperi)
if ayuda2("  COMPROBANTE    FECHA   PROVEEDOR                  TOTAL","NROCOMP+'³'+DTOC(FECCOMP)+'³'+verProv(Provid)+'³'+str(total)",,"COMPRAS",{{"Fecha:",2,str(xprov,5)+dtos(ctod("01/"+xperi))}})
   xrecord:= compras->(recno())
   xfecha:= compras->FECHA
   xtc   :=  compras->TIPOCOMP
   xsigno:= aTComp[xtc,2]
   xletra:= left(compras->NROCOMP,1)
   xsuc:=   val(substr(compras->NROCOMP,3,5)) //3,4
   xnro:= val(substr(compras->NROCOMP,9,8)) //8,8
   xneto:= compras->NETO*xsigno
   xiva:= compras->IVA*xsigno
   xivaadi:= compras->IVADIF*xsigno
   xperc:= compras->PERCEP*xsigno
   xreten:= compras->RETEN*signo
   ximpint:= compras->IMPINT*xsigno
   xexento:= compras->EXENTO*xsigno
   xtotal:= compras->TOTAL*xsigno
   say(proveed->proveedor,11,15)
   say(str(xtotal,10,2),21,18)
   ReDrawGet(__Lista)
   xop:= confirm("Seleccione:",{"Modificar","Borrar"})
   if xop==0
      xopcion:= 1
   else
      xopcion:= xop+1
   endif
   if xop==2
      ReadKill(.t.)
   endif
endif
Set Filter to
select (ca)
return

Function verprov(x)
return proveed->(cmpreturn(x,{|| proveedor},1,.f.))
