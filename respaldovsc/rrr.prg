#include "error.ch"
#include "inkey.ch"
#include "print.ch"
#include "button.ch"

procedure main()
local aDir
_sourcedbf:= '/datos'
carred(.f.)
while .t.
   hb_idlestate()
   aDir:= Directory("qpr/*.txt")
   aDir:= aSort(aDir,,,{|x,y| val(left(x[1],8))<val(left(y[1],8))})
   aEval(aDir,{|aFile| epr(aFile)})
enddo
return

procedure epr(aFile)
local nHandle
local aPar
local i
local xtab:= chr(9)
local xlf:= chr(10)

hb_idlestate()
aPar:= leerparam(aFile[1])

arch:= "rta/"+aFile[1]+".rta"

IF len(aPar)>0
    frename('qpr/'+aFile[1],'prexec/'+aFile[1])
    pproc:= parametro(aPar,"PROCESO")
    if pproc<>nil
        proceso:= &("{|aPar| "+alltrim(pproc[2])+"(aPar) }")
	aRta:= eval(proceso, aPar)
        frename('prexec/'+aFile[1],'prexec2/'+aFile[1])

	if aRta<>nil
    	    IF (nHandle := FCREATE(arch, 0)) == -1
		? "File cannot be created:", FERROR()
	    ELSE
		FOR i:= 1 to len(aRta)
		    for j:= 1 to len(aRta[i])
			FWRITE(nHandle, aRta[i,j])
			if j==len(aRta[i])
			    FWRITE(nHandle, xlf)
			else
			    FWRITE(nHandle, xtab)
			endif
		    endfor
		ENDFOR
		FWRITE(nHandle,"EOF")
		FCLOSE(nHandle)
		//copiar al servidor.
		reintentos:= 0
		while reintentos<10
	    	    __run("./rta.sh "+arch+" > "+afile[1]+".res")
	            buff:= memoread(afile[1]+".res")
	    	    if "transferido"$buff
	        	ferase(aFile[1]+".res")
	        	exit
	    	    endif
	            reintentos++
		enddo
	    ENDIF
	endif
    else
        frename('qpr/'+aFile[1],'prnoexec/'+aFile[1])
    endif
else
    frename('qpr/'+aFile[1],'prnoexec/'+aFile[1])
ENDIF
return

Function ActuCambioCh(aPar)
xRegistro:= VAL(parametro(aPar,"REGISTRO")[2])
xFecha:= CTOD(parametro(aPar,"FECHA")[2])
cambioch->(dbgoto(xRegistro))
cambioch->(nrlock())
cambioch->fechaop:= xFecha
xCheque:= parametro(aPar,"CHEQUE")
if xCheque<>nil
   cheq_ter->(ndbappend())
   cheq_ter->cliente:= val(parametro(aPar,"CHEQUE")[2])
   cheq_ter->cli2:= val(parametro(aPar,"CHEQUE")[2])
   cheq_ter->nrocheque:= parametro(aPar,"CHEQUE")[3]
   cheq_ter->codbanco:= parametro(aPar,"CHEQUE")[4]
   cheq_ter->vtocheque:= CTOD(parametro(aPar,"CHEQUE")[5])
   cheq_ter->cond_cheq:= "1"
   cheq_ter->importe_ch:= val(parametro(aPar,"CHEQUE")[6])
   cheq_ter->fechacarga:= ctod(parametro(aPar,"CHEQUE")[7])
   cheq_ter->nrofactura:= parametro(aPar,"CHEQUE")[8]
endif
dbcommitall()
dbunlockall()
return 

function SeekChequeTer(aPar)
local aRta:= {}
xfactura:= parametro(aPar,"FACTURA")[2]
xcheque:= parametro(aPar,"CHEQUE")[2]
if !empty(xcheque)
   xfound:= cheq_ter->(cmpreturn(left(xfactura,12),,8,.f.))
else
   xfound:= cheq_ter->(cmpreturn(xcheque,,1,.f.))
endif
if xfound
   aAdd(aRta,{"ENCONTRADO","SI"})
   aReg:= cheq_ter->(GetAfield())
   for i:= 1 to len(aReg)
       aAdd(aRta,{cheq_ter->(fieldname(i)),transform(aReg[i,1],aReg[i,2])})
   endfor
else
   aAdd(aRta,{"ENCONTRADO","NO"})
endif
return aRta


function SeekCambioCh(aPar)
local aRta:= {}
xfactura:= parametro(aPar,"FACTURA")[2]
if cambioch->(cmpreturn(xfactura,,1,.f.))
   aAdd(aRta,{"REGISTRO",str(cambioch->(recno()))})
   aAdd(aRta,{"ENCONTRADO","SI"})
   aReg:= cambioch->(GetAfield())
   for i:= 1 to len(aReg)
       aAdd(aRta,{cambioch->(fieldname(i)),transform(aReg[i,1],aReg[i,2])})
   endfor
else
   aAdd(aRta,{"ENCONTRADO","NO"})
endif
if cheq_ter->(cmpreturn(left(xfactura,12),,8,.f.))
   aAdd(aRta,{"CHEQUEFACT","SI"})
else
   aAdd(aRta,{"CHEQUEFACT","NO"})
endif
return aRta

function test(aPar)
local aRta:= {}
aAdd(aRta,{"FECHA",dtoc(date())})
aAdd(aRta,{"HORA",time()})
return aClone(aRta)

function CHMostChTer(aPar)

xInterno:= ActRecurso(47)
xint:= val(parametro(aPar,"PARAMETROS")[6])
rela_internos(47,xinterno,xint)

xNota:= parametro(aPar,"PARAMETROS")[4]
xdate:= ctod(parametro(aPar,"PARAMETROS")[2])
ximporte_ch:= val(parametro(aPar,"PARAMETROS")[3])
xvto:= ctod(parametro(aPar,"PARAMETROS")[5])

xActuCaja(29,xDate,0,ximporte_ch,xnota,,,.F.,,xvto,xInterno)
xActuCaja(893,xDate,ximporte_ch,0,xnota,,,.F.,,xvto,xInterno)

return {}

Function CHMostAplic(aPar)
xInterno:= ActRecurso(47)
xint:= val(parametro(aPar,"PARAMETROS")[6])
rela_internos(47,xinterno,xint)

xNota:= parametro(aPar,"PARAMETROS")[4]
xdate:= ctod(parametro(aPar,"PARAMETROS")[2])
ximporte_ch:= val(parametro(aPar,"PARAMETROS")[3])
xvto:= ctod(parametro(aPar,"PARAMETROS")[5])

xActuCaja(893,xDate,0,ximporte_ch,xnota,,,.F.,,xvto,xInterno)

return {}

function CAMFONGAR(aPar)
xInterno:= ActRecurso(47)
xint:= val(parametro(aPar,"PARAMETROS")[5])
rela_internos(47,xinterno,xint)

xNota:= parametro(aPar,"PARAMETROS")[4]
xdate:= ctod(parametro(aPar,"PARAMETROS")[2])
xdif:= val(parametro(aPar,"PARAMETROS")[3])

if xdif>0
   xActuCaja(29 ,mydate(),xdif,0,xnota,0,0,.F.,,,xInterno)
   xActuCaja(70 ,mydate(),0,xdif ,xnota,0,0,.F.,,,xInterno)
else
   xActuCaja(70 ,mydate(),abs(xdif),0,xnota,0,0,.F.,,,xInterno)
   xActuCaja(29 ,mydate(),0,abs(xdif),xnota,0,0,.F.,,,xInterno)
endif
return {}

function anutrasp(aPar)
local aRta:= {}
fec1:= date()
nrotrasp:= 0

   fec1:= ctod(parametro(aPar,"FECHA")[2])
   xcc:= 0

   ainternos:= {}
   _error:= .t.
   minfecha:= nil
   select car_caja
   dbsetorder(2)
   dbseek(dtos(fec1),.f.)
   while !eof() .and. fecha==fec1
      if traspaso>0
         _error:= .f.
         nrlock()
	 dbdelete()
	 if interno>0
   	    aAdd(aInternos,interno)
         endif
      endif
      car_caja->(dbskip())
   enddo
   if !_error
	cantcpas:= val(parametro(aPar,"CANTIDADCOMPRAS")[2])
	for c:= 1 to cantcpas
	    cpa:= parametro(aPar,"COMPRAS"+STRZERO(C,5))
	    next:= val(cpa[3])
	    //buscar el numero interno
	    nint:= buscainterno(46,next)
	    if aScan(aInternos,nint)>0
	        //aca responder con el mismo parametro
	        xcc++
	        cpa[1]:= "COMPRAS"+STRZERO(xcc,5)
		aAdd(aRta,aclone(cpa))
	        /*
                compras->(nrlock())
                compras->interno:= 0
                */
	     else
	        cperiodo:= ctod(cpa[4])
	        cdate:= ctod(cpa[5])
                if cperiodo>ctod('01/01/2000') 
                   if fstday(date)<>fstday(cperiodo)
                      //hay que asentar la compra con fecha del periodo del libro iva compras
                      xfecha:= lstday(cperiodo)
                   else
                      xfecha:= cdate
                   endif
		   if minfecha==nil
		      minfecha:= xfecha
		   else
		      if xfecha<minfecha
		         minfecha:= xfecha
		      endif
		   endif
                endif
		car_caja->(dbsetorder(2))
		if car_caja->(dbseek(dtos(xfecha)+str(nint,10),.f.))
		    while car_caja->(!eof() .and. fecha==xfecha .and. interno==nint)
                      car_caja->(nrlock())
	              car_caja->(dbdelete())
	              car_caja->(dbskip())
		    enddo
	            xcc++
	            cpa[1]:= "COMPRAS"+STRZERO(xcc,5)
		    aAdd(aRta,aClone(cpa))
		   /*
		   aca responder
                   compras->(nrlock())
                   compras->interno:= 0		   
                   */
		endif		
	     endif
        endfor
        select car_caja 
        if minfecha==nil
	    dbSEEK(DTOS(fec1),.t.)
	    fe:= fec1
	else
	    dbSEEK(DTOS(minfecha),.t.)
	    fe:= minfecha
	endif
        While !Eof()
	    de:= ha:= 0
            fe:= fecha
            while !Eof() .and. fecha==fe
        	de+= debe
        	ha+= haber
                skip
            endDo
            tot_caja->(dbSEEK(DTOS(fe),.t.))
            IF tot_caja->(EOF())
        	tot_caja->(dbSKIP(-1))
                salaldi=tot_Caja->saldoaldia
                tot_caja->(ndbAppend())
                REPLA tot_caja->fecha WITH fe,;
		    tot_caja->impdebe WITH de,;
                    tot_caja->imphaber WITH ha,;
                    tot_caja->saldoaldia WITH salaldi+de-ha
                tot_caja->(dbunlock())
            ELSE
        	tot_caja->(dbSKIP(-1))
                salaldi=tot_Caja->saldoaldia
                tot_caja->(dbSKIP())
                If tot_caja->fecha==Fe
            	    tot_caja->(nRLOCK())
                Else
            	    tot_caja->(ndbAppend())
            	EndIf
                REPLA tot_caja->Fecha With Fe,;
            	    tot_caja->impdebe WITH de,;
                    tot_caja->imphaber WITH ha,;
                    tot_caja->saldoaldia WITH salaldi+de-ha
                tot_Caja->(dbunlock())
            ENDIF
        EndDo
        tot_Caja->(dbSeek(fe+1,.t.))
        While tot_caja->(!Eof())
    	    tot_Caja->(nRLock())
            tot_Caja->(dbDelete())
            tot_Caja->(dbUnLock())
            tot_Caja->(dbSkip())
        EndDo
        dbunlockall()
        dbcommitall()
        close data
   endif
   aAdd(aRta,{"CANTIDADCOMPRAS",alltrim(str(xcc,10))})

return aClone(aRta)

function modifact(aPar)

xInterno:= ActRecurso(47)
xint:= val(parametro(aPar,"INTERNO")[2])
rela_internos(47,xinterno,xint)

for pp:= 1 to 8
   p:= parametro(aPar,"P"+str(pp,1))
   xActuCaja(val(p[2]),ctod(p[3]),val(p[4]),val(p[5]),p[6],0,0,.F.,,,xInterno)
endfor
return {}

Function modiimpu(aPar)
xinterno:= val(parametro(aPar,"PARAMETROS")[2])
xtipoant:= val(parametro(aPar,"PARAMETROS")[3])
xtipo:= val(parametro(aPar,"PARAMETROS")[4])
if xinterno>0
   xinterno:= buscainterno(47,xinterno)
endif

if xinterno<>0 .and. xtipoant<>0 .and. xtipo<>0
    xxok:= .f.
    car_caja->(dbsetorder(1))
    if car_caja->(dbseek(str(xtipoant,3),.f.,.t.))
	while car_caja->(!bof() .and. codigo==xtipoant)
	    if car_caja->interno==xinterno
		xxok:= .t.
		exit
	    endif
	    car_caja->(dbskip(-1))
	    work()
	enddo
    endif
    if xxok      
	fechas:=car_caja->fecha
	de:=car_caja->debe
	ha=car_caja->haber
	notas=car_caja->nota
	mNro_op=car_caja->Nro_Op
	mNro_Rec=Val(car_caja->Nro_Rec)
	fecacred=car_caja->FechaAcre
	ActuCaja(xtipo,fechas,de,ha,Notas,mNro_op,mNro_Rec,.T.,.F.,Fecacred)
    endif
endif
return {}


Function AnuCheOP(aPar)
xid:= val(parametro(aPar,"PARAMETROS")[2])
mae_bank->(dbsetorder("OPFIL"))
if xid>0 .and. mae_bank->(dbseek(str(xid,5),.f.))
   while mae_bank->(!eof() .and. nroop==xid)
      mae_bank->(nrlock())
      mae_bank->(dbdelete())
      mae_bank->(dbskip())      
   enddo
   mae_bank->(dbunlock())
   mae_bank->(dbcommit())
endif
return {}

Function OpCamChe(aPar)
cNroch:= parametro(aPar,"PARAMETROS")[2]
xid:= val(parametro(aPar,"PARAMETROS")[3])
if mae_bank->(cmpreturn(cNroCh,,2,.f.))
   mae_bank->(nrlock())
   mae_bank->opcambio:= xid
   dbunlockall()
   dbcommitall()
endif
return {}

Function AnuAsixNroRec(aPar)
xNroInt:= val(parametro(aPar,"PARAMETROS")[2])
if xNroInt>0
   xNroInt:= buscainterno(46,xNroInt)
endif

car_caja->(dbSetOrder("CAJA_RC")) // NRO_REC
car_caja->(dbSeek(str(xnroint,8),.f.))
While car_Caja->(!Eof() .and. nro_rec==str(xnroint,8))
   codi:=car_caja->codigo
   fechas:=car_caja->Fecha
   Notas:="Anu.>"+car_caja->Nota
   mNro_op:=car_caja->Nro_Op
   mNro_Rec:=val(car_caja->Nro_Rec)
   xxrn:= car_Caja->(recno())
   ActuCaja(codi,fechas,0,0,Notas,mNro_op,mNro_Rec,.T.,.F.)
   car_caja->(dbSetOrder("CAJA_RC")) // NRO_REC
   car_Caja->(dbGoto(xxrn))
   car_Caja->(dbSkip())
   work()
Enddo
car_caja->(dbSetOrder(1))
return {}

Function AnulaCheque(aPar)
compid:= left(parametro(aPar,"PARAMETROS")[2],10)
if mae_bank->(cmpreturn(compid,,2,.f.))
   mae_bank->(nrlock())
   mae_bank->opcambio:= 0
   dbunlockall()
   dbcommitall()
endif
return {}


Function ContraAsiento(aPar)

Local vRegistro:=Recno(),vBase:=Select(),vOrden:=IndexOrd()

vinterno:= val(parametro(aPar,"VINTERNO")[2])
ninterno:= val(parametro(aPar,"NINTERNO")[2])
nfecha:= ctod(parametro(aPar,"NFECHA")[2])

//buscar la relacion 
if vinterno>0
   vinterno:= buscainterno(47,vinterno)
endif
if ninterno>0
   ninterno:= buscainterno(46,ninterno)
endif

If Empty(vInterno)
  if nInterno>0
     Select Car_Caja
     DbSetOrder(2)
     If !DbSeek(dtos(nfecha))
        return
     else
        vInterno:= 0
        while !eof() .and. fecha==nFecha
	   if val(nro_rec)==nInterno
	      vInterno:= Interno
	      exit
	   endif
	   dbskip()
	enddo
	if vInterno==0
           return
	endif
     endif
  else
     Return
  endif
Endif
Select Car_Caja
DbSetOrder(2)
If vInterno>0 .and. DbSeek(dtos(nfecha)+str(vInterno,10))
  Base:=GetNomDbfAux("WERWE")
  Copy All To (Base) While Interno==vInterno .and. fecha==nfecha
  Use (Base) Exclusive New
  Go Top
  While !Eof()
    Temp=Debe
    if nfecha<>nil
       Replace Fecha With nFecha
    endif
    Replace Debe  With Haber
    Replace Haber With Temp
    Replace Nota  With "Anul.:"+Nota
    Skip
  Enddo
  Base2:=GetNomDbfAux("WERWE")
  Sort On Haber To (Base2)
  Use
  Select Car_Caja
  Append From (Base2)
  fErase (Base)
Endif
Select (vBase)
DbSetOrder(vOrden)
DbGoTo(vRegistro)
Return {}


Function asiBco(aPar)
local aRta:= {}
Local nInterno:= 0
Local xcta
local p1

p1:= parametro(aPar,"PARAMETROS")

xnota:= p1[2]
xctaban:= p1[3]
fec:= ctod(p1[4])
ximpo:= val(p1[5])
xid:= val(p1[6])
xvto:= ctod(p1[7])
xnota2:= p1[8]

//control de duplicados
nint:= val(parametro(aPar,"NINTERNO")[2])
xint:= val(parametro(aPar,"XINTERNO")[2])
if internoduplicado(46,nint)
   aAdd(aRta,{"ERROR","DUPLICADO"})
   aAdd(aRta,{"NEXTERNO",alltrim(str(nint,10))})
   aAdd(aRta,{"XEXTERNO",alltrim(str(xint,10))})
   return aRta
endif

xcta:= val(tab_Banc->(cmpreturn(xctaban,{|| TB_CODCAJA},1,.f.)))

ifnil(@xnota2,"(ET)"+xnota)
nInterno:= ActRecurso(46)
xInterno:= ActRecurso(47)

rela_internos(46,ninterno,nint)
rela_internos(47,xinterno,xint)

p1:= parametro(aPar,"CHEQUE")

if p1<>nil
    mae_bank->(ndbAppend())
    mae_bank->NROCTABAN       := p1[2]
    mae_bank->NROCHEQUE       := p1[3]
    mae_bank->VTOCHEQUE       := ctod(p1[4])
    mae_bank->FECEMISION      := ctod(p1[5])
    mae_bank->IMPORTECHE      := val(p1[6])
    mae_bank->NROOP           := val(p1[7])
    mae_bank->FIRMA           := p1[8]
endif

p1:= parametro(aPar,"CTABAN")

if p1<>nil
    ctaban->(ndbAppend())
    ctaban->nroop   := val(p1[2])
    ctaban->detalle := p1[3]
    ctaban->ctabanc := p1[4]
    ctaban->fecemis := ctod(p1[5])
    ctaban->fecacre := ctod(p1[6])
    ctaban->codmov  := p1[7]
    ctaban->compid  := p1[8]
    ctaban->haber   := val(p1[9])
    CtaBan->NroInt := nInterno
endif
xActuCaja(xcta,fec,ximpo,0,xnota,xid,nInterno,.F.,,xvto,xInterno)
xActuCaja(897,fec,0,ximpo,xnota2,xid,nInterno,.F.,,xvto,xInterno) //cheque en transito

aAdd(aRta,{"NINTERNO",alltrim(str(ninterno,10))})
aAdd(aRta,{"XINTERNO",alltrim(str(xinterno,10))})
aAdd(aRta,{"NEXTERNO",alltrim(str(nint,10))})
aAdd(aRta,{"XEXTERNO",alltrim(str(xint,10))})
return aRta

function ASIMOVBCO(aPar)
local aRta:= {}
Local nInterno:= 0
local xcta
local p1

p1:= parametro(aPar,"PARAMETROS")
xnota:= p1[2]
xctaban:= p1[3]
fec:= ctod(p1[4])
xde:= val(p1[5])
xha:= val(p1[6])
xid:= val(p1[7]) 
xvto:= ctod(p1[8])
xconf:= p1[9]=="S"
xcta2:= val(p1[10])
xiva:= val(p1[11])
xretgan:= val(p1[12])
xivaadi:= val(p1[13])

//control de duplicados
nint:= val(parametro(aPar,"NINTERNO")[2])
xint:= val(parametro(aPar,"XINTERNO")[2])
if internoduplicado(46,nint)
   aAdd(aRta,{"ERROR","DUPLICADO"})
   aAdd(aRta,{"NEXTERNO",alltrim(str(nint,10))})
   aAdd(aRta,{"XEXTERNO",alltrim(str(xint,10))})
   return aRta
endif

xcta:= val(tab_Banc->(cmpreturn(xctaban,{|| TB_CODCAJA},1,.f.)))
ifnil(@xiva,0)
nInterno:= ActRecurso(46)
xInterno:= ActRecurso(47)

rela_internos(46,ninterno,nint)
rela_internos(47,xinterno,xint)

ifnil(@xcta2,0)
ifnil(@xretgan,0)
ifnil(@xivaadi,0)
if xde>0
   xActuCaja(xcta,fec,0,xde,xnota,xid,nInterno,.F.,,xvto,xInterno)
else
   xActuCaja(xcta,fec,xha,0,xnota,xid,nInterno,.F.,,xvto,xInterno)
endif
if xconf .or. xcta2<>0
   if xcta2==0
      xcta2:= 902
   endif
   if xiva+xretgan+xivaadi>0
      if xde>0
         xActuCaja(xcta2,fec,xde-(xiva+xretgan+xivaadi),0,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
         xActuCaja(17,fec,xiva,0,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
         xActuCaja(385,fec,xretgan,0,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
         xActuCaja(19,fec,xivaadi,0,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
      else
         xActuCaja(xcta2,fec,0,xha-(xiva+xretgan+xivaadi),xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
         xActuCaja(17,fec,0,xiva,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
         xActuCaja(385,fec,0,xretgan,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
         xActuCaja(19,fec,0,xivaadi,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
      endif
   else
      if xde>0
         xActuCaja(xcta2,fec,xde,0,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
      else
         xActuCaja(xcta2,fec,0,xha,xnota,xid,nInterno,.F.,,xvto,xInterno) //mov de banco en transito
      endif
   endif
endif
aAdd(aRta,{"NINTERNO",alltrim(str(ninterno,10))})
aAdd(aRta,{"XINTERNO",alltrim(str(xinterno,10))})
aAdd(aRta,{"NEXTERNO",alltrim(str(nint,10))})
aAdd(aRta,{"XEXTERNO",alltrim(str(xint,10))})
return aRta

function buscainterno(xrecurso,xext)
local rta:= 0
relaint->(dbsetorder(1))
if relaint->(dbseek(str(xrecurso,10)+str(xext,10),.f.))
   rta:= relaint->int
else
   rta:= xext
endif
return rta


function internoduplicado(xrecurso,xext)
local rta:= .f.
relaint->(dbsetorder(1))
rta:= relaint->(dbseek(str(xrecurso,10)+str(xext,10),.f.))
return rta

function rela_internos(xrecurso,xint,xext)
relaint->(ndbappend())
relaint->recurso:= xrecurso
relaint->int:= xint
relaint->ext:= xext
relaint->(dbunlock())
relaint->(dbcommit())
return


function parametro(aPar,p)
local rta:= nil
local xpos
xpos:= ascan(aPar,{|x| alltrim(upper(x[1]))==alltrim(upper(p))})
if xpos>0
    rta:= aPar[xpos]
endif
return rta

function leerparam(xarch)
local xpar
local aPar:= {}
local xpos
local i

local buff:= ""
local xsec:= second()+240

while second()<xsec
   buff:= memoread("qpr/"+xarch)
   if right(buff,3)=="EOF"
      exit
   endif
enddo

//leer parametros
while !empty(buff)
    xpos:= at(chr(10),buff)
    if xpos>0
	xreng:= left(buff,xpos-1)
	buff:= substr(buff,xpos+1)
    else
	xreng:= buff
	buff:= ""
    endif

    if !empty(xreng)
	aAdd(aPar,{})
	i:= len(aPar)
    endif    
    while !empty(xreng)
	xpos:= at(chr(9),xreng)
	if xpos>0
	    xpar:= left(xreng,xpos-1)
	    xreng:= substr(xreng,xpos+1)
	else
	    xpar:= xreng
	    xreng:= ""
	endif
	aAdd(aPar[i],xpar)
    enddo
enddo
return aPar

FUNCTION xActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
local ca:= select()
if !(codi==0 .or. de+ha==0)
   ifnil(@mNro_Op,0)
   ifnil(@mNro_Rec,0)
   ActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
   select (ca)
endif
return nil

FUNCTION tActuCaja(aPar)
local ca:= select()
p1:= parametro(aPar,"PARAMETROS")
codi:= val(p1[2])
fechas:= ctod(p1[3])
de:= val(p1[4])
ha:=  val(p1[5])
mNota:=  p1[6]
mNro_op:= val(p1[7])
mNro_Rec:= val(p1[8])
Modif:= p1[9]=="S"
Automa:= p1[10]=="S"
FechaA:= ctod(p1[11])
xExterno:= val(p1[12])
__traspaso:= val(p1[13])
//busco el numero interno
//si existe tomo el relacionado
//si no existe asigno un nuevo interno

if internoduplicado(47,xExterno)
   xinterno:= relaint->int
else
   xInterno:= ActRecurso(47)
   rela_internos(47,xinterno,xExterno)
endif

ActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
select (ca)
return nil

Function ActRecurso(x,lpt,tprn)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
