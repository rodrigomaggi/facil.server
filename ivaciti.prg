#include "inkey.ch"
#include "print.ch"
#include "box.ch"

Procedure main()

Local Scr:= SaveScreen(),op:= 1

Cls


__iva:= 1.21
SetCal(K_F11)
SetFec(K_F12)
Set Wrap On
Set Exact On
Set ScoreBoard Off
Set Delete On
COptMBar:= 2
COptMItem:= 1
Borraaux()
MenuBar:= {}
MenuItem:= {}
TiraP:= {}
_curval:= 0
_lstval:= 0
_lstoper:= " "
_Deci:= 2
_StrVal:= ""
private PNivel,PUser,PUsuario
prdev := .f.
filetxt:=' '

Telef     :=''
Direcc    :=''
empresa   :=''
mcuit     :=''
mingbru   :=''
GetDatos(@empresa,@Direcc,@Telef,@mCuit,@mIngBru)
ivaventas()
Restore Screen From Scr
Return


procedure ivaventas()
Local Scr:= SaveScreen()
mMes:= Month(DATE())
mAno:= year(date()) //Val(SubStr(Str(Year(DATE()),4),3))
h:= 0
mComp:= 'C'
mLibro:= ' '
nRecu(10,10,15,70)
@ 11,11 Say "Mes:" Get mMes Picture "99" Range 1,12
@ 12,11 Say "A¤o:" Get mAno Picture "9999"
mlibro:= "R"
Read
If LastKey()==27
   Restore Screen From Scr
   Return
EndIf
if file("/srv/iva/citi"+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+".txt")
   ooo:= confirm("Libro ya emitido",{"Reimprimir","Regenerar Datos"})
   if ooo==0
      Restore Screen From Scr
      Return
   endif
   if ooo==1
      //__run('pcl2pdf /srv/iva/iv'+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+'.txt /srv/iva/iv'+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+'.pdf')
      //run("evince /srv/iva/iv"+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+'.pdf')
      Return
   endif
endif
StartPrint("/srv/iva/citi"+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+".txt",3)
fff:= aToD({1,mMES,mANO})
Select 1
nUse("ContMae",{"Mae2"},.T.)
Select 2
nUse("Maestro",{"mae1"},.T.)
Select 3
nUse("Mae_Ven",{"mcodigo"},.T.)
Select 4
nUse("Arc_rec",{"recind","arc_Rec2"},.T.)

dbSetOrder(2)
gj:= ""
Select 5
nUse(gj+"recjud",{gj+"recjud1",gj+"recjud2",gj+"recjud3",gj+"recjud4",gj+"recjud5"},.T.)
Select 6
nUse(gj+"credges",{gj+"credges1",gj+"credges2",gj+"credges3",gj+"credges4",gj+"credges5",gj+"credges6"},.T.)

hh:= h

aAlic:= {}

texento:= tneto:= tiva:= 0

if mLibro$"RA"
   select arc_rec
   dbSetOrder(1)
   dbseek(dtos(fff),.t.)
   While !Eof() .and. fechapago<=lstday(fff)
         //recibo por anticipo                   o  anulado
         if empty(nrocredito) .or. anulado
            WORK()
            skip
            loop
         endif
         calcinter:= .f.
         intersigno:= 1
         if nrocuota>0
            if cuotacapit<0
               intersigno:= -1
            endif
            if cuotacapit<>0
               cred:= codoperac+Str(nrocredito,5)
               fcred2:= ctod('')
               if contmae->(dbSeek(cred,.f.))
                  fcred1:= contmae->(fstday(fecha)) 
                  if !(empty(fCred1) .or. !Rangos(contmae->mes1vto,1,12))
                     while contmae->mes1vto!=month(fcred1)
                        fcred1:= IncMonth(fcred1,1)
                     enddo                             //CUOTA QUE SE ESTA PAGANDO
                     fcred2:= FstDay(IncMonth(fcred1,nroCuota-1))
                  endif
               endif
               calcinter:= .t.
            endif
	    esanti:= .f.
	 else
	    //es anticipo
	    esanti:= .t.
         endif
         cred:= codoperac+Str(nrocredito,5)
         nrorec:= letrarec+"-"+str(nrorecibo)
         xiva:= xiva1:= xiva2:= 0
         Maestro->(dbSeek(cred,.f.))
         select arc_rec
         mae_ven->(cmpreturn(arc_rec->codoperac,,1,.f.))
	 _neto:= _exento:= _iva:= 0
	 if !esanti
	    ncuota:= nrocuota
	    __intcta:= GetInter(nCuota)

	    _exento:= cuotacapit-__intcta
	    _neto:= __intcta+punitorios+recgas+sellado+gastos

	    //aplicar el anticipo al exento y luego al neto
	    if otros<0
		_anti:= -otros
		//imputo el anticipo a lo exento
		if _anti>=_exento
		    _anti-= _exento
		    _exento:= 0
		else
		    _exento-= _anti
		    _anti:= 0
		endif
		//imputo el anticipo a lo gravado
		if _anti>0
		    if _anti>= _neto
			_anti-= _neto
			_neto:= 0
		    else
			_neto-= _anti
			_anti:= 0
		    endif
		endif
	    endif
	    if descinter>0
		_desc:= descinter
		if _desc>=_neto
		    _desc-= _neto
		    _neto:= 0
		else
		    _neto-= _desc
		    _desc:= 0
		endif
		if _desc>0
		    if _desc>=_exento
			_desc-= _exento
			_exento:= 0
		    else
			_exento-= _desc
			_desc:= 0
		    endif
		endif
	    endif
	    if _neto>0
		_netoaux:= round(_neto/__iva,2)
		_iva:= round(_neto-_netoaux,2)
		_neto:= _neto-_iva
	    endif
	 else
	    //anticipo
	    ncuota:= 0
	    _exento:= arc_rec->otros
	 endif

        maestro->(dbSeek(cred,.f.))
        ? dtos(fechapago)+"00600003000000000000"+substr(comprob,8)+"000000000000"+substr(comprob,8)+"96"+strzero(maestro->ndocsolic,20)+;
	  Maestro->(Padr(Alltrim(ApelSolic)+" "+Alltrim(NombSolic),30))+;
          strzero((_exento+_neto+_iva)*100,15,0)+;
	  strzero(0,15,0)+;
	  strzero(0,15,0)+;
	  strzero(_exento*100,15,0)+;
	  strzero(0,15,0)+;
	  strzero(0,15,0)+;
	  strzero(0,15,0)+;
	  strzero(0,15,0)+;
	  'PES'+;
	  '0001000000'+;
	  '1'+;
	  if(_iva<>0,'0','N')+;
	  strzero(0,15,0)+;
	  '00000000'

	if _iva<>0
	   aAdd(aAlic,"00600003000000000000"+substr(comprob,8)+strzero(_neto*100,15,0)+"0005"+strzero(_iva*100,15,0))
	else
	   aAdd(aAlic,"00600003000000000000"+substr(comprob,8)+strzero(_neto*100,15,0)+"0003"+strzero(_iva*100,15,0))
	endif

        texento+= _exento
        tneto+= _neto
        tiva+= _iva
         Skip
   EndDo
endif
///
//SetComp(.t.)
//? "     ",str(texento,12,2),str(tneto,12,2),str(tiva,12,2),str(texento+tneto+tiva,12,2)
//SetComp(.f.)

EndPrint()
StartPrint("/srv/iva/alic"+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+".txt")
for j:= 1 to len(aAlic)
    ? aAlic[j]
endfor
EndPrint()
Close Data
//__run('pcl2pdf /srv/iva/iv'+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+'.txt /srv/iva/iv'+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+'.pdf')
//run("evince /srv/iva/iv"+StrTran(Str(mMes,2)+Str(mAno,4),' ','0')+'.pdf')
Return

Function ncuota(primvto,actvto)
Local Rta:= 0
Rta:= (year(actvto)-year(primvto))*12+(month(actvto)-month(primvto))
Return Int(Rta+1)

Function cuotpagar()
local credi:= contmae->(codoperac+str(nrocredito+1,5))
local rta:= contmae->cuotpagar
arc_rec->(dbSetOrder(2))
arc_rec->(dbSeek(credi,.t.))
arc_rec->(dbSkip(-1))
while arc_rec->(!Bof() .and. codoperac==contmae->codoperac .and. nrocredito==contmae->nrocredito)
   if arc_Rec->fechapago>lstday(fff) .and. !arc_Rec->anulado
      //es un recibo posterior al mes del iva
      if arc_rec->nrocuota>0
         rta++
      endif
   else
      exit
   endif
   arc_rec->(dbSkip(-1))
endDo
Return rta

Function fecpagocta(xcta)
local credi:= contmae->(codoperac+str(nrocredito+1,5)),rta:= ctod('')
arc_rec->(dbSetOrder(2))
arc_rec->(dbSeek(credi,.t.))
arc_rec->(dbSkip(-1))
while arc_rec->(!Bof() .and. codoperac==contmae->codoperac .and. nrocredito==contmae->nrocredito)
   if arc_Rec->nrocuota==xcta .and. !arc_Rec->anulado
      rta:= arc_rec->fechapago
      exit
   endif
   arc_rec->(dbSkip(-1))
endDo
Return rta

function ceros(x)
local rta:= '',letra:= left(x,1),suc,nro
if subStr(x,3,1)=='-'
   suc:= padl(substr(x,2,1),4,'0')
   nro:= padl(alltrim(substr(x,4)),8,'0')
else
   suc:= padl(substr(x,2,2),4,'0')
   nro:= padl(alltrim(substr(x,5)),8,'0')
endif
rta:= letra+'-'+suc+'-'+nro
return rta

function ceros2(x)
local rta:= '',letra:= left(x,1),suc,nro
suc:= padl(allTrim(substr(x,3,2)),4,'0')
nro:= padl(alltrim(substr(x,6)),8,'0')
rta:= letra+'-'+suc+'-'+nro
return rta

Function GetSuc(xcod)
if val(xcod)>=200
   return 2
else
   return 1
endif
return
