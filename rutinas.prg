****************************
** CONTINUACION DEL FUERA **
****************************
*
* Copyright (c) 1992-95 Organizacion & Sistemas. All rights reserved.
*
* Compile: /m /n /b
*
* Necesita del FUERA
*
* PROHIBIDO:    1. INCLUIR RUTINAS NO DOCUMENTADAS
*               2. NO INCLUIRLAS EN UNA SECCION APROPIADA

#INCLUDE "print.ch"
#define HB_EXT_INKEY
#INCLUDE "inkey.ch"
#INCLUDE "set.ch"
#INCLUDE "achoice.ch"
#include "getmemo.ch"
#include "memoedit.ch"
#include "getexit.ch"

STATIC SegDir:="/datos/login/seg/"  // directorio de las bases SEGURO
STATIC intts:= .f.

*** status de impresora (para control de impresion) ***
Static _papelact:=0  //papel actual
Static _ultlin :=66 //ultima linea (depende de la anterior)
Static _formact:=0 // codigo de formulario actual
Static _ultlinea:= 0
Static _maxlinea:= 0
Static _N_USERID:= NIL

/*            I N D I C E    AL  10/3/95

LINEA                                          SECCION

 ********************************************** SECCION NUMEROS ***********
 ********************************************** SECCION IMPRESION ***********
 ********************************************** SECCION GETS *************************
 ********************************************** SECCION INDICES ********************
 ********************************************** SECCION CONVERSION ******************
 ********************************************** SECCION AYUDA ***********
 ********************************************** SECCION RED ***********
 ********************************************** SECCION FUERAVIE ***********
 ********************************************** SECCION VARIOS *************
*/
*
********************************************** SECCION NUMEROS ***********
* RUTINAS NUMERICAS

Function Nada()

Return("")

Function ldbsetindex(x)
local pa:= getpath()
Return dbsetindex(pa[2]+lower(x))

Function myDate()
local fn:= lnetname()+".day"
local sfec
local rta:= date()
if file(fn)
   sfec:= MEMOREAD(fn)
   if !empty(ctod(sfec))
      rta:= ctod(sfec)
   endif
endif
Return rta

Function SetSegDir(newdir)
if newdir!=nil
   SegDir:= newDir
endif
Return segDir

Function GetBit(b,n)
* b:word , n:0-15 ,... devuelve el bit n de b
* siendo b: [15][14]..[7][6][5][4][3][2][1][0]<-LSB
local bi[16],i
for i=1 to 16
   bi[i]:=0
next
b=b%65536
n=n%16
i=15
do while i>=0
  if b>=2^i
    bi[i+1]=1
    b=b-(2^i)
  endif
  i--
enddo
return bi[n+1]

Function nII(f)
local rta:= 0
local ca:= select()
ifnil(@f,myDate())
if select("IVA")==0
   nUse("IVA",{},.T.,.T.)
endif
iva->(dbGoBottom())
while iva->(!bof() .and. iva->fecha>f)
   iva->(dbSkip(-1))
enddo
rta:= iva->iva
select (ca)
return rta

/*
if f<ctod('01/03/92')
   return .16
elseif f<ctod('01/04/95')
   return .18
else
   return .21
endif
*/


Function nINI(f)
local rta:= 0
ifnil(@f,myDate())
if select("IVA")==0
   nUse("IVA",{},.T.,.T.)
endif
iva->(dbGoBottom())
while iva->(!bof() .and. iva->fecha>f)
   iva->(dbSkip(-1))
enddo
rta:= iva->ivadif
return rta

Function Iv_Ins(f)
Return nII(f)

Function Iv_1Ins(f)
Return 1+nII(f)

Function Iv_NoI(f)
Return nINI(f)

Function Iv_1NoI(f)
Return 1+nII(f)+nINI(f)

*
********************************************** SECCION IMPRESION ***********
* RUTINAS DE IMPRESION

#define _ESC CHR(27)

Procedure setelite(lswitch)
* activa o desactiva la letra tama�o elite (12 CPI)
* cuando la desactiva vuelve a la letra pica o normal (10 CPI)
ifnil(@lswitch,.f.)
if prdev()
   return
endif
if lswitch
   do case
    case GetPrinter()=1
      ??chr(27)+"(s12H"
    otherwise
      ??_ESC+"M"
   endcase
 else
   do case
    case GetPrinter()=1
      ??chr(27)+"(s10H"
    otherwise
      ??_ESC+"P"
   endcase
endif
return

Function nelite(s)
* devuelve s modificada para:
* activar la letra elite (12 CPI), imprimir s, volver a pica (10 CPI)
s:=xtos(s)
if prdev()
   return s
endif
do case
  case GetPrinter()=1
     s:=chr(27)+"(s12H"+s+chr(27)+"(s10H"
  otherwise
     s:=_ESC+"M"+s+_ESC+"P"
endcase
return s

FUNCTION nExpande2(s)
//expandido CON DOBLE ESPACIO ENTRE LETRAS (aplicacion: listados modif. p/laser)
do case
  case GetPrinter()=1
     s:=doblspc(s)
  otherwise
     //s:=s
endcase
return nexpande(s)

Function DoblSpc(s)
Local Rta:='',I
For I=1 to Len(S)
   Rta+=SubStr(S,I,1)+' '
EndFor
Return Rta




************* Funciones exclusivas de impresoras Laser **********

/* Funciones setLetra(lswitch,tama)
  activa o desactiva la letra 'Letra' en impresora laser
  si lswitch=.t., tama (opcional,nil==10) puede especificar el tama�o
  de cuerpo (o paso, en Courier) de la letra
*/

Function setCourier(lswitch,tama)
if(tama==nil,tama:=10,0)
  if getprinter()==2 .and. !prdev()
     if lswitch
        ?? "{f=courier new;s="+alltrim(str(tama,10,0))+"}"
     else	
        ?? "{f=courier new;s=12}"
     endif	
  else
     setLetra(lswitch,tama,"0p"+alltrim(str(tama))+"h0s0b4099T")
  endif
return

Function setUnivers(lswitch,tama)
if(tama==nil,tama:=10,0)
  if getprinter()==2 .and. !prdev()
     if lswitch
        ?? "{f=universal;s="+alltrim(str(tama,10,0))+"}"
     else	
        ?? "{f=courier new;s=12}"
     endif	
  else
     setLetra(lswitch,tama,"1p"+alltrim(str(tama))+"v0s0b4148T")
  endif     
return

Function setTimes(lswitch,tama)
if(tama==nil,tama:=10,0)
  if getprinter()==2 .and. !prdev()
     if lswitch
        ?? "{f=times new roman;s="+alltrim(str(tama,10,0))+"}"
     else	
        ?? "{f=courier new;s=12}"
     endif	
  else
     setLetra(lswitch,tama,"1p"+alltrim(str(tama))+"v0s0b4101T")
  endif     
return

Function setOmega(lswitch,tama)
if(tama==nil,tama:=10,0)
  if getprinter()==2 .and. !prdev()
     if lswitch
        ?? "{f=omega;s="+alltrim(str(tama,10,0))+"}"
     else	
        ?? "{f=courier new;s=12}"
     endif	
  else
     setLetra(lswitch,tama,"1p"+alltrim(str(tama))+"v0s0b4113T")
  endif     
return

Function setAntique(lswitch,tama)
if(tama==nil,tama:=10,0)
  if getprinter()==2 .and. !prdev()
     if lswitch
        ?? "{f=antique;s="+alltrim(str(tama,10,0))+"}"
     else	
        ?? "{f=courier new;s=12}"
     endif	
  else
     setLetra(lswitch,tama,"1p"+alltrim(str(tama))+"v0s3b4168T")
  endif
return

static function setletra(lswitch,tama,tl)
if prdev() .or. !rangos(getprinter(),1,2)
   return
endif
if(lswitch==nil,lswitch:=.f.,0)
if lswitch
   ??_ESC+"(10U"+_ESC+"(s"+tl
 else
   ??_ESC+"(10U"+_ESC+"(s0p10h0s0b4099T"
endif
return

function setDuplex(x)
/*
0 - Single
1 - Duplex Long Edge binding
2 - Duplex Short Edge binding
*/
if prdev() .or. !rangos(getprinter(),1,2)
   return
endif
ifnil(@x,0) //single sheet
?? _ESC+"&l"+str(x,1)+"S"
return 

/* Funciones nTipoletra(s,tama)
  devuelven s modificada para:
  activar la letra Tipoletra, imprimir s, volver a Courier
  tama (ifnil->10) especifica el tama�o de cuerpo (o 'paso' en Courier)
*/

Function nUnivers(s,tama)
if(tama==nil,tama:=10,0)
return eliletra(s,"1p"+alltrim(str(tama))+"v0s0b4148T")

Function nTimes(s,tama)
if(tama==nil,tama:=10,0)
return  eliletra(s,"1p"+alltrim(str(tama))+"v0s0b4101T")

Function nCourier(s,tama)
if(tama==nil,tama:=10,0)
return eliletra(s,"0p"+alltrim(str(tama))+"h0s0b4099T")

static Function eliletra(s,tl)
s:=xtos(s)
if prdev() .or. !rangos(getprinter(),1,2)
   return s
endif
s:= _ESC+"(10U"+_ESC+"(s"+tl+s+_ESC+"(10U"+_ESC+"(s0p10h0s0b4099T"
return s


Procedure SetOrientation(n)
/* define la orientacion de la impresion en laser
 n: 0 o nil --> vertical,retrato o portrait
 n: 1       --> horizontal,apaisada o landscape
 n: 2,3     --> reversos respectivos
*/
if prdev() .or. !rangos(getprinter(),1,2)
   return
endif
if(n==nil,n:=0,0)
??_ESC+"&l"+alltrim(str(n,1))+"O"
return


************* Control de Impresion  ********************
* Especial para sistemas con impresoras de distinto tipo

**** rutinas **************

Function PonImpForm(pstat,nform,nimpre,npapel)
// Setea el numero de impresora para un formulario 'form',
// en la comput. 'pstat'(sinil,=left(lnetname(),12)) ,
// lo pasa a la impresora numero 'nimpre'
// con el 'npapel' dado, (sinil, lo toma del papel activo en impresor)
// si no existe, lo agrega , equivale a altas/modif. de FORMAPA.DBF
// devuelve: 0 no error
//           1 impresora no activa o no se encontro
local sl:=select()
if npapel==nil
     SetOpenIndex(.f.)
     nuse("impresor",{"impreso1"},.t.,.t.)
     SetOpenIndex(.t.)
     dbseek(nimpre,.f.)
     if found()
         if impresor->activa
              npapel:=impresor->papel
           else
               nuse()
               select (sl)
               return 1
         endif
      else
         nuse()
         select (sl)
         return 1
     endif
     nuse()
endif
if pstat==nil
   pstat:=left(lnetname(),12)
endif
SetOpenIndex(.f.)
nuse("formapa",{"formapa1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(pstat+str(nform,4),.f.)
if !found()
   ndbappend()
 else
   nrlock()
endif
replace p_station with pstat,formulario with nform,impresora with nimpre,;
        papel with npapel
ndbunLock()
dbcommit()
nuse()
select (sl)
return 0

Function ObtNimpre(form,pstat)
// retorna el numero de recurso de impresora para un formulario dado
// y computadora (opcional, la actual por defecto)
// form: campo clave en recurso
// retorna 0 si no encuentra ninguna
local sl:=select(),rta:=0
if pstat==nil
   pstat:=left(lnetname(),12)
endif
SetOpenIndex(.f.)
nuse("formapa",{"formapa1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(pstat+str(form,4),.f.)
if found()
   rta:=formapa->impresora
 else
   rta:=0
endif
nuse()
SELECT (SL)
return rta

Function ObtTimpre(nimpre)
// retorna el numero de tipo de impresora
// a partir de su numero de recurso
// 0 si no encuentra ninguna o no esta activa
local sl:=select(),rta:=0
SetOpenIndex(.f.)
nuse("impresor",{"impreso1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(nimpre,.f.)
if found() .and. impresor->activa
   rta=impresor->tipo
 else
   rta=0
endif
nuse()
select (sl)
return rta

Function ObtNomimpre(nimpre)
// retorna el nombre de impresora
// a partir de su numero de recurso
// 0 si no encuentra ninguna o no esta activa
local sl:=select(),rta:=0
SetOpenIndex(.f.)
nuse("impresor",{"impreso1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(nimpre,.f.)
if found() .and. impresor->activa
   rta=impresor->descrip
 else
   rta=""
endif
nuse()
select (sl)
return rta

Function ObtPimpre(nimpre)
// retorna el numero de tipo de papel
// a partir del numero de recurso de la impresora
// 0 si no encuentra ninguno / impresora no activa
local sl:=select(),rta:=0
SetOpenIndex(.f.)
nuse("impresor",{"impreso1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(nimpre,.f.)
if found() .and. impresor->activa
   rta=impresor->papel
 else
   rta=0
endif
nuse()
select (sl)
return rta

Function GetUltLPap(npapel)
// retorna el numero de lineas (imprimibles) del papel numero npapel
// 60 si no lo encuentra
local sl:=select(),rta:=60
SetOpenIndex(.f.)
nuse("papel",{"papel1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(npapel,.f.)
if found()
   rta=alto_Filas-Jumpifless
 else
   rta=0
endif
nuse()
select (sl)
return rta

Function ObtTparaF(nform,pstat)
// devuelve el numero de tipo de impresora para un formulario dado
// y para una computadora (opcional) dada
return ObtTImpre(ObtNimpre(nform,pstat))

Function ObtPuerImpre(nimpre,pstat)
// devuelve el puerto de salida para el form. nimpre en la maq. psal (opc.)
local sl:=select(),rta
if pstat==nil
   pstat:=left(lnetname(),12)
endif
SetOpenIndex(.f.)
nuse("impmapa",{"impmap1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(pstat+str(nimpre,2),.f.)
if found()
   rta=puerto
 else
   rta= prnDef() //"LPT1"
endif
nuse()
select (sl)
return rta


Function ObtPuertoForm(nform,pstat)
// devuelve el puerto de salida para un formulario dado
// en la maq. dada (opcional)
return ObtPuerImpre(ObtNimpre(nform,pstat),pstat)

Function ObtUltLin()
// rutina que devuelve la ultima linea disponible en la hoja
return _UltLin

Function ObtPForm(form,pstat)
// devuelve el papel para un formulario
local sl:=select(),rta:=0
if pstat==nil
   pstat:=left(lnetname(),12)
endif
SetOpenIndex(.f.)
nuse("formapa",{"formapa1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(pstat+str(form,4),.f.)
if found()
   rta:=formapa->papel
 else
   rta:=0
endif
nuse()
SELECT (SL)
return rta

Function ObtNomPapel(npapel)
local sl:=select(),rta:=0
SetOpenIndex(.f.)
nuse("papel",{"papel1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(npapel,.f.)
if found()
   rta:=papel->descrip
 else
   rta:=0
endif
nuse()
select (sl)
return rta

Function ObtNomPForm(form,pstat)
// devuelve nombre del papel para un formulario
local np:=ObtPForm(form,pstat)
return ObtNomPapel(np)

Function SetFormPap(form,pstat)
// setea las estaticas sobre tipo y ultima linea del papel
// de un formulario y computadora determinada (opcional)
// devuelve el tipo de papel
_papelact=ObtPForm(form,pstat)
_ultlin:=GetUltLPap(_papelact)
_formact:=form
return _papelact

Function ResetFormPap()
_papelact:=0  //papel actual
_ultlin :=66 //ultima linea
_formact:=0
return

Function ObtNomFormu(nform)
local sl:=select(),rta
SetOpenIndex(.f.)
nuse("recursos",{"recurso1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(nform,.f.)
if found()
   rta=recursos->descrip
 else
   rta=""
endif
nuse()
select (sl)
return rta

Function ObtnomPimpre(n)
// retorna el nombre del papel en impresora n
// '' si no lo encuentra
local sl:=select(),rta:='',p
p:=ObtPimpre(n)
SetOpenIndex(.f.)
nuse("papel",{"papel1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(p,.f.)
if found()
   rta=descrip
 else
   rta=''
endif
nuse()
select (sl)
return rta

Function SeleFormu()
// cuadro de dialogo que
// permite elegir la impresora y tipo de papel para
// el formulario nform en la maquina actual
local scr:=savescreen(),sl:=select(),getlist:={}
   y:=12
   x:=10
nform:=_formact
if nform=0
   return
endif
cajas(y-1,x-1,y+3,x+60)
@y,x     say "+- Formulario: "+padr(ObtNomFormu(nform),44)
@y+1,x   say "�  Impresora                            Papel              "
@y+2,x   say "+>                                                         "
save scre to tscre1
set cursor on
clear typeahead
// viejos ....
set cursor on
clear typeahead
im:=ObtNImpre(nform)
imt:=ObtNomImpre(im)
np1:=ObtNomPForm(nform)
nup:=ObtPForm(nform)
@y+2,x+3 get im picture "99" valid {||xx:=.t.,say(left(ObtNomImpre(im),24),y+2,x+6),xx}
@y+2,x+6 say left(imt,24)
@y+2,x+34 get nup picture "999" valid {||xx:=.t.,say(left(ObtNomPapel(nup),24),y+2,x+38),xx}
@y+2,x+38 say left(np1,20)
read
PonImpForm(,nform,im,nup)
select (sl)
rest scre from scr
return

********************************************** SECCION GETS *************************
*
* Rutinas para manejo de gets
*
*

*******
Function ReDrawGet(getList)

* redibuja una lista de gets
* es util para llamar en funciones de validacion que afectan el display de
* gets no enfocados

local pr,pc,n
   pr:= Row()
   pc:= Col()
   For n:= 1 to len(getlist)
       oGet:= getList[n]
       setPos(getList[n]:Row,getList[n]:Col)
       GetList[n]:Display()
   EndFor
   SetPos(pr,pc)
   Return nil

********************************************** SECCION INDICES ********************
*
* Rutinas para reorganizacion de indices                       *
**********

************
Static Function Barra(modo)

LOCAL L:= 70,RR:=10,CC:=05
TIT:= "INDEXANDO ARCHIVOS. ESPERE UN MOMENTO."
if modo
   CB++
   X1:= 1
   indi:= 0
else
   X1:= ROUND(RECNO()/LASTREC()*100,2)
ENDIF
X:= ROUND(CB/TB*100,2)
@ RR+2,CC+2 SAY PADC(TIT,L-4) Color nGetColor(6)
@ RR+4,CC+2 SAY PADR(REPLICATE("�",X*(L-10)/100)+ALLTRIM(STR(X))+"%",L-3) Color nGetColor(6)
@ RR+6,CC+2 SAY PADR(REPLICATE("�",X1*(L-10)/100)+ALLTRIM(STR(X1))+"%",L-3) Color nGetColor(6)
if modo
   @ RR+8,CC+2 SAY PADC("Archivo:"+AllTrim(Bases->Descrip)+" - COMPRIMIENDO",L-4) Color nGetColor(6)
else
   @ RR+8,CC+2 SAY PADC("Archivo:"+AllTrim(Bases->Descrip)+" - Indice N�:"+Str(indi,2),L-4) Color nGetColor(6)
endif
RETURN .T.

*
*****************************************************************
* rutinas de reorganizacion seg�n archivos bases.dbf y bases1.ntx


Function nIndices()
Local aSele:= {},scr:= SaveScreen(),xindi,recSele:= {}
local nIni,op,i,nPath,inicio
LOCAL L:= 70,RR:=10,CC:=05
CB:= 0
TB:= 0
INDI:= 0
bEvery:= {|| indi++,lastrec()/10}
Close Data
SetOpenIndex(.f.)
nUse('Bases',{},.t.)
Do Case
Case Upper(OrdBagExt())==".CDX"
  if (f:= FOpen("Bases"+OrdBagExt(),16))!=-1 .or. !File("Bases"+OrdBagExt())
    FClose(f)
    fErase ("Bases"+OrdBagExt())
    index on Upper(ALIAS) Tag Bases1
    dbClearIndex()
  endif
  OrdListAdd("Bases")
  dBSetOrder(1)
OtherWise
  if (f:= FOpen(lower("bases1"+OrdBagExt()),16))!=-1 .or. !File(lower("Bases1"+OrdBagExt()))
    FClose(f)
    index on Upper(ALIAS) to bases1
    dbClearIndex()
  endif
  dbSetIndex("bases1"+OrdBagExt())
EndCase
SetOpenIndex(.t.)
Go Top
While !Eof()
   aAdd(aSele,PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+'  ')
   aAdd(recSele,{PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+'  ',RecNo()})
   Skip
EndDo
aSort(aSele,,,{|x,y| upper(x) < upper(y)})
aSort(recSele,,,{|x,y| upper(x[1]) < upper(y[1])})
rowini:= 1
alto:=   Min(maxRow()-RowIni-2,len(aSele))
nIni:= 1
nVen:= 1
nRecu( rowIni-1, 1, rowIni+Alto+1 , len(aSele[1])+3 )
While .T.
   if nIni<=Round(alto/2,0)
      nVen:= nIni-1
   else
      nVen:= Round(alto/2,0)
   endif
   op:= aChoice( rowIni, 2, rowIni+Alto , len(aSele[1])+1 ,aSele, , , nIni,nVen)
   if op==0
      exit
   else
      if Right(aSele[Op],1)=='v'
         aSele[Op]:= Left(aSele[op],Len(aSele[op])-1)+' '
      else
         aSele[Op]:= Left(aSele[op],Len(aSele[op])-1)+'v'
      endif
      nIni:= op+1
      if nIni>len(aSele)
         nIni:= len(aSele)
      endif
   endif
EndDo
tt:= 0
For op:= 1 to len(aSele)
    if Right(aSele[Op],1)=='v'
       dbgoto(RecSele[op,2])
       tt+= Tiempo
       tb++
    endif
EndFor
If tb==0 .or. Confirm('Tiempo estimado '+SecToStr(tt),{'Indexa','Cancela'})!=1
   Close Data
   Restore Screen From Scr
   Return
EndIf
CAJAS(RR,CC,RR+10,CC+L)
Do Case
Case Upper(OrdBagExt())==".CDX"
  For op:= 1 to len(aSele)
    if Right(aSele[Op],1)=='v'
       inicio:= Seconds()
       dbgoto(RecSele[op,2])
       nPath:= allTrim(bases->Camino)
       SetOpenIndex(.f.)
       nUSE(nPath+bases->alias,{},.f.,.t.)
       SetOpenIndex(.t.)
       BARRA(.t.)
       PACK
       i:=1
       fErase(nPath+FFstName(bases->alias)+OrdBagExt())
       While .t.
         xindi:= bases->(FieldPos('Indice'+AllTrim(Str(i,2))))
         if empty(xindi)
            exit
         endif
         xindi:= FFstName(bases->(AllTrim(FieldGet(xindi))))
         if empty(xindi)
            exit
         endif
         __clave:= bases->(AllTrim(FieldGet(FieldPos('Clave'+allTrim(Str(i,2))))))
         INDEX ON &__clave Tag (nPath+xindi) && EVAL BARRA(.f.) EVERY Eval(bEvery)
         i++
       EndDo
       nUse()
       Select Bases
       nRLock()
       Replace Tiempo with Seconds()-Inicio
       ndbunLock()
    endif
  EndFor
OtherWise
  For op:= 1 to len(aSele)
    if Right(aSele[Op],1)=='v'
       inicio:= Seconds()
       dbgoto(RecSele[op,2])
       nPath:= lower(allTrim(bases->Camino))
       SetOpenIndex(.f.)
       nUSE(nPath+bases->alias,{},.f.,.t.)
       SetOpenIndex(.t.)
       BARRA(.t.)
       //PACK
       i:=1
       While .t.
         xindi:= Bases->(FieldPos('Indice'+AllTrim(Str(i,2))))
         if empty(xindi)
            exit
         endif
         xindi:= lower(bases->(AllTrim(FieldGet(xindi))))
         if empty(xindi)
            exit
         endif
         __clave:= bases->(AllTrim(FieldGet(FieldPos('Clave'+allTrim(Str(i,2))))))
         INDEX ON &__clave To (nPath+xindi) EVAL BARRA(.f.) EVERY Eval(bEvery)
         i++
       EndDo
       nUse()
       Select Bases
       nRLock()
       Replace Tiempo with Seconds()-Inicio
       ndbunLock()
    endif
  EndFor
EndCase
Close Data
Restore Screen From Scr

Return nil

Function FFstName(x)
if '.'$x
   Return Left(x,AT('.',x)-1)
else
   Return x
endif


*****************************************************************************
Procedure nUse2(db,index,sh,new,rdd,a,ro)
*****************************************************************************
Local I,aInfo1,aInfo2,SCR:= saveScreen()
If New==Nil
   New:= .F.
EndIf
If Index==Nil
   Index:= {}
EndIf
If db==Nil
   nDbCloseArea()
   Return
EndIf
nDbUseArea(new,rdd,db,a,sh,ro)
While NetErr()
      nDbUseArea(new,rdd,db,a,sh,ro)
      Errort("Espere un momento....","Archivo "+db,"bloqueado por otro usuario.")
EndDo
if Len(Index)==0
   Error:= .f.
else
   Error:= .t.
endif
While Error
   Close Index
   Error:= .f.
   For I:= 1 To Len(Index)
       aInfo1:= directory(db+if('.'$db,'','.DBF'),'H')
       aInfo2:= directory(Index[I]+if('.'$Index[I],'',INDEXEXT()),'H')
       if len(aInfo2)==1
          //agrego 10 minutos a la fecha del indice
          nuevahora:= ntot(incTime(val(substr(aInfo2[1,4],1,2)+'.'+substr(aInfo2[1,4],4,2)),10))
          if val(left(nuevahora,2))<val(left(aInfo2[1,4],2))
             aInfo2[1,3]:= aInfo2[1,3]+1
             aInfo2[1,4]:= nuevahora
          endif
       endif
       if len(aInfo2)==1
          if lReindex
             hh:= fopen(bases->(alltrim(camino))+aInfo2[1,1],64)
             fclose(hh)
          else
             hh:= fopen(aInfo2[1,1],64)
             fclose(hh)
          endif
       else
          hh:= 0
       endif
       if hh>0 .and. len(aInfo2)==1 .and. dtos(aInfo1[1,3])+LEFT(aInfo1[1,4],5)<=dtos(aInfo2[1,3])+LEFT(aInfo2[1,4],5)
          ldbSetIndex(Index[I])
       else
          Error:= .t.
          If lReindex
             ErrorZ("ESPERE UN MOMENTO","SE DETECTO CORRUPCION EN","ARCHIVO DE INDICES")
             xindi:= Bases->(FieldPos('Indice'+AllTrim(Str(i,2))))
             if !empty(xindi)
                xindi:= bases->(AllTrim(FieldGet(xindi)))
                while .t.
                   aInfo1:= directory(db+if('.'$db,'','.DBF'),'H')
                   aInfo2:= directory(Index[I]+if('.'$Index[I],'',INDEXEXT()),'H')
                   if len(aInfo2)==1
                      //agrego 10 minutos a la fecha del indice
                      nuevahora:= ntot(incTime(val(substr(aInfo2[1,4],1,2)+'.'+substr(aInfo2[1,4],4,2)),10))
                      if val(left(nuevahora,2))<val(left(aInfo2[1,4],2))
                         aInfo2[1,3]:= aInfo2[1,3]+1
                         aInfo2[1,4]:= nuevahora
                      endif
                   endif
                   if len(aInfo2)==1 .and. dtos(aInfo1[1,3])+LEFT(aInfo1[1,4],5)<=dtos(aInfo2[1,3])+LEFT(aInfo2[1,4],5)
                      exit
                   endif
                   hh:= fopen(bases->(alltrim(camino))+xindi,16)
                   if hh>0 .or. !file(bases->(alltrim(camino))+xindi)
                     fclose(hh)
                     __clave:= bases->(AllTrim(FieldGet(FieldPos('Clave'+AllTrim(Str(i,2))))))
                     INDEX ON &__clave To (bases->(alltrim(camino))+xindi) Eval {|| xSay(xindi,maxrow(),1),Work()} Every LastRec()/10
                     DBCOMMIT()
                     exit
                   else
                     ErrorZ("ESPERE UN MOMENTO","ARCHIVO "+XINDI+" BLOQUEADO","POR OTRO USUARIO")
                     Inkey(2)
                     Loop
                   endif
                enddo
                Exit
             EndIf
          Else
             ErrorZ("ESPERE UN MOMENTO","SE DETECTO CORRUPCION EN","ARCHIVO DE INDICES")
             while .t.
                aInfo1:= directory(db+if('.'$db,'','.DBF'),'H')
                aInfo2:= directory(Index[I]+if('.'$Index[I],'',INDEXEXT()),'H')
                if len(aInfo2)==1
                   //agrego 10 minutos a la fecha del indice
                   nuevahora:= ntot(incTime(val(substr(aInfo2[1,4],1,2)+'.'+substr(aInfo2[1,4],4,2)),10))
                   if val(left(nuevahora,2))<val(left(aInfo2[1,4],2))
                      aInfo2[1,3]:= aInfo2[1,3]+1
                      aInfo2[1,4]:= nuevahora
                   endif
                endif
                if len(aInfo2)==1 .and. dtos(aInfo1[1,3])+LEFT(aInfo1[1,4],5)<=dtos(aInfo2[1,3])+LEFT(aInfo2[1,4],5)
                   exit
                endif
                if len(aInfo2)==0
                   ERROR("ARCHIVO INDICE NO SE ENCUENTRA","HAGA INDICES",INDEX[I])
                   COMMIT
                   CLOSE DATA
                   QUIT
                endif
                hh:= fopen(aInfo2[1,1],16)
                if hh>0
                  fclose(hh)
                  ldbSetIndex(Index[I])
                  __clave:= IndexKey(I)
                  INDEX ON &__clave To (Index[I]) Eval {|| xSay(Index[I],maxrow(),1),Work()} Every LastRec()/10
                  DBCOMMIT()
                  exit
                else
                  ErrorZ("ESPERE UN MOMENTO","ARCHIVO "+Index[I]+" BLOQUEADO","POR OTRO USUARIO")
                  Inkey(2)
                  Loop
                endif
             enddo
             Exit
          Endif
       endif
   EndFor
EndDo
Restore Screen From Scr
Return


*
********************************************** SECCION CONVERSION ******************
* RUTINAS DE CONVERSION



********
Function SecToStr(sec)
* Sirve para transformar segundos en minutos y segundos
* retorna un string de 18 con nn min ss.cc seg
local rta:= '',xmin,xsec,xcen
xmin:= int(sec/60)
xsec:= round(sec-(xmin*60),2)
rta:= PadR(AllTrim(Str(xMin,10))+' min '+AllTrim(Str(xSec,5,2))+' sec',18)
Return rta

**********

Function _Str(N,L,D)
* Si N=0 retorna espacios; sirve para aquellos listados que cuando el valor es
* cero no se muestre nada.
Local Rta
If L=Nil .and. D=Nil
   Rta:=Str(N)
ElseIf L<>Nil .and. D=Nil
   Rta:=Str(N,L)
Else
   Rta:=Str(N,L,D)
Endif
Return If(N=0,Space(Len(Rta)),Rta)

**********

*
********************************************** SECCION AYUDA ***********
* RUTINAS DE AYUDAS

Function nPickLst(aSele,rowini,colini)
Local scr:= SaveScreen()
local nIni,nVen,op,i,alto,L
local aRta:= {}
ifnil(@rowini,1)
ifnil(@colini,1)
alto:=   Min(maxRow()-RowIni-2,len(aSele))
l:= maxlen(aSele)+3
nIni:= 1
nVen:= 1
nRecu( rowIni-1, colini, rowIni+Alto+1 , colini+l )
While .T.
   if nIni<=Round(alto/2,0)
      nVen:= nIni-1
   else
      nVen:= Round(alto/2,0)
   endif
   op:= aChoice( rowIni, colini+1, rowIni+Alto , colini+l-1 ,aSele, , , nIni,nVen)
   if op==0
      exit
   else
      if Right(aSele[Op],1)=='v'
         aSele[Op]:= Left(aSele[op],Len(aSele[op])-1)+' '
      else
         aSele[Op]:= Left(aSele[op],Len(aSele[op])-1)+'v'
      endif
      nIni:= op+1
      if nIni>len(aSele)
         nIni:= len(aSele)
      endif
   endif
EndDo
For op:= 1 to len(aSele)
   if Right(aSele[Op],1)=='v'
      aAdd(aRta,op)
   endif
EndFor
Restore Screen From Scr
Return aRta

Function VerArray(Array,Opci,Fil,Col,ArrayRet)

/*
ARRAY---->Array de cadenas : Son las diferentes opciones.
OPCI----->Numero :Si se le pasa OPCI va a devolver un valor logico
          .t. si lo que se selecciono es igual a OPCI
          .f.  si lo que se selecciono no es igual a OPCI
          Si no se le pasa OPCI devuelve un nro. que indica la posicion de la
          opcion seleccionada o 0 si se apreto ESC.
          El nro de seleccion se pasara al KEYBOARD.
FILA----->Es la fila de la esquina superior izquierda de la caja.
COL------>Es la columna de la esquina superior izquierda de la caja.
          Si no se le pasa (o son incorrectos) FIL o COL se ubicara en la
          esquina inferior derecha de la pantalla.
ArrayRet->Array de retornos : Es lo que nos retornara en el buffer del
          teclado, si no se pasa retornara el nro. de opcion seleccionada.

Ej: Iva:=0
    @10,10 Say 'Ingrese Iva:' Get Iva Picture '9'
             Valid VerArray({'R.I.','R.N.I.','N.R.','C.F.},Iva)
*/
Local Rta:=0, Ancho:=MaxLen(Array),Largo:=Len(Array),Rta2
Local Pant:=SaveScreen(),ColorAnt:=Set(_SET_COLOR,nGetColor(10))

If Opci=Nil .or. If(ArrayRet=Nil,!Rangos(Opci,1,Largo),AScan(ArrayRet,Opci)=0)
  If Fil=Nil .or. Largo+Fil+2>=MaxRow()
    Fil:=MaxRow()-Largo-3
  EndIf
  If Col=Nil .or. Ancho+Col+2>=MaxCol()
    Col:=MaxCol()-Ancho-3
  EndIf
  Cajas(Fil,Col,Fil+Largo+1,Col+AnCho+1)
  Rta:=Achoice(Fil+1,Col+1,Fil+Largo,Col+Ancho,Array,,"VA_Func")
  If ArrayRet=Nil
     KeyBoard Chr(K_CTRL_U)+ATrimNum(Rta)
  elseIf Rta<>0
     KeyBoard Chr(K_CTRL_U)+AllTrim(XtoS(ArrayRet[Rta]))
  EndIf
  Restore Screen From Pant
  If Opci=Nil
     Rta2:=If(ArrayRet=Nil.or.Rta=0,Rta,ArrayRet[Rta])+Chr(K_ENTER)
  else
     Rta2:=If(ArrayRet=Nil,Rta=Opci,AScan(ArrayRet,Opci)<>0).and.!Empty(Rta)
  EndIf
Else
  Rta2:=.t.
EndIf
Set(_SET_COLOR,ColorAnt)
Return Rta2

**********

Function VA_Func(Modo,Elem,Fila)
Local Rta:=AC_CONT,Tecla:=LastKey()
If Modo=AC_IDLE                         // Inactivo
ElseIf Modo=AC_HITTOP.and.Tecla=K_UP
   Keyboard(Chr(K_CTRL_END))
ElseIf Modo=AC_HITBOTTOM.and.Tecla=K_DOWN
   Keyboard(Chr(K_CTRL_HOME))
ElseIf Modo=AC_EXCEPT
   If Tecla=K_RETURN
      Rta:=AC_SELECT
   ElseIf Tecla=K_ESC
      Rta:=AC_ABORT
   Else
      Keyboard(Chr(K_RETURN))
      Rta:=AC_GOTO
   EndIf
EndIf
Return Rta

**********

Function CmpGraba(cBusq,Campo,nOrder,lSoft,noMove,NuevoValor,Agrega)

/* Esta funcion se posiciona y reemplaza un campo por un nuevo valor
   cBusq:=Clave a buscar
   Campo:=Campo a reemplazar
   nOrder:=Orden de la b�squeda
   lSoft:=Modo de la busqueda blanda o dura
   noMove:=Si vuelve al reg. que estaba antes de la busqueda
   Agrega:=Si no encuentra lo buscado y agrega es .t. se agregara un
           nuevo registro reemplazando Campo with NuevoValor.
*/

Local nAntOrder:=IndexOrd(),nAntRecno:= RecNo(),Rta
IfNil(@lSoft,.f.)
IfNil(@noMove,.f.)
IfNil(@Agrega,.f.)
If nOrder#Nil
   DbSetOrder(nOrder)
EndIf
Rta:=DbSeek(cBusq,lSoft)
If Campo#Nil .and. NuevoValor#Nil .and. (Rta .or. Agrega)
   If Rta
      nRLock()
   ElseIf Agrega
      nDbAppend()
   EndIf
   Replace &Campo With NuevoValor
   ndbunLock()
EndIf
If nOrder#Nil
   DbSetOrder(nAntOrder)
EndIf
if noMove
   dbGoto(nAntRecno)
endif
Return Rta

**********


*
********************************************** SECCION RED ***********
* FUNCIONES DE RED

*******************************
* Hacen uso de las bases mantenidas por el programa SEGURO
* .fe.1/95

Function lNetName()
local rta:= getenv("DISPLAY")
local poruser:= .f.
/*
if empty(alltrim(rta))
   poruser:= .t.
else
   rta:= strtran(rta,"localhost","")
   if at(':',rta)>0
      rta:= substr(rta,at(':',rta))
   endif
   poruser:= val(substr(rta,2))>=1000
endif
*/
poruser:= .t.
if poruser
   //estoy conectado por NX
   //tomar rta del usuario
   usr:= alltrim(upper(getenv("USER")))
   do case
   case usr=="MATILDE"
      rta:= ":1.0"
   case usr=="WS1"
      rta:= ":31.0" //este lo usa cesar
   case usr=="WS2"
      rta:= ":2.0"
   case usr=="WS3"
      rta:= ":3.0"
   case usr=="WS4"
      rta:= ":4.0"
   case usr=="WS5"
      rta:= ":5.0"
   case usr=="WS6"
      rta:= ":6.0"
   case usr=="WS7"
      rta:= ":7.0"
   case usr=="WS8"
      rta:= ":8.0"
   case usr=="WS9"
      rta:= ":9.0"
   case usr=="CONTADOR"
      rta:= ":10.0"
   case usr=="CONTADOR2"
      rta:= ":10.0"
   case usr=="WS10"
      rta:= ":30.0" //este no lo usa nadie
   case usr=="WS11"
      rta:= ":11.0"
   case usr=="WS12"
      rta:= ":12.0"
   case usr=="WS13"
      rta:= ":13.0"
   case usr=="ROMAN"
      rta:= ":14.0"
   case usr=="NOTEBOOK"
      rta:= ":15.0"
   case usr=="RODRIGO"
      rta:= ":16.0"
   case usr=="SUC4"
      rta:= ":21.0"
   case usr=="SUC4_1"
      rta:= ":22.0"
   case usr=="SUC4_2"
      rta:= ":23.0"
   case usr=="SUC4_3"
      rta:= ":24.0"
   endcase
endif
RETURN rta


************
Function n_Login(row,col,msg)
* sirve para hacer un logout/login falso o sea que las funciones de red
* del prg. nos van a retornar un usuario cuya password es pss
*
*
Local pss:= Space(10)
Local GetList:= {}
Local pr,pc,oc,scr:= saveScreen()
pr:= row()
pc:= col()
oc:= SetCursor(1)
ifnil(@row,10)
ifnil(@col,10)
if msg==nil
   nRecu(row,col,row+2,col+30)
else
   nRecu(row-2,col,row+2,col+30,msg)
endif
xcount:= 0
@ row+1,col+1 say "Operador:" color nGetColor(6) get pss Picture "@K!" color "X" valid {|| xcount++,xx:= n_ReLogin(n_Pass2ID(allTrim(pss))),if(!xx,ErrorClave(@xCount),nil),xx}
Read
Restore Screen From Scr
SetCursor(oc)
setpos(pr,pc)
return lastkey()!=27

Procedure ErrorClave(x)
local aux:= 0
local sdevi,scons,sprin,sfile,i,xx
if x>=3
   Beep_Error()
   Error("Llame al supervisor para desbloquear la clave")

   if !GetClave("#35")
      Error("Fallo en desbloqueo","El programa sera cerrado")

      if type('settext()')=='UI'
         xx:= &('settext()')
         set(_SET_CONSOLE,.t.)
      endif
      sdevi:= Set(_SET_DEVICE,"PRINTER")
      scons:= Set(_SET_CONSOLE,.f.)
      sprin:= Set(_SET_PRINTER,.t.)
      sfile:= Set(_SET_PRINTFILE,"Error.Doc",.t.)
      qOut('Fecha:',myDate(),'Hora:',time(),"Estacion:",lnetname())
      qOut('Descripcion.: Error en password - Programa cerrado por no desbloquearse')
      qOut('Operacion...: Password')
      i := 2
      while ( !Empty(ProcName(i)) )
              qOut("Llamado por", Trim(ProcName(i)) + ;
                      "(" + AllTrim(Str(ProcLine(i))) + ")  ")
              i++
      end
      qOut(Replicate('-',80))
      Set(_SET_DEVICE,sdevi)
      Set(_SET_CONSOLE,scons)
      Set(_SET_PRINTER,sprin)
      Set(_SET_PRINTFILE,sfile,.t.)
      Set(_SET_CONSOLE,.T.)
      Set(_SET_PRINTER,.F.)
      Set(_SET_PRINTFILE,'')
      dbCommitAll()
      close data
      quit
   endif
   if type('settext()')=='UI'
      xx:= &('settext()')
      set(_SET_CONSOLE,.t.)
   endif
   sdevi:= Set(_SET_DEVICE,"PRINTER")
   scons:= Set(_SET_CONSOLE,.f.)
   sprin:= Set(_SET_PRINTER,.t.)
   sfile:= Set(_SET_PRINTFILE,"Error.Doc",.t.)
   qOut('Fecha:',myDate(),'Hora:',time(),"Estacion:",lnetname())
   qOut('Descripcion.: Error en password')
   qOut('Operacion...: Password')
   i := 2
   while ( !Empty(ProcName(i)) )
           qOut("Llamado por", Trim(ProcName(i)) + ;
                   "(" + AllTrim(Str(ProcLine(i))) + ")  ")
           i++
   end
   qOut(Replicate('-',80))
   Set(_SET_DEVICE,sdevi)
   Set(_SET_CONSOLE,scons)
   Set(_SET_PRINTER,sprin)
   Set(_SET_PRINTFILE,sfile,.t.)
   Set(_SET_CONSOLE,.T.)
   Set(_SET_PRINTER,.F.)
   Set(_SET_PRINTFILE,'')
   x:= 0
else
   Beep_Error()
endif
return
****************
Function Autorizado(Grupo,lRegistra)
* retorna .T. o .F. segun el usuario pertenezca al Grupo o no
* Si lRegistra=.t., registra la pila de llamada en la base n_AutReg
* Grupo es un string
local glista,i,g,hallado,s,grp,gru
local un:= ""
hallado=.f.
sl=select()
if valtype(Grupo)=="A"
   l_user=n_UserID()
   un:= n_whoami(l_user)
   For gru:= 1 to len(Grupo)
      if alltrim(Grupo[gru])==alltrim(un)
	hallado:= .t.
      else
        grp:=n_GetGCod(Grupo[gru])
        SetOpenIndex(.f.)
        nuse(_sourcedbf+"/login/seg/N_perten",{_sourcedbf+"/login/seg/n_Perte1"},.t.,.t.,,"N_Perten")
        SetOpenIndex(.t.)
        hallado:=N_Perten->(CmpReturn(str(grp,4)+l_user,,1))
        if !hallado
            grp:=n_GetGCod("EXTRASUP")
            hallado:=N_Perten->(CmpReturn(str(grp,4)+l_user,,1))
        endif
        nuse()
      endif
      if hallado
	exit
      endif
   EndFor
else
   l_user=n_UserID()
   un:= n_whoami(l_user)
   if alltrim(Grupo)==alltrim(un)
        hallado:= .t.
   else
	grp:=n_GetGCod(Grupo)
	SetOpenIndex(.f.)
	nuse(_sourcedbf+"/login/seg/N_perten",{_sourcedbf+"/login/seg/n_Perte1"},.t.,.t.,,"N_Perten")
	SetOpenIndex(.t.)
	hallado:=N_Perten->(CmpReturn(str(grp,4)+l_user,,1))
	if !hallado
    	    grp:=n_GetGCod("EXTRASUP")
    	    hallado:=N_Perten->(CmpReturn(str(grp,4)+l_user,,1))
	endif
	nuse()
   endif
endif
if hallado
 if !(lregistra==nil) .and. if(valtype(lregistra)="L",lregistra!=.f.,.t.)
   i:=2
   s:=procname(1)
   do while !(procname(i)=="")
     s+="�"+procname(i)
     i++
   enddo
   if Valtype(lregistra)#"L"
        s:=xtos(lregistra)+":"+s
   endif
   s:=left(s,64)
   SetOpenIndex(.f.)
   nuse(_sourcedbf+"/login/seg/n_AutReg",{_sourcedbf+"/login/seg/n_AutRe1"},.t.,.t.,,"n_AutReg")
   SetOpenIndex(.t.)
   ndbappend()
   replace n_AutReg->numero with n_GetSession(),;
           n_AutReg->pila with s
   ndbunLock()
   nuse()
 endif
endif
select (sl)
return hallado

Function n_UserID()
* devuelve el UserID del usuario actual
local sl,p_stat
if _N_USERID<>NIL
   return _N_USERID
endif
return ""
/*
sl=select()
p_stat:=lnetname() // suponiendo que machine=P_Station...
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_Estacn",{_sourcedbf+"/login/seg/n_estac1"},.t.,.t.,,"N_Estacn")
SetOpenIndex(.t.)
l_user:=N_Estacn->(CmpReturn(p_stat,{||usuario},1))
if len(alltrim(l_user))<8
   error("Problema de seguridad 1 (n_UserId)")
   l_user:=""
endif
nuse()
select (sl)
_N_USERID:= l_user
Return l_user
*/

Function n_WhoAmI(cUserID)
* devuelve el Login Name del usuario actual
* cUserID -> nil usuario actual sino quien es cUserID
local nus,nom
if cUserID==Nil
   nus=n_UserId()
else
   nus:=cUserID
endif
sl=select()
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_User",{_sourcedbf+"/login/seg/n_user1"},.t.,.t.,,"N_User")
SetOpenIndex(.t.)
nom:=alltrim(N_User->(CmpReturn(nus,{||login},1)))
nuse()
select (sl)
Return nom

Function n_GetGCod(grupo)
* devuelve el codigo (numerico) del grupo a partir del nombre
local g,grp,sl,hallado:=.f.
g=alltrim(Upper(Grupo))
sl=select()
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_Grupos",{_sourcedbf+"/login/seg/n_grupo2"},.t.,.t.,,"N_Grupos")
SetOpenIndex(.t.)
grp:=val(N_Grupos->(CmpReturn(g,{||codigo},1))) //correc 1 antes 2
nuse()
select (sl)
return grp

Function n_GetGNom(cod)
* devuelve el nombre del grupo a partir del codigo
sl=select()
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_Grupos",{_sourcedbf+"/login/seg/n_grupo1"},.t.,.t.,,"N_Grupos")
SetOpenIndex(.t.)
nom:=N_Grupos->(CmpReturn(cod,{||nombre},1))
nuse()
select (sl)
return nom

Function n_GetPsswd()
* devuelve el password del usuario actual
sl=select()
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_User",{_sourcedbf+"/login/seg/n_user1"},.t.,.t.,,"N_User")
SetOpenIndex(.t.)
psswd:=alltrim(N_User->(CmpReturn(n_UserID(),{||password},1)))
nuse()
select (sl)
if psswd==""
   error("Problema de seguridad 2 (n_GetPsswd)")
   return "zzzz"
endif
if right(psswd,2)=chr(133)+chr(134)
         psswd=""
       else
         psswd=crip(psswd)
endif
return psswd

Function n_Pass2ID(pss)
* devuelve el User ID de una password
local encontro:=.f.,rta
sl=select()
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_User",{_sourcedbf+"/login/seg/n_user1"},.t.,.t.,,"N_User")
SetOpenIndex(.t.)
rta:=""
do while !eof()
   psswd:=alltrim(N_User->password)
   if !(empty(psswd) .or. psswd=="FALSE")
      if right(psswd,2)=chr(133)+chr(134)
         psswd=""
      else
         psswd=crip(psswd)
      endif
      if psswd==pss
         rta:=n_User->Usuario
         exit
      endif
   endif
   skip
enddo
nuse()
select (sl)
return rta


Function n_VeriPsswd(pass)
* Verifica si el usuario actual posee el password pass
return pass==n_GetPsswd()

Function n_GetSession()
* Devuelve el n�mero de la sesion actual
sl=select()
p_stat:=lnetname() // suponiendo que machine=P_Station...
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_Estacn",{_sourcedbf+"/login/seg/n_estac1"},.t.,.t.,,"N_Estacn")
SetOpenIndex(.t.)
num:=val(N_Estacn->(CmpReturn(p_stat,{||numero},1)))
if num<=0
        error("Problema de seguridad 3 (n_GetSession)")
        num:=0
endif
nuse()
select (sl)
return num

/*
Function n_ReLogin(usID)
* efectua un falso logout/login del usuario usID
* devuelve .t. o .f. segun tenga exito o no
local rta,sl:=select()
if usID==""
   return .f.
endif
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_User",{_sourcedbf+"/login/seg/n_user1",_sourcedbf+"/login/seg/n_user2"},.t.,.t.,,"N_User")
SetOpenIndex(.t.)
if !N_User->(CmpReturn(usID,,1))
   n_User->(nuse())
   select (sl)
   return .f.
endif
n_User->(nuse())
rta:=reA_Station("O",n_UserID())
if rta
   rta:=reA_Station("I",usID)
endif
return rta
*/

Function n_ReLogin(usID)
* efectua un falso logout/login del usuario usID
* devuelve .t. o .f. segun tenga exito o no
local rta,sl:=select()
if usID==""
   return .f.
endif
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_User",{_sourcedbf+"/login/seg/n_user1",_sourcedbf+"/login/seg/n_user2"},.t.,.t.,,"N_User")
SetOpenIndex(.t.)
if !N_User->(CmpReturn(usID,,1))
   n_User->(nuse())
   select (sl)
   _N_UserId:= Nil
   return .f.
endif
_N_UserId:= usId
n_User->(nuse())
return .t.
/*
rta:=reA_Station("O",n_UserID())
if rta
   rta:=reA_Station("I",usID)
endif
return rta
*/

static Procedure ReA_Station(log,usID)
* reactualiza la estacion actual registrando el logout/login de un usuario
* log: "I" (login) , "O" (logout)
* usID: un UserId valido (registrado por SEGURO)
local sl:=select()
p_stat:=lnetname() // suponiendo que machine=P_Station...
SetOpenIndex(.f.)
nuse(_sourcedbf+"/login/seg/N_Estacn",{_sourcedbf+"/login/seg/n_estac1",_sourcedbf+"/login/seg/n_estac2",_sourcedbf+"/login/seg/n_estac3"},.t.,.t.,,"N_Estacn")
SetOpenIndex(.t.)
 if !n_Estacn->(Cmpreturn(p_stat,,1))
    n_Estacn->(nuse())
    select (sl)
    return .f.
 endif
 if log="O"
    if !rereglog("O",usID)
      n_Estacn->(nuse())
      select (sl)
      return .f.
    endif
 endif
 n_Estacn->(nrlock())
 replace n_Estacn->usuario with usID
 replace n_Estacn->modfecha with myDate(),n_Estacn->modtime with time()
 n_Estacn->(ndbunLock())
 _N_USERID:= usID
 if log="I"
    if !rereglog("I",usID)
       n_Estacn->(nUse())
       select (sl)
       return .f.
    endif
 endif
n_Estacn->(nUse())
select (sl)
return .t.

static Procedure reRegLog(tipo,usID)
* registra un Logout o Login en las bases de datos de SEGURO
local nr,ifecha,ihora,ofecha,ohora,sl:=select()
  p_stat:=lnetname() // suponiendo que machine=P_Station...
  SetOpenIndex(.f.)
  nuse(_sourcedbf+"/login/seg/N_Param",,.t.,.t.,,"N_Param")
  SetOpenIndex(.t.)
  nr:=n_Param->ultlog
  ifecha:=myDate()
  ihora:=time()
  ofecha:=myDate()
  ohora:=time()
 if !n_Estacn->(Cmpreturn(p_stat,,1))
   error("Problema de seguridad 3 (reRegLog)")
   n_Param->(nuse())
   select (sl)
   return .f.
 endif
 if tipo="I"
    n_Param->(nrlock())
    nr++
    replace N_Param->ultlog with nr
    n_Param->(ndbunLock())
    n_Estacn->(nrlock())
    ofecha:=ctod("  /  /  ")
    ohora:="     "
    replace n_Estacn->hora with ihora,n_Estacn->fecha with ifecha,;
            n_Estacn->outfec with ofecha,n_Estacn->outhora with ohora,n_Estacn->numero with nr
    n_Estacn->(ndbunLock())
 elseif tipo="O"
         n_Estacn->(nrlock())
         replace n_Estacn->outfec with ofecha,n_Estacn->outhora with ohora
         ihora:=n_Estacn->hora
         ifecha:=n_Estacn->Fecha
         nr:=n_Estacn->numero
         n_Estacn->(ndbunLock())
 endif
 select n_Param
 nuse()
 select (sl)
return .t.



*
********************************************** SECCION FUERAVIE ***********
* RUTINAS ANTIGUAS, ex- FUERAVIE.PRG
*
*      !!!!!  N O  U S A R  !!!!!!
* (existen rutinas nuevas que las reemplazan)
*

PROCEDURE ventana
  PARAMETERS l1_,c1_,l2_,c2_
  PRIVATE i,j
  j = 0
  @ l1_,c1_ CLEAR TO l2_,c2_
  @ l1_,c1_ TO l2_,c2_
  FOR i = l1_ TO l2_-1
    j = j + 1
    @ l1_+j,c2_+1 SAY '�'
  NEXT
  @ l2_+1,c1_+2 SAY REPLICATE('�',c2_-c1_)
RETURN

**************************

FUNCTION ATrimNum(X)

RETURN ALLTRIM(STR(X))

**************************

PROCEDURE seteo

SAVE SCREEN TO ven09
elec=1
DO WHILE .T.
    @ 23,01 CLEAR TO 23,78
    opc=1
    RCONFIR('Salida por: ','Pantalla,Impresora',opc,2,23,02)
    DO CASE
        CASE opc = 1
            iniciar=.T.
            EXIT
        CASE opc = 2
            iniciar=.F.
            EXIT
    ENDCASE
    IF LASTKEY()=27
        EXIT
    ENDIF
ENDDO
REST SCREEN FROM ven09
RETURN

*************************
FUNCTION negrita
PARAMETER cadena

IF iniciar
   RETURN(cadena)
ELSE
   RETURN(CHR(14)+CHR(15)+cadena+CHR(18)+CHR(20))
ENDIF
RETURN(.t.)

*******************************
PROCEDURE impresora

SAVE SCREEN TO pantimpr
DO WHILE .T.
     @ 18,21 CLEAR TO 22,48
     @ 18,21 TO 22,48
     @ 20,23 SAY 'Prepare la impresora...'
     nINKEY(0)
     IF !ISPRINTER()
        @ 19,22 CLEAR TO 21,47
        @ 19,28 SAY '! ATENCION !'
        @ 21,23 SAY 'IMPRESORA FUERA DE LINEA'
        nINKEY(0)
        LOOP
    ELSE
        @ 19,22 CLEAR TO 21,47
        @ 20,27 SAY 'Imprimiendo...'
        EXIT
    ENDIF
ENDDO
RESTORE SCREEN FROM pantimpr
RETURN

**** RCONFIR : RUTINA DE CONFIRMACION GENERAL. ****
PROCEDURE rconfir
   PARAMETERS ven_,vop_,var_,sal_,fi_,col_
   local prevColor
   PRIVATE in_,maxlen_,tit_
   DECLARE opcion_[15], ifsn_[15]
   STORE 0 TO in_,maxlen_
   STORE SPACE(33) TO tit_
   vop_ = vop_ + ','
   fi_ = IF(TYPE('fi_') = 'U',22,fi_)
   col_ = IF(TYPE('col_') = 'U',34-((len(vop_)+len(ven_))/2),col_)
   DO WHILE AT (',',vop_) > 0
      in_ = in_ + 1
      opcion_[in_] = LEFT(vop_,AT (',',vop_) - 1)
      maxlen_ = MAX ( maxlen_ , LEN(opcion_[in_]) )
      vop_ = STUFF (vop_, 1 , AT (',',vop_) , '' )
   ENDDO
   tit_    = IIF ( LEN(ven_) > 0, ven_ , '' )
   @ fi_,col_ SAY tit_
   IF maxlen_ <= 3
      maxlen_ = 4
   ENDIF
   len2_ = IIF(ROUND((maxlen_ /2),0) > (maxlen_ / 2),ROUND((maxlen_/2),0)-1,ROUND(maxlen_/2,0))
   prevColor:= SETCOLOR("W+")
   FOR i_ = 1 TO in_
      xlen2_ = IIF(ROUND((LEN(opcion_[i_]) /2),0) > (LEN(opcion_[i_]) / 2),ROUND((LEN(opcion_[i_])/2),0),ROUND(LEN(opcion_[i_])/2,0))
      aux_  = SPACE(len2_ - xlen2_ ) + opcion_[i_] + SPACE(maxlen_ - (LEN(opcion_[i_]) + (len2_ - xlen2_)))
      @ fi_,col() PROMPT aux_
      IF i_ <> in_
         @ fi_,col() SAY ' '
      ENDIF
   NEXT i_
   MENU TO var_
   SetColor(prevColor)
   IF var_ = 0 .AND. TYPE('sal_') = 'N'
      var_ = sal_
   ENDIF
RETURN


**************************
PROCEDURE inicio

IF iniciar=.T.
   SET DEVICE TO PRINT
   SET PRINTER TO lst.txt
ELSE
   impresora()
   retorno=.F.
   IF LASTKEY()=27
      retorno=.T.
      RETURN
   ENDIF
   @ 23,01 CLEAR TO 23,78
   @ 23,01 SAY "Imprimiendo ....." color "W+*"
   SET DEVICE TO PRINT
   SETPRC(00,00)
ENDIF


*****************************
FUNCTION txt

PARAMETER x1,y1,x2,y2,long

fila=0
IF iniciar
   @ fila+1,00 SAY CHR(26)
   SET PRINTER TO
   SET DEVICE TO SCREEN
   mostrar=MEMOREAD("lst.txt")
*   SAVE SCREEN TO panta10
   @ x1,y1 CLEAR TO x2,y2
   IF PCOUNT()=5
      mostrar=MEMOEDIT(mostrar,x1,y1,x2,y2,.F.,"func",long)
   ELSE
      long=80
      mostrar=MEMOEDIT(mostrar,x1,y1,x2,y2,.F.,"func",long)
   ENDIF
   @ x1,y1 CLEAR TO x2,y2
ELSE
   SET DEVICE TO SCREEN
   @ 23,01 SAY "IMPRESION FINALIZADA..." color "W+"
   nInkey(2)
ENDIF
RETURN(.T.)


****************************
Function Alta_Asiento(aDatos,emp1,fec,expli,AbreBases,DirBases)

*  Rutina para agregar asientos automaticos
*
*  aDatos[x,1] -> Cuenta Contable
*  aDatos[x,2] -> Debe
*  aDatos[x,3] -> Haber
*  aDatos[x,4] -> Cuenta Caja
*  emp1 -> empresa codigo (char de 3)
*  fec -> fecha del asiento
*  expli -> nota exlicativa
*  AbreBases -> .t. si abre las bases mae_emp, mae_cuen y mae_diar.
*  DirBases -> Directorio donde se encuentran las bases.
*
Local Ca:= Select(),xxSaldo:= 0

ifNil(@AbreBases,.f.)
ifNil(@DirBases,"")

if AbreBases
   SetOpenIndex(.f.)
   Select 150
   nUse(DirBases+"mae_Emp",{DirBases+"em_codigo",DirBases+"em_denom"},.t.)
   Select 151
   nUse(DirBases+"mae_cuen",{DirBases+"mccaja",DirBases+"mccodigo",DirBases+"mcdenom"},.t.)
   Select 152
   nUse(DirBases+"mae_diar",{DirBases+"mdasiento",DirBases+"mdfecha",DirBases+"mdcuenta",DirBases+"mdfecasien"},.t.)
   Select 153
   SetOpenIndex(.t.)
endif
mae_emp->(cmpreturn(emp1,,1,.f.))
mae_emp->(nrlock())
asien=mae_emp->(em_asiento)+1
//primero controlo si existen todas las cuentas
for i:= 1 to len(adatos)
   if !empty(round(adatos[i,2]+adatos[i,3],2))
      xcuenta:= ""
      xctacaja:= 0
      if empty(aDatos[I,1]) .and. empty(aDatos[I,4])
         xcuenta:= "01.01.01.00.00.00" //cuenta caja
         xctaCaja:= ""
      else
         if !empty(aDatos[I,1])
            xcuenta:= aDatos[I,1]
            if mae_cuen->(cmpReturn(emp1+aDatos[I,1],,2,.f.))
               xcuenta:= mae_cuen->mc_codigo
               xctacaja:= mae_cuen->mc_caja
            else
               xcuenta:= ""
            endif
         else
            if mae_cuen->(cmpReturn(emp1+PadR(AllTrim(Str(aDatos[I,4])),3),,1,.f.))
               xcuenta:= mae_cuen->mc_codigo
               xctacaja:= mae_cuen->mc_caja
            endif
         endif
      endif
      if empty(xcuenta)
         error("ASIENTO N�"+STR(ASIEN,5),"CON ERRORES (2)")
         mae_emp->(ndbunLock())
         if abreBases
            (150)->(nUse())
            (151)->(nUse())
            (152)->(nUse())
         endif
         Select (ca)
         return
      endif
   endif
   xxsaldo+= aDatos[i,2]-adatos[i,3]
endfor
//segundo si balancea
if abs(round(xxSaldo,2))>0.01
   error("ASIENTO N�"+STR(ASIEN,5),"CON ERRORES (3)")
   mae_emp->(ndbunLock())
   if abreBases
      (150)->(nUse())
      (151)->(nUse())
      (152)->(nUse())
   endif
   Select (ca)
   return
endif
//tercero grabo
replace mae_emp->em_asiento with mae_emp->em_asiento+1
mae_emp->(ndbunLock())
for i:= 1 to len(adatos)
   if !empty(round(adatos[i,2]+adatos[i,3],2))
      xcuenta:= ""
      xctacaja:= 0
      if empty(aDatos[I,1]) .and. empty(aDatos[I,4])
         xcuenta:= "01.01.01.00.00.00" //cuenta caja
         xctaCaja:= ""
      else
         if !empty(aDatos[I,1])
            xcuenta:= aDatos[I,1]
            if mae_cuen->(cmpReturn(emp1+aDatos[I,1],,2,.f.))
               xcuenta:= mae_cuen->mc_codigo
               xctacaja:= mae_cuen->mc_caja
            else
               xcuenta:= ""
            endif
         else
            if mae_cuen->(cmpReturn(emp1+PadR(AllTrim(Str(aDatos[I,4])),3),,1,.f.))
               xcuenta:= mae_cuen->mc_codigo
               xctacaja:= mae_cuen->mc_caja
            endif
         endif
      endif
      if !empty(xcuenta)
         mae_diar->(ndbappend())
         replace mae_diar->md_empre with emp1,;
                 mae_diar->md_asiento with asien,;
                 mae_diar->md_fecha with fec,;
                 mae_diar->md_cuenta with xcuenta,;
                 mae_diar->md_caja with xctacaja,;
                 mae_diar->md_debe with adatos[i,2],;
                 mae_diar->md_haber with adatos[i,3],;
                 mae_diar->md_explica with expli
         mae_diar->(ndbunLock())
      else
         error("ASIENTO N�"+STR(ASIEN,5),"CON ERRORES (2)")
      endif
   endif
endfor
if abreBases
   (150)->(nUse())
   (151)->(nUse())
   (152)->(nUse())
endif
Select (ca)
return

**********

PROCEDURE cr

@ 22,00 TO 24,79
@ 23,01 SAY "Organizacion & Sistemas - Sarmiento 71 2� Of 8 Cba. Te\Fax\MODEM:242545/254394"
RETURN

**********

PROCEDURE numlet(numero,decimales,long1,long2,long3,fi1,fi2,relleno)
   Local i,linea
   reng1 ='               '
   reng2 = ''
   reng3 = ''
   u2  = 'dos'
   u3  = 'tres'
   u4  = 'cua-tro'
   u5  = 'cin-co'
   u6  = 'seis'
   u7  = 'sie-te'
   u8  = 'o-cho'
   u9  = 'nue-ve'
   u10 = 'diez'
   u11 = 'on-ce'
   u12 = 'do-ce'
   u13 = 'tre-ce'
   u14 = 'ca-tor-ce'
   u15 = 'quin-ce'
   u16 = 'die-si-seis'
   u17 = 'die-si-sie-te'
   u18 = 'die-si-o-cho'
   u19 = 'die-si-nue-ve'
   u20 = 'vein-te'
   u30 = 'trein-ta'
   u40 = 'cua-ren-ta'
   u50 = 'cin-cuen-ta'
   u60 = 'se-sen-ta'
   u70 = 'se-ten-ta'
   u80 = 'o-chen-ta'
   u90 = 'no-ven-ta'
   u200 = 'dos-cien-tos'
   u300 = 'tres-cien-tos'
   u400 = 'cua-tro-cien-tos'
   u500 = 'qui-nien-tos'
   u600 = 'seis-cien-tos'
   u700 = 'se-te-cien-tos'
   u800 = 'o-cho-cien-tos'
   u900 = 'no-ve-cien-tos'
   um3  = 'mi-llon'
   um5  = 'bi-llon'
   SET DECIMAL TO 15
   numero = ROUND(numero,decimales)
   linea  = ''
   IF numero = 0
      i    = 1
      iant = 1.1
   ELSE
      iant = LOG(numero)/LOG(1000) + 1
      i    = INT(iant)
   ENDIF
   numant   = STR(INT(numero),15,0)
   dec      = VAL(STR(numero*1000 - INT(numero)*1000))
   proc1000 = 0
   DO WHILE i > -1
      pr1000ant = proc1000
      IF i > 0
         proceso = VAL(SUBSTR(numant,3*(5-i)+1,3))
      ELSE
         proceso = dec
      ENDIF
      proc1000     = proceso
      IF i > 0 .OR. (i = 0 .AND. decimales = 3)
         proc100   = INT(proc1000/100)*100
         proceso   = proceso - proc100
         proc10    = INT(proceso/10)*10
         proceso   = proceso - proc10
         proc1     = proceso
      ELSE
         proc100   = 0
         proc10    = INT(proceso/100)*10
         proceso   = proceso - proc10*10
         proc1     = INT(proceso/10)
      ENDIF
      DO CASE
         CASE proc100 = 100 .AND. proc10 = 0 .AND. proc1 = 0
            linea = linea + 'cien '
         CASE proc100 = 100 .AND. (proc10 > 0 .OR. proc1 > 0)
            linea = linea + 'cien-to '
         CASE proc100 > 100
            auxc  = TRANSFORM(proc100,'999')
            linea = linea + u&auxc + ' '
      ENDCASE
      DO CASE
         CASE proc10 > 0 .AND. proc10+proc1 < 21
            proc10 = proc10 + proc1
            proc1  = 0
            auxc   = TRANSFORM(proc10,'99')
            linea  = linea + u&auxc + ' '
         CASE proc10 = 20 .AND. proc10+proc1 < 30
            linea  = linea + 'veinti'
         CASE proc10 >= 30
            auxc   = TRANSFORM(proc10,'99')
            linea  = linea + u&auxc + ' '
            IF proc1 > 0
               linea = linea + 'y '
            ENDIF
      ENDCASE
      DO CASE
         CASE proc1 = 1 .AND. i = 1
            linea = linea + 'u-no '
         CASE proc1 = 1 .AND. (proc10+proc100>0 .OR. i<>1)
            linea = linea + 'un '
         CASE proc1 > 1
            auxc  = TRANSFORM(proc1,'9')
            linea = linea + u&auxc + ' '
      ENDCASE
      DO CASE
         CASE proc1000 > 0 .AND. INT(i/2)*2 = i  .AND. i > 1
            linea = linea + 'mil '
         CASE pr1000ant >= 0 .AND. INT(i/2)*2 <> i .AND. i > 1
            auxc = TRANSFORM(i,'9')
            linea = linea + um&auxc
            IF numero > (1000**(i-1))*2 - 1
               linea = linea + '-es '
            ELSE
               linea = linea + ' '
            ENDIF
         CASE i = 1
            IF numero = 0
               linea = linea + 'ce-ro '
            ENDIF
            IF dec > 0
               linea = linea + 'con '
            ELSE
               i = -1
            ENDIF
         CASE i = 0
            IF decimales = 2
               linea = linea + 'cen-ta-vo'
            ELSE
               linea = linea + 'mil-a-vo'
            ENDIF
            IF proc1 > 1 .OR. proc10 > 0 .OR. proc100 > 0
               linea = linea + 's '
            ELSE
               linea = linea + ' '
            ENDIF
      ENDCASE
      i = i - 1
   ENDDO
   linea = reng1 + TRIM(linea)
   linea = linea + REPLICATE(relleno,254-LEN(linea))
   antgui = 0
   DO WHILE AT('-',linea) < long1 .AND. AT('-',linea) > 0
      antgui = AT('-',linea)
      linea = SUBSTR(linea,1,antgui-1)+SUBSTR(linea,antgui+1,LEN(linea)-antgui)
   ENDDO
   i = long1
   letra    = SUBSTR(linea,long1,1)
   posletra = SUBSTR(linea,long1+1,1)
   DO WHILE i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
      i = i - 1
      letra    = SUBSTR(linea,i,1)
      posletra = SUBSTR(linea,i+1,1)
   ENDDO
   DO CASE
      CASE i = antgui
         reng1 = SUBSTR(linea,1,i-1) + '-'
         linea = SUBSTR(linea,LEN(reng1),LEN(linea)-LEN(reng1)+1) + REPLICATE(relleno,254-LEN(linea))
      CASE posletra = ' '
         reng1 = SUBSTR(linea,1,i)
         linea = SUBSTR(linea,LEN(reng1)+2,LEN(linea)-LEN(reng1)-1) + REPLICATE(relleno,254-LEN(linea))
      OTHERWISE
         reng1 = SUBSTR(linea,1,i)
         linea = SUBSTR(linea,LEN(reng1)+1,LEN(linea)-LEN(reng1)) + REPLICATE(relleno,254-LEN(linea))
   ENDCASE
   IF long2 > 0
      antgui = 0
      DO WHILE AT('-',linea) < long2 .AND. AT('-',linea) > 0
         antgui = AT('-',linea)
         linea = SUBSTR(linea,1,antgui-1)+SUBSTR(linea,antgui+1,LEN(linea)-antgui)
      ENDDO
      i = long2
      letra    = SUBSTR(linea,long2,1)
      posletra = SUBSTR(linea,long2+1,1)
      DO WHILE i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
         i = i - 1
         letra    = SUBSTR(linea,i,1)
         posletra = SUBSTR(linea,i+1,1)
      ENDDO
      DO CASE
         CASE i = antgui
            reng2 = SUBSTR(linea,1,i-1) + '-'
            linea = SUBSTR(linea,LEN(reng2),LEN(linea)-LEN(reng2)+1) + REPLICATE(relleno,254-LEN(linea))
         CASE posletra = ' '
            reng2 = SUBSTR(linea,1,i)
            linea = SUBSTR(linea,LEN(reng2)+2,LEN(linea)-LEN(reng2)-1) + REPLICATE(relleno,254-LEN(linea))
         OTHERWISE
            reng2 = SUBSTR(linea,1,i)
            linea = SUBSTR(linea,LEN(reng2)+1,LEN(linea)-LEN(reng2)) + REPLICATE(relleno,254-LEN(linea))
      ENDCASE
   ENDIF
   IF long3 > 0
      antgui = 0
      DO WHILE AT('-',linea) < long3 .AND. AT('-',linea) > 0
         antgui = AT('-',linea)
         linea = SUBSTR(linea,1,antgui-1)+SUBSTR(linea,antgui+1,LEN(linea)-antgui)
      ENDDO
      i = long3
      letra    = SUBSTR(linea,long3,1)
      posletra = SUBSTR(linea,long3+1,1)
      DO WHILE i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
         i = i - 1
         letra    = SUBSTR(linea,i,1)
         posletra = SUBSTR(linea,i+1,1)
      ENDDO
      IF i = antgui
         reng3 = SUBSTR(linea,1,i-1) + '-'
      ELSE
         reng3 = SUBSTR(linea,1,i)
      ENDIF
   ENDIF
   @ fi1,00 SAY reng1
   @ fi2,00 SAY reng2
RETURN

**********

PROCEDURE letnum

   PARAMETERS numero,decimales,long1,long2,long3,fi1,fi2,relleno
   PRIVATE i,fila
*  reng1 = TRIM(reng1) + ' '
*  IF reng1 = ' '
      reng1 ='La Suma de Pesos ....:'
*  ENDIF
   reng2 = ''
   reng3 = ''
   u2  = 'dos'
   u3  = 'tres'
   u4  = 'cua-tro'
   u5  = 'cin-co'
   u6  = 'seis'
   u7  = 'sie-te'
   u8  = 'o-cho'
   u9  = 'nue-ve'
   u10 = 'diez'
   u11 = 'on-ce'
   u12 = 'do-ce'
   u13 = 'tre-ce'
   u14 = 'ca-tor-ce'
   u15 = 'quin-ce'
   u16 = 'die-si-seis'
   u17 = 'die-si-sie-te'
   u18 = 'die-si-o-cho'
   u19 = 'die-si-nue-ve'
   u20 = 'vein-te'
   u30 = 'trein-ta'
   u40 = 'cua-ren-ta'
   u50 = 'cin-cuen-ta'
   u60 = 'se-sen-ta'
   u70 = 'se-ten-ta'
   u80 = 'o-chen-ta'
   u90 = 'no-ven-ta'
   u200 = 'dos-cien-tos'
   u300 = 'tres-cien-tos'
   u400 = 'cua-tro-cien-tos'
   u500 = 'qui-nien-tos'
   u600 = 'seis-cien-tos'
   u700 = 'se-te-cien-tos'
   u800 = 'o-cho-cien-tos'
   u900 = 'no-ve-cien-tos'
   um3  = 'mi-llon'
   um5  = 'bi-llon'
   SET DECIMAL TO 15
   numero = ROUND(numero,decimales)
   fila  = ''
   IF numero = 0
      i    = 1
      iant = 1.1
   ELSE
      iant = LOG(numero)/LOG(1000) + 1
      i    = INT(iant)
   ENDIF
   numant   = STR(INT(numero),15,0)
   dec      = VAL(STR(numero*1000 - INT(numero)*1000))
   proc1000 = 0
   DO WHILE i > -1
      pr1000ant = proc1000
      IF i > 0
         proceso = VAL(SUBSTR(numant,3*(5-i)+1,3))
      ELSE
         proceso = dec
      ENDIF
      proc1000     = proceso
      IF i > 0 .OR. (i = 0 .AND. decimales = 3)
         proc100   = INT(proc1000/100)*100
         proceso   = proceso - proc100
         proc10    = INT(proceso/10)*10
         proceso   = proceso - proc10
         proc1     = proceso
      ELSE
         proc100   = 0
         proc10    = INT(proceso/100)*10
         proceso   = proceso - proc10*10
         proc1     = INT(proceso/10)
      ENDIF
      DO CASE
         CASE proc100 = 100 .AND. proc10 = 0 .AND. proc1 = 0
            fila = fila + 'cien '
         CASE proc100 = 100 .AND. (proc10 > 0 .OR. proc1 > 0)
            fila = fila + 'cien-to '
         CASE proc100 > 100
            auxc  = TRANSFORM(proc100,'999')
            fila = fila + u&auxc + ' '
      ENDCASE
      DO CASE
         CASE proc10 > 0 .AND. proc10+proc1 < 21
            proc10 = proc10 + proc1
            proc1  = 0
            auxc   = TRANSFORM(proc10,'99')
            fila  = fila + u&auxc + ' '
         CASE proc10 = 20 .AND. proc10+proc1 < 30
            fila  = fila + 'veinti'
         CASE proc10 >= 30
            auxc   = TRANSFORM(proc10,'99')
            fila  = fila + u&auxc + ' '
            IF proc1 > 0
               fila = fila + 'y '
            ENDIF
      ENDCASE
      DO CASE
         CASE proc1 = 1 .AND. i = 1
            fila = fila + 'u-no '
         CASE proc1 = 1 .AND. (proc10+proc100>0 .OR. i<>1)
            fila = fila + 'un '
         CASE proc1 > 1
            auxc  = TRANSFORM(proc1,'9')
            fila = fila + u&auxc + ' '
      ENDCASE
      DO CASE
         CASE proc1000 > 0 .AND. INT(i/2)*2 = i  .AND. i > 1
            fila = fila + 'mil '
         CASE pr1000ant >= 0 .AND. INT(i/2)*2 <> i .AND. i > 1
            auxc = TRANSFORM(i,'9')
            fila = fila + um&auxc
            IF numero > (1000**(i-1))*2 - 1
               fila = fila + '-es '
            ELSE
               fila = fila + ' '
            ENDIF
         CASE i = 1
            IF numero = 0
               fila = fila + 'ce-ro '
            ENDIF
            IF dec > 0
               fila = fila + 'con '
            ELSE
               i = -1
            ENDIF
         CASE i = 0
            IF decimales = 2
               fila = fila + 'cen-ta-vo'
            ELSE
               fila = fila + 'mil-a-vo'
            ENDIF
            IF proc1 > 1 .OR. proc10 > 0 .OR. proc100 > 0
               fila = fila + 's '
            ELSE
               fila = fila + ' '
            ENDIF
      ENDCASE
      i = i - 1
   ENDDO
   fila = reng1 + TRIM(fila)
   fila = fila + REPLICATE(relleno,254-LEN(fila))
   antgui = 0
   DO WHILE AT('-',fila) < long1 .AND. AT('-',fila) > 0
      antgui = AT('-',fila)
      fila = SUBSTR(fila,1,antgui-1)+SUBSTR(fila,antgui+1,LEN(fila)-antgui)
   ENDDO
   i = long1
   letra    = SUBSTR(fila,long1,1)
   posletra = SUBSTR(fila,long1+1,1)
   DO WHILE i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
      i = i - 1
      letra    = SUBSTR(fila,i,1)
      posletra = SUBSTR(fila,i+1,1)
   ENDDO
   DO CASE
      CASE i = antgui
         reng1 = SUBSTR(fila,1,i-1) + '-'
         fila = SUBSTR(fila,LEN(reng1),LEN(fila)-LEN(reng1)+1) + REPLICATE(relleno,254-LEN(fila))
      CASE posletra = ' '
         reng1 = SUBSTR(fila,1,i)
         fila = SUBSTR(fila,LEN(reng1)+2,LEN(fila)-LEN(reng1)-1) + REPLICATE(relleno,254-LEN(fila))
      OTHERWISE
         reng1 = SUBSTR(fila,1,i)
         fila = SUBSTR(fila,LEN(reng1)+1,LEN(fila)-LEN(reng1)) + REPLICATE(relleno,254-LEN(fila))
   ENDCASE
   IF long2 > 0
      antgui = 0
      DO WHILE AT('-',fila) < long2 .AND. AT('-',fila) > 0
         antgui = AT('-',fila)
         fila = SUBSTR(fila,1,antgui-1)+SUBSTR(fila,antgui+1,LEN(fila)-antgui)
      ENDDO
      i = long2
      letra    = SUBSTR(fila,long2,1)
      posletra = SUBSTR(fila,long2+1,1)
      DO WHILE i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
         i = i - 1
         letra    = SUBSTR(fila,i,1)
         posletra = SUBSTR(fila,i+1,1)
      ENDDO
      DO CASE
         CASE i = antgui
            reng2 = SUBSTR(fila,1,i-1) + '-'
            fila = SUBSTR(fila,LEN(reng2),LEN(fila)-LEN(reng2)+1) + REPLICATE(relleno,254-LEN(fila))
         CASE posletra = ' '
            reng2 = SUBSTR(fila,1,i)
            fila = SUBSTR(fila,LEN(reng2)+2,LEN(fila)-LEN(reng2)-1) + REPLICATE(relleno,254-LEN(fila))
         OTHERWISE
            reng2 = SUBSTR(fila,1,i)
            fila = SUBSTR(fila,LEN(reng2)+1,LEN(fila)-LEN(reng2)) + REPLICATE(relleno,254-LEN(fila))
      ENDCASE
   ENDIF
   IF long3 > 0
      antgui = 0
      DO WHILE AT('-',fila) < long3 .AND. AT('-',fila) > 0
         antgui = AT('-',fila)
         fila = SUBSTR(fila,1,antgui-1)+SUBSTR(fila,antgui+1,LEN(fila)-antgui)
      ENDDO
      i = long3
      letra    = SUBSTR(fila,long3,1)
      posletra = SUBSTR(fila,long3+1,1)
      DO WHILE i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
         i = i - 1
         letra    = SUBSTR(fila,i,1)
         posletra = SUBSTR(fila,i+1,1)
      ENDDO
      IF i = antgui
         reng3 = SUBSTR(fila,1,i-1) + '-'
      ELSE
         reng3 = SUBSTR(fila,1,i)
      ENDIF
   ENDIF
   @ fi1,02 SAY reng1
   @ fi2,02 SAY reng2
RETURN

**********

****************************
* TTS Functions
*
Function Start_TTS()
if Upper(GetEnv("TTS"))=="ON"
   dbCommitAll()
   if !intts
      //AX_Transaction( 1 )
      intts:= .t.
   endif
EndIf
Return Nil

Function End_TTS()
local tran:= 0
if Upper(GetEnv("TTS"))=="ON"
   inttts:= .f.
   dbCommitAll()
   //AX_Transaction( 2 )
   ndbunLockAll()
EndIf
Return Nil

Function ndbUnLock()
if !intts
   dbunLock()
endif
Return

Function ndbUnLockAll()
if !intts
   dbunlockAll()
endif
Return

*********************************************************

***************************

PROCEDURE SALVA_DBFS()
LOCAL I
SELECT_ACT:= SELECT()
STATUS_DBF:= {}
FOR I:= 1 TO 255
    IF !EMPTY(ALIAS(I))
       SELECT(I)
       AADD(STATUS_DBF,{I,INDEXORD(),ALIAS()})
    ENDIF
ENDFOR
SELECT (SELECT_ACT)
RETURN

***************************
PROCEDURE RESTORE_DBFS()
LOCAL I
FOR I:= 1 TO LEN(STATUS_DBF)
    IF !EMPTY(ALIAS(STATUS_DBF[I,1])) .AND. ALIAS(STATUS_DBF[I,1])==STATUS_DBF[I,3]
       SELECT(STATUS_DBF[I,1])
       IF !EMPTY(STATUS_DBF[I,2])
          DBSETORDER(STATUS_DBF[I,2])
       ENDIF
    ENDIF
ENDFOR
SELECT (SELECT_ACT)
STATUS_DBF:= {}
SELECT_ACT:= 0
RETURN

*
********************************************** SECCION VARIOS *************

Procedure PrintFecha
Local StrFec:=CdoW(myDate())+', '+ATrimNum(Day(myDate()))+' de '+CMonth(myDate())+' de '+ATrimNum(Year(myDate()))
@00,40 Say PadL(StrFec,39) Color 'W+'
Return

Function FmtDate(f,p)
Local pdf,rta
ifnil(@f,myDate())
if __SetCentury()
   ifnil(@p,"dd/mm/yyyy")
   pdf:= Set(_SET_DATEFORMAT, p)
else
   ifnil(@p,"dd/mm/yy")
   pdf:= Set(_SET_DATEFORMAT, p)
endif
RTA:= DTOC(F)
Set(_SET_DATEFORMAT, pdf)
RETURN RTA

**************************
Function DispMemo(cadena,nTop,nLeft,nBottom,nRight,lBox,nLongLinea,nTab,titulo)
Local I
ifnil(@cadena,'')
ifnil(@ntop,5)
ifnil(@nleft,5)
ifnil(@nBottom,22)
ifnil(@nRight,75)
ifnil(@lBox,.t.)
if lbox
   nRecu(nTop,nLeft,nBottom,nRight)
   If Titulo<>Nil
      Say("�"+AllTrim(Titulo)+"�",nTop,nLeft+1)
   EndIf
endif
ifnil(@nLongLinea,(nRight-1)-(nLeft+1))
ifnil(@nTab,4)
For I:= nTop+1 To nBottom-1
   @ I,nLeft+1 Say memoLine(cadena,nLongLinea,I-nTop,nTab,.t.)
// @ I,nLeft+1 Say memoLine(cadena,nLongLinea,I-nTop+2,nTab,.t.)
EndFor
Return


***********************

Function GetMemo(cadena,;
                 nTop,nLeft,nBottom,nRight,;
                 lBox,;
                 lModoEdicion,;
                 cFuncUser,;
                 nLongLinea,;
                 nTab,;
                 nFila,nColu,;
                 nFilaV,nColuV,;
                 lRestoreScr,;
                 Titulo)

local Scr:= SaveScreen()
local oget:= GetActive()
local pcadena:= cadena

oGet:exitState := GE_ENTER

IF ( mGetPreValidate( oGet ) )

   private keyOut:= 0

   ifnil(@cadena,'')
   ifnil(@ntop,5)
   ifnil(@nleft,5)
   ifnil(@nBottom,22)
   ifnil(@nRight,75)
   ifnil(@lBox,.t.)
   ifnil(@lModoEdicion,.t.)
   ifnil(@cFuncUser,"FGetMemo")
   ifnil(@nTab,4)
   ifnil(@nFila,1)
   ifnil(@nColu,0)
   ifnil(@nFilaV,0)
   ifnil(@nColuV,0)
   ifnil(@lRestoreScr,.f.)

   if lbox
      nRecu(nTop,nLeft,nBottom,nRight)
      If Titulo<>Nil
         Say("�"+AllTrim(Titulo)+"�",nTop,nLeft+1)
      EndIf
      nTop++
      nLeft++
      nBottom--
      nRight--
   endif
   ifnil(@nLongLinea,(nRight-1)-(nLeft+1))
   //KeyBoard(Chr(0))
   HB_KeyPut( 0 )
   nInkey()
   WHILE ( oGet:exitState == GE_NOEXIT )
      _ultlinea:= 1
      _maxlinea:= mlcount( cadena , nLongLinea ,nTab)
      cadena:= memoedit( cadena,;
                         nTop,nLeft,nBottom,nRight,;
                         lModoEdicion,;
                         cFuncUser,;
                         nLongLinea,;
                         nTab,;
                         nFila,nColu,;
                         nFilaV,nColuV)

      Store cadena To &(OGet:Name)

   	IF ( !mGetPostValidate( oGet ) )
   	    oGet:exitState := GE_NOEXIT
            cadena:= pcadena
            Store cadena To &OGet:Name
        Else
            oGet:exitState := GE_ENTER
   	ENDIF
   endDo
   if lRestoreScr
      Restore Screen From Scr
   endif
   if keyout==1
      oGet:exitState := GE_ENTER
   endif
   if keyout==2
      oGet:exitState := GE_UP
      inkey()
   endif
else
   oGet:exitState := GE_WHEN
endif
Return cadena

***************
Function FGetMemo( nMode , nLinea , nColumn)
if KeyOut==2
   Return( K_CTRL_W )
endif
Do Case
   Case nMode = ME_INIT
        _ultlinea:= nLinea
        if nLinea>_maxlinea
           _maxLinea:= nLinea
        endif
        Return( ME_DEFAULT )
   Case nMode = ME_IDLE
        do case
         case LastKey()= K_UP .and. _ultlinea==1
                KeyOut:= 2
                _ultlinea:= nLinea
                //Keyboard( chr(K_CTRL_W) )
                HB_KeyPut( K_CTRL_W )
                Return( ME_DEFAULT )
         case LastKey()= K_DOWN .and. _maxlinea==_ultlinea
                KeyOut:= 1
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                //Keyboard( chr(K_CTRL_W) )
                HB_KeyPut( K_CTRL_W )
                Return( ME_BOTTOMRIGHT )
        otherwise
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( ME_DEFAULT )
        endcase
   Case nMode = ME_UNKEYX
        Do Case
           Case LastKey()= K_ESC
                KeyOut:= 1
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
           Case LastKey()= K_CTRL_UP
                KeyOut:= 2
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
           Case LastKey()= K_UP .and. nLinea<=1
                KeyOut:= 2
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
           Case LastKey()= K_CTRL_DOWN
                KeyOut:= 1
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
        EndCase
    OtherWise
        Do Case
           Case LastKey()= K_ESC
                KeyOut:= 1
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
           Case LastKey()= K_CTRL_UP
                KeyOut:= 2
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
           Case LastKey()= K_UP .and. nLinea<=1
                KeyOut:= 2
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
           Case LastKey()= K_CTRL_DOWN
                KeyOut:= 1
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( K_CTRL_W )
            OtherWise
                KeyOut:= 1
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Return( ME_DEFAULT )
        EndCase
EndCase
if nLinea>_maxlinea
   _maxLinea:= nLinea
endif
_ultlinea:= nLinea
Return

FUNCTION mGetPreValidate( oGet )

   LOCAL lWhen := .T.

   IF !( oGet:preBlock == NIL )

      lWhen := EVAL( oGet:preBlock, oGet )

   ENDIF

   IF ( !lWhen )

      oGet:exitState := GE_WHEN         // Indicates failure

   ELSE

      oGet:exitState := GE_NOEXIT       // Prepares for editing

   END

   RETURN ( lWhen )



FUNCTION mGetPostValidate( oGet )

   LOCAL lValid := .T.


   IF !( oGet:postBlock == NIL )

      lValid := EVAL( oGet:postBlock, oGet )

   ENDIF

   RETURN ( lValid )

**********************************

Function GetMenu(Var,aDatos,nTop,nLeft,nLong)

// veustat ovulos x 3 una caja

local oget:= GetActive()
local op:= Var
local pop:= op

oGet:exitState := GE_ENTER

IF ( mGetPreValidate( oGet ) )

   private keyOut:= 0

   ifnil(@aDatos,{'Enter'})
   ifnil(@nLong,Len(aDatos))

   WHILE ( oGet:exitState == GE_NOEXIT )

      op:= nChoice(nTop,nLeft,nTop+nLong+1,nLeft+maxlen(aDatos)+1,aDatos,,,.t.,,op)

      Store op To &(OGet:Name)

   	IF ( !mGetPostValidate( oGet ) )
   	    oGet:exitState := GE_NOEXIT
          op:= pop
          Store op To &OGet:Name
      Else
          oGet:exitState := GE_ENTER
   	ENDIF
   endDo
   if keyout==1
      oGet:exitState := GE_ENTER
   endif
   if keyout==2
      oGet:exitState := GE_UP
   endif
else
   oGet:exitState := GE_WHEN
endif
Return op

**********************************

Function DispMenu(Var,aDatos,nTop,nLeft,nLong)

ifnil(@aDatos,{'Enter'})
ifnil(@nLong,Len(aDatos))

nChoice(nTop,nLeft,nTop+nLong+1,nLeft+maxlen(aDatos)+1,aDatos,,,.t.,,Var,.t.)

Return

Function prnmemo(M,Largo,bBloque)
Local Cant:=MlCount(M),Renglon:=0
If Cant>0
   ?'+'+Replicate('-',Largo)+'+'
   For Renglon=1 to Cant
      ? '�'+MemoLine(M,Largo,Renglon)+'�'
      If (PRow()>60 .and. !PrDev())
         ?'+'+Replicate('-',Largo)+'+'
         if bBloque!=nil
            eval(bBloque)
         endif
         ?'...Continuacion'
         ?'+'+Replicate('-',Largo)+'+'
      EndIf
   Next Renglon
   ?'+'+Replicate('-',Largo)+'+'
EndIf
Return

******************************
FUNCTION Cartel
PARAMETERS X1,Y1,Y2,Cadena,Caja,Sombra
PRIVATE Columna,Largo
Largo= Y2-Y1+1
Columna=(Largo-LEN(Cadena))/2
Columna=ROUND(Columna,0)+Y1
IF SOMBRA=1
   Pinta(X1,Columna-1,X1+2,LEN(Cadena)+4+Columna,176)
ENDIF
IF Caja=1
   @ X1-1,Columna-2 TO X1+1,LEN(CADENA)+2+Columna
   @ X1,Columna-1 CLEAR TO X1,LEN(Cadena)+1+Columna
ENDIF
@ X1,Columna SAY Cadena
RETURN .T.

**********

FUNCTION Pinta
* Pinta entre coordenadas dadas *
PARAMETERS X1,Y1,X2,Y2
PRIVATE Largo,Alto,Linea,I
I=0
Largo=0
Alto=0
Largo=Y2-Y1
Alto=X2-X1
Linea=CHR(176)
DO WHILE LEN(Linea) <= Largo
   Linea=Linea+CHR(176)
ENDDO
DO WHILE I <= Alto
   @ X1,Y1 SAY Linea
   X1=X1+1
   I=I+1
ENDDO
RETURN .T.

**********

Function GraboBase()
LOCAL I,J,CA,CBASES,XALIAS,LI,li2,pp
CA:= SELECT()
FOR I:= 1 TO 255
    IF !EMPTY(ALIAS(I)) .AND. ALIAS(I)<>"BASES" .AND. SUBSTR(ALIAS(I),6,1)<>"0"
       cbases:= Select('Bases')
       if cbases==0
          Select 240
          SetOpenIndex(.f.)
          nUse('Bases',{'Bases1'},.t.)
          SetOpenIndex(.t.)
       else
          Select (cBases)
       endif
       xAlias:=Upper(AllTrim(Alias(i))+'.DBF')
       if !dBSeek(Upper(xAlias),.f.)
          ndbAppend()
          Replace Alias with xAlias
          Replace Descrip with xAlias
          LI:= (I)->(INDEXLST())
          For j:= 1 to len(li)
              xxntx:= "INDICE"+ALLTRIM(STR(J))
              xxkey:= "CLAVE"+ALLTRIM(STR(J))
              Replace &xxntx with Upper(allTrim(li[j]+'.NTX'))
              Replace &xxkey with (i)->(indexkey(j))
          EndFor
       else
          //controlar cambios de clave e indices nuevos
          nrLock()
          li2:= {}
          for j:= 1 to 9
              xxntx:= "INDICE"+ALLTRIM(STR(J))
              xxkey:= "CLAVE"+ALLTRIM(STR(J))
              if !empty(&xxntx)
                 aAdd(li2,{&xxntx,&xxkey})
              endif
          endFor
          xcont:= len(li2)
          LI:= (I)->(INDEXLST())
          For j:= 1 to len(li)
              pp:= aScan(li2,{|x| Upper(AllTrim(x[1]))==Upper(AllTrim(li[j])+'.NTX') })
              if pp>0
                 xxkey:= "CLAVE"+ALLTRIM(STR(pp))
                 if upper(&xxkey) != upper((i)->(indexkey(j)))
                    Replace &xxkey with upper((i)->(indexkey(j)))
                 endif
              else
                 xcont++
                 xxntx:= "INDICE"+ALLTRIM(STR(xcont))
                 xxkey:= "CLAVE"+ALLTRIM(STR(xcont))
                 Replace &xxntx with upper(allTrim(li[j])+'.NTX')
                 Replace &xxkey with upper((i)->(indexkey(j)))
              endif
          EndFor
       endif
    ENDIF
ENDFOR
SELECT (CA)
RETURN

Function addColumn(aCampos,aDescris,cCampo,cTitulo,cPicture,cTipo,cValid,cWhen,cPrint,cDefault)
Local lCampos:= "",lDescris:= ""

   ifnil(@cPrint,".F.")
   ifnil(@cTipo,"M")
   ifnil(@cTitulo,cCampo)
   ifnil(@cWhen,".T.")
   ifnil(@cValid,".T.")
   ifnil(@cPicture,"")
   ifnil(@cDefault,"")

   lCampos:= '{"'+cCampo+'","'+cTipo+'","'+cWhen+'","'+cValid+'","'+cPrint+'"}'
   lDescris:= '{"'+cTitulo+'","'+cDefault+'","'+cPicture+'"}'

   aAdd(aCampos,lCampos)
   aAdd(aDescris,lDescris)

   Return

Function addIndex(aIndices,cSubTit,cIndexName,CtrlKey,Numera,cOrder)
Local lIndices:= ""

   ifnil(@cSubTit,">>")
   ifnil(@cIndexName,"")
   ifnil(@CtrlKey,".T.")
   ifnil(@Numera,".T.")

   lIndices:= '{"'+cSubTit+'","'+cIndexName+'",'+CtrlKey+','+Numera+if(cOrder!=Nil,',"'+cOrder+'"','')+'}'

   aAdd(aIndices,lIndices)

   Return

Function mSel(n)
  //10 cpi  -------   0
  //12 cpi  -------   1
  //condensed -----   4
  //emphasized ----   8
  //double-strike -  16
  //double-wide ---  32
  //italics -------  64
  //underline ----- 128
  if !prdev()
     ?? "!"+chr(n)
  endif
  Return ''

**********

Function VerBase()

Local Buf:=SaveScreen(),zActual:=Recno(),zBase:=Select(),zOrden:=IndexOrd(),Cont:=F:=0,Bases:={},LecPend:=GetList
Local Base,Tmp,Tmp1,Tmp2,nArea,vb:= 0,pn:= 0,Fin
local xx1,xx2,xx3
While !empty(ProcName(pn))
  If ProcName(pn)=="VERBASE"
    vb++
  Endif
  pn++
enddo
if vb==1
  Set Key K_ALT_F1 To
  If !GetClave("RIVER")
     Set Key K_ALT_F1 To VerBase()
     Return
  Endif
endif
Set Key K_ALT_F1 To VerBase()
GetList:={}
aStru:={}
Tmp:= GetNomDbfAux("Tmp",'.DBF')
Tmp2:= GetNomDbfAux("Tmp2",'.NTX')
Tmp1:= GetNomDbfAux("Tmp1",'.NTX')
aadd(aStru,{"Area"  ,"N",03,0})
aadd(aStru,{"Nombre","C",10,0})
aadd(aStru,{"Activa","C",01,0})
dbCreate(Tmp,aStru)
SetOpenIndex(.f.)
nUse(Left(Tmp,8),,.f.,.t.)
SetOpenIndex(.t.)
Index On Area to (Tmp2)
Index On Nombre to (Tmp1)
Set Index to (Tmp2),(Tmp1)
nArea:=Select()
For F:=1 To 255
  If (F)->(Used()) .and. F<>nArea
    (nArea)->(DbAppend())
    Replace (nArea)->Area With F
    Replace (nArea)->Nombre With (F)->(Alias())
    Replace (nArea)->Activa With If(F=zBase,'�',' ')
    Cont++
  Endif
Endfor
(nArea)->(DbGoTop())
if (nArea)->(Eof())
   openAlias(nArea)
endif
If !(nArea)->(Eof())
  ok4:= SetKey(K_F4,{|| openAlias(nArea)})
  fin:= !Ayuda2('Area�Alias',"Str(Area,4)+'�'+Nombre+Activa",,Left(Tmp,8),{{'Alias:',2},{'Area :',1}})
  SetKey(K_F4,ok4)
  Base:=(nArea)->Nombre
  While !fin
    (nArea)->(nUSe())
    xx1:= fopen(tmp,16) //evita que otros lo borren
    xx2:= fopen(tmp2,16) //evita que otros lo borren
    xx3:= fopen(tmp1,16) //evita que otros lo borren
    zVerbase(rtrim(Left(Base,10)))
    fclose(xx1)
    fclose(xx2)
    fclose(xx3)
    SetOpenIndex(.f.)
    nUse(Left(Tmp,8),{Left(Tmp2,8),Left(Tmp1,8)},.f.,.t.)
    SetOpenIndex(.t.)
    ok4:= SetKey(K_F4,{|| openAlias(nArea)})
    fin:= !Ayuda2('Area�Alias',"Str(Area,4)+'�'+Nombre+Activa",,Left(Tmp,8),{{'Alias:',2},{'Area :',1}})
    SetKey(K_F4,ok4)
    Base:=(nArea)->Nombre
  Enddo
  Restore Screen From Buf
  Select(zBase)
  If !Empty(Alias())
    DbSetOrder(zOrden)
    DbGoto(zActual)
  endif
endif
GetList:=LecPend
(nArea)->(nUSe())
fErase(Tmp)
fErase(Tmp2)
fErase(Tmp1)
Return

Procedure OpenAlias(nArea)
local ca:= select()
local scr:= saveScreen()
local getlist:= {}
local xAlias:= space(8)
local xarea
nRecu(5,5,7,50)
@ 6,6 Say "Alias:" Get xAlias Picture "@!" valid !empty(xAlias)
read
if lastkey()<>27
   nuse(alltrim(xalias),{},.t.,.t.)
   xarea:= select()
   (nArea)->(DbAppend())
   Replace (nArea)->Area With xarea
   Replace (nArea)->Nombre With xalias
endif
restore Screen From Scr
select (ca)
Return
**********

Function zVerBase(Base)

Local Campos:={},F:=0,Descris:={},Dat:={},Indices:={}
Local zActual,zBase,zOrden

Clave:=Clave1:=""
Select (Base)
zActual:=Recno()
zBase:=Select()
zOrden:=IndexOrd()
Dat:=DbStruct()
For F=1 TO fcount()
  NomCampo:=Dat[F,1]
  Do Case
  Case Type(NomCampo)=='C'
    IF Dat[F,3]>75
       Formato:="@S75"
    Else
       Formato:=""
    EndIf
  Case Type(NomCampo)=='N'
    Cant1:=Dat[F,3]
    Cant2:=Dat[F,4]
    If !Empty(Cant2)
      Cant1:=Cant1-Cant2-1
    Endif
    Cad:=Replicate("9",Cant1)
    If !Empty(Cant2)
      Cad+='.'+Replicate("9",Cant2)
    Endif
    Formato:=Cad
  OtherWise
    Formato:=""
  Endcase
  Aadd(Campos,'{"&NomCampo","M",".T.",".T."}')
  Aadd(Descris,'{"&NomCampo","","&Formato"}')
EndFor
For F:=1 To 15
  Clave:=IndexKey(F)
  If !Empty(IndexKey(F)) .And. !(Clave1==Clave)
    Aadd(Indices,'{"&Clave","",.F.,.F.}')
    Clave1:=Clave
  Endif
EndFor
AbmInSitu(Campos,Descris,Indices,{},6,0,22,79,,,,{{"SHIFT-F2","ORDER 0",K_SH_F2,"dbSetOrder(0)"},{"SHIFT-F3","ZAP",K_SH_F3,"dbDeleCond()"}},,Alias())
Select(zBase)
DbSetOrder(zOrden)
DbGoto(zActual)
Return

Function dbDeleCond()
local scr:= saveScreen(),getlist:= {},fcond:= wcond:= space(100),ncond:= 0
nRecu(0,0,5,50)
@ 1,1 Say "WHILE:" get wcond picture "@S30"
@ 2,1 Say "FOR  :" get fcond picture "@S30"
@ 3,1 Say "NEXT (0 -> ALL):" get ncond picture "99999999" when empty(wcond) valid ncond>=0
read
if lastkey()!=27
   if empty(wcond)
      wcond:= ".t."
   endif
   if empty(fcond)
      fcond:= ".t."
   endif
   nFLock()
   if empty(ncond)
      Delete All While &wcond For &fcond
   else
      Delete For &fcond Next ncond
   endif
   ndbunLock()
   dbCommit()
endif
restore Screen From Scr
Return

