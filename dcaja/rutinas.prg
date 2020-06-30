
****************************
** CONTINUACION DEL FUERA **
****************************
*
* Copyright (c) 1992-95 Organizaci¢n & Sistemas. All rights reserved.
*
* Compile: /m /n /b
*
* Necesita del FUERA
*
* PROHIBIDO:    1. INCLUIR RUTINAS NO DOCUMENTADAS
*               2. NO INCLUIRLAS EN UNA SECCION APROPIADA
*               3. INCLUIR UNA FUNCION SIN DISCUTIRLO CON LOS DEMAS
*               4. SER UN TRUCHO

#INCLUDE "print.ch"
#INCLUDE "inkey.ch"
#INCLUDE "set.ch"
#INCLUDE "achoice.ch"
#include "getmemo.ch"
#include "memoedit.ch"
#include "getexit.ch"

STATIC SegDir:="F:\LOGIN\SEG\"  // directorio de las bases SEGURO

*** status de impresora (para control de impresion) ***
Static _papelact:=0  //papel actual
Static _ultlin :=66 //ultima linea (depende de la anterior)
Static _formact:=0 // codigo de formulario actual
Static _ultlinea:= 0
Static _maxlinea:= 0
Static vpathbases:= ""

Static STATUS_DBF:= {}
Static SELECT_ACT:= 0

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
ifnil(@f,date())
if f<ctod('01/03/92')
   return .16
elseif f<ctod('01/04/95')
   return .18
elseif f<ctod('18/11/2002')
   return .21
elseif f<ctod('18/01/2003')
   return .19
else
   return .21
endif

Function nINI(f)
ifnil(@f,date())
if f<ctod('01/03/92')
   return .08
Elseif f<ctod('01/04/95')
   return .09
Elseif f<ctod('18/11/2002')
   return .105
Elseif f<ctod('18/01/2003')
   return .095
else
   return .105
endif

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
* activa o desactiva la letra tama¤o elite (12 CPI)
* cuando la desactiva vuelve a la letra pica o normal (10 CPI)
ifnil(@lswitch,.f.)
/*
if prdev()
   return
endif
*/
if lswitch
   do case
    case GetPrinter()=1
      ??ccp()+chr(27)+"(s12H"+ccf()
    otherwise
      ??ccp()+_ESC+"M"+ccf()
   endcase
 else
   do case
    case GetPrinter()=1
      ??ccp()+chr(27)+"(s10H"+ccf()
    otherwise
      ??ccp()+_ESC+"P"+ccf()
   endcase
endif
return

Function nelite(s)
* devuelve s modificada para:
* activar la letra elite (12 CPI), imprimir s, volver a pica (10 CPI)
s:=xtos(s)
/*
if prdev()
   return s
endif
*/
do case
  case GetPrinter()=1
     s:=ccp()+chr(27)+"(s12H"+ccf()+s+ccp()+chr(27)+"(s10H"+ccf()
  otherwise
     s:=ccp()+_ESC+"M"+ccf()+s+ccp()+_ESC+"P"+ccf()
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

Procedure setlpi(n)
// setea la impresora para imprimir a n lineas por pulgada
// n=6 o nil para espaciado normal
// n=8 para 8 lpi (mas juntas), n=4 para mas separadas, etc.
if n==nil
   n:=6
endif
if prdev() .or. int(n)=0
   return
endif
do case
  case GetPrinter()=1
     ??ccp()+_ESC+"&l"+ltrim(str(n))+"D"+ccf()
  otherwise
     k:=int(216/n)%256
     ??ccp()+chr(27)+"3"+chr(n)+ccf()
endcase
return



************* Funciones exclusivas de impresoras Laser **********

/* Funciones setLetra(lswitch,tama)
  activa o desactiva la letra 'Letra' en impresora laser
  si lswitch=.t., tama (opcional,nil==10) puede especificar el tama¤o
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

static function setletra(lswitch,tama,tl)
/*
if prdev() .or. !rangos(getprinter(),1,2)
   return
endif
*/
if(lswitch==nil,lswitch:=.f.,0)
if lswitch
   ??ccp()+_ESC+"(10U"+_ESC+"(s"+tl+ccf()
 else
   ??ccp()+_ESC+"(10U"+_ESC+"(s0p10h0s0b4099T"+ccf()
endif
return

/* Funciones nTipoletra(s,tama)
  devuelven s modificada para:
  activar la letra Tipoletra, imprimir s, volver a Courier
  tama (ifnil->10) especifica el tama¤o de cuerpo (o 'paso' en Courier)
*/

Function nUnivers(s,tama)
if(tama==nil,tama:=10,0)
return eliletra(s,"1p"+alltrim(str(tama))+"v0s0b4148T")

Function nTimes(s,tama)
if(tama==nil,tama:=10,0)
return  eliletra(s,"1p"+alltrim(str(tama))+"v0s0b4101T")

Function nCourier(s,tama)
if(tama==nil,tama:=10,0)
  if getprinter()==2 .and. !prdev()
     return "{f=courier;s="+alltrim(str(tama,10,0))+"}"+s+"{f=courier new;s=12}"
  else
     return eliletra(s,"0p"+alltrim(str(tama))+"h0s0b4099T")
  endif

static Function eliletra(s,tl)
s:=xtos(s)
/*
if prdev() .or. !rangos(getprinter(),1,2)
   return s
endif
*/
s:= ccp()+_ESC+"(10U"+_ESC+"(s"+tl+ccf()+s+ccp()+_ESC+"(10U"+_ESC+"(s0p10h0s0b4099T"+ccf()
return s


Procedure SetOrientation(n)
/* define la orientacion de la impresion en laser
 n: 0 o nil --> vertical,retrato o portrait
 n: 1       --> horizontal,apaisada o landscape
 n: 2,3     --> reversos respectivos
*/
/*
if prdev() .or. !rangos(getprinter(),1,2)
   return
endif
*/
if(n==nil,n:=0,0)
??ccp()+_ESC+"&l"+alltrim(str(n,1))+"O"+ccf()
return


************* Control de Impresion  ********************
* Especial para sistemas con impresoras de distinto tipo

**** rutinas **************

Function PonImpForm(pstat,nform,nimpre,npapel)
// Setea el numero de impresora para un formulario 'form',
// en la comput. 'pstat'(sinil,=left(nNetName(),12)) ,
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
   pstat:=left(nNetName(),12)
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
dbunlock()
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
   pstat:=left(nNetName(),12)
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
   pstat:=left(nNetName(),12)
endif
SetOpenIndex(.f.)
nuse("impmapa",{"impmap1"},.t.,.t.)
SetOpenIndex(.t.)
dbseek(pstat+str(nimpre,2),.f.)
if found()
   rta=puerto
 else
   rta="LPT1"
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
   pstat:=left(nNetName(),12)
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
@y,x     say "ÚÄ Formulario: "+padr(ObtNomFormu(nform),44)
@y+1,x   say "³  Impresora                            Papel              "
@y+2,x   say "À>                                                         "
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
* Rutinas para reorganizaci¢n de indices                       *
**********

************
Static Function _Barra(modo)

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
@ RR+4,CC+2 SAY PADR(REPLICATE("²",X*(L-10)/100)+ALLTRIM(STR(X))+"%",L-3) Color nGetColor(6)
@ RR+6,CC+2 SAY PADR(REPLICATE("²",X1*(L-10)/100)+ALLTRIM(STR(X1))+"%",L-3) Color nGetColor(6)
if modo
   @ RR+8,CC+2 SAY PADC("Archivo:"+AllTrim(Bases->Descrip)+" - COMPRIMIENDO",L-4) Color nGetColor(6)
else
   @ RR+8,CC+2 SAY PADC("Archivo:"+AllTrim(Bases->Descrip)+" - Indice N§:"+Str(indi,2),L-4) Color nGetColor(6)
endif
RETURN .T.

*
*****************************************************************
* rutinas de reorganizaci¢n seg£n archivos bases.dbf y bases1.ntx


Function nIndices(aBases)
Local aSele:= {},scr:= SaveScreen(),xindi,recSele:= {}
local nIni,op,i,nPath,inicio,nOp
LOCAL L:= 70,RR:=10,CC:=05
CB:= 0
TB:= 0
INDI:= 0
bEvery:= {|| indi++,lastrec()/10}
Close Data
SetOpenIndex(.f.)
nUse(pathbases()+'Bases',{},.t.)
SetOpenIndex(.t.)
Do Case
Case Upper(OrdBagExt())==".CDX"
  if (f:= FOpen(pathbases()+"Bases"+OrdBagExt(),16))!=-1 .or. !File(pathbases()+"Bases"+OrdBagExt())
    FClose(f)
    fErase (pathbases()+"Bases"+OrdBagExt())
    index on Upper(ALIAS) Tag Bases1
    dbClearIndex()
  endif
  OrdListAdd("Bases")
  dBSetOrder(1)
OtherWise
  if (f:= FOpen(pathbases()+"Bases1"+OrdBagExt(),16))!=-1 .or. !File(pathbases()+"Bases1"+OrdBagExt())
    FClose(f)
    index on Upper(ALIAS) to (pathbases()+"bases1")
    dbClearIndex()
  endif
  dBSetIndex(pathbases()+"bases1"+lower(OrdBagExt()))
EndCase
If aBases=NIL
   nOp:=Confirm('Seleccione indices...',{'Totales','Parciales'})
   Do Case
      Case nOp=0
         Close Data
         Restore Screen From Scr
         Return
      Case nOp=1
         Go Top
         While !Eof()
            If FieldPos('NoIndexa')=0 .or. !NoIndexa
               aAdd(aSele,PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+' û')
               aAdd(recSele,{PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+'  ',RecNo()})
            EndIf
            Skip
         EndDo
         KeyBoard(Chr(K_ESC))
      Case nOp=2
         Go Top
         While !Eof()
            aAdd(aSele,PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+'  ')
            aAdd(recSele,{PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+'  ',RecNo()})
            Skip
         EndDo
   EndCase
Else
   Go Top
   While !Eof()
      If aScan(aBases,{|Val| Upper(AllTrim(Val))==Upper(AllTrim(Alias))})<>0
         aAdd(aSele,PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+' û')
         aAdd(recSele,{PadR(AllTrim(Descrip),40,'.')+' '+SecToStr(Tiempo)+'  ',RecNo()})
      EndIf
      Skip
   EndDo
   KeyBoard(Chr(K_ESC))
EndIf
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
      if Right(aSele[Op],1)=='û'
         aSele[Op]:= Left(aSele[op],Len(aSele[op])-1)+' '
      else
         aSele[Op]:= Left(aSele[op],Len(aSele[op])-1)+'û'
      endif
      nIni:= op+1
      if nIni>len(aSele)
         nIni:= len(aSele)
      endif
   endif
EndDo
tt:= 0
For op:= 1 to len(aSele)
    if Right(aSele[Op],1)=='û'
       dbgoto(RecSele[op,2])
       tt+= Tiempo
       tb++
    endif
EndFor
If aBases=NIL .and. (tb==0 .or. Confirm('Tiempo estimado '+SecToStr(tt),{'Indexa','Cancela'})!=1)
   Close Data
   Restore Screen From Scr
   Return
EndIf
CAJAS(RR,CC,RR+10,CC+L)
Do Case
Case Upper(OrdBagExt())==".CDX"
  For op:= 1 to len(aSele)
    if Right(aSele[Op],1)=='û'
       inicio:= Seconds()
       dbgoto(RecSele[op,2])
       nPath:= allTrim(bases->Camino)
       SetOpenIndex(.f.)
       nUSE(nPath+bases->alias,{},.f.,.t.)
       SetOpenIndex(.t.)
       _Barra(.t.)
       PACK
       i:=1
       fErase(nPath+FFstName(bases->alias)+OrdBagExt())
       While .t.
         xindi:= FFstName(bases->(AllTrim(FieldGet(FieldPos('Indice'+AllTrim(Str(i,2)))))))
         if empty(xindi)
            exit
         endif
         __clave:= bases->(AllTrim(FieldGet(FieldPos('Clave'+AllTrim(Str(i,2))))))
         INDEX ON &__clave Tag (nPath+xindi) && EVAL _Barra(.f.) EVERY Eval(bEvery)
         i++
       EndDo
       nUse()
       Select Bases
       nRLock()
       Replace Tiempo with Seconds()-Inicio
       dbUnLock()
    endif
  EndFor
OtherWise
  For op:= 1 to len(aSele)
    if Right(aSele[Op],1)=='û'
       inicio:= Seconds()
       dbgoto(RecSele[op,2])
       nPath:= allTrim(bases->Camino)
       SetOpenIndex(.f.)
       nUSE(nPath+bases->alias,{},.f.,.t.)
       SetOpenIndex(.t.)
       _Barra(.t.)
       PACK
       i:=1
       While .t.
         xindi:= bases->(FieldGet(FieldPos('Indice'+ATrimNum(i))))
         if xindi=Nil.or.Empty(xIndi:=AllTrim(xIndi))
            exit
         endif
         __clave:= bases->(AllTrim(FieldGet(FieldPos('Clave'+ATrimNum(i)))))
         rb:= bases->(recno())
         INDEX ON &__clave To (lower((nPath+xindi))) EVAL _Barra(.f.) EVERY Eval(bEvery)
         rb:= bases->(dbgoto(rb))
         i++
       EndDo
       nUse()
       Select Bases
       nRLock()
       Replace Tiempo with Seconds()-Inicio
       dbUnLock()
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
          dbSetIndex(lower(Index[I]))
       else
          Error:= .t.
          If lReindex
             ErrorZ("ESPERE UN MOMENTO","SE DETECTO CORRUPCION EN","ARCHIVO DE INDICES")
             xindi:= bases->(AllTrim(FieldGet(FieldPos('Indice'+Str(i,1)))))
             if !empty(xindi)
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
                     __clave:= bases->(AllTrim(FieldGet(FieldPos('Clave'+Str(i,1)))))
                     INDEX ON &__clave To (bases->(alltrim(camino))+xindi) Eval {|| xSay(xindi,maxrow(),1),Work()} Every LastRec()/10
                     DBCOMMIT()
                     exit
                   else
                     ErrorZ("ESPERE UN MOMENTO","ARCHIVO "+XINDI+" BLOQUEADO","POR OTRO USUARIO")
                     nInkey(2)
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
                  dbSetIndex(lower(Index[I]))
                  __clave:= IndexKey(I)
                  INDEX ON &__clave To (Index[I]) Eval {|| xSay(Index[I],maxrow(),1),Work()} Every LastRec()/10
                  DBCOMMIT()
                  exit
                else
                  ErrorZ("ESPERE UN MOMENTO","ARCHIVO "+Index[I]+" BLOQUEADO","POR OTRO USUARIO")
                  nInkey(2)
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

**********

Procedure Mult_Choice

   Parameters _aV,_nC,_nH,_nA, _cLista, cTitulo

   Local Tope := 23 - Len(_aV) - 3
   Local nU := 0, lNuevo := .F., nS := Select()

   Private Rta

   Rta := Afill(Array(Len(_aV)), .F.)
   If(!Empty(_cLista))
      If(!File(_cLista+".TMP"))
         lNuevo := .T.
         DbCreate(_cLista+".TMP", {{"VALOR", "L", 1, 0}} )
      EndIf

      nUse(_cLista+".TMP", ,.F., .T., , "LISTATMP")

      For nU := 1 To Len(_aV)
         If(nU > LISTATMP->(LastRec()) .or. lNuevo)
            DbAppend()
            nRLock()
            LISTATMP->valor := .F.
            DbUnLock()
         EndIf

         If(!lNuevo)
            DbGoTo(nU)

            Rta[nU] := LISTATMP->valor
            If(Rta[nU])
               _aV[nU] := Stuff(_aV[nU], Len(_aV[nU]) - 1, 1, 'û')
            EndIf
         EndIf
      Next

   EndIf

   IfNil(@_nH,.f.)

   IfNil(@_nA,20)

   IfNil(@cTitulo, 'Seleccione...')

   If Tope<0
      Tope:=0
   EndIf

   If _nH
      MC_Alreves()
   EndIf

   Cajas(Tope,_nC,23,_nC+_nA+2, cTitulo)
   @Tope,_nC+(_nA+2)-9 Say 'F1-Ayuda' Color 'I'
   Achoice(Tope+3,_nC+1,22,_nC+_nA+1,_aV,,"Func_Mult_C")

   If(!Empty(_cLista))
      DbSelectAr("LISTATMP")
      For nU := 1 To Len(Rta)
         DbGoTo(nU)
         nRLock()
         LISTATMP->valor := Rta[nU]
         DbUnLock()
      Next

      DbSelectAr("LISTATMP")
      DbCloseArea()

      DbSelectAr(nS)
   EndIf

Return Rta

**********

Function Func_Mult_C(nModo,nElemAct,nRosFila)
Local nRta := AC_CONT
Do Case
   Case nModo = AC_EXCEPT
      Do Case
         Case LastKey()=K_RETURN
            Rta[nElemAct] := !Rta[nElemAct]
            _aV[nElemAct]   := Left(_aV[nElemAct],_nA-5)+If(Rta[nElemAct],'   û ',Space(5))
            nRta := AC_CONT
         Case LastKey()=K_ESC
            nRta := AC_ABORT
         Case LastKey()=K_ALT_T
            MC_Todo()
            nRta := AC_REDRAW
         Case LastKey()=K_ALT_A
            MC_AlReves()
            nRta := AC_REDRAW
         Case LastKey()=K_F1
            Error('Busca con primera letra','Alt-T Selecciona todo','Alt-A Selecciona alrev‚s')
            nRta := AC_REDRAW
         OtherWise
            nRta := AC_GOTO
      EndCase
EndCase
Return nRta

**********

Static Procedure MC_Alreves()
Local nI
For nI:=1 to Len(_aV)
   Rta[nI] := !Rta[nI]
   _aV[nI]   := Left(_aV[nI],_nA-5)+If(Rta[nI],'   û ',Space(5))
EndFor
Return

Function nNetName()
Do Case
Case upper(alltrim(getenv("DISPLAY")))=="RODRIGO"
   return "1"
Case upper(alltrim(getenv("DISPLAY")))=="CRISTIAN"
   return "2"
Case upper(alltrim(getenv("DISPLAY")))=="MONICA"
   return "3"
Case upper(alltrim(getenv("DISPLAY")))=="LUCIA"
   return "4"
Case upper(alltrim(getenv("DISPLAY")))=="CRISTIANR"
   return "5"
otherwise
   Return strtran(strtran(alltrim(upper(getenv("DISPLAY"))),":",""),".0","")
endcase

**********

Static Procedure MC_Todo()
Local nI
For nI:=1 to Len(_aV)
   Rta[nI] := .T.
   _aV[nI]   := Left(_aV[nI],_nA-5)+If(Rta[nI],'   û ',Space(5))
EndFor
Return

**********

Function VerArray(Array,Opci,Fil,Col,ArrayRet, cTit, cTit1)

/*
ARRAY---->Array de cadenas : Son las diferentes opciones.

OPCI----->Numero :Si se le pasa OPCI va a devolver un valor logico
          .t. si lo que se selecciono es igual a OPCI
          .f. si lo que se selecciono no es igual a OPCI
          Si no se le pasa OPCI devuelve un nro. que indica la posicion de la
          opcion seleccionada o 0 si se apreto ESC.
          El nro de seleccion se pasara al KEYBOARD.

FILA----->Es la fila de la esquina superior izquierda de la caja.

COL------>Es la columna de la esquina superior izquierda de la caja.
          Si no se le pasa (o son incorrectos) FIL o COL se ubicara en la
          esquina inferior derecha de la pantalla.

ArrayRet->Array de retornos : Es lo que nos retornara en el buffer del
          teclado, si no se pasa retornara el nro. de opcion seleccionada.

cTit----->Primera linea con encabezados

cTit1---->Titulo de la ventana

Ej: Iva:=0
    @10,10 Say 'Ingrese Iva:' Get Iva Picture '9'
             Valid VerArray({'R.I.','R.N.I.','N.R.','C.F.},Iva)
*/
   Local Rta, Ancho, Largo, Rta2, Pant, ColorAnt, cColAnte

   Rta      := 0
   Ancho    := MaxLen(Array)
   Largo    := Len(Array)
   Pant     := SaveScreen()
   ColorAnt := Set(_SET_COLOR, nGetColor(10))

   IfNil(@cTit, "")
   IfNil(@cTit1, "")

   If Opci=Nil .or. If(ArrayRet=Nil,!Rangos(Opci,1,Largo),AScan(ArrayRet,Opci)=0)
      If Fil=Nil .or. Largo+Fil+2>=MaxRow()
         Fil:=MaxRow()-Largo-3
      EndIf

      If Col=Nil .or. Ancho+Col+2>=MaxCol()
         Col:=MaxCol()-Ancho-3
      EndIf

      Cajas(Fil - If(Empty(cTit), 0, 1), Col, Fil+Largo+1, Col+AnCho+1)

      If(!Empty(cTit1))
         @ Fil - If(Empty(cTit), 0, 1), Col + 1 Say cTit1
      EndIf

      If(!Empty(cTit))
        cColAnte := SetColor(nGetColor(6))
        @ Fil, Col + 1 Say cTit
        SetColor(cColAnte)
      EndIf

      Rta:=Achoice(Fil+1, Col+1, Fil+Largo, Col+Ancho, Array,, "VA_Func")

      If ArrayRet=Nil
         KeyBoard Chr(K_CTRL_U)+ATrimNum(Rta)+Chr(K_ENTER)
      elseIf Rta<>0
         KeyBoard Chr(K_CTRL_U)+AllTrim(XtoS(ArrayRet[Rta]))+Chr(K_ENTER)
      EndIf

      Restore Screen From Pant

      If Opci=Nil
         Rta2:=If(ArrayRet=Nil.or.Rta=0,Rta,ArrayRet[Rta])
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

Function VerSN(C)
Return C$'SN'

**********

Function CmpGraba(cBusq,Campo,nOrder,lSoft,noMove,NuevoValor,Agrega)

/* Esta funci¢n se posiciona y reemplaza un campo por un nuevo valor
   cBusq:=Clave a buscar
   Campo:=Campo a reemplazar
   nOrder:=Orden de la b£squeda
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
   DbUnLock()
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

************
Function n_Login(row,col)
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
nRecu(row,col,row+2,col+30)
@ row+1,col+1 say "Operador:" color nGetColor(6) get pss Picture "@K!" color "B/B" valid {|| xx:= n_ReLogin(n_Pass2ID(allTrim(pss))),if(!xx,Beep_Error(),nil),xx}
Read
Restore Screen From Scr
SetCursor(oc)
setpos(pr,pc)
return lastkey()!=27

****************
Function Autorizado(Grupo,lRegistra)
* retorna .T. o .F. segun el usuario pertenezca al Grupo o no
* Si lRegistra=.t., registra la pila de llamada en la base n_AutReg
* Grupo es un string
local glista,i,g,hallado,s,grp
hallado=.f.
sl=select()
l_user=n_UserID()
grp:=n_GetGCod(Grupo)
SetOpenIndex(.f.)
nuse(SegDir+"N_perten",{segdir+"n_Perte1"},.t.,.t.,,"N_Perten")
SetOpenIndex(.t.)
hallado:=N_Perten->(CmpReturn(str(grp,4)+l_user,,1))
nuse()
if hallado
 if !(lregistra==nil) .and. if(valtype(lregistra)="L",lregistra!=.f.,.t.)
   i:=2
   s:=procname(1)
   do while !(procname(i)=="")
     s+="®"+procname(i)
     i++
   enddo
   if Valtype(lregistra)#"L"
        s:=xtos(lregistra)+":"+s
   endif
   s:=left(s,64)
   SetOpenIndex(.f.)
   nuse(segdir+"n_AutReg",{segdir+"n_AutRe1"},.t.,.t.,,"n_AutReg")
   SetOpenIndex(.t.)
   ndbappend()
   replace n_AutReg->numero with n_GetSession(),;
           n_AutReg->pila with s
   dbunlock()
   nuse()
 endif
endif
select (sl)
return hallado

Function n_UserID()
* devuelve el UserID del usuario actual
local sl,p_stat
sl=select()
p_stat:=nNetName() // suponiendo que machine=P_Station...
SetOpenIndex(.f.)
nuse(Segdir+"N_Estacn",{SEGDIR+"n_estac1"},.t.,.t.,,"N_Estacn")
SetOpenIndex(.t.)
l_user:=N_Estacn->(CmpReturn(p_stat,{||usuario},1))
if len(alltrim(l_user))<8
        error("Problema de seguridad 1 (n_UserId)")
        l_user:=""
endif
nuse()
select (sl)
Return l_user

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
nuse(Segdir+"N_User",{SEGDIR+"n_user1"},.t.,.t.,,"N_User")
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
nuse(SegDir+"N_Grupos",{segdir+"n_grupo2"},.t.,.t.,,"N_Grupos")
SetOpenIndex(.t.)
grp:=val(N_Grupos->(CmpReturn(g,{||codigo},1))) //correc 1 antes 2
nuse()
select (sl)
return grp

Function n_GetGNom(cod)
* devuelve el nombre del grupo a partir del codigo
sl=select()
SetOpenIndex(.f.)
nuse(SegDir+"N_Grupos",{segdir+"n_grupo1"},.t.,.t.,,"N_Grupos")
SetOpenIndex(.t.)
nom:=N_Grupos->(CmpReturn(cod,{||nombre},1))
nuse()
select (sl)
return nom

Function n_GetPsswd()
* devuelve el password del usuario actual
sl=select()
SetOpenIndex(.f.)
nuse(SegDir+"N_User",{SegDir+"n_user1"},.t.,.t.,,"N_User")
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
nuse(SegDir+"N_User",{SegDir+"n_user1"},.t.,.t.,,"N_User")
SetOpenIndex(.t.)
rta:=""
do while !eof()
   psswd:=alltrim(N_User->password)
   if psswd==""
      error("Problema de seguridad 2 (n_Pass2ID)")
      return ""
   endif
   if right(psswd,2)=chr(133)+chr(134)
         psswd=""
       else
         psswd=crip(psswd)
   endif
   if psswd==pss
      rta:=n_User->Usuario
      exit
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
* Devuelve el n£mero de la sesi¢n actual
sl=select()
p_stat:=nNetName() // suponiendo que machine=P_Station...
SetOpenIndex(.f.)
nuse(Segdir+"N_Estacn",{SEGDIR+"n_estac1"},.t.,.t.,,"N_Estacn")
SetOpenIndex(.t.)
num:=val(N_Estacn->(CmpReturn(p_stat,{||numero},1)))
if num<=0
        error("Problema de seguridad 3 (n_GetSession)")
        num:=0
endif
nuse()
select (sl)
return num

Function n_ReLogin(usID)
* efectua un falso logout/login del usuario usID
* devuelve .t. o .f. segun tenga exito o no
local rta,sl:=select()
if usID==""
   return .f.
endif
SetOpenIndex(.f.)
nuse(Segdir+"N_User",{SEGDIR+"n_user1",SEGDIR+"n_user2"},.t.,.t.,,"N_User")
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

static Procedure ReA_Station(log,usID)
* reactualiza la estacion actual registrando el logout/login de un usuario
* log: "I" (login) , "O" (logout)
* usID: un UserId valido (registrado por SEGURO)
local sl:=select()
p_stat:=nNetName() // suponiendo que machine=P_Station...
SetOpenIndex(.f.)
nuse(Segdir+"N_Estacn",{SEGDIR+"n_estac1",SEGDIR+"n_estac2",SEGDIR+"n_estac3"},.t.,.t.,,"N_Estacn")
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
 replace n_Estacn->modfecha with date(),n_Estacn->modtime with time()
 n_Estacn->(dbunlock())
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
  p_stat:=nNetName() // suponiendo que machine=P_Station...
  SetOpenIndex(.f.)
  nuse(Segdir+"N_LogReg",{segdir+"n_logre1",segdir+"n_logre2",segdir+"n_logre3"},.t.,.t.,,"N_LogReg")
  nuse(Segdir+"N_Param",,.t.,.t.,,"N_Param")
  SetOpenIndex(.t.)
  nr:=n_Param->ultlog
  ifecha:=date()
  ihora:=time()
  ofecha:=date()
  ohora:=time()
 if !n_Estacn->(Cmpreturn(p_stat,,1))
   error("Problema de seguridad 3 (reRegLog)")
   n_Param->(nuse())
   n_LogReg->(nuse())
   select (sl)
   return .f.
 endif
 if tipo="I"
    n_Param->(nrlock())
    nr++
    replace N_Param->ultlog with nr
    n_Param->(dbunlock())
    n_Estacn->(nrlock())
    ofecha:=ctod("  /  /  ")
    ohora:="     "
    replace n_Estacn->hora with ihora,n_Estacn->fecha with ifecha,;
            n_Estacn->outfec with ofecha,n_Estacn->outhora with ohora,n_Estacn->numero with nr
    n_Estacn->(dbunlock())
    n_LogReg->(dbappend())
 elseif tipo="O"
         n_Estacn->(nrlock())
         replace n_Estacn->outfec with ofecha,n_Estacn->outhora with ohora
         ihora:=n_Estacn->hora
         ifecha:=n_Estacn->Fecha
         nr:=n_Estacn->numero
         if !n_LogReg->(Cmpreturn(nr,,3))
              tipo="U"
              n_LogReg->(dbappend())
         endif
         n_Estacn->(dbunlock())
 endif
 n_LogReg->(nrlock())
 replace n_LogReg->Numero with nr, n_LogReg->Usuario with usID,;
          n_LogReg->p_station with p_stat, n_LogReg->hora with ihora,;
          n_LogReg->fecha with ifecha,n_LogReg->outfec with ofecha,;
          n_LogReg->outhora with ohora,n_LogReg->Log with tipo
 n_LogReg->(dbunlock())
 n_LogReg->(nuse())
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
    @ l1_+j,c2_+1 SAY 'Û'
  NEXT
  @ l2_+1,c1_+2 SAY REPLICATE('ß',c2_-c1_)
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
    DO RCONFIR WITH 'Salida por: ','Pantalla,Impresora',opc,2,23,02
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

/*
IF iniciar
   RETURN(cadena)
ELSE
*/
   RETURN(ccp()+CHR(14)+CHR(15)+ccf()+cadena+ccp()+CHR(18)+CHR(20)+ccf())
//ENDIF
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
         error("ASIENTO N§"+STR(ASIEN,5),"CON ERRORES (2)")
         mae_emp->(dbunlock())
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
   error("ASIENTO N§"+STR(ASIEN,5),"CON ERRORES (3)")
   mae_emp->(dbunlock())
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
mae_emp->(dbunlock())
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
         mae_diar->(dbunlock())
      else
         error("ASIENTO N§"+STR(ASIEN,5),"CON ERRORES (2)")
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
@ 23,01 SAY "Organizaci¢n & Sistemas - Sarmiento 71 2§ Of 8 Cba. Te\Fax\MODEM:242545/254394"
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
   /*while !nNetTTSBeg()
      MenDesde("","No se pudo iniciar transacci¢n.","")
      nInkey(2)
      MenHasta()
   enddo*/
EndIf
Return Nil

Function End_TTS()
local tran:= 0
if Upper(GetEnv("TTS"))=="ON"
   /*tran:= nNetTTSEnd()
   While tran<0
      MenDesde("","No se pudo terminar transacci¢n.","")
      nInkey(2)
      MenHasta()
      tran:= nNetTTSEnd()
   enddo
   While !nNetTTSSta(tran)
      MenDesde("","Escribiendo Transacci¢n N§ "+AllTrim(Str(tran)),"")
      nInkey(.5)
      MenHasta()
   EndDo*/
EndIf
Return Nil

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

Function CopiaReg(dbf1,dbf2,nModo)
IfNil(@nModo,1)
aaa:= &(dbf1)->(GetaField2())
&(dbf2)->(PutaField2(aaa,nModo))
Return

Procedure PrintFecha
Local StrFec:=CdoW(Date())+', '+ATrimNum(Day(Date()))+' de '+CMonth(Date())+' de '+ATrimNum(Year(Date()))
@00,40 Say PadL(StrFec,39) Color 'W+'
Return

Function FmtDate(f,p)
Local pdf,rta
ifnil(@f,date())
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

/*Function Repli_Fila(__C,__F)
  Forma de uso:
  ?AllTrim(Mc_Denom),Repli_Fila(' ',70)+DtoC(Date())
  Este ejemplo imprime el date() en la columna 71.
  Se debe usar con ',' para que se pueda procesar la columna en la cual se
  encuentra.
*/

Function Repli_Fila(C,F)
Local _Cant:=F-PCol(),Rta
Rta:=Replicate(C,_Cant)
Return Left(Rta,_Cant)

Function RegCount()
Local CantReg:=0,R:=Recno()
Count to CantReg
DbGoTo(R)
Return CantReg

Function Per_a_Fecha(P)
Return CtoD('01/'+StrTran(P,' ','0'))

Function Fecha_a_Per(F)
Return(PadL(Month(F), 2, "0")+"/"+PadL(Year(F), 4, "0"))

Function Fecha2_a_Per(F)
Return Right(DtoC(F),7)

Function Vali_Per(P)
Local lRta:=!Empty(CToD("01/"+P))
/*
Do Case
   Case Len(P)=5
      lRta := Rangos(Val(Left(P,2)),1,12).and.Val(Right(P,2))>90
   Case Len(P)=7
      lRta := Rangos(Val(Left(P,2)),1,12).and.Val(Right(P,4))>1990
EndCase
*/
Return lRta

Function MesAno_AnoMes(P)
Local cRta:=Space(1)
Do Case
   Case Len(P)=5
      cRta := Right(P,2)+'/'+Left(P,2)
   Case Len(P)=7
      cRta := Right(P,4)+'/'+Left(P,2)
EndCase
Return cRta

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
      Say("¶"+AllTrim(Titulo)+"Ç",nTop,nLeft+1)
   EndIf
endif
ifnil(@nLongLinea,(nRight-1)-(nLeft+1))
ifnil(@nTab,4)
If lBox
   For I:= nTop+1 To nBottom-1
      @ I,nLeft+1 Say memoLine(cadena,nLongLinea,I-nTop,nTab,.t.)
   EndFor
Else
   For I:= nTop To nBottom
      @ I,nLeft Say memoLine(cadena,nLongLinea,I-nTop+1,nTab,.t.)
   EndFor
EndIf
Return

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
         Say("¶"+AllTrim(Titulo)+"Ç",nTop,nLeft+1)
      EndIf
      nTop++
      nLeft++
      nBottom--
      nRight--
   endif
   ifnil(@nLongLinea,(nRight-1)-(nLeft+1))
   KeyBoard(Chr(0))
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
      ninkey()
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
                Keyboard( chr(K_CTRL_W) )
                Return( ME_DEFAULT )
         case LastKey()= K_DOWN .and. _maxlinea==_ultlinea
                KeyOut:= 1
                _ultlinea:= nLinea
                if nLinea>_maxlinea
                   _maxLinea:= nLinea
                endif
                Keyboard( chr(K_CTRL_W) )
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
   ?'Ú'+Replicate('Ä',Largo)+'¿'
   For Renglon=1 to Cant
      ? '³'+MemoLine(M,Largo,Renglon)+'³'
      If (PRow()>60 .and. !PrDev())
         ?'À'+Replicate('Ä',Largo)+'Ù'
         if bBloque!=nil
            eval(bBloque)
         endif
         ?'...Continuaci¢n'
         ?'Ú'+Replicate('Ä',Largo)+'¿'
      EndIf
   Next Renglon
   ?'À'+Replicate('Ä',Largo)+'Ù'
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
          nUse(pathbases()+'Bases',{pathbases()+'Bases1'},.t.)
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
  //if !prdev()
     ?? ccp()+"!"+chr(n)+ccf()
  //endif
  Return ''

**********

Function VerNotas()

Local OldKey:=SetKey(K_ALT_F12,{||.T.}),Buf:=SaveScreen(),Fec1:=Date(),vAbre
Local vBase:=Select(),aStru:={},OldGet:=GetList
Local OldCursor:=SetCursor(1)
Local OldColor:=SetColor(nGetColor(6))

GetList:={}
If !File("Mensajes.Dbf")
  Tabla:="Mensajes"
  aAdd(aStru,{ 'Fecha      ','D',8 ,0 })
  aAdd(aStru,{ 'Nota       ','M',10,0 })
  DbCreate(Tabla,aStru)
  Use Mensajes Exclusive New
  Index On DtoS(Fecha) To Mensaje1
  DbCloseArea()
Endif
If Select("Mensajes")=0
  nUse("Mensajes",{"Mensaje1"},.T.,.T.)
  vAbre:=.T.
Else
  vAbre:=.F.
Endif
Select Mensajes
Cajas(0,30,20,78,"Notas")
LineaHor(4,30,4,78)
@ 3,31 Say "Fecha a consultar:" Get Fec1 Color nGetColor(6)
Read
If LastKey()=27
  Restore Screen From Buf
  If vAbre
    Select Mensajes
    DbCloseArea()
  Endif
  Select (vBase)
  GetList:=OldGet
  SetCursor(OldCursor)
  SetColor(OldColor)
  SetKey(K_ALT_F12,OldKey)
  Return
Endif
If !DbSeek(DtoS(Fec1),.F.)
  nDbAppend()
  Replace Fecha With Fec1
Endif
nRLock()
Replace Nota With MemoEdit(Nota,5,31,19,77,.T.,"EDITMEMO")
DbUnLock()
Restore Screen From Buf
If vAbre
  Select Mensajes
  DbCloseArea()
Endif
Select (vBase)
GetList:=OldGet
SetCursor(OldCursor)
SetColor(OldColor)
SetKey(K_ALT_F12,OldKey)
Return

**********

* TONOS

FUNCTION BEEP_END()
  TONE(300,1)
  TONE(100,1)
  TONE(300,1)
  TONE(100,1)
  Return

FUNCTION BEEP_ERROR()
  TONE(100,3)
  Return

**********

FUNCTION impant

PARAMETERS ingreso
netoanos=0
netomeses=0
cantdia=DATE()-ingreso
*
IF cantdia >= 365
    *
    cantanos=cantdia/365
    netoanos=INT(cantanos)
    meses=cantanos-netoanos
    *
    IF meses > 30
        cantmeses=meses/30
        netomeses=ROUND(d,0)
        dias=cantmeses-meses
    ENDIF
    *
ELSE
    *
    IF cantdia > 30
        d=cantdia/30
        meses=ROUND(d,0)
        dias=d-meses
   ENDIF
ENDIF
cadena=STR(netoanos,2)
RETURN (cadena)

************
Function GetFecha()

Local ca:= Select(),rta:= ctod('')

if Select("Param")==0
   nUse("Param",{},.T.,.T.)
endif
if Empty(Param->FecDia)
   Rta:= Date()
else
   Rta:= Param->FecDia
endif
Select (ca)
Return Rta

************

Function GetFechaPunit()

Local ca:= Select(),rta:= ctod('')

if Select("Param")==0
   nUse("Param",{},.t.,.t.)
endif
if Empty(Param->DiaPunit)
   Rta:= GetFecha()
else
   Rta:= Param->DiaPunit
endif
Select (ca)
Return Rta

**********

FUNCTION dias

PARAMETER fecha

mes=MONTH(fecha)
ano=YEAR(fecha)
cantidad=0
DO CASE
   CASE mes=1
        cantidad=31
   CASE mes=2
        cantidad=31
   CASE mes=3
        IF divisible(ano,4)
           cantidad=28
        ELSE
           cantidad=29
        ENDIF
   CASE mes=4
        cantidad=31
   CASE mes=5
        cantidad=30
   CASE mes=6
        cantidad=31
   CASE mes=7
        cantidad=30
   CASE mes=8
        cantidad=31
   CASE mes=9
        cantidad=31
   CASE mes=10
        cantidad=30
   CASE mes=11
        cantidad=31
   CASE mes=12
        cantidad=30
ENDCASE
RETURN(cantidad)

***********

Function Nada()

Return("")

**********

FUNCTION divisible

PARAMETERS dividendo,divisor
cociente=dividendo/divisor
IF ROUND(cociente,0)*divisor#dividendo
   divisible=.T.
ELSE
   divisible=.F.
ENDIF
RETURN(divisible)

***********

Function PathBases()
Return vPathBases

Procedure SetPathBases(x)
vPathBases:= x
Return vPathBases

Function SaveStat()
Return {Row(),Col(),SetCursor(),SetColor(),GetList}

Function RestStat(aStat)
SetPos(aStat[1],aStat[2])
SetCursor(aStat[3])
SetColor(aStat[4])
GetList:= aStat[5]
Return {Row(),Col(),SetCursor(),SetColor(),GetList}

**********

Function CountStr(cStr,cCadena)
Local nPos:=0
If (nPos:=At(cStr,cCadena)) > 0
   Return 1+CountStr(cStr,SubStr(cCadena,nPos+1))
Else
   Return 0
EndIf

**********

Procedure __ndbApp(file)
local af1
local ca:=select()
nuse(file,{},.f.,.t.)
While !Eof()
   af1:= GetAField()
   (ca)->(PutAField(af1,1))
   dbSkip()
EndDo
nUse()
select (ca)
return

**********

procedure cambia_menos

rest screen from pant_blanca
keyb chr(27)
opcion = opcion - 1
if opcion < 1
opcion = cantvent
endif
senal = .t.
return

**********
procedure cambia_mas

rest screen from pant_blanca
keyb chr(27)
opcion = opcion + 1
if opcion > cantvent
opcion = 1
endif
senal = .t.
return

**********

procedure enter

keyb chr(13)
return

**********

procedure clave1

 set key 4 to
 set key 19 to
 set key 5 to nada
 set key 24 to enter
 clav1:=clav2:=clav3:=clav4:=.f.
 clav1:=.t.
return

**********

procedure clave2

 set key 5 to
 set key 24 to
 set key 19 to cambia_menos
 set key 4 to cambia_mas
 clav1:=clav2:=clav3:=clav4:=.f.
 clav2:=.t.
return

**********

procedure clave3

 set key 19 to
 set key 4 to
 set key 5 to
 set key 24 to
 clav1:=clav2:=clav3:=clav4:=.f.
 clav3:=.t.
return

**********

procedure clave4

 set key 19 to nada
 set key 4 to  nada
 set key 5 to
 set key 24 to
 clav1:=clav2:=clav3:=clav4:=.f.
 clav4:=.t.
return



FUNCTION centra(cad1,long,cad2)
DO CASE
    CASE PCOUNT()=1
        cad2:=SPACE(1)
        long:=78
    CASE PCOUNT()=2
        cad2:=SPACE(1)
ENDCASE
cad1:=REPLICATE(cad2,INT((long-LEN(cad1))/2))+cad1+ ;
     REPLICATE(cad2,INT((long-LEN(cad1))/2))
RETURN cad1

FUNCTION rjust(cad1,cad2)
IF PCOUNT() = 1
    cad2 := SPACE(1)
ENDIF
cad1 := REPLICATE(cad2,LEN(cad1)-LEN(LTRIM(RTRIM(cad1))))
RETURN cad1

Function tono
Local I
FOR i=1 TO 2
    TONE(1650-(18*i),2)
    TONE( 650-( 5*i),2)
NEXT
RETURN Nil

Function SaveKey(exceptionkey)
Local oKey:= {}

if exceptionkey==nil
   exceptionkey:= {}
endif

_Key(K_F1,exceptionkey,@oKey)
_Key(K_F2,exceptionkey,@oKey)
_Key(K_F3,exceptionkey,@oKey)
_Key(K_F4,exceptionkey,@oKey)
_Key(K_F5,exceptionkey,@oKey)
_Key(K_F6,exceptionkey,@oKey)
_Key(K_F7,exceptionkey,@oKey)
_Key(K_F8,exceptionkey,@oKey)
_Key(K_F9,exceptionkey,@oKey)
_Key(K_F10,exceptionkey,@oKey)
_Key(K_F11,exceptionkey,@oKey)
_Key(K_F12,exceptionkey,@oKey)
_Key(K_CTRL_F1,exceptionkey,@oKey)
_Key(K_CTRL_F2,exceptionkey,@oKey)
_Key(K_CTRL_F3,exceptionkey,@oKey)
_Key(K_CTRL_F4,exceptionkey,@oKey)
_Key(K_CTRL_F5,exceptionkey,@oKey)
_Key(K_CTRL_F6,exceptionkey,@oKey)
_Key(K_CTRL_F7,exceptionkey,@oKey)
_Key(K_CTRL_F8,exceptionkey,@oKey)
_Key(K_CTRL_F9,exceptionkey,@oKey)
_Key(K_CTRL_F10,exceptionkey,@oKey)
_Key(K_CTRL_F11,exceptionkey,@oKey)
_Key(K_CTRL_F12,exceptionkey,@oKey)
_Key(K_ALT_F1,exceptionkey,@oKey)
_Key(K_ALT_F2,exceptionkey,@oKey)
_Key(K_ALT_F3,exceptionkey,@oKey)
_Key(K_ALT_F4,exceptionkey,@oKey)
_Key(K_ALT_F5,exceptionkey,@oKey)
_Key(K_ALT_F6,exceptionkey,@oKey)
_Key(K_ALT_F7,exceptionkey,@oKey)
_Key(K_ALT_F8,exceptionkey,@oKey)
_Key(K_ALT_F9,exceptionkey,@oKey)
_Key(K_ALT_F10,exceptionkey,@oKey)
_Key(K_ALT_F11,exceptionkey,@oKey)
_Key(K_ALT_F12,exceptionkey,@oKey)
_Key(K_SH_F1,exceptionkey,@oKey)
_Key(K_SH_F2,exceptionkey,@oKey)
_Key(K_SH_F3,exceptionkey,@oKey)
_Key(K_SH_F4,exceptionkey,@oKey)
_Key(K_SH_F5,exceptionkey,@oKey)
_Key(K_SH_F6,exceptionkey,@oKey)
_Key(K_SH_F7,exceptionkey,@oKey)
_Key(K_SH_F8,exceptionkey,@oKey)
_Key(K_SH_F9,exceptionkey,@oKey)
_Key(K_SH_F10,exceptionkey,@oKey)
_Key(K_SH_F11,exceptionkey,@oKey)
_Key(K_SH_F12,exceptionkey,@oKey)
Return oKey

Function _Key(K,E,oKey)
if aScan(E,K) == 0
   aAdd(oKey,{K,setkey(K,NIL)})
endif
return

Function RestoreKey(oKey)
local k
for k:= 1 to len(oKey)
   SetKey(oKey[k,1],oKey[k,2])
endfor
Return

Function TToN(x)
Local h:= Val(SubStr(x,1,2)),m:= Round(Val(subStr(x,4,2))/100,2)
Return Round(h+m,2)

**************

Function NToT(x)
Return StrTran(str(x,5,2)+'.00','.',':')

**************

FUNCTION GETAFIELD(MODO)

LOCAL RTA:= ARRAY(FCOUNT(),2)
LOCAL  AN:= ARRAY(FCOUNT())
LOCAL  AT:= ARRAY(FCOUNT())
LOCAL  AD:= ARRAY(FCOUNT())
LOCAL  AL:= ARRAY(FCOUNT())
LOCAL  I
IF MODO==NIL
   MODO:= 1
ENDIF
AFIELDS(AN,AT,AL,AD)
FOR I:= 1 TO FCOUNT()
    DO CASE
    CASE AT[I]=='C'
         RTA[I,2]:= "@!"
    CASE AT[I]=='D'
         RTA[I,2]:= NIL
    CASE AT[I]=='L'
         RTA[I,2]:= NIL
    CASE AT[I]=='N'
         RTA[I,2]:= REPLICATE("9",AL[I])
         IF AD[I]>0
            RTA[I,2]:= STUFF(RTA[I,2],AL[I]-AD[I],1,".")
         ENDIF
    ENDCASE
    IF MODO==1
       RTA[I,1]:= FIELDGET(I)
    ELSE
       DO CASE
       CASE AT[I]=='C'
            RTA[I,1]:= SPACE(AL[I])
       CASE AT[I]=='D'
            RTA[I,1]:= CTOD('')
       CASE AT[I]=='L'
            RTA[I,1]:= .F.
       CASE AT[I]=='N'
            RTA[I,1]:= 0
       ENDCASE
    ENDIF
ENDFOR
RETURN RTA

***********

PROCEDURE PUTAFIELD(AF,MODO,aCAMP)

LOCAL RTA:= ARRAY(FCOUNT())
IF MODO==NIL
   MODO:= 0
ENDIF
IF MODO==1
   NDBAPPEND()
ELSE
   NRLOCK()
ENDIF
IF aCAMP==Nil
   FOR I:= 1 TO FCOUNT()
       IF AF[I,1]<>NIL
          FIELDPUT(I,AF[I,1])
       ENDIF
   ENDFOR
ELSE
   FOR I:= 1 TO LEN(aCAMP)
       IF AF[aCAMP[I,1],1]<>NIL
          FIELDPUT(aCAMP[I,2],AF[aCAMP[I,1],1])
       ENDIF
   ENDFOR
ENDIF
UNLOCK
RETURN

**********

FUNCTION GETAFIELD2()
LOCAL RTA:= ARRAY(FCOUNT())
FOR I:= 1 TO FCOUNT()
    RTA[I]:= FIELDGET(I)
ENDFOR
RETURN RTA

PROCEDURE PUTAFIELD2(AF,MODO,aCAMP)
LOCAL RTA:= ARRAY(FCOUNT())
IF MODO==NIL
   MODO:= 0
ENDIF
IF MODO==1
   NDBAPPEND()
ELSE
   NRLOCK()
ENDIF
IF aCAMP==Nil
   FOR I:= 1 TO min(FCOUNT(),len(af))
       IF AF[I]<>NIL
          FIELDPUT(I,AF[I])
       ENDIF
   ENDFOR
ELSE
   FOR I:= 1 TO LEN(aCAMP)
       IF AF[aCAMP[I,1]]<>NIL
          FIELDPUT(aCAMP[I,2],AF[aCAMP[I,1]])
       ENDIF
   ENDFOR
ENDIF
UNLOCK
RETURN

**********

FUNCTION VALIFEC(X,VF)
LOCAL RTA:= .F.
IF EMPTY(X)
   GETDATE()
ELSE
   RTA:= &VF
ENDIF
RETURN RTA
