/***
*       Fuera.prg
*       Standard Clipper 5.1 Functions.
*       Copyright (c) 1992-95 Organización & Sistemas. All rights reserved.
*
*       Compile:  /m/n/b
*/

#include "error.ch"
#include "box.ch"
#include "inkey.ch"
#include "print.ch"
#include "memoedit.ch"
#include "setcurs.ch"
#include "dbedit.ch"

#include "getexit.ch"

#define _GET_INSERT_ON   7     // "Ins"
#define _GET_INSERT_OFF  8     // "   "
#define _GET_INVD_DATE   9     // "Invalid Date"
#define _GET_RANGE_FROM  10    // "Range: "
#define _GET_RANGE_TO    11    // " - "

#define K_UNDO          K_CTRL_U

STATIC sbFormat
STATIC slUpdated := .F.
STATIC slKillRead
STATIC slBumpTop
STATIC slBumpBot
STATIC snLastExitState
STATIC snLastPos
STATIC soActiveGet
STATIC scReadProcName
STATIC snReadProcLine
STATIC SegDir:="F:\LOGIN\SEG\"
STATIC Printer:=0 // impresora por defecto: Epson esc/p
STATIC spacing:= 240
STATIC Papel:=0 // legal
STATIC ImprCtrl:=.f. // control de impresion activo
STATIC PuertoSal:=""   // puerto de salida impresa
STATIC prndef:= ""
STATIC lstport:= ""
STATIC lstarch:= ""
STATIC aprn:= {}
STATIC Estado:=0 // Estado indica el modo del modulo de mensajes
STATIC __modocasa:= .f.

#define GSV_KILLREAD       1
#define GSV_BUMPTOP        2
#define GSV_BUMPBOT        3
#define GSV_LASTEXIT       4
#define GSV_LASTPOS        5
#define GSV_ACTIVEGET      6
#define GSV_READVAR        7
#define GSV_READPROCNAME   8
#define GSV_READPROCLINE   9

#define GSV_COUNT          9

#define NTRIM(n)                ( LTrim(Str(n)) )

Static aNegrita:= {}
Static prdev2:= .t.
Static _EstoyEnTabla:=.f.
Static filetxt2:= ' '
Static prn:= .f.
Static scrprn
Static __ch:= ''
Static dbfAutom:= .f.
Static openIndex:= .t.

Static PrevPosCalc:= 55

Static MenuBar:= {}
Static MenuItem:= {}
Static SubMenuItem:= {}
Static COptSMItem:= 1
Static COptMItem:= 1
Static COptMBar:= 1
Static SubMenu:= .f.
Static ScrMenu

Static Clav1:= .F.
Static Clav2:= .F.
Static Clav3:= .F.
Static Clav4:= .F.

Static cajass     :="w/n/w/n/w/n"        //1
Static Tablas     :="w/n/w/n/w/n"        //2
Static Mensajes   :="n/w,n/w,"           //3
Static TeclasPract:="w/n/w/n,w/n"        //4
Static Textos     :="w/n/w/n/w/n"        //5
Static TextosInv  :="n/w/w/n/w/n"        //6
Static TextosInv2 :="n/W,n/w,/w/n"       //7
Static Fondos     :="w/n/w/n/w/n"        //8
Static Sombras    :="w/n/w/n/w/n"        //9
Static Menues     :="w/n/w/n/w/n"        //10
Static Edicion    :="n/w/n/w/n/w"        //11
Static MenuSel    :="I"
Static MenuTxt    :="W/N"
Static MenuLet    :="W+/N"
Static TextosInv3 :="w+/n/w/n/w/n"       //15

Static Ins:=.F.
Static zMostrar:=.F.
Static zInColu:=.F.
Static zModificar:=.F.
Static zModif:=.F.
Static tPantalla

Static STATUS_DBF:= {}
Static SELECT_ACT:= 0

Function mntfloppy(sn)
/*
if sn
   error("INSERTE EL DISQUETE EN EL SERVER")
   __run('mount /mnt/floppy')
else
   __run('umount /mnt/floppy')
   error("RETIRE EL DISQUETE DEL SERVER")
endif
*/
return

Function dtoc4(f)
local _d:= day(f)
if _d<=15
    _d:= 16
endif
return strzero(_d,2)+"/"+strzero(month(f),2)+"/"+strzero(year(f),4)

Function inskey()
local scr:= saveScreen()
local getlist:= {}
local xnro:= 0
@ 1,1 Say "ALT-" Get xnro
read
KeyBoard(Chr(0))
nInkey()
if xnro>0
   HB_KEYPUT(xnro)
endif
restore screen from scr
Return

**********************


Function PrDev()

Return Prdev2

Function Clav1(x)

if x==nil
   Clav1:= x
endif
Return Clav1

Function Clav2(x)

if x==nil
   Clav2:= x
endif
Return Clav2

Function Clav3(x)

if x==nil
   Clav3:= x
endif
Return Clav3

Function Clav4(x)

if x==nil
   Clav4:= x
endif
Return Clav4

FUNCTION err_msg
  PARAMETERS row_,col_,msg_,tie_
  SAVE SCREEN
  IF col_ = 99
     col_ = 40-(LEN(msg_)/2)
  ENDIF
  @ row_,col_ SAY msg_ color textosinv
  nINKEY(tie_)
  RESTORE SCREEN
RETURN(.T.)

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

**********

*     RUTINAS DE RED                                *

**********

* RUTINA COMIENZO DE RED
* VARIABLES GENERALES

Procedure keyb(t)
keyboard (t)
return

Function prnscr()
local scr:= saveScreen()
local i
local impar:= .t.
local rta:= ""
local contcol:= 0
startprint(,1)
SetOrientation(1)
for i:= 1 to len(scr)
   if impar
      rta+= substr(scr,i,1)
      contcol++
      if contcol>maxcol()
         ? rta
         rta:= ""
         contcol:= 0
      endif
   endif
   impar:= !impar
endfor
SetOrientation()
endprint()
Return

Function txtscr()
local scr:= saveScreen()
local i
local impar:= .t.
local rta:= ""
local contcol:= 0
for i:= 1 to len(scr)
   if impar
      rta+= substr(scr,i,1)
      contcol++
      if contcol>maxcol()
         rta+= chr(13)+chr(10)
         contcol:= 0
      endif
   endif
   impar:= !impar
endfor
return rta

function modocasa()
   local h
   setkey(K_CTRL_P, nil)
   __modocasa:= !__modocasa
   showmodocasa()
   if __modocasa
      h:= fcreate(lnetname()+".casa")
      fwrite(h,dtos(date())+time())
      fclose(h)
      hb_run("scp "+lnetname()+".casa ipgame:/srv/sistema/"+lnetname()+".casa")
      //Error("MODO CASA","ACTIVADO")
   else
      ferase(lnetname()+".casa")
      hb_run('ssh ipgame "rm /srv/sistema/'+lnetname()+'.casa"')
      //Error("MODO CASA","DESACTIVADO")
   endif
   setkey(K_CTRL_P, {|| modocasa()})
return

function showmodocasa()
   if __modocasa
      SAY("Casa "+time(), maxrow(), 1,"W+/N")
   else
      SAY("     "+time(), maxrow(), 1,"W+/N")
   endif
return __modocasa

function getmodocasa()
return __modocasa

PROCEDURE CARRED(modo)
PUBLIC SHARED,OFF,ALL,ON,EXCLUSIVE,INDEX,zInSitu:=.F.

REQUEST HB_LANG_ES
REQUEST HB_CODEPAGE_ES850C
HB_CDPSELECT('ES850C')
HB_SETTERMCP('ES850C')
HB_LANGSELECT('ES')

setkey(K_ALT_T, {|| inskey()})

if alltrim(upper(getenv("USER")))$"^MATILDE^CONTADOR^RODRIGO^"
   hb_idleAdd( {|| showmodocasa() } )
   setkey(K_CTRL_P, {|| modocasa()})
endif

ifnil(@modo,.t.)
STORE 0   TO SHARED
STORE 1   TO ALL,EXCLUSIVE
STORE 100 TO INDEX
STORE "1" TO ON
STORE "0" TO OFF

SET SCORE OFF
SET WRAP ON
//SET DATE FRENCH
SET DELETE ON
SET KEY K_F1 TO VERBASE()
SET CONFIRM ON
SET EXCLUSIVE OFF

SET EPOCH TO (year(date())-75)
SET DATE TO BRITISH

if !modo
   dbfAutom:= .t.
endif
ErrorBlock( {|e| DefError(e)} )
SetCancel(.f.)
SetKey(K_ALT_C,{|cProc,nLine,cVar| altc(cProc,nLine,cVar)})

if alltrim(upper(getenv("USER")))$"^MATILDE^CONTADOR^RODRIGO^"
   __modocasa:= file(lnetname()+".casa")
   showmodocasa()
else
   __modocasa:= .f.
endif

RETURN

**********

/*Function SendMsg()

local getlist:= {}
local scr:= saveScreen(),op,xmsg:= space(30)
local ca:= select()
local oldKey:= SetKey(K_ALT_M,{|| nil})

nRecu(10,10,13,70)
@ 11,11 Say "mensaje:" Get xmsg Picture "@!" valid !Empty(xmsg)
Read
if lastkey()!=27
   SetOpenIndex(.f.)
   nUse("machines",{"machines"},.t.,.t.)
   SetOpenIndex(.t.)
   aList:= nNetLGUser()
   aList:= aSort(aList)
   Fin:= .f.
   While !Fin
      Fin:= .t.
      For i:= 1 to len(aList)-1
         if aList[i]==aList[i+1]
            aList:= aDel(aList,i)
            aList:= aSize(aList,len(aList)-1)
            Fin:= .f.
            Exit
         endif
      EndFor
   EndDo
   aDatos:= {}
   aAdrStr:= {}
   For number:= 1 to len(aList)
     nro:= 0
     while .t.
       nro++
       adr:= right(nnetAdr(aList[number],nro),12)
       if adr!=lnetname()
          If !Empty(adr)
             aAdd(aAdrStr,machines->(cmpReturn(adr,{|| descrip},1,.f.)))
             aAdd(aDatos,{adr,aList[number],nro})
          else
             exit
          endif
       endif
     endDo
   endFor

   machines->(nUse())
   if ca>0
      Select (CA)
   endif

   aAdd(aAdrStr,"ENVIAR A TODOS")

   op:= confirm("Destino:",aAdrStr,12,12,"M")
   if op>0
      if op<len(aAdrStr)
         xxx:= nNETOCNUMS(aDatos[op,2])
         xRun:= 'SEND "'+AllTrim(xmsg)+'" TO STATION '+Str(Asc(SubStr(xxx,aDatos[op,3],1)),1)+' >NUL'
         Run (xRun)
         restore Screen From Scr
      endif
      if op==len(aAdrStr)
         For op:= 1 to Len(aDatos)
            xxx:= nNETOCNUMS(aDatos[op,2])
            xRun:= 'SEND "'+AllTrim(xmsg)+'" TO STATION '+Str(Asc(SubStr(xxx,aDatos[op,3],1)),1)+' >NUL'
            Run (xRun)
            restore Screen From Scr
         EndFor
      endif
   endif
endif
restore Screen From Scr
SetKey(K_ALT_M,oldKey)
Return */

/*EXIT PROCEDURE CerrarMsg()

if Upper(GetEnv("MSG"))="ON"
   NNETMSGCLO()
EndIf

Return Nil*/

/*Function NetMsg()
  LOCAL cMsg:=NNETMSGRD()

  @ MaxRow(),0 SAY PadC(AllTrim(cMsg)+" ("+Time()+")",80)
  Tone(100,3)
  Tone(200,3)
  Tone(300,3)
  Tone(400,3)
  Tone(100,3)
  Tone(200,3)
  Tone(300,3)
  Tone(400,3)

RETURN(NIL)*/

PROCEDURE RAPPEND(xpar1)
ndbAppend()
RETURN

PROCEDURE RCLOSE(xpar1)
IF xpar1 != Nil
   DO CASE
    CASE xpar1 = 1
      CLOSE DATA
    CASE xpar1 = 100
      CLOSE INDEXES
   ENDCASE
ELSE
   nUSE()
ENDIF
RETURN


PROCEDURE RFLOCK(xpar1)
nFLock()
RETURN

PROCEDURE RRLOCK(xpar1)
nRLock()
RETURN

PROCEDURE RUNLOCK
ndbUnLock()
RETURN

PROCEDURE RUSE(xpar1,xpar2)
Local aIndex:={},nCnt,cAux

IF PCOUNT() = 1
   xpar2=0
ENDIF

xi=0
xi1=""
xi2=""
xi3=""
xi4=""
xi5=""
xi6=""
xi7=""
xi8=""
xi9=""
xi10=""
xi11=""
xi12=""
xi13=""
xi14=""
xi15=""
xlon = LEN(xpar1)
IF xlon > 0
   xpar1 = lower(xpar1)
   DO CASE
   CASE AT("index", xpar1) > 0
      xpos = AT("index",xpar1)
      xpa1 = SUBSTR(xpar1,1,xpos-1)
      xi=0
      xpar1 = SUBSTR(xpar1,xpos+5,LEN(xpar1))
      DO WHILE AT(",",xpar1) > 0
         xi=xi+1
         xpos = AT(",",xpar1)
         IF xpos>0
            xa="xi"+ALLTRIM(STR(xi,2))
            &xa=SUBSTR(xpar1,1,xpos-1)
         ELSE
            EXIT
         ENDIF
         xpar1=SUBSTR(xpar1,xpos+1,LEN(xpar1))
      ENDDO
      xi = xi+1
      xa="xi"+AllTrim(STR(xi,2))
      &xa=xpar1
      // Calculo de Array de Indices
      For nCnt=1 to xi
          cAux:="xi"+Alltrim(Str(nCnt))
          cAux:=&cAux
          aadd(aIndex,cAux)
      Next
      Nuse(Xpa1,aIndex,xPar2==0)
   CASE xpar2 = 1
      nUse(xpar1,{},.f.)
   OTHERWISE
      nUse(xpar1,{},.t.)
   ENDCASE
ELSE
   nUSE()
ENDIF

RETURN

PROCEDURE RERRGRL
   PARAMETERS param1_, param2_, param3_
   DO CASE
      CASE param1_ = 40
         @ 22,2 SAY " ERROR EN BLOQUEO DE ARCHIVO" color "W+"
      CASE param1_ = 41
         @ 22,2 SAY " ARCHIVO BLOQUEADO POR OTRA TERMINAL" color "W+"
      CASE param1_ = 42
         @ 22,2 SAY " ERROR EN BLOQUEO DE REGISTRO" color "W+"
      CASE param1_ = 43
         @ 22,2 SAY " REGISTRO BLOQUEADO POR ESTA TERMINAL" color "W+"
      CASE param1_ = 44
         @ 22,2 SAY " NO SE PUEDE ABRIR COMO EXCLUSIVO ARCHIVO: "+xpar1 color "W+"
      CASE param1_ = 49
         @ 22,2 SAY " ERROR EN USO DE PROCEDIMIENTO " color "W+"
      OTHERWISE
         @ 22,2 SAY "ERROR DETECTADO EN BLOQUEO DE ARCHIVOS" color "W+"
   ENDCASE
   @ col(),row() SAY "<Oprima ENTER>" color "W*+"
   nInkey(0)
RETURN

FUNCTION ljust
PARAMETERS cad1,cad2
IF PCOUNT()=1
    cad2:=SPACE(1)
ENDIF
cad1:=LTRIM(RTRIM(cad1)) + ;
REPLICATE(cad2,LEN(cad1)-LEN(LTRIM(RTRIM(cad1))))
RETURN cad1

FUNCTION leftj
PARAMETERS cad1,cad2
IF PCOUNT()=1
    cad2:='0'
ENDIF
cad1:=REPLICATE(cad2,LEN(cad1)-LEN(ALLTRIM(cad1)))+ALLTRIM(cad1)

RETURN cad1

*************************
FUNCTION nNegrita(str)

// enfatizado
IF PRDEV2
   RETURN(str)
ELSE
  do case
    case printer=1
         return(chr(27)+"(s2B"+str+chr(27)+"(s0B")
    case printer=2
         return("{b=y}"+str+"{b=n}")
    otherwise
         RETURN(CHR(27)+CHR(69)+str+CHR(27)+CHR(70))
  endcase
ENDIF
return str

**************************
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
  case Printer=1
     ?? chr(27)+"&l"+ltrim(str(n))+"D"
  case Printer=2
     spacing:= int(240*6/n)
     ?? "{spacing="+alltrim(str(spacing))+"}"
  otherwise
     k:=int(216/n)%256
     ??chr(27)+"3"+chr(n)
endcase
return


*************************
FUNCTION nExpande(str)
//expandido
IF PRDEV2
   RETURN(str)
ELSE
  do case
    case printer=1
         return (CHR(27)+"(10U"+chr(27)+"(s1p15v0s1b4101T"+str+chr(27)+"(s0p10h0s0b4099T"+chr(27)+"(10U")
         // return(chr(27)+"(s5H"+str+chr(27)+"(s10H")
    case printer=2
         return "{f=times new roman;s=17}"+str+"{f=courier new;s=12;\N}"
    otherwise
         RETURN(CHR(14)+str+CHR(20))
  endcase
ENDIF
return str


*************************
FUNCTION nComprime(str)
IF PRDEV2
   RETURN(str)
ELSE
  do case
    case printer=1
         return(chr(27)+"(s17H"+str+chr(27)+"(s10H")
    case printer=2
         return "{s=7}"+str+"{s=12}"
    otherwise
         RETURN(CHR(15)+str+CHR(18))
  endcase
ENDIF
return str

*************************

FUNCTION nSubraya(str)
IF PRDEV2
   RETURN(str)
ELSE
  do case
    case printer=1
       return(chr(27)+"&d0D"+str+chr(27)+"&d@")
    case printer=2
       return("{u=y}"+str+"{u=n}")
    otherwise
       RETURN(CHR(27)+CHR(45)+CHR(1)+str+CHR(27)+CHR(45)+CHR(0))
  endcase
ENDIF
return str

*************************
Procedure SetSubrraya(x)
If !PRDEV2
   If x
    do case
     case printer=1
      ??chr(27)+"&d0D"
     case printer=2
      ?? "{u=y}"
     otherwise
      ?? CHR(27)+CHR(45)+chr(1)
    endcase
   Else
    do case
      case printer=1
      ??chr(27)+"&d@"
     case printer=2
      ?? "{u=n}"
     otherwise
      ?? CHR(27)+CHR(45)+chr(0)
    endcase
   EndIf
EndIf
Return



*************************
Procedure SetItalico(x)
If !PRDEV2
   If x
    do case
     case printer=1
      ??chr(27)+"(s1S"
     case printer=2
      ?? "{i=y}"
     otherwise
      ?? CHR(27)+CHR(52)
    endcase
   Else
    do case
      case printer=1
      ??chr(27)+"(s0S"
     case printer=2
      ?? "{i=n}"
     otherwise
      ?? CHR(27)+CHR(53)
    endcase
   EndIf
EndIf
Return


*************************
FUNCTION nItalico(str)
IF PRDEV2
   RETURN(str)
ELSE
  do case
    case printer=1
       return(chr(27)+"(s1S"+str+chr(27)+"(s0S")
    case printer=2
       return("{i=y}"+str+"{i=n}")
    otherwise
       RETURN(CHR(27)+CHR(52)+str+CHR(27)+CHR(53))
  endcase
ENDIF

*************************
FUNCTION nSupraIndice(str)
IF PRDEV2
   RETURN(str)
ELSE
  do case
   case printer=1
      return str
   case printer=2
      return str
  otherwise
   RETURN(CHR(27)+CHR(83)+CHR(0)+str+CHR(27)+CHR(84))
  endcase
ENDIF

*************************
FUNCTION nSubIndice(str)
IF PRDEV2
   RETURN(str)
ELSE
  do case
   case printer=1
      return str
   case printer=2
      return str
  otherwise
   RETURN(CHR(27)+CHR(83)+CHR(1)+str+CHR(27)+CHR(84))
  endcase
ENDIF

*************************
FUNCTION nDoubleStrike(str)
IF PRDEV2
   RETURN(str)
ELSE
  do case
    case printer=1
         return(chr(27)+"(s2B"+str+chr(27)+"(s0B")
    case printer=2
         return("{st=y}"+str+"{st=n}")
    otherwise
         RETURN(CHR(27)+CHR(71)+str+CHR(27)+CHR(72))
  endcase
ENDIF

*************************
FUNCTION expande
PARAMETER cadena,fil,col1,col2

IF iniciar
   @ fil,col1 SAY centra(cadena)
ELSE
  do case
    case printer=1
         @ fil,col2 say chr(27)+"(s5H"+cadena+chr(27)+"(s10H"
    case printer=2
         @ fil,col2 say "{f=times new roman;s=17}"+cadena+"{f=courier new;s=12;\N}"
    otherwise
         @ fil,col2 SAY CHR(14)+cadena+CHR(18)
  endcase
ENDIF
RETURN(.t.)


FUNCTION nSay(row,col,xpr,color)
if !prn
    DevPos( row, col )
    DevOut( xpr, color )
else
    if prow()>row
       eject()
    endif
    While prow()<row
       ?
    enddo
    if pcol()>col
       if pcol()==0 .and. prow()==0
          ? xpr
       else
          ?? xpr
       endif
    else
       if pcol()==col
          ?? xpr
       else
          ?? space(col-pcol()-1),xpr
       endif
    endif
endif

FUNCTION nSayp(row,col,xpr,pic,color)
if !prn
    DevPos( row, col )
    DevOutPict( xpr, pic , color )
else
    if pic!=nil
       xpr:= transform(xpr,pic)
    endif
    if prow()>row
       eject()
    endif
    While prow()<row
       ?
    enddo
    if pcol()>col
       ?? xpr
    else
       if pcol()==col
          ?? xpr
       else
          ?? space(col-pcol()-1),xpr
       endif
    endif
endif

***************************
FUNCTION EJECT()
local s
IF !PRDEV2 .or. !PRN
   do case
      case printer=1
         s:=chr(12)
      case printer=2
         s:= "{\np}"
      otherwise
         s:=chr(12)
   endcase
   if !prn
      if set(20)=="SCREEN" .OR. set(23)
         qqout(s)
      else
         @ prow(),pcol() Say s
      endif
   else
      ?? s
   endif
ENDIF
SetPrc(0,0)
RETURN NIL

*************************
Procedure SetComp(x)
If !PRDEV2
   If x
    do case
     case printer=1
      ??chr(27)+"(s17H"
     case printer=2
      ?? "{s=7}"
     otherwise
      ??Chr(15)
    endcase
   Else
    do case
      case printer=1
      ??chr(27)+"(s10H"
     case printer=2
      ?? "{s=12}"
     otherwise
      ?? Chr(18)
    endcase
   EndIf
EndIf
Return

*************************
Procedure SetNegrita(x)
If !PRDEV2
   If x
    do case
     case printer=1
      ?? chr(27)+"(s2B"
     case printer=2
      ?? "{b=y}"
     otherwise
      ??CHR(27)+CHR(69)
    endcase
   Else
    do case
      case printer=1
         ?? chr(27)+"(s0B"
     case printer=2
      ?? "{b=n}"
     otherwise
         ?? CHR(27)+CHR(70)
    endcase
   EndIf
EndIf
Return

*************************
FUNCTION comprime
PARAMETER cadena

IF iniciar
   RETURN(cadena)
ELSE
   do case
    case printer=0
         RETURN(CHR(15)+cadena+CHR(18))
    case printer=1
         return(chr(27)+"(s17H"+cadena+chr(27)+"(s10H")
    case printer=2
         return "{s=7}"+cadena+"{s=12}"
   endcase
ENDIF
RETURN(.t.)

**********

FUNCTION tMes(Valor)
If ValType(Valor)=='D'
  Valor:=Month(Valor)
ElseIf ValType(Valor)=='U' .or. ValType(Valor)<>'N'
  Valor:=Month(myDate())
EndIf
If !Rangos(Valor,1,12)
  Return Space(9)
EndIF

DECLARE meses[12]
meses[1]='ENERO'
meses[2]='FEBRERO'
meses[3]='MARZO'
meses[4]='ABRIL'
meses[5]='MAYO'
meses[6]='JUNIO'
meses[7]='JULIO'
meses[8]='AGOSTO'
meses[9]='SETIEMBRE'
meses[10]='OCTUBRE'
meses[11]='NOVIEMBRE'
meses[12]='DICIEMBRE'
RETURN(meses[valor])


**********

FUNCTION antig

PARAMETERS ingreso
netoanos=0
netomeses=0
cantdia=myDate()-ingreso
*
IF cantdia >= 365
    *
    cantanos=cantdia/365
    netoanos=ROUND(cantanos,0)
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
        IF dias > 0
            @ 03,01 SAY "DIAS: "+STR(dias)
        ENDIF
   ENDIF
ENDIF
cadena=STR(netoanos,2)+" Año/s"
RETURN (cadena)

*******************************
Procedure SetPageL(x)
If !PRDEV2
  do case
  case printer=1
   ?? chr(27)+"&l"+alltrim(str(x,3))+"F"
  otherwise
   ?? Chr(27)+Chr(67)+Chr(x)
  endcase
EndIf
Return


**************************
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

***********************
FUNCTION divisible

PARAMETERS dividendo,divisor
cociente=dividendo/divisor
IF ROUND(cociente,0)*divisor#dividendo
   divisible=.T.
ELSE
   divisible=.F.
ENDIF
RETURN(divisible)

Function prnDef(x)
if x<>nil
   prnDef:= x
endif
Return prnDef
*************

Function StartPrint(lpt,impresora,nform,cduplex)
* lpt: puerto de salida, anula a la definida por nform
* impresora: tipo de impresora:
*                               0: Epson Esc/P
*                               1: PCL 4
*                               2: PCL 5          no implementada(usar anterior)
*                               3: IBM Proprinter no implementada
*                               4: PostScript      " " (usar modo PCL)
*            anula a la definida por nform
* nform: numero de recurso del formulario a imprimir
*        setea papel, impresora, puerto, etc.
local prnok
local __lpt
ifnil(@cduplex,"N")
prdev:= .t.
prdev2:= .f.
if nform==nil
   imprctrl:=.f.
 else
   imprctrl:=.t.
   if impresora==nil
     impresora:=ObtTparaF(nform)
   endif
endif
if impresora==nil
   impresora=0
 else
   imprctrl:=.f.
endif
spacing:= 240
Printer:=impresora
if imprctrl
  Papel:=SetFormPap(nform)
  PuertoSal:=ObtPuertoForm(nform)
  lpt:=PuertoSal
else
  Papel:=0 // continuo
endif
ifnil(@lpt,prnDef())
if upper(lpt)=="LPT1"
   PrnOk:= isPrinter()
   DO While !PrnOk
      Confirm("IMPRESORA FUERA DE LINEA",{"VERIFIQUE!"},10,22,"B")
      PrnOk:= isPrinter()
   EndDo
endif
Set Console Off
Set Print On
lstport:= lpt
if "/"$lpt
   __lpt:= lpt+time()+".prn"
   while file(__lpt)
      __lpt:= lpt+time()+".prn"
   enddo
   Set Print to (__lpt) //&lpt
   lstarch:= __lpt
else
   Set Print to (lnetname()+".prn") //&lpt
   lstarch:= lnetname()+".prn"
endif
Set Device To Printer
SetPrc(0,0)
// ****** El bloque a continuacion es una copia del PrnFile()
// acordarse de mantenerlos sincronizados
do case
  case Printer=0
      qQout(CHR(27)+CHR(64))
  case Printer=1
      qQout(chr(27)+"E") //reset
      do case
         case papel==0
            // continuo?, usar el que haya
         case papel==26
            qQOUT(CHR(27)+"&l26A") //tamano de pagina: A4
         case papel==1
            qQOUT(CHR(27)+"&l1A") //tamano de pagina: Ejecutivo
         case papel==2
            qQOUT(CHR(27)+"&l2A") //tamano de pagina: Carta
         case papel==3
            qQOUT(CHR(27)+"&l3A") //tamano de pagina: Oficio
      endcase
      do case
         case papel==0
            //qQout(chr(27)+"&l99F") // pl=99
            qQOUT(CHR(27)+"&l26A") //tamano de pagina: A4
      endcase
      qQout(chr(27)+"9") //borrar margenes

      if cDuplex=="S"
         qQout(chr(27)+"&l1S")  //duplex
      endif
      qQOUT(CHR(27)+"&l6D") //lpi=6
      qQOUT(CHR(27)+"(10U"+chr(27)+"(s0p10h0s0b4099T") // Courier PC437 10pt
      //               \set              \tam.
endcase
Return

************

Function EndPrint(t,c,filepdf,Bandeja)
local stitle:= ""
local _xcola
local _xpdf
if t<>nil
   stitle:= " -t "+alltrim(t)
endif
ifnil(@bandeja,"TRAY1")
ifnil(@c,1)
Set Console On
Set Print Off
Set Print to
Set Device To Screen
if filepdf<>nil
   __run("pcl2pdf "+lnetname()+".prn "+filepdf)
else
   if !"/"$lstport
      dbcommitall() //para prevenir que se grabe todo
      _opt:= " -o inputslot="+Bandeja+" " 
      if !getmodocasa()
         //__run("pcl2ps "+lnetname()+".prn "+lnetname()+".ps")
         __run("lp -n "+str(c,1)+" -d "+lstport+stitle+" "+_opt+lnetname()+".prn")
      endif
      if lstport=="hp1600" .or. getmodocasa()
         //cola de impresion
         _xcola:= getenv("HOME")+"/pdfs"
         makedir(_xcola)
         while .t.
            _xpdf:= _xcola+"/"+dtos(date())+"_"+strtran(time(),":","-")+".pdf"
            if !file(_xpdf)
               exit
            endif
         enddo
         __run("pcl2pdf "+lnetname()+".prn "+_xpdf)
         __run("chmod 777 "+_xpdf)
         if  getmodocasa()
            __run("cp "+_xpdf+" /srv/spooler/hp-laser/"+right(_xpdf,18))
         else
            __run("evince "+_xpdf)
         endif
      endif
   endif
endif
prdev:= .f.
prdev2:= .f.
spacing:= 240
Printer:=0
if ImprCtrl
   ResetFormPap()
endif
Papel:= 0
PuertoSal:= prnDef() //"LPT1"
ImprCtrl:=.f.
Return

**********

Function StartPrn(x,impresora,nform)

**********
* x: .t. ==> a pantalla, .f.==> impresora
* impresora: tipo de impresora: (opcional)
*                               0: Epson Esc/P
*                               1: PCL 4
*                               2: PCL 5          no implementada(usar anterior)
*                               3: IBM Proprinter no implementada
*                               4: PostScript      " " (usar modo PCL)
*
* nform: codigo de formulario (numero de recurso) (opcional)
*        si impresora#nil, impresora tiene preferencia sobre nform

local rta:= .t.,nocontro:=.f.

aNegrita:= {}

if !(impresora==nil)
   nocontro:=.t.
endif
if nform==nil
   imprctrl:=.f.
 else
   imprctrl:=.t.
endif
If x==Nil
   if imprctrl.and.!nocontro
       set key 289 to SeleFormu()     // ALT-F
   endif
   rta:= RedirectPrn()
   if imprctrl.and.!nocontro
       set key 289 to
   endif
Else
   SetPrintF(x)
EndIf
if imprctrl.and.(impresora==nil)
     impresora:=ObtTparaF(nform)
endif
if impresora==nil
   impresora=0
endif
if nocontro
   imprctrl:=.f.
endif
spacing:= 240
Printer:=impresora
if imprctrl
  Papel:=SetFormPap(nform)
  PuertoSal:=ObtPuertoForm(nform)
 else
  Papel:=0 // continuo
  PuertoSal:= prnDef() //"LPT1"
endif

//prn:= rta
prn:= .t.

setprc(0,0)
scrprn:= savescreen(maxrow(),maxcol(),maxrow(),maxcol())
Return rta

**********

Procedure ClosePrn()

restScreen(maxrow(),maxcol(),maxrow(),maxcol(),scrprn)
MenDesde()
filetxt2:= aPrn[len(aPrn),1]
auxarea:= aPrn[len(aPrn),3]
(auxarea)->(dbclosearea()) //fprint
fErase(filetxt2)
aPrn:= aDel(aPrn,len(aPrn))
aPrn:= aSize(aPrn,len(aPrn)-1)
MenHasta()
prdev2:= .t.
prdev:= .t.
prn:=.f.
Papel:=0
if ImprCtrl
   ResetFormPap()
endif
ImprCtrl:=.f.
spacing:= 240
Printer:=0
puertosal:= prnDef() //"LPT1"
Return

**********

Function EndPrn(x, Conf,rt,st,sr,lpt,preview,_title,filepdf,Bandeja)

Local OldScr, OldColor, cDuplex:= "N", nCopy:= 1, I, PrnOk:= .T., PrnCancel:= 0, Scr, GL, h,;
      PrnHojaIni:= PrnHojaFin:= 0, ok
prn:= .f.
ifnil(@bandeja,"TRAY1")
Set Print To
restScreen(maxrow(),maxcol(),maxrow(),maxcol(),scrprn)
if preview==Nil
   preview:= .f.
endif

If x!=Nil
   nCopy:= x
EndIf
if lpt==nil
  if imprctrl
      lpt:=puertosal
  else
      lpt:= prnDef()
  endif
endif
If Conf==Nil
   Conf:= .T.
EndIf
OldScr:= SaveScreen( 0,0, MaxRow(),MaxCol()-1)
If PRDEV2 .Or. Upper(GetEnv("DEBUG"))=='ON'
   DispBox( 6,0, MaxRow(),MaxCol()-1, B_DOUBLE+" ",cajass)
   @ 6, 36 Say ' SALIDA ' Color 'I'
   MemoBrow( 7,2,  MaxRow()-1,MaxCol()-3,rt,st,sr)
Else
   ok:= .T.
   While ok
      if preview
         DispBox( 6,0, MaxRow(),MaxCol()-1, B_DOUBLE+" ",cajass)
         @ 6, 36 Say ' VISTA PREVIA ' Color 'I'
         MemoBrow( 7,2,  MaxRow()-1,MaxCol()-3,,,)
         ok:= Confirm("Imprime:",{"Si","No"})==1
         if !ok
            exit
         endif
      endif
      If Conf
         Save Screen To Scr
         DispBox(MaxRow()-3,0, MaxRow()-1,MaxCol()-1, B_SINGLE+" ",cajass)
         Err_Msg(maxrow()-2,01,PadC("Prepare la impresora. Pulse una tecla cuando este lista.",MaxCol()-2),0)
         Restore Screen From Scr
         If Conf .And. LastKey()==K_ESC
            PrnOk:= .F.
            Exit
         EndIf
      EndIf
      if !getmodocasa()
         if upper(LPT)=="LPT1"
            PrnOk:= isPrinter()
            While !PrnOk
               If Confirm('IMPRESORA FUERA DE LINEA !!!',If(Conf, {'Reintentar','Cancelar'}, {'Reintentar'}),10,22,"B") == 2
                  Exit
               EndIf
               PrnOk:= isPrinter()
            EndDo
         else
            PrnOk:= .t.
         endif
      else
         PrnOk:= .t.
      endif
      If PrnOk
         If x==Nil
            DispBox(MaxRow()-3,0, MaxRow()-1,MaxCol()-1, B_SINGLE+" ",cajass)
            gl:= getlist
            getlist:= {}
            @ maxrow()-2,01 Say "Cantidad de copias:" Color textosinv Get nCopy Picture "999" Valid nCopy>0
            @ maxrow()-2,35 Say "Hoja (Desde/Hasta)" Color textosinv Get prnHojaIni Picture "99999" Valid prnHojaIni>=0
            @ maxrow()-2,60 Say "/" Color textosinv Get prnHojaFin Picture "99999" Valid prnHojaIni>=0
	    	   if printer==1
               @ maxrow()-2,69 Say "Duplex" Color textosinv Get cDuplex Picture "!" valid cDuplex$"SN"	
	    	   else
	       		cDuplex:="N"
            endif	
         	@ maxrow()-2,80 Say lpt Color textosinv
            Read
            getlist:= gl
         EndIf
         Save Screen To Scr
         DispBox(MaxRow()-3,0, MaxRow()-1,MaxCol()-1, B_SINGLE+" ",cajass)
         @ maxrow()-2,01 Say PadC("Imprimiendo datos."+If(Conf," <Esc> Cancela Impresi¢n.",""),78) Color textosinv
         For I:= 1 To nCopy
            PrnCancel:= PrnFile( Conf, lpt, prnHojaIni, prnHojaFin, cDuplex,_title,filepdf,Bandeja)
            If PrnCancel==1
               Exit
            EndIf
         EndFor
         Restore Screen From Scr
         If PrnCancel!=2 .and. (!Conf .Or. PrnCancel==1 .Or. Confirm('Impresi¢n correcta?',{'Si','No'})==1)
            Exit
         EndIf
      Else
         Exit
      EndIf
   EndDo
EndIf
RestScreen( 0,0, MaxRow(),MaxCol()-1, OldScr)
MenDesde()
filetxt2:= aPrn[len(aPrn),1]
auxarea:= aPrn[len(aPrn),3]
(auxarea)->(dbclosearea()) //fprint
fErase(filetxt2)
aPrn:= aDel(aPrn,len(aPrn))
aPrn:= aSize(aPrn,len(aPrn)-1)
MenHasta()
prdev2:= .t.
prdev:= .t.
spacing:= 240
Printer:=0
Papel:= 0
if ImprCtrl
   ResetFormPap()
endif
ImprCtrl:=.f.
PuertoSal:= prnDef() //"LPT1"
Return PrnOk

Procedure acentos(x)
x:= strtran(x,'Ã¡',' ')
x:= strtran(x,'Ã©','‚')
x:= strtran(x,'é','‚') //Ã©
x:= strtran(x,'Ã­','¡')
x:= strtran(x,'Ã³','¢')
x:= strtran(x,'Ãº','£')
x:= strtran(x,'Ãœ','š')
x:= strtran(x,'Ã¼','')
x:= strtran(x,'Ã‘','¥')
x:= strtran(x,'Ã±','¤')
x:= strtran(x,'Âº','§')
x:= strtran(x,'Â¿','¨')
return x

**********

Function PrnFile(Conf, lpt, prnHojaIni, prnHojaFin, cDuplex,_title,filepdf,Bandeja)

Local Rta:= 0, PrnOk:= .T., auxDbf, curarea:= select(),prnHoja:= 1,ctrlHF:= .f.
Local __lpt
local _xcola
local _xpdf

ifnil(@Bandeja,"TRAY1")
ifNil(@prnHojaIni,0)
ifNil(@prnHojaFin,0)
if prnHojaFin>0
   ctrlHF:= .t.
endIf
Set Print On
Set Console Off
if "/"$lpt
   if printer==2
      __lpt:= lpt+time()+".rpv"
      while file(__lpt)
         __lpt:= lpt+time()+".rpv"
      enddo
      Set Print to (__lpt)
      lstport:= __lpt
      lstarch:= __lpt
   else
      __lpt:= lpt+time()+".prn"
      while file(__lpt)
         __lpt:= lpt+time()+".prn"
      enddo
      Set Print to (__lpt)
      lstport:= __lpt
      lstarch:= __lpt
   endif
else
   Set Print to (lnetname()+".prn")
   lstport:= (lnetname()+".prn")
   lstarch:= (lnetname()+".prn")
endif
SetPrc(0,0)
// ****** El bloque a continuacion es una copia del del startprint()
// acordarse de mantenerlos sincronizados
do case
  case Printer=0
      qQout(CHR(27)+CHR(64))
  case Printer=1
      qQout(chr(27)+"E") //reset
      do case
         case papel==0
            // continuo?, usar el que haya
         case papel==26
            qQOUT(CHR(27)+"&l26A") //tamano de pagina: A4
         case papel==1
            qQOUT(CHR(27)+"&l1A") //tamano de pagina: Ejecutivo
         case papel==2
            qQOUT(CHR(27)+"&l2A") //tamano de pagina: Carta
         case papel==3
            qQOUT(CHR(27)+"&l3A") //tamano de pagina: Oficio
      endcase
      do case
         case papel==0
            //qQout(chr(27)+"&l99F") // pl=99
            qQOUT(CHR(27)+"&l26A") //tamano de pagina: A4
      endcase
      qQout(chr(27)+"9") //borrar margenes
      if cDuplex=="S"
         qQout(chr(27)+"&l1S")  //duplex
      endif
      qQOUT(CHR(27)+"&l6D") //lpi=6
      qQOUT(CHR(27)+"(10U"+chr(27)+"(s0p10h0s0b4099T") // Courier PC437 10pt
      //               \set              \tam.
  case Printer=2
      qQout("report_title=Reporte fecha "+dtoc(mydate())+" "+time()+" "+lNetName()+chr(13))
      Qout("Papersize=A4"+chr(13))
      Qout("barwidth=2"+chr(13))
      Qout("spacing=240"+chr(13))
      Qout("[header]"+chr(13))
      Qout("{f=courier new;s=12}"+chr(13))
      Qout("[data]"+chr(13))
endcase
auxarea:= aPrn[len(aPrn),3]
Select (auxarea)
Go Top

While !Eof()
      If Conf .and. nInkey()==27
         Rta:= Confirm('Seleccione:',{'Cancela','Reinicia','Contin£a'},10,25,"B")
         if Rta==1 .or. Rta==2
            Exit
         else
            Rta:= 0
         Endif
      EndIf
      if !ctrlHF
         prnHojaFin:= prnHoja+1
      endIf
      if prnhoja>=prnHojaIni .and. prnHoja<=prnHojaFin
         if printer==2
            qout("{trim=N;567}"+RTrim(Linea)+chr(13))
         else
            qout(acentos(RTrim(Linea))+chr(13))
         endif
      endif
      if chr(12)$linea .or. "{\NP}"$linea
         prnHoja++
      endif
      Skip
EndDo

if _title<>nil
   _title:= " -t "+strtran(_title," ","_")
else
   _title:= ""
endif
Set Print To
Set Print Off
Set Console On
if filepdf<>nil
    __run("pcl2pdf "+lnetname()+".prn "+filepdf)
else
   if !"/"$lpt
      dbcommitall()
      _opt:= " -o inputslot="+Bandeja+" "
      if !getmodocasa()
         //__run("pcl2ps "+lnetname()+".prn "+lnetname()+".ps")
         __run("lp -d "+lpt+_title+" "+_opt+lnetname()+".prn")
      endif
      if lpt=="hp1600" .or. getmodocasa()
         //cola de impresion
         _xcola:= getenv("HOME")+"/pdfs"
         makedir(_xcola)
         while .t.
            _xpdf:= _xcola+"/"+dtos(date())+"_"+strtran(time(),":","-")+".pdf"
            if !file(_xpdf)
               exit
            endif
         enddo
         __run("pcl2pdf "+lnetname()+".prn "+_xpdf)
         __run("chmod 777 "+_xpdf)
         if  getmodocasa()
            __run("cp "+_xpdf+" /srv/spooler/hp-laser/"+right(_xpdf,18))
         else
            __run("evince "+_xpdf)
         endif
      endif
   endif
endif
select (curarea)
Return Rta

function xstr(n,l,d)
return strtran(str(n,l,d),".",",")


Function getlstport()
return lstport

Function getlstarch()
return lstarch

**********

Function RedirectPrn()

SetPrintF(PRDEV2:= Confirm('Seleccione...', {'Pantalla', 'Impresora'})!=2)
Return lastkey()!=27

**********

Function SetPrintF(newStatus)

Local e:= 1,aStru:= {},ca:= select()
PRDEV2:=NewStatus
prdev:= NewStatus
Iniciar:= NewStatus
filetxt2:= GetNomDbfAux("Print")
aadd(aStru,{"linea","c",340,0})
aadd(aStru,{"colores","c",80,0})
aadd(aStru,{"marca"  ,"c",1,0})
dbCreate(filetxt2,aStru)
numarea:= 250+len(aPrn)
select (numarea)
SetOpenIndex(.f.)
nUse(filetxt2,{},.f.,,,"fprint"+str(len(aPrn),1))
aAdd(aPrn,{filetxt2,"fprint"+str(len(aPrn),1),numarea})
SetOpenIndex(.t.)
select (ca)
Return NIL

**********

Static Function Swap(X,Y)

Local Temp:=X
X:= Y
Y:= Temp
Return NIL

**********

Function MemoBrow(nTop, nLeft, nBottom, nRight, rt, st, sr)

Local aLine, i:=1, sLine, eLine, sCol, fWide, lCount, Ch, aStru, cBuscar:= Space(60),oldCur
Local CurBase:= Select(), ext:= 1, e:= "001", auxDbf,xPos
local getlist:= {}

   Private nLinea

   if rt==NIL
      rt:= 1
   endif
   if sr==NIL
      sr:= 0
   endif
   if st==NIL
      st:=1
   endif
   aMarcas:= Array(10,2)
   muestrobarra:= .t.
   hbarra:= .t.
   nTop:= If( Valtype(nTop)!='N', 0, nTop)
   nLeft:= If( Valtype(nLeft)!='N', 0, nLeft)
   nBottom:= If( Valtype(nBottom)!='N', 24, nBottom)
   nRight:= If( Valtype(nRight)!='N', 79, nRight)

   If nTop>nBottom
      Swap(@nTop, @nBottom)
   EndIf

   If nLeft>nRight
      Swap(@nLeft, @nRight)
   EndIf

   auxarea:= aPrn[len(aPrn),3]
   Select (auxarea) //fPrint
   lCount:= LastRec()

   sCol:= 0
   fWide:= nRight - nLeft + 1

   sLine := rt
   eLine := nBottom - nTop + 1
   @ nTop-1, nLeft+5 Say " <Alt+B> -> Buscar  <Alt+N> -> Continuar " Color "I"

   scroll:= 0
   spcolor:= sucolor:= textosinv

   While .T.
      if rt>1
         Goto 1
         For i:= 1 To rt-1
            If !Eof()
               if nextkey()==0
                  if i<st
                     xLinea:= ExtraeChrCtrl(Linea)
                     PrnLineaBrow(SubStr(xLinea,sCol*4,fWide),cBuscar,nTop+i-1,nLeft,,RecNo(),sCol,sr)
                  else
                     xLinea:= ExtraeChrCtrl(Linea)
                     PrnLineaBrow(IF(sr>0,SubStr(xLinea,1,sr),'')+SubStr(xLinea,(sCol*4)+sr+1,fWide-sr),cBuscar,nTop+i-1,nLeft,,RecNo(),sCol,sr)
                  endif
               endif
               Skip
            Else
               @ nTop+i-1, nLeft Say Space(fWide) color textosinv
            EndIf
         EndFor
      endif
      Goto sLine
      plin:= ulin:= ''
      For i:= rt To eLine
         if Scroll!=0
            If !Eof()
               if i==rt
                  if aScan(aMarcas,{|x| x[1]==recno()})>0
                     spcolor:= MenuLet
                  endif
                  plin:= Linea
               endif
               if i==eLine
                  if aScan(aMarcas,{|x| x[1]==recno()})>0
                     sucolor:= MenuLet
                  endif
                  ulin:= Linea
               endif
               Skip
            else
               if i==rt
                  plin:= Linea
               endif
               if i==eLine
                  ulin:= Linea
               endif
            EndIf
         else
            If !Eof()
               if nextkey()==0
                  xLinea:= ExtraeChrCtrl(Linea)
                  lColor:= TextosInv
                  if aScan(aMarcas,{|x| x[1]==recno()})>0
                     lcolor:= MenuLet
                  endif
                  PrnLineaBrow(IF(sr>0,SubStr(xLinea,1,sr),'')+SubStr(xLinea,(sCol*4)+sr+1,fWide-sr),cBuscar,nTop+i-1,nLeft,lColor,RecNo(),sCol,sr)
               endif
               Skip
            Else
               @ nTop+i-1, nLeft Say Space(fWide) color textosinv
            EndIf
         EndIf
      EndFor
      if Scroll!=0
         Scroll(nTop+rt-1,nleft,nTop+eLine-1,nright,Scroll)
         if Scroll>0
            //poner ultima linea
            xLinea:= ExtraeChrCtrl(uLin)
            PrnLineaBrow(IF(sr>0,SubStr(xLinea,1,sr),'')+SubStr(xLinea,(sCol*4)+sr+1,fWide-sr),cBuscar,nTop+eLine-1,nLeft,suColor,sLine+eLine-1-(rt-1),sCol,sr)
         else
            //poner primera
            xLinea:= ExtraeChrCtrl(pLin)
            PrnLineaBrow(IF(sr>0,SubStr(xLinea,1,sr),'')+SubStr(xLinea,(sCol*4)+sr+1,fWide-sr),cBuscar,nTop+rt-1,nLeft,spColor,sLine,sCol,sr)
         endif
         spColor:= suColor:= textosinv
         Scroll:= 0
      EndIf
      if MuestroBarra
         // mostrar barra vertical de posicion
         sbarra:= Replicate("¦",nBottom-nTop+1)
         porBarra:= (100/lastrec())*sLine
         posBarra:= ((nBottom-nTop+1)/100)*porBarra
         sBarra:= stuff(sbarra,posBarra,1,"¦")
         For I:= 1 to len(sBarra)
            @ nTop+I-1,nRight+2 Say SubStr(sBarra,I,1) color nGetColor(1)
         EndFor
         MuestroBarra:= .f.
         // fin
      endif
      if hBarra
         // mostrar barra horizontal de posicion
         sbarra:= Replicate("¦",fWide)
         porBarra:= (100/180)*(sCol*4)
         posBarra:= ((fWide)/100)*porBarra
         sBarra:= stuff(sbarra,posBarra,1,"¦")
         @ nBottom+1, nLeft Say sBarra color nGetColor(1)
         hBarra:= .f.
         // fin
      endif
      Ch:= nInkey(0)
      Do Case
      Case Ch == 401 //K_CTRL_DN
         goto sLine
         Skip
         Locate Rest For Marca=="S"
         if Found()
            sLine:= recNo()
         else
            Goto sLine
         endif
         muestroBarra:= .t.
      Case Ch == 397 //K_CTRL_UP
         goto sLine
         skip -1
         While !Bof()
            if Marca=="S"
               sLine:= recNo()
               Exit
            endif
            Skip -1
         EndDo
         Goto sLine
         muestroBarra:= .t.
      Case Ch == K_ALT_B
         Save Screen
         oldCur:= SetCursor(1)
         @ nTop-1, nLeft+5 Say "                                         " Color "I"
         @ nTop-1,nLeft+5 Say "Buscar:" color textosinv Get cBuscar Picture "@S20"
         Read
         SetCursor(oldCur)
         Restore Screen
         if LastKey()!=27
            Locate For upper(AllTrim(cBuscar))$upper(Linea)
            if Found()
               sLine:= recNo()
            else
               Error("Dato no encontrado!!!")
               Goto sLine
            endif
         endif
         muestroBarra:= .t.
      Case Ch == K_ALT_N
         goto sLine
         Skip
         Locate Rest For upper(AllTrim(cBuscar))$upper(Linea)
         if Found()
            sLine:= recNo()
         else
            Error("Dato no encontrado!!!")
            Goto sLine
         endif
         muestroBarra:= .t.
      Case Ch == K_UP
         If sLine>rt
            sLine--
            Scroll:= -1
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         muestroBarra:= .t.
      Case Ch == K_DOWN
         If sLine<lCount
            sLine++
            Scroll:= 1
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         muestroBarra:= .t.
      Case Ch == K_PGUP
         If sLine==rt
            Tone(300)
            Clear TypeAhead
         EndIf
         If sLine>=eLine
            sLine-=eLine-rt
         else
            sLine:= rt
         EndIf
         If sLine<rt
            sLine:=rt
         EndIf
         muestroBarra:= .t.
      Case Ch == K_PGDN
         If sLine+eLine<lCount+1
            sLine+=eLine-rt
         ElseIf sLine!=lCount
            sLine:=lCount
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         muestroBarra:= .t.
      Case Ch == K_HOME
         If sLine>rt
            sLine:=rt
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         muestroBarra:= .t.
      Case Ch == K_END
         If sLine<lCount
            sLine:=lCount - eLine + rt
            if sLine<rt
               sLine:=rt
            EndIf
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         muestroBarra:= .t.
      Case Ch == K_LEFT
         If sCol>0
            sCol--
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         hBarra:= .t.
      Case Ch == K_RIGHT
         If sCol<45
            sCol++
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         hBarra:= .t.
      Case Ch == K_SH_TAB
         If sCol>0
            sCol-=5
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         hBarra:= .t.
      Case Ch == K_TAB
         If sCol<45
            sCol+=5
         Else
            Tone(300)
            Clear TypeAhead
         EndIf
         hBarra:= .t.
      Case Ch == K_ESC
         Exit
      Case Rangos(Ch,376,385)
         //alt 0 - alt 9 376-> alt 1
         aMarcas[Ch-376+1,1]:= sLine
         aMarcas[Ch-376+1,2]:= sCol
      Case Rangos(Ch,48,57)
         //0 - 9
         if ch==48
            if aMarcas[10,1]!=nil
               sLine:= aMarcas[10,1]
               sCol:= aMarcas[10,2]
            endif
         else
            if aMarcas[Ch-48,1]!=nil
               sLine:= aMarcas[Ch-48,1]
               sCol:= aMarcas[Ch-48,2]
            endif
         endif
         muestroBarra:= .t.
         hBarra:= .t.
      Case Ch == K_DEL
         aMarcas:= Array(10,2)
      OtherWise
         Tone(300)
      EndCase
   EndDo
   Select (CurBase)
Return Nil


Function RM(Str,fg,bg,busq)
local color
ifnil(@busq,.f.)
ifnil(@Str,"")
if nisColor()==1
   ifnil(@fg,11)
   ifnil(@bg,1)
else
   ifnil(@fg,15)
   ifnil(@bg,0)
endif
color:= chr(fg+(bg*16))
auxarea:= aPrn[len(aPrn),3] //fprint
replace (auxarea)->colores with RTrim((auxarea)->colores)+Str(pCol(),3)+Str(len(Str),3)+Color
if busq
   replace (auxarea)->marca with "S"
endif
Return Str

Procedure PrnLineaBrow(cMsg,cBuscar,row,col,lcolor,rec,sCol,sr)
local xmsg,msg,sen:= .t.,contcol:= 0,fondo:= Replicate(if(nisColor()==1,"",""),len(cMsg))
local auxColores,auxColor,column,long,color,msgAux,fpr,l1,senFondo:= .f.
local pc
local pr
local xcolor
auxarea:= aPrn[len(aPrn),3] //fprint
fpr:= (auxarea)->(recno())
cBuscar:= allTrim(cBuscar)
SetPos(row,col)
(auxarea)->(dbGoto(rec)) //fprint
auxColores:= RTrim((auxarea)->colores)
(auxarea)->(dbGoto(fpr))
if !empty(auxcolores)
   While .t.
      //extraigo de la lista de colores
      auxColor:= Left(auxColores,7)
      auxColores:= SubStr(auxColores,8)
      if Val(Left(auxColor,3))==0
         column:= Val(Left(auxColor,3))+1
      else
         column:= Val(Left(auxColor,3))+2
      endif
      long:= Val(SubStr(auxColor,4,3))
      if column<sr
         //desde column hasta min(sr,column+long) colorear
         l1:= min(sr-column+1,column+long)
         //si sobra long desde sr hasta sobrante de long - scol*4
         if long>l1
            long-=scol*4
         endif
         if long<l1
            long:= l1
         endif
      else
         column-=scol*4
         if column<=sr
            long-=sr-column+1
            column:= sr+1
         endif
      endif
      if long<0
         long:= 0
      endif
      color:=  SubStr(auxColor,7)
      if long>len(fondo)
         long:= len(fondo)
      endif
      fondo:=  Stuff(fondo,column,long,Replicate(color,long))
      senfondo:= .t.
      if Empty(auxColores)
         exit
      endif
   endDo
endif
if !empty(cBuscar)
   xMsg:= cMsg
   color:= chr(112)
   column:= 0
   While .t.
      if At(upper(cBuscar),upper(xMsg))!=0
         column+= At(upper(cBuscar),upper(xMsg))
         long:= len(cBuscar)
         xMsg:= SubStr(xmsg,At(upper(cBuscar),upper(xMsg))+Len(cBuscar))
         fondo:=  Stuff(fondo,column,long,Replicate(color,long))
         senFondo:= .t.
         column+=len(cBuscar)-1
      else
         exit
      endif
   endDo
endif
if senFondo
   pr:= row()
   pc:= col()
   msgAux:=""
   For i:= 1 to len(cMsg)
      xcolor:= alltrim(str(d2b(asc(subStr(fondo,i,1))),20,0))
      mcolorfg:= mcolor(b2d(val(left(xcolor,4))))
      mcolorbg:= mcolor(b2d(val(substr(xcolor,5,4))))
      xcolor:= mcolorfg+"/"+mcolorbg
      //DevPos(pr,pc+i-1)
      //DevOut( subStr(cMsg,i,1), xcolor )
      if alltrim(xcolor)=="R/B"
         xcolor:= textosinv
      endif	
      @ row(),col() say subStr(cMsg,i,1) color xcolor
   EndFor

   SetPos(pr,pc)

else
   ifnil(@lcolor,textosinv)
   @ row(),col() Say cMsg color lcolor
endif
Return

/*Procedure PrnLineaBrow(cMsg,cBuscar,row,col,lcolor)
local msg
ifnil(@lcolor,textosinv)
cBuscar:= allTrim(cBuscar)
SetPos(row,col)
While .t.
   if At(upper(cBuscar),upper(cMsg))!=0
      msg:= left(cmsg,At(upper(cBuscar),upper(cMsg))-1)
      cMsg:= SubStr(cmsg,At(upper(cBuscar),upper(cMsg))+Len(cBuscar))
      @ row(),col() Say msg color lcolor
      @ row(),col() Say cBuscar Color "I"
   else
      @ row(),col() Say cMsg color lcolor
      exit
   endif
endDo
Return*/

Function b2d(b)
local d
local i
d:= 0
b:= alltrim(str(b,20,0))
for i:= 1 to len(b)
   d:= d + (val(substr(b,i,1)) ** (len(b)-i) )
endfor
Return d

Function d2b(d)
local b:= ""
while d>1
   b:= b + str(d % 2,1)
   d:= int(d/2)
enddo
b:= b + str(int(d),1)
return val(b)

Function ExtraeChrCtrl(cMsg)
local i:= 0
local aChar:= {"@","","","","","-","-"+chr(0),"4","5","S"+chr(0),"T","S","G","H","E","F",""}
For i:= 1 to len(aChar)
   cMsg:= ECC(cMsg,aChar[I])
EndFor
Return cMsg

Function ECC(cMsg,ch)
local pos
pos:= at(Ch,cMsg)
if pos>0
   cMsg:= Left(cMsg,pos-1)+ECC(SubStr(cMsg,pos+len(Ch)),ch)
endif
Return cMsg


******************************
Function Confirm(msg,opt,row,col,modo,noRestore,fstOpt)

/* msg : Mensaje a mostrar antes de las opciones
   opt : matriz de cadenas conteniendo el texto de las opciones
  [row],[col]: fila y columna de la esq. sup. izq. de la ventana
  modo : col#nil   modo="M" : tipo men£ vertical:  |  msg  |
                                                   |  opc1 |
                                                   |  opc2 |
                   modo="B" : es asi: |        msg        |
                                      | opc1 opc2 opc3... |
         col=nil            : abajo, |msg  opc1 opc2 ....|
  noRestore: .t. para dejar las opciones en pantalla (no restore screen)
*/
Local Scr, i:= 1, colb:= 05+Len(msg), Rta:= 1, rr,cc,oc,ancho1,ancho,nmsg,SM,SMC
rr:= Row()
cc:= Col()
sm:= set(_SET_MESSAGE,maxrow()-1)
smc:= set(_SET_MCENTER,.T.)
if fstOpt!=Nil
   Rta:= fstOpt
endif
if noRestore==Nil
   noRestore:= .f.
endif
If modo==Nil
   Modo:="M"
EndIf
If Opt==Nil
   Opt:= {'Enter'}
EndIf
If Col==Nil
   Col:= 0
   alto:= 2
   ancho:= maxcol()-1
   If Row==Nil
      Row:= maxrow()-3
   EndIf
else
   If Row==Nil
      row:= (maxRow()/2)-2
   EndIf
   if modo=="M"
      alto:= len(opt)+1
      ancho:= max(maxlen(opt),len(msg)+2)+1
   else
      alto:= 4
      ancho1:= 0
      aEval(Opt,{|x| ancho1+=Len(if(valType(x)=="A",x[1],x))+3})
      ancho:= max(ancho1,len(msg)+2)+1
   endif
EndIf
Save Screen To Scr
Cajas(row,col,min(row+alto,maxRow()),col+ancho)
DispBox(row+1,col+1,min(row+alto-1,maxrow()-1),col+ancho-1,Space(9),cajass)
i:= 1
colb:= 05+Len(msg)
if col==0
   @ row+1,02 Say msg color cajass
   oc:= SetColor(menues)
   for i:= 1 to len(opt)
       nmsg:= (if(valType(opt[i])=="A".and.!Empty(opt[i,2]),PadC(opt[i,2],maxcol()+1),""))
       @ row+1,colb Prompt if(valType(opt[i])=="A",opt[i,1],opt[i]) message nmsg
       colb+= len(if(valType(opt[i])=="A",opt[i,1],opt[i]))+3
   EndFor
else
   oc:= SetColor(menues)
   if modo=="M"
      @ row,col+1 Say padc(msg,ancho-1,'-') color cajass
      StrAux:= {}
      MsgAux:= {}
      for i:= 1 to len(opt)
          aAdd(StrAux,padc(if(valType(opt[i])=="A",opt[i,1],opt[i]),ancho-1))
          aAdd(MsgAux,if(valType(opt[i])=="A",PadC(opt[i,2],maxcol()+1),""))
      EndFor
      Rta:= nChoice(row+1,col+1,min(row+len(opt),maxrow()-1),col+ancho-1,StrAux,,,noRestore,MsgAux,fstopt)
   else
      @ row+1,col+1 Say padc(allTrim(msg),ancho-1) color cajass
      if ancho1<ancho
         colb:= round(col+((ancho-ancho1)/2),0)+1
      else
         colb:= col+1
      endif
      for i:= 1 to len(opt)
          nmsg:= (if(valType(opt[i])=="A",PadC(opt[i,2],maxcol()+1),""))
          @ row+3,colb Prompt if(valType(opt[i])=="A",opt[i,1],opt[i]) message nmsg
          colb+= len(if(valType(opt[i])=="A",opt[i,1],opt[i]))+3
      EndFor
   endif
EndIf
if !(col!=0 .and. modo=="M")
   Menu To Rta
endif
SetColor(oc)
if !noRestore
   Restore Screen From Scr
endif
SetPos(rr,cc)
set(_SET_MESSAGE,SM)
set(_SET_MCENTER,SMC)
Return Rta

*************************
* Function nChoice() -> opcion

Function nChoice(r1,c1,r2,c2,aStr,aColor,fr,noRestore,aMsg,opini,displ,Sec,aKey)
*
* paramertos: r1,c1,r2,c2 -> ventana
*             aStr -> array de opciones
*             aColor -> array de colores
*             fr -> primer fila visible y actual
*             noResotre -> .t. no restaura pantalla
*             aMsg -> opcion de mensajes
*             opini -> opcion inicial por defecto es fr
*             displ -> muestra y se va
*             sec -> time
*
local i:= 1,f1:=1,f2:=r2-r1+1
local xr1:= r1
local p1:= 1
local scr:= saveScreen()
ifnil(@Sec,0)
keyout:= 0
ifnil(@noRestore,.t.)
ifnil(@displ,.f.)
if fr!=nil .and. (fr>=1 .and. fr<=len(aStr))
   // seteo la primer fila
   f1+= fr-1
   f2+= fr-1
   p1:= fr
else
   fr:= 1
endif
if aColor==Nil
   aColor:= Array(len(aStr),2)
   For I:= 1 to Len(aColor)
      aColor[I,1]:= nGetColor(13)
      aColor[I,2]:= nGetColor(12)
   EndFor
   I:= 1
EndIf
if aMsg==Nil
   aMsg:= Afill(Array(len(aStr),2),"")
EndIf
if opIni!=nil
   if opIni<1 .or. opIni>Len(aStr)
      opIni:= fr
   EndIf
   p1:= opIni
   if p1>f2
      f1+= p1-f2
      f2+= p1-f2
   else
      if p1<f1
         f2-= f1-p1
         f1-= f1-p1
      endif
   endif
endif
While .t.
   for i:= f1 to f2
      if i>len(aStr)
         exit
      endif
      if i==p1
         @ r1+i-f1,c1 Say aStr[i] Color aColor[i,2]
      else
         @ r1+i-f1,c1 Say aStr[i] Color aColor[i,1]
      endif
   endfor
   @ maxRow(),00 Say PadC(aMsg[p1],80) Color Mensajes
   if displ
      key:= K_ENTER
   else
      key:= nInkey(Sec)
   endif
   do case
   case key==K_DOWN
      p1++
      if p1>len(aStr)
         p1:= 1
         if p1<f1
            f2-= f1-p1
            f1-= f1-p1
         endif
      else
         if p1>f2
            f2++
            f1++
         endif
      endif
   case key==K_UP
      p1--
      if p1<1
         p1:= len(aStr)
         if p1>f2
            f1+= p1-f2
            f2+= p1-f2
         endif
      else
         if p1<f1
            f2--
            f1--
         endif
      endif
   case key==K_ENTER .or. key==K_ESC .or. key==K_CTRL_UP .or. key==K_CTRL_DOWN
      if key==K_ESC
         p1:= 0
      endif
      if Key==K_CTRL_UP
         keyout:= 2
      else
         keyout:= 1
      endif
      exit
   case key==0
      p1:= 0
      keyout:= 1
      exit
   case aKey<>nil 
      paKey:= ascan(aKey,{|x| x[1]==key})
      if paKey>0
         auxmov:= eval(aKey[paKey,2],p1)
	 if auxmov==1
            p1++
            if p1>len(aStr)
               p1--
            else
               if p1>f2
                  f2++
                  f1++
               endif
            endif
	 endif
	 if auxmov==-1
            p1--
            if p1<1
               p1:= 1
            else
               if p1<f1
                  f2--
                  f1--
               endif
            endif
	 endif
      endif
   endcase
enddo
if !noRestore
   Restore Screen From Scr
endif
Return p1


******************************
Function MaxLen(x)
local rta:= 0
For I:=1 To Len(x)
 If Len(if(valType(x[i])=="A",x[i,1],x[i]))>rta
    rta:=Len(if(valType(x[i])=="A",x[i,1],x[i]))
 Endif
EndFor
Return rta

******************************
Function GetNomDbfAux(dbf,ext)
Local e:= 1, h:= -1
dbf:= lower(dbf)
ifnil(@ext,'.dbf')
ext:= lower(ext)
While h==-1
   While File(PadR(dbf,5,"_")+StrTran(Str(e,3)," ","0")+ext)
      e++
   EndDo
   if e<100
      h:= FCreate(PadR(dbf,5,"_")+StrTran(Str(e,3)," ","0")+ext)
      If h==-1
         Error("Error Creando Archivo Temporal","LLamar al Analista")
         Quit
      Else
         FClose(h)
      EndIf
   else
      Error("Error Creando Archivo Temporal","LLamar al Analista")
      Quit
   endif
EndDo
Return PadR(dbf,5,"_")+StrTran(Str(e,3)," ","0")+ext

**********

**********

Function BorraAux()
Local aDir:= Directory("?????0*.*")
aEval(aDir,{|aFile| if(et(aFile[3],aFile[4])>10800 ,FErase(lower(aFile[1])), nil) })
//borrar si pasaron 10800 segundos o 3 horas
//aEval(aDir,{|aFile| FErase(lower(aFile[1])) })
Return

Function et(f,h) //elapsed time in seconds
local rta:= 0
local difdias:= (date()-f)*86400 //en segundos
if date()==f
   //diferencia de horas
   rta:= difhs(time(),h)
else
   if date()>f
      //sumar
      //horas desde h hasta el fin del dia
      //mas horas desde inicio del dia hasta time()
      //mas los dias intermedios (date()-f)-1
      rta:= difhs("24:00:00",h) + difhs(time(),"00:00:00") + (((date()-f)-1)*86400)
   else
      //idem anterior pero a la inversa      
      //sumar
      //horas desde time() hasta la media noche
      //horas desde la manana hasta h
      //mas dias intermedios
      rta:= -(difhs("24:00:00",time()) + difhs(h,"00:00:00") + (((f-date())-1)*86400))
   endif
endif
return rta

Function difhs(h1,h2)
local rta
local hmen
local hmay
local xsigno:= 1
local s1
local s2
if h1 == h2
   rta:= 0
else
   if h1 > h2
      hmen:= h2
      hmay:= h1
      xsigno:= 1
   else
      hmen:= h1
      hmay:= h2
      xsigno:= -1
   endif
   s1:= (val(substr(hmen,1,2))*3600) + (val(substr(hmen,4,2))*60) + val(substr(hmen,7,2))
   s2:= (val(substr(hmay,1,2))*3600) + (val(substr(hmay,4,2))*60) + val(substr(hmay,7,2))
   
   rta:= (s2 - s1) * xsigno     
   
endif
return rta




*******************
* Function Ayuda(Tit, Linea, Retorno, Dbf, Ord, X, Y, H, noMove )
*
* Se utiliza como ayuda de codigos en los gets.
*
* Parametros:
*
* Tit: Cabecera del browse de ayuda. (String) Ej: "Cod Denominacion"
*
* Linea: Define el renglon del browse de ayuda. (String)
* Ej: "MP_CODIGO+SP+MP_DENOM" donde SP es el separador por ej "¦"
*
* Retorno: Valor que es puesto en el buffer del teclado para que el get
*          lo tome sin necesidad de ser escrito. si va en NIL no hace nada
* Ej: "MP_CODIGO"
*
* Dbf, Ord: son para seleccionar otra area y/u otros indices.
* luego son puestos los valores ant.
*
* noMove: indica si se preserva la posicion del registro actual
*
* X,Y: son valores de la esquina sup. izq. del ventana,
*      si van en nil la funcion les asigna un valor opuesto al lugar donde
*      se efectua el get.
* H: es la altura del browse, por defecto va en 8
* aForm: es array para el formulario de abm
*

******************************
Function Ayuda2(Tit, Linea, Retorno, Dbf, Ord, X, Y, H, noMove, aForm , nogotop)

Local Scr,nw,pw
Local CA:= Select(), Co, OldCur
Local PRw:= Row(), PCl:= Col(), prevColor:= SetColor()
Local xx:= 0
Local nAntRecno
Private L:= 0
Private Search:= ''
Private T:= 0
Private Sen:= .T.
Private aF:= aForm
If NextKey()==0
   KeyBoard(Chr(0))
   nInkey()
EndIf
ifNil(@noMove,.f.)
Save Screen To Scr
If H==Nil
   H:= 8
EndIf
If Dbf!=Nil
   Select (Dbf)
EndIf
CO:= IndexOrd()
nAntRecno:= RecNo()
CurOrd:= 1
do Case
Case Valtype(Ord)=="N"
   dBSetOrder(Ord)
   aOrd:= {{"",1}}
Case Valtype(Ord)=="A"
   aOrd:= Ord
   dBSetOrder(Ord[1,2])
EndCase
if nogotop<>nil
   if !nogotop
      Go Top
   endif
else
   go top
endif
L:= Len(&Linea)
If X==Nil
   If Col()<(maxcol()/2)
      X:= maxcol()-3-L
   Else
      X:= 2
   EndIf
EndIf
If Y==Nil
   If Row()<(maxRow()/2)
      Y:= maxRow()-6-H
   Else
      Y:= 2
   EndIf
EndIf
SetColor(cajass)
Cajas(Y,X,Y+H+5,X+L+1)
Private Y1:=Y+H+4
Private X1:=X+Len(aOrd[1,1])+1
DispBox(Y+2,X+1,Y+2,X+L,B_SINGLE+" ",cajass)
DispBox(Y+H+3,X+1,Y+H+3,X+L,B_SINGLE+" ",cajass)
Y3:= Y+H+4
X3:= X+1
@ Y3,X3 Say aOrd[1,1] Color cajass
if Len(aOrd)>1
   @ Y3+1,X3 Say '¦F2-Orden+' Color cajass
endif
if af!=Nil
   @ Y3+2,X3 Say '+F3-Borra F4-Agrega F5-Modifica.' Color cajass
endif
SetColor(textosinv)
//_filtro:= SPACE(L)
//_filtroini:= dbfilter()
_linea:= linea
dbEdit(Y+1,X+1,Y+H+2,X+L,{Linea},"AyudaFun","@!",Tit)
If Retorno!=Nil .and. T!=K_ESC
   KeyBoard Chr(K_CTRL_U)+&Retorno
EndIf
dBSetOrder(CO)
//set filter to &(_filtroini)
if noMove
   dbGoto(nAntRecno)
endif
Select (CA)
Restore Screen From Scr
SetPos(PRw,PCl)
SetColor(PrevColor)
Return !(T==K_ESC)

function _marca(x)
local xr:= row()
local xc:= col()
@ 1,1 Say str(x,1)+" "+time()
setpos(xr,xc)
return

Function AyudaFun(Pos,Mode)
Local Rta:= 1, Cr:= Row(), Cc:= Col(), KeyVal:= '', R:= RecNo(), i, zClave, nBusIni, scr, gl
Local invalidKey:= {K_ESC,K_ENTER,K_CTRL_PGDN,K_CTRL_PGUP,K_CTRL_END,K_CTRL_HOME,K_END,K_HOME,K_CTRL_LEFT,K_CTRL_RIGHT,K_UP,K_DOWN,K_LEFT,K_RIGHT,K_PGDN,K_PGUP,K_BS,K_F2,K_F3,K_F4,K_F5,0}
if mode==3
   Error("No Existen Datos","Verifique")
   T:=K_ESC
   Return 0
endif
T:= LastKey()
If NextKey()==0
   KeyBoard(Chr(0))
   nInkey()
EndIf
If T<>0
   Do Case
   Case aScan(invalidKey,T)==0
      If IndexOrd()!=0
         Do Case
         Case ValType(&(IndexKey()))=="C"
            if type('aOrd[curOrd,3]')=='C'
               nBusIni:= aOrd[curOrd,3]
            else
               nBusIni:= ''
            endif
	    //_marca(1)
            dBSeek(Upper(nBusIni+Search+Chr(T)),.T.)
	    //_marca(2)
            KeyVal:= &(IndexKey())
            If Upper(Left(KeyVal,Len(nBusIni+Search+Chr(T))))==Upper(nBusIni+Search+Chr(T))
               Search+=Chr(T)
               Rta:= 2
            Else
               Tone(300)
               Go R
            EndIf
         Case ValType(&(IndexKey()))=="N"
            Rta:= 1
            KeyVal:=&(IndexKey())
            For I:= 1 To Len(Str(KeyVal))
              dBSeek(Val(Search+Chr(T)+Replicate("0",I-1)),.T.)
              KeyVal:=&(IndexKey())
              If Left(Alltrim(Str(KeyVal)),Len(Search+Chr(T)))==Search+Chr(T)
                 Search+=Chr(T)
                 Rta:= 2
                 Exit
              Endif
            Endfor
            if Rta==1
               Tone(300)
               Go R
            EndIf
         OtherWise
            Tone(300)
         EndCase
      Else
         Tone(300)
      EndIf
   Case T==K_F2
      Search:= ''
      CurOrd++
      if CurOrd>Len(aOrd)
         CurOrd:=1
      endif
      dBSetOrder(aOrd[CurOrd,2])
      @ Y3,X3 Say aOrd[CurOrd,1] Color cajass
      Rta:= 2
   Case T==K_BS
      Search:= Left(Search,Len(Search)-1)
   Case T==K_ENTER
      Rta:= 0
   Case T==K_ESC
      Rta:= 0
   Case T==K_F3 .and. aF!=Nil
      if Confirm("Confirma baja",{"Si","No"})==1
         nRLock()
         dbDelete()
         ndbunLock()
         dbSkip(-1)
         if Bof()
            dbGoTop()
         endif
         Rta:= 2
      endif
      KeyBoard(Chr(0))
      nInkey()
   Case T==K_F4 .and. aF!=Nil
      // alta de registro
      Save Screen To Scr
      gl:= getlist
      getlist:= {}
      ndbAppend()
      For xx:= 1 to len(aF)
          nGet(aF[xx,1],aF[xx,2],aF[xx,3],aF[xx,4],aF[xx,5],nil,nil,nil,aF[xx,6])
      EndFor
      if Len(af)>22
         nRead(2,5,22,75,.t.)
      else
         nRead((maxRow()-Len(af))/2,5,((maxRow()-Len(af))/2)+Len(af)+1,75,.t.)
      endif
      getList:= gl
      ndbunLock()
      Restore Screen From Scr
      Rta:= 2
      KeyBoard(Chr(0))
      nInkey()
   Case T==K_F5 .and. aF!=Nil
      // modificacion de registro
      Save Screen To Scr
      gl:= getlist
      getlist:= {}
      nRLock()
      For xx:= 1 to len(aF)
          nGet(aF[xx,1],aF[xx,2],aF[xx,3],aF[xx,4],aF[xx,5],nil,nil,nil,aF[xx,6])
      EndFor
      if Len(af)>22
         nRead(2,5,22,75,.t.)
      else
         nRead((maxRow()-Len(af))/2,5,((maxRow()-Len(af))/2)+Len(af)+1,75,.t.)
      endif
      getList:= gl
      ndbunLock()
      Restore Screen From Scr
      Rta:= 2
      KeyBoard(Chr(0))
      nInkey()
      /*
   Case T==K_ALT_F
      Save Screen To Scr
      gl:= getlist
      getlist:= {}
      @ Y1,X3 get _filtro 
      read
      getList:= gl
      Restore Screen From Scr
      Rta:= 2
      if lastkey()==13
    	    if !empty(_filtro)
		if !empty(_filtroini)
    		    set filter to "("+_filtroini+") .and. ("+upper(alltrim(_filtro))$upper((&_linea))+")"
		else
    		    set filter to upper(alltrim(_filtro))$upper((&_linea))
		endif
    	    else
    		set filter to (_filtroini)
    	    endif
    	    KeyBoard(Chr(K_CTRL_PGUP))
      else
    	    KeyBoard(Chr(0))
    	    nInkey()
      endif
      */
   OtherWise
      Search:= ''
   EndCase
   @ Y1,X1 Say PadR(Search,L-Len(aOrd[1,1]))
EndIf
SetPos(Cr,Cc)
Return Rta



******************************
Function Ayuda(Tit, Linea, Retorno, Dbf, Ord, X, Y, H )

Local Scr, L:= 0, I, R, Tecla, FR, Fin:= .F., Search:= ""
Local CA:= Select(), Co, OldCur
Local PRw:= Row(), PCl:= Col()
Local xx:= 0
Save Screen To Scr
If H==Nil
   H:= 8
EndIf
If Dbf!=Nil
   Select (Dbf)
EndIf
CO:= IndexOrd()
If Ord!=Nil
   dBSetOrder(Ord)
EndIf
Go Top
L:= Len(&Linea)
If X==Nil
   If Col()<40
      X:= 78-L
   Else
      X:= 2
   EndIf
EndIf
If Y==Nil
   If Row()<13
      Y:= 18-H
   Else
      Y:= 2
   EndIf
EndIf
R:= RecNo()
FR:= 0
DispBox(Y,X,Y+H+5,X+L+1,B_SINGLE+" ","W+")
DispBox(Y+2,X+1,Y+2,X+L,B_SINGLE+" ","W+")
DispBox(Y+H+3,X+1,Y+H+3,X+L,B_SINGLE+" ","W+")
@ Y+1,X+1 Say Tit Color "W+"
@ Y+H+4,X+1 Say "" Color "W+"
While !Fin
   If NextKey()==0
      && Refresco la ventana
      Skip -FR
      OldCur:= SetCursor(0)
      For I:= 1 To H
          @ Y+2+I,X+1 Say &Linea Color If(RecNo()==R,"I","W+")
          If !Eof()
             Skip
          EndIf
      EndFor
      @ Y+H+4,X+2 Say Space(L-1)
      @ Y+H+4,X+2 Say Search Color "W+"
      SetCursor(OldCur)
   EndIf
   Go R
   Tecla:= nInkey(0)
   Do Case
   Case Tecla==K_PGUP
        Search:= ""
        xx:= 0
        While xx<h
           if !Bof()
              xx++
              Skip-1
           else
              Exit
           endIf
        EndDo
        If Bof()
           Go R
           Tone(300)
        Else
           R:= RecNo()
        EndIf
   Case Tecla==K_UP
        Search:= ""
        Skip-1
        If Bof()
           Go R
           Tone(300)
        Else
           If FR>0
              FR--
           EndIf
           R:= RecNo()
        EndIf
   Case Tecla==K_PGDN
        Search:= ""
        xx:= 0
        While xx<h
           if !Eof()
              xx++
              Skip
           else
              Exit
           endIf
        EndDo
        If Eof()
           Go R
           Tone(300)
        Else
           R:= RecNo()
        EndIf
   Case Tecla==K_DOWN
        Search:= ""
        Skip
        If Eof()
           Go R
           Tone(300)
        Else
           If FR<H-1
              FR++
           EndIf
           R:= RecNo()
        EndIf
   Case Tecla==K_BS
        Search:= Left(Search,Len(Search)-1)
   Case Tecla==K_ENTER .Or. Tecla==K_ESC
        Fin:= .T.
   OtherWise
        If IndexOrd()!=0
           If ValType(&(IndexKey()))=="C"
              dBSeek(Upper(Search+Chr(Tecla)),.T.)
              KeyVal:= &(IndexKey())
              If Upper(Left(KeyVal,Len(Search+Chr(Tecla))))==Upper(Search+Chr(Tecla))
                 Search+=Chr(Tecla)
                 R:= RecNo()
                 FR:= Round(H/2,0)
              Else
                 Tone(300)
                 Go R
              EndIf
           Else
              Tone(300)
           EndIf
        Else
           Tone(300)
        EndIf
   EndCase
EndDo
If Retorno!=Nil .and. Tecla!=K_ESC
   KeyBoard Chr(K_CTRL_U)+&Retorno
EndIf
dBSetOrder(CO)
Select (CA)
Restore Screen From Scr
SetPos(PRw,PCl)
Return Nil

******************************
FUNCTION EXIST
PARAMETERS archivo,indice,cadena,fil,col,denom,tinte,funcion,base

IF FIL==NIL
   FIL:= 23
ENDIF
IF COL==NIL
   COL:=2
ENDIF
IF BASE==NIL
   BASE:= ARCHIVO
ENDIF

SELE VAL(archivo)
SET ORDER TO VAL(indice)
SEEK cadena
IF EOF()
    err_msg(23,01,centra("NO REGISTRADO, OPRIMA TECLA P/CONTINUAR"),0)
    SELE VAL(base)
    RETURN(.F.)
ELSE
    IF DENOM!=NIL
       @ fil,col CLEAR TO fil,78
       @ fil,col SAY &denom COLOR "w+"
    ENDIF
    SELE VAL(base)
    RETURN(.T.)
ENDIF

******************************
FUNCTION ESTA

PARAMETERS archivo,indice,cadena

SELE VAL(archivo)
SET ORDER TO VAL(indice)
SEEK STR(cadena,3)
IF EOF()
    RETURN(.F.)
ELSE
    @ 23,25 SAY concepto
    RETURN(.T.)
ENDIF

******************************
FUNCTION DBEDITBOX()
PARAMETERS nTop,nLeft,nBottom,nRight,acColumns,cUserFunction,acColumnSayPictures,;
acColumnHeaders,acHeadingSeparators,acColumnSeparators,acFootingSeparators,acColumnFooings
Local Scr:= SaveScreen(nTop,nLeft,nBottom+2,nRight+2)
Local OldColor:= SetColor("I,B+")
DispBox(nTop,nLeft,nBottom,nRight)
dBEdit(nTop+1,nLeft+1,nBottom-1,nRight-1,acColumns,cUserFunction,acColumnSayPictures,;
acColumnHeaders,acHeadingSeparators,acColumnSeparators,acFootingSeparators,acColumnFooings)
RestScreen(nTop,nLeft,nBottom+2,nRight+2,Scr)
SetColor(OldColor)
Return Nil

******************************
Function ValiTime(x)
Local Rta:= .T.
Local h:= Val(SubStr(x,1,2))
Local m:= Val(SubStr(x,4,2))
Local s:= Val(SubStr(x,7))
If h<0 .or. h>23
   Rta:= .F.
EndIf
If m<0 .or. m>59
   Rta:= .F.
EndIf
If s<0 .or. s>59
   Rta:= .F.
EndIf
Return Rta

******************************
Function SetKeySF10()
Return SetKey(K_SH_F10,{|| PrintScreen()})


******************************
Function PrintScreen()
Local Scr:= '', SC:= ''
Set Console Off
Set Printer To "Panta.Txt" Additive
Set Printer On
For I:= 1 To MaxRow()+1
    Scr:= SaveScreen(I-1,0,I-1,79)
    SC:=''
    FOR J=1 TO 160 STEP 2
        SC:=SC+SUBSTR(SCR,J,1)
    NEXT
    ? SC
EndFor
?
?
? Replicate("~",80)
?
?
Set Printer To
Set Printer Off
Set Console On
Return nil

******************************
Function PrintScrO()
Local Scr:= Array(MaxRow()+1)
LOCAL SC:=ARRAY(MAXROW()+1)
Set Console Off
Set Printer To "Panta.Txt" Additive
Set Printer On
For I:= 1 To MaxRow()+1
  Scr[I]:= SaveScreen(I-1,0,I-1,79)
  SC[I]=''
  FOR J=1 TO 160 STEP 2
    SC[I]=SC[I]+SUBSTR(SCR[I],J,1)
  NEXT
  ?SC[I]
EndFor
?
Set Printer To
Set Printer Off
Set Console On
Return nil

**********

* Rutinas de menu

Procedure AddMenuBar(x)
aAdd(MenuBar,x)
Return

Procedure AddMenuItem(x,v,msg,hk,bBloque)
If msg==Nil
   msg:= ''
EndIf
If hk==Nil
   hk:= 0
EndIf
aAdd(MenuItem,{x,v,Len(MenuBar),msg,hk,.f.,bBloque})
Return

Procedure AddSubMenuItem(x,v,msg,hk,bBLoque)
If msg==Nil
   msg:= ''
EndIf
If hk==Nil
   hk:= 0
EndIf
aAdd(SubMenuItem,{x,v,Len(MenuItem),msg,hk,bBloque})
MenuItem[len(MenuItem),6]:= .t.
Return


Procedure DispMenuBar(r)
Local I, X:= 1, Y:= r+1
For I:= 1 To Len(MenuBar)
    @ Y, X Say MenuBar[I] Color If(I==COptMBar,MenuSel,MenuTxt)
    X+= Len(MenuBar[I])+1
EndFor
Return

Procedure DispMenuItem(antItem,r)
Local I, X:= 1, Y:= r+3, Q:= aScan(MenuItem,{|a| a[3]==COptMBar }), H:= 0, SSS, lr:= 0
local rrr:= Row(),xxx:= Col()
aEval(MenuItem,{|a| H+=If(a[3]==COptMBar,1,0) })
aEval(MenuBar,{|a| X+= Len(a)+1 },1,COptMBar-1)
if X+Len(MenuItem[Q,1])+1>MaxCol()
   X:= MaxCol()-(Len(MenuItem[Q,1])+2)
Endif
if antItem==Nil
   antItem:= 0
   Cajas(Y,X,Y+H+1,X+Len(MenuItem[Q,1])+1)
endif
For I:= Q To Q+H-1
    if antItem==0 .or. antItem==I-Q+1 .or. COptMItem==I-Q+1
       lr  := At(">/",MenuItem[I,1])
       If lr==0
          @ I-Q+Y+1, X+1 Say MenuItem[I,1] Color If(I-Q+1==COptMItem,MenuSel,MenuTxt)
       Else
          SSS:= Left(MenuItem[I,1],lr-1)
          @ I-Q+Y+1, X+2 Say SSS Color If(I-Q+1==COptMItem,MenuSel,MenuTxt)
          SSS:= SubStr(MenuItem[I,1],lr+2,1)
          @ Row(), Col() Say SSS Color If(I-Q+1==COptMItem,MenuSel,MenuLet)
          SSS:= SubStr(MenuItem[I,1],lr+3)
          @ Row(), Col() Say SSS Color If(I-Q+1==COptMItem,MenuSel,MenuTxt)
       EndIf
       If I-Q+1==COptMItem
          rrr:= I-Q+Y+1
          xxx:= X+1
          @ maxRow(),00 Say PadC(MenuItem[I,4],maxcol()) Color Mensajes
       EndIf
    EndIF
EndFor
SetPos(rrr,xxx)
Return

Function DispSubMenuItem(antItem,r)
Local aMenu:={},I, X:= 3, Y:= r+4+COptMITem, Q:= aScan(MenuItem,{|a| a[3]==COptMBar }), H:= 0, lr:= 0, SSS
Local xxx:= Col(),rrr:= Row()
aEval(MenuItem,{|a| H+=If(a[3]==COptMBar,1,0) })
aEval(MenuBar,{|a| X+= Len(a)+1 },1,COptMBar-1)
aEval(SubMenuItem,{|a| if(a[3]==Q+COptMItem-1,aAdd(aMenu,a),nil) })
if Len(aMenu)==0
   return 0
endif
if Y+Len(aMenu)+1 > maxrow()-1
   //le resto lo que se paso de largo
   Y-= (Y+Len(aMenu)+1) - (maxrow()-1)
endif
if X+Len(MenuItem[Q,1])+1>MaxCol()
   X:= MaxCol()-(Len(MenuItem[Q,1])+2)
Endif
if antItem==Nil
   antItem:= 0
   Cajas(Y,X,Y+Len(aMenu)+1,X+Len(aMenu[1,1])+1)
endif
For I:= 1 To len(aMenu)
    if antItem==0 .or. antItem==I .or. COptSMItem==I
       lr  := At(">/",aMenu[I,1])
       If lr==0
          @ Y+I, X+1 Say aMenu[I,1] Color If(I==COptSMItem,MenuSel,MenuTxt)
       Else
          SSS:= Left(aMenu[I,1],lr-1)
          @ Y+I, X+2 Say SSS Color If(I==COptSMItem,MenuSel,MenuTxt)
          SSS:= SubStr(aMenu[I,1],lr+2,1)
          @ Row(), Col() Say SSS Color If(I==COptSMItem,MenuSel,MenuLet)
          SSS:= SubStr(aMenu[I,1],lr+3)
          @ Row(), Col() Say SSS Color If(I==COptSMItem,MenuSel,MenuTxt)
       EndIf
       If I==COptSMItem
          @ maxRow(),00 Say PadC(aMenu[I,4],maxcol()) Color Mensajes
          rrr:= Y+1
          xxx:= X+1
       EndIf
    EndIF
EndFor
SetPos(rrr,xxx)
Return len(aMenu)

Function GetMenuOpt(Let)
Local I, Q:= aScan(MenuItem,{|a| a[3]==COptMBar }), H:= 0, lr:= 0
aEval(MenuItem,{|a| H+=If(a[3]==COptMBar,1,0) })
For I:= Q To Q+H-1
    lr  := At(">/",MenuItem[I,1])
    If lr!=0
       If Upper(Let)==Upper(SubStr(MenuItem[I,1],lr+2,1))
          COptMItem:= I-Q+1
          Return .T.
       EndIf
    EndIf
EndFor
Return .F.

Function GetSubMenuOpt(Let)
Local aMenu:= {}, I, Q:= aScan(MenuItem,{|a| a[3]==COptMBar }), H:= 0, lr:= 0
aEval(MenuItem,{|a| H+=If(a[3]==COptMBar,1,0) })
aEval(SubMenuItem,{|a| if(a[3]==Q+COptMItem-1,aAdd(aMenu,a),nil) })
For I:= 1 To Len(aMenu)
    lr  := At(">/",aMenu[I,1])
    If lr!=0
       If Upper(Let)==Upper(SubStr(aMenu[I,1],lr+2,1))
          COptSMItem:= I
          Return .T.
       EndIf
    EndIf
EndFor
Return .F.

Function GetMenuHK(HK)
Local Q:= aScan(MenuItem,{|a| a[5]==HK }), I
Local J:= aScan(SubMenuItem,{|a| a[5]==HK })
If Q==0 .and. J==0
   Return .F.
EndIf
IF Q==0
   Q:= SubMenuItem[J,3]
   COptMBar:= MenuItem[Q,3]
   COptMItem:= 0
   For I:= 1 To Q
       If COptMBar==MenuItem[I,3]
          COptMItem++
       EndIf
   EndFor
   COptSMItem:= 0
   For I:= 1 To J
       If Q==SubMenuItem[I,3]
          COptSMItem++
       EndIf
   EndFor
   SubMenu:= .t.
Else
   COptMBar:= MenuItem[Q,3]
   COptMItem:= 0
   For I:= 1 To Q
       If COptMBar==MenuItem[I,3]
          COptMItem++
       EndIf
   EndFor
   COptSMItem:= 1
   SubMenu:= .f.
Endif
Return .T.

Function ActiveSubMenuItem(r,MuestroFecha,MuestroHora,FilaHora)
local rta:= DispSubMenuItem(,r), tecla, maxItem
if rta>0
   maxItem:= rta
   While .T.
      While .T.
         Tecla:= nInkey()
         If Tecla!=0
            Exit
         EndIf
         if MuestroFecha
            Say(DTOC(myDate()),FilaHora,63)
         endif
         if MuestroHora
            Say(Time(),filaHora,72)
         endif
      EndDo
      Do Case
      Case Tecla == K_UP
         antItem:=COptSMItem
         If COptSMItem>1
            COptSMItem--
         Else
            COptSMItem:= MaxItem
         EndIf
         DispSubMenuItem(antItem,r)
      Case Tecla == K_DOWN
         antItem:=COptSMItem
         If COptSMItem<MaxItem
            COptSMItem++
         Else
            COptSMItem:= 1
         EndIf
         DispSubMenuItem(antItem,r)
      Case Tecla == K_ENTER
         SubMenu:= .t.
         Return .t.
      Case Tecla == K_ESC .or. Tecla == K_LEFT .or. Tecla == K_RIGHT
         COptSMItem:= 1
         SubMenu:= .f.
         Return .f.
      OtherWise
         If GetSubMenuOpt(Chr(Tecla))
            DispSubMenuItem(,r)
            KeyBoard(Chr(K_ENTER))
         ElseIf GetMenuHK(Tecla)
            KeyBoard(Chr(K_ENTER))
            Return .f.
         EndIf
      EndCase
   EndDo
else
   COptSMItem:= 1
   Return .t.
endif

Function ActiveMenuBar(r,MuestroFecha,MuestroHora,filaHora)
Local OldCur:= SetCursor(0), Tecla, MaxBar:= Len(MenuBar), MaxItem:= 0, Fin:= .F., antItem
Local Scr,Scr2
ifNil(@MuestroFecha,.f.)
ifNil(@MuestroHora,.t.)
ifNil(@FilaHora,maxRow())
if ScrMenu!=Nil
   Restore Screen From ScrMenu
else
   ScrMenu:= SaveScreen()
endif
if r==nil
   r:= 06
endif
Cajas(r,00,r+2,maxcol()-2)
DispMenuBar(r)
Save Screen To Scr
DispMenuItem(,r)
While !Fin
   MaxItem:= 0
   aEval(MenuItem,{|a| MaxItem+=If(a[3]==COptMBar,1,0) })
   if !SubMenu
      While .T.
         Tecla:= nInkey()
         If Tecla!=0
            Exit
         EndIf
         if MuestroFecha
            Say(DTOC(myDate()),FilaHora,63)
         endif
         if MuestroHora
            Say(Time(),filaHora,72)
         endif
	 //"sleep for 0.01 seconds..."
         hb_idlesleep(.01)
      EndDo
   else
      Tecla:= K_ENTER
   endif
   Do Case
   Case Tecla == K_UP
      antItem:=COptMItem
      If COptMItem>1
         COptMItem--
      Else
         COptMItem:= MaxItem
      EndIf
      DispMenuItem(antItem,r)
   Case Tecla == K_DOWN
      antItem:=COptMItem
      If COptMItem<MaxItem
         COptMItem++
      Else
         COptMItem:= 1
      EndIf
      DispMenuItem(antItem,r)
   Case Tecla == K_LEFT
      Restore Screen From Scr
      If COptMBar>1
         COptMBar--
      Else
         COptMBar:= MaxBar
      EndIf
      COptMItem:= 1
      DispMenuBar(r)
      DispMenuItem(,r)
   Case Tecla == K_RIGHT
      Restore Screen From Scr
      If COptMBar<MaxBar
         COptMBar++
      Else
         COptMBar:= 1
      EndIf
      COptMItem:= 1
      DispMenuBar(r)
      DispMenuItem(,r)
   Case Tecla == K_ESC
      Fin:= .t.
   Case Tecla == K_ENTER
      Fin:= ActiveSubMenuItem(r,MuestroFecha,MuestroHora,filaHora)
      If !Fin
         Restore Screen From Scr
         DispMenuBar(r)
         DispMenuItem(,r)
      Else
         Save Screen To Scr2
         Fin:= ExeCurValue()
         Restore Screen From Scr2
      EndIf
   OtherWise
      If GetMenuOpt(Chr(Tecla))
         DispMenuItem(,r)
         KeyBoard(Chr(K_ENTER))
      ElseIf GetMenuHK(Tecla)
          Restore Screen From Scr
          DispMenuBar(r)
          DispMenuItem(,r)
          KeyBoard(Chr(K_ENTER))
      EndIf
   EndCase
EndDo
if MuestroFecha
   @ 0,63 SAY SPACE(17) COLOR "I"
else
   @ maxrow(),72 SAY SPACE(8) COLOR "I"
endif
SetCursor(OldCur)
Return GetCurValue()

Function GetCurValue()
Local Rta, I,aMenu:= {}
Local Q:= aScan(MenuItem,{|a| a[3]==COptMBar }), H:= 0
aEval(MenuItem,{|a| H+=If(a[3]==COptMBar,1,0) })
For I:= Q To Q+H-1
    If I-Q+1==COptMItem
       if MenuItem[I,6]
          aEval(SubMenuItem,{|a| if(a[3]==Q+COptMItem-1,aAdd(aMenu,a),nil) })
          Rta:= aMenu[COptSMItem,2]
       else
          Rta:= MenuItem[I,2]
       endif
       Exit
    EndIf
EndFor
Return Rta

Function ExeCurValue()
Local Rta:= .t., I,aMenu:= {},oldcursor:= 0
Local Q:= aScan(MenuItem,{|a| a[3]==COptMBar }), H:= 0
aEval(MenuItem,{|a| H+=If(a[3]==COptMBar,1,0) })
For I:= Q To Q+H-1
    If I-Q+1==COptMItem
       if MenuItem[I,6]
          aEval(SubMenuItem,{|a| if(a[3]==Q+COptMItem-1,aAdd(aMenu,a),nil) })
          if aMenu[COptSMItem,6]!=nil
             oldcursor:= SetCursor(1)
             Eval(aMenu[COptSMItem,6])
             SetCursor(oldcursor)
             Rta:= .f.
          EndIf
       else
          if MenuItem[I,7]!=nil
             oldcursor:= SetCursor(1)
             Eval(MenuItem[I,7])
             SetCursor(oldcursor)
             Rta:= .f.
          EndIf
       endif
       Exit
    EndIf
EndFor
Return Rta

**********

Function nBusca(Str,Dbf,Ntx,ss,blkcmp)

Return

**********

Function IfNil(cVar,cNewVal)
Local cRet

If cVar=Nil
   cRet:=cNewVal
   cVar:= cNewVal
Else
   cRet:=cVar
EndIf

Return cRet

Function Localiza(localizar)
locate for &localizar
return found()

**********
//    Funcion Retorno de campo que a Buscar o de poscicionamiento
//    Por defecto se posiciona en el nuevo registro y tambien por
//    defecto hace una busqueda dura.
//    Parametros Dato de busqueda
//               Blk de retorno
//               lSoft: softseek; ifnil:off
//               nOrder: order del indice deseado
//               Ej:    Alias->CmpReturn(x,y,z)
**********

Function CmpReturn(cBusq,blkCmp,nOrder,lSoft,noMove,bforcond,lLast)
Local nAntOrder:=IndexOrd(),nAntRecno:= RecNo(),Rta
Local found
IfNil(@lLast,.f.)
IfNil(@lSoft,.f.)
IfNil(@noMove,.f.)

If nOrder#Nil
   DbSetOrder(nOrder)
EndIf

DbSeek(cBusq,lSoft,lLast)
if bforcond<>nil
   found:= .f.
   do Case
   Case valtype(cBusq)=="C"
      While !Eof() .and. cBusq==left(&(indexkey()),len(cBusq))
         if eval(bforcond)
            found:= .t.
            exit
         endif
         dbSkip()
      endDo
   Case valtype(cBusq)=="N"
      While !Eof() .and. cBusq==&(indexkey())
         if eval(bforcond)
            found:= .t.
            exit
         endif
         dbSkip()
      endDo
   Case valtype(cBusq)=="D"
      While !Eof() .and. cBusq==&(indexkey())
         if eval(bforcond)
            found:= .t.
            exit
         endif
         dbSkip()
      endDo
   endCase
   if !found
      if !lSoft
         dbGoto(lastrec()+1)
      endif
   endif
endif

If nOrder#Nil
   DbSetOrder(nAntOrder)
EndIf

Rta:= if(blkCmp==Nil,!Eof(),xTos(Eval(BlkCmp)))

if noMove
   dbGoto(nAntRecno)
endif

Return Rta

**********

Function nExist(Str,dbf,ntx,f,c,fmsg,nfmsg,ss)

Local Ca, Co, Cf, Cc, Rta
Cf:= Row()
Cc:= Col()
Ca:= Select()
If ss==Nil
   ss:= Set(9)     // devuelve estado de softseek
EndIf
If dbf!=Nil
   If ValType(dbf)=='C'
      Select(dbf)
   Else
      Select (dbf)
   EndIf
endIf
Co:= IndexOrd()
If ntx!=Nil
   dbSetOrder(ntx)
endif
dBSeek(Str,ss)
Rta:= !Eof()
If f<>nil
  If Rta
    @ f, c Say &fmsg
  Else
    @ f, c Say nfmsg
  Endif
EndIf
dbSetOrder(Co)
Select (Ca)
SetPos(Cf,Cc)
Return Rta

**********

Function Denom(Str,dbf,ntx,fmsg,nfmsg,ss)

Local Ca, Co, Cf, Cc, Rta, Men
Cf:= Row()
Cc:= Col()
Ca:= Select()
If ss==Nil
   ss:= Set(9)     // devuelve estado de softseek
EndIf
If dbf!=Nil
   If ValType(dbf)=='C'
      Select(dbf)
   Else
      Select(dbf)
   EndIf
endIf
Co:= IndexOrd()
If ntx!=Nil
   dbSetOrder(ntx)
endif
dBSeek(Str,ss)
Rta:= !Eof()
  If Rta
    Men=&fmsg
  Else
    Men=nfmsg
EndIf
dbSetOrder(Co)
Select (Ca)
SetPos(Cf,Cc)
Return Men

**********

Function Crip(x)
*** Esta funcion encripta strings y se utiliza actualmente en key.prg
Local I, Rta:= ''
For I:= 1 To Len(x)
    If Asc(SubStr(x,I,1))>127
       Rta+= Chr(Asc(SubStr(x,I,1))-127)
    Else
       Rta+= Chr(Asc(SubStr(x,I,1))+127)
    EndIf
EndFor
Return Rta

**********

Function nRLock(Sec)

Local Rta:= .T., ForEver:= .F.
If PCount()=0
   ForEver= .T.
   Sec= 0
EndIf
While !RLock()
      Errort("Espere un momento.... ","Registro o Archivo "+Alias()," bloqueado por otro usuario.")
      If !ForEver
         If Sec>0
            Sec=Sec-1
            nInkey(1)
         Else
            Rta= .F.
            Exit
         EndIf
      EndIf
EndDo
Return Rta

**********

Function nFLock(Sec)

Local Rta:= .T., ForEver:= .F.
If pcount()=0
   ForEver= .T.
   Sec=0
EndIf
Do While !FLock()
      Errort("Espere un momento....","Archivo "+Alias(),"bloqueado por otro usuario.")
      If !ForEver
         If Sec>0
            Sec=sec-1
            nInkey(1)
         Else
            Rta= .F.
            Exit
         EndIf
      EndIf
EndDo
Return Rta

**********

Function ndbZap()

Zap
Return nil

**********

Function ndbPack()

Pack
Return nil

**********

Function ndBAppend(Sec)

Local Rta:= .T., ForEver:= .F.,lr:= 0
If PCount()=0
   ForEver= .T.
   Sec= 0
EndIf
lr:= lastRec()
dBAppend()
While NetErr()
      dBAppend()
      Errort("Espere un momento......","Archivo "+Alias(),"bloqueado por otro usuario.")
      If !ForEver
         If Sec>0
            Sec=Sec-1
            nInkey(1)
         Else
            Rta= !NetErr()
            Exit
         EndIf
      EndIf
EndDo
if Rta .and. lastRec()==lr
   Error("Movimento no registrado en la","base de datos.","Reorganizar indices antes de continuar")
   Quit
endif
Return Rta

Function GetPath(xalias)
Local cbases,pa:= select()
Local nPath:= '',ipath:= '',nAlias
local xxe:= .f.
if xAlias==nil
   xalias:= alias()
endif
if '.dbf'$lower(xAlias)
   nAlias:=PadR(Left(xAlias,at('.',xAlias)-1),8)
   xAlias:= AllTrim(nAlias)+'.dbf'
else
   nAlias:=PadR(allTrim(xAlias),8)
   xAlias:=AllTrim(nAlias)+'.dbf'
endif
cbases:= Select('Bases')
if cbases==0
   Select 240
   SetOpenIndex(.f.)
   nUse('Bases',{'Bases1'},.t.)
   SetOpenIndex(.t.)
else
   Select (cBases)
endif
if dBSeek(Upper(xAlias),.f.)
   nPath:= allTrim(bases->Camino)
   if empty(nPath)
      nPath:= _sourcedbf+"/sistema/"
   else
      //ver si el archivo existe ... sino abrir de bases vacias
      if !file(nPath+lower(alltrim(bases->alias)))
         Error("Error interno 1301","Poca Memoria")
	 nPath:= _sourcedbf+"/sistema/spd/"
         xxe:= .t.
      endif
   endif      
   if xxe
      ipath:= npath      
   else
      if !empty(bases->ntx)
         ipath:= alltrim(bases->ntx)
      else
         ipath:= npath      
      endif
   endif
else
   nPath:= _sourcedbf+"/sistema/"
   ipath:= npath      
endif
select (pa)
Return {nPath,iPath}


***********
* xUse() abre las bases con sus respactivos indices segun archivo bases.dbf y bases.ntx
***********

Function xUse(xalias,modo,new)
Local Rta:= .t.,ca,cbases,pa:= select()
Local aInd:= {},i,indi,nPath:= '',iPath:= '',nAlias
local xxe:= .f.
ifnil(@modo,.f.)
ifnil(@new,.f.)
if '.dbf'$lower(xAlias)
   nAlias:=PadR(Left(xAlias,at('.',xAlias)-1),8)
   xAlias:= AllTrim(nAlias)+'.dbf'
else
   nAlias:=PadR(allTrim(xAlias),8)
   xAlias:=AllTrim(nAlias)+'.dbf'
endif
ca:= select(nAlias)
if ca==0 .or. modo
   if ca!=0
      (ca)->(nUse())
   endif
   cbases:= Select('Bases')
   if cbases==0
      Select 240
      SetOpenIndex(.f.)
      nUse('Bases',{'Bases1'},.t.)
      SetOpenIndex(.t.)
   else
      Select (cBases)
   endif
   if dBSeek(Upper(xAlias),.f.)
      nPath:= allTrim(bases->Camino)
      if empty(nPath)
         nPath:= _sourcedbf+"/sistema/"
      else	 
         if !file(nPath+lower(alltrim(bases->alias)))
            Error("Error interno 1305","Poca Memoria")
   	    nPath:= _sourcedbf+"/sistema/spd/"
            xxe:= .t.
         endif
      endif    
      if xxe
         ipath:= npath      
      else  
         if !empty(bases->ntx)
            ipath:= alltrim(bases->ntx)
         else
            ipath:= npath      
         endif
      endif
      i:=1
      While .t.
        indi:= FieldGet(FieldPos('Indice'+alltrim(Str(i,2))))
        if empty(indi)
           exit
        endif
        indi:= alltrim(indi)
        aAdd(aInd,iPath+indi)
        i++
      EndDo
   endif
   SetOpenIndex(.f.)
   nUse(lower(nPath+xAlias),aInd,.t.,new,,nAlias)
   SetOpenIndex(.t.)
endif
select (pa)
Return Rta

Function SetOpenIndex(x)
OpenIndex:= x
Return

**********

Procedure nUse(db,index,sh,new,rdd,a,ro)

Local I,aInd:= {},cBases:= 0,indi:= '',ca
Local npath
local ipath
local xxe:= .f.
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
/////
if !"/"$db
   if dbfautom .and. OpenIndex
      ca:= Select()
      cbases:= Select('Bases')
      if cbases==0
         Select 240
         SetOpenIndex(.f.)
         nUse('Bases',{'Bases1'},.t.)
         SetOpenIndex(.t.)
      else
         Select (cBases)
      endif
      if !"."$db
         xdb:= db+".dbf"
      else
         xdb:= db
      endif
      if dBSeek(Upper(xdb),.f.)
         nPath:= allTrim(bases->Camino)
	 iPath:= alltrim(bases->ntx)
      else
         nPath:= ''
	 iPath:= ''
      endif
      if empty(nPath)
         nPath:= _sourcedbf+"/sistema/"
      else	 
         if !file(nPath+lower(alltrim(bases->alias)))
            Error("Error interno 1345","Poca Memoria")
   	    nPath:= _sourcedbf+"/sistema/spd/"
            xxe:= .t.
         endif
      endif    
      if xxe
         ipath:= npath      
      else  
         if empty(iPath)
            iPath:= nPath
         endif
      endif
      Select (ca)
   else
      nPath:= _sourcedbf+"/sistema/"
      iPath:= nPath      
   endif   
else
   nPath:= ''
   iPath:= ''
endif   
/////
nDbUseArea(new,rdd,nPath+db,a,sh,ro)
While NetErr()
   nDbUseArea(new,rdd,nPath+db,a,sh,ro)
   Errort("Espere un momento....","Archivo "+nPath+db,"bloqueado por otro usuario.")
EndDo
Do Case
Case Upper(OrdBagExt())==".CDX"
  If !Empty(Len(Index))
    OrdListAdd(FFstName(db)+OrdBagExt())
    DbSetOrder(1)  &&  Para Compatibilidad
  Endif
OtherWise
  For I:= 1 To Len(Index)
     if "/"$index[i]
        dbSetIndex(lower(Index[I]))
     else
        dbSetIndex(iPath+lower(Index[I]))
     endif	
  EndFor
  if dbfautom .and. OpenIndex
     nndbf:= upper(allTrim(db))
     if !"."$nndbf
        nndbf+= '.dbf'
     endif
     ca:= Select()
     aInd:= {}
     cbases:= Select('Bases')
     if cbases==0
        Select 240
        SetOpenIndex(.f.)
        nUse('Bases',{'Bases1'},.t.)
        SetOpenIndex(.t.)
     else
        Select (cBases)
     endif
     if dBSeek(Upper(nndbf),.f.)
        nPath:= allTrim(bases->Camino)
        if empty(nPath)
           nPath:= _sourcedbf+"/sistema/"
        else	 
           if !file(nPath+lower(alltrim(bases->alias)))
              Error("Error interno 1345","Poca Memoria")
     	      nPath:= _sourcedbf+"/sistema/spd/"
              xxe:= .t.
           endif
        endif    
        if xxe
           ipath:= npath      
        else  
  	   iPath:= allTrim(bases->ntx)
	   if empty(iPath)
	      iPath:= nPath
	   endif
	endif   
        i:=1
        While .t.
          indi:= FieldGet(FieldPos('Indice'+AllTrim(Str(i,2))))
          if empty(indi)
             exit
          endif
          indi:= alltrim(indi)
          if '.'$Upper(indi)
             nIndi:=Left(Indi,at('.',Indi)-1)
          else
             nIndi:=allTrim(Left(Indi,8))
          endif
          agrega:= .t.
          For xx:= 1 to len(Index)
	      if "/"$Index[xx]
	         xIndi:= substr(Index[xx],rat("/",Index[xx])+1)
	      else
	         xIndi:= Index[xx]	 
	      endif
              if '.'$Upper(xIndi)
                 xIndi:=Left(xIndi,at('.',xIndi)-1)
              else
                 xIndi:=allTrim(left(xIndi,8))
              endif
              if Upper(nIndi)==Upper(xIndi)
                 agrega:= .f.
                 exit
              endif
          EndFor
          if agrega
             aAdd(aInd,iPath+indi)
          endif
          i++
        EndDo
     endif
     Select (ca)
     For I:= 1 to Len(aInd)
        dbSetIndex(lower(aInd[I]))
     EndFor
  endif
EndCase
Return

**********
*                                                                         *
*                                                                         *
*                 RUTINAS DE BLOQUEOS DE BASES DE DATOS.                  *
*                                                                         *
*        SE COMPILAN TODOS LOS PRGS CON LA OPCION /USTD.CH /DCRIP         *
*                                                                         *
*                                                                         *
**********

Function nDbUseArea(lNewArea,cDriver,cName,cAlias,lShared,lReadOnly)
 if !lNewArea
    nDbCloseArea()
 endIf
 #ifdef CRIP
    dbfUnLock(cName)
 #endif
 if !"/"$cname
    cName:= _sourcedbf+"/sistema/"+cName
 endif
 DbUseArea(lNewArea,cDriver,alltrim(lower(cName)),cAlias,lShared,lReadOnly)
 Return Nil

**********

Function dbfLock(dbf)

 Local h, buff
 if At(".",dbf)==0
    dbf+= ".dbf"
 Endif
 h:= FOpen(dbf,2)
 if h>0
    buff:= ' '
    FSeek(h,0,0)
    if FRead(h,@buff,1)==1
       FSeek(h,0,0)
       #ifdef CRIP
          if asc(buff)<127
             FWrite(h,"",1)
          else
             FWrite(h,"é",1)
          endif
       #else
          if asc(buff)<127
             FWrite(h,"",1)
          else
             FWrite(h,"â",1)
          endif
       #endif
    endif
    FClose(h)
 endif
 Return Nil

**********

Function dbfUnLock(dbf)

 Local h, buff
 if At(".",dbf)==0
    dbf+= ".dbf"
 Endif
 h:= FOpen(dbf,2)
 if h>0
    buff:= ' '
    if FRead(h,@buff,1)==1
       FSeek(h,0,0)
       if asc(buff)<127
          FWrite(h,"",1)
       else
          FWrite(h,"â",1)
       endif
    endif
    FClose(h)
 endif
 Return Nil

**********

Function nDbCloseArea()

 Local dbf:= Alias()+".dbf"
 if len(dbf)>4
    dbCloseArea()
    #ifdef CRIP
       dbfLock(dbf)
    #endif
 endif
 Return Nil

**********

Function nDbCloseAll()
 Local I
 #ifdef CRIP
    For I:= 1 To 255
       (I)->(nDbCloseArea())
    endFor
 #else
    dbCloseAll()
 #endif
 Return Nil

**********

Procedure nMsg(msg)

local cc:= col(),rr:= row()
DispBox(10,38-(Len(msg)/2),14,42+(Len(msg)/2),B_DOUBLE+" ","W+/R")
@ 12,40-(Len(msg)/2) Say Msg Color "W+/R"
SetPos(rr,cc)
Return

***********

FUNCTION impant

PARAMETERS ingreso
netoanos=0
netomeses=0
cantdia=myDate()-ingreso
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

*************************

PROCEDURE SETFEC()

SET DATE TO FRENCH
SET KEY K_F12 TO GETDate()
RETURN

FUNCTION GETDate()
LOCAL RTA:= myDate(), SCR, SCR2, MATMES, FA:= myDate(), T, CM:= .T., FAA, OC:= SETCURSOR(0), SS, R:= 10, C:= 10, CC:= COL(), CR:= ROW(), Dias, GL
SAVE SCREEN TO SCR
IF CC>40
   C:= 10
ELSE
   C:= 55
ENDIF
IF CR>12
   R:= 5
ELSE
   R:= 14
ENDIF
SS:= READVAR()
IF TYPE(SS)=="D" .AND. !EMPTY(&SS)
   FA:= &SS
ENDIF
WHILE .T.
   IF CM
      MATMES:= ARMOMAT(FA)
      RESTORE SCREEN FROM SCR
      DISPMAT(MATMES,R,C,FA)
      CM:= .F.
   ENDIF
   DISPDAY(MATMES,R,C,FA)
   FAA:= FA
   T:= nInkey(0)
   OCULDAY(MATMES,R,C,FA)
   DO CASE
   CASE T==K_ESC   // CANCELO OPERACION
        RTA:= CTOD('')
        CLEAR TYPEAHEAD
        KEYBOARD(CHR(0))
        EXIT
   CASE T==K_ENTER // FINALIZO Y DEVUELVO FECHA EN BUFFER DE TECLADO
        RTA:= FA
        SS:= READVAR()
        IF TYPE(SS)=="D"
           SS:= DTOC(FA)
           SS:= STUFF(SS,3,1,"")
           SS:= STUFF(SS,5,1,"")
           KEYBOARD(CHR(K_HOME)+SS)
        ENDIF
        EXIT
   CASE T==K_CTRL_LEFT
        FAA:= CTOD('')
        C--
        IF C<4
           C:= 3
        ENDIF
   CASE T==K_CTRL_RIGHT
        FAA:= CTOD('')
        C++
        IF C>58
           C:= 58
        ENDIF
   CASE T==397 // PANT ARRIBA ctrl_up
        FAA:= CTOD('')
        R--
        IF R<3
           R:= 3
        ENDIF
   CASE T==401 // PANT ABAJO ctrl_dn
        FAA:= CTOD('')
        R++
        IF R>15
           R:= 15
        ENDIF
   CASE CHR(T)$'-+0123456789'
        GL:= GetList
        GetList:= {}
        SetCursor(1)
        dias:= 0
        KeyBoard(Chr(T))
        Save Screen To Scr2
        @ R+Len(matmes),C+2 GET dias Picture "¦ 9999 DIAS ¦-" Color "I"
        Read
        Restore Screen From Scr2
        SetCursor(0)
        GetList:= GL
        FA:= FA+dias
   CASE T==K_PGDN  // PRIMER DIA DEL MES SIGUIENTE
        FA:= LSTDAY(FA)+1
   CASE T==K_PGUP  // ULTIMO DIA MES ANTERIOR
        FA:= FSTDAY(FA)-1
   CASE T==K_LEFT  // DISMINUYO UN DIA
        FA--
   CASE T==K_RIGHT // AUMENTO UN DIA
        FA++
   CASE T==K_DOWN  // AUMENTO UNA SEMANA
        FA+=7
   CASE T==K_UP    // DISMINUYO UNA SEMANA
        FA-= 7
   CASE T==K_HOME  // PRIMER DIA DEL MES
        FA:= FSTDAY(FA)
   CASE T==K_END   // ULTIMO DIA DEL MES
        FA:= LSTDAY(FA)
   CASE T==K_INS   // FECHA ACTUAL
        FA:= myDate()
   CASE T==K_F1
        Save Screen To Scr2
        HR:= R+Len(matmes)
        HC:= C
        IF HR+13>MAXROW()
           HR:= MAXROW()-13
        ENDIF
        IF HC+26>MAXCOL()
           HC:= MAXCOL()-26
        ENDIF
        DispBox(HR,HC,HR+12,HC+26,B_DOUBLE+" ","I")
        @ HR+ 1,HC+1 SAY "INS    : Fecha actual   " COLOR "I"
        @ HR+ 2,HC+1 SAY Chr(26)+Chr(27)+"     : +- un día      " COLOR "I"
        @ HR+ 3,HC+1 SAY Chr(25)+Chr(24)+"     : +- una semana  " COLOR "I"
        @ HR+ 4,HC+1 SAY "HOME   : Primero de mes " COLOR "I"
        @ HR+ 5,HC+1 SAY "END    : Fin de mes     " COLOR "I"
        @ HR+ 6,HC+1 SAY "PGUP   : Fin mes ant.   " COLOR "I"
        @ HR+ 7,HC+1 SAY "PGDN   : Prim.mes sig.  " COLOR "I"
        @ HR+ 8,HC+1 SAY "Ctrl+: Mov.ventana    " COLOR "I"
        @ HR+ 9,HC+1 SAY "ENTER  : Finalizo       " COLOR "I"
        @ HR+10,HC+1 SAY "ESC    : Cancelo        " COLOR "I"
        @ HR+11,HC+1 SAY "NUM    : Avanzo NUM dias" COLOR "I"
        nInkey(0)
        Restore Screen From Scr2
   OTHERWISE
        TONE(300)
   ENDCASE
   CM:= CM(FAA,FA)
ENDDO
SETCURSOR(OC)
SETPOS(CR,CC)
RESTORE SCREEN FROM SCR
RETURN RTA

FUNCTION CM(F1,F2)
RETURN MONTH(F1)!=MONTH(F2)

PROCEDURE DISPMAT(MAT,R,C,FECHA)
LOCAL RR:= R, I, J
DISPBOX(R-2,C,R+LEN(MAT),C+21,B_DOUBLE+' ','I')
@ R-2,C+2 SAY "¦ "+TMES(MONTH(FECHA))+" "+STR(YEAR(FECHA),4)+" ¦" COLOR "I"
@ R-1,C+1 SAY "Do¦Lu¦Ma¦Mi¦Ju¦Vi¦Sa" COLOR "I"
@ R+LEN(MAT),C+2 SAY "¦ F1 - AYUDA ¦" COLOR "I"
FOR J:= 1 TO LEN(MAT)
   FOR I:= 1 TO 7
     IF EMPTY(MAT[J,I])
       @ RR,C+((I-1)*3) SAY "¦  ¦" COLOR "I"
     ELSE
       @ RR,C+((I-1)*3) SAY "¦"+STR(MAT[J,I],2)+"¦" COLOR "I"
     ENDIF
   ENDFOR
   RR++
ENDFOR
RETURN

PROCEDURE DISPDAY(MAT,R,C,FECHA)
LOCAL RR:= R, I, J
FOR J:= 1 TO LEN(MAT)
   FOR I:= 1 TO 7
       IF MAT[J,I]==DAY(FECHA)
          @ RR,C+((I-1)*3)+1 SAY STR(MAT[J,I],2) COLOR "W+"
          RETURN
       ENDIF
   ENDFOR
   RR++
ENDFOR
RETURN

PROCEDURE OCULDAY(MAT,R,C,FECHA)
LOCAL RR:= R, I, J
FOR J:= 1 TO LEN(MAT)
   FOR I:= 1 TO 7
       IF MAT[J,I]==DAY(FECHA)
          @ RR,C+((I-1)*3)+1 SAY STR(MAT[J,I],2) COLOR "I"
          RETURN
       ENDIF
   ENDFOR
   RR++
ENDFOR
RETURN

FUNCTION ARMOMAT(FECHA)
LOCAL MAT:= {}, FECINI
FECINI:= FSTDAY(FECHA)
WHILE .T.
   AADD(MAT,GETSEM(FECINI))
   FECINI+= 8-DOW(FECINI)
   IF FECINI>LSTDAY(FECHA)
      EXIT
   ENDIF
ENDDO
RETURN MAT

FUNCTION GETSEM(FECHA)
LOCAL SEM:= AFILL(ARRAY(7),0), I, FECINI
FECINI:= FECHA-DOW(FECHA)+1
FOR I:= 1 TO 7
  IF MONTH(FECINI)==MONTH(FECHA)
    SEM[I]:= DAY(FECINI)
  ENDIF
  FECINI++
ENDFOR
RETURN SEM

FUNCTION FSTDAY(FECHA)
LOCAL MM, AA, RTA ,pdf
if __SetCentury()
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yyyy")
else
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yy")
endif
MM:= STR(MONTH(FECHA),2)
AA:= STR(YEAR(FECHA),4)
RTA:= '01/'
RTA:= STRTRAN(RTA+MM+'/'+AA,' ','0')
RTA:= CTOD(RTA)
Set(_SET_DATEFORMAT, pdf)
RETURN RTA


FUNCTION LSTDAY(FECHA)
LOCAL MM:= MONTH(FECHA)+1, AA:= YEAR(FECHA), RTA:= '01/', pdf

if __SetCentury()
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yyyy")
else
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yy")
endif

IF MM>12
   MM:= 1
   AA++
ENDIF
MM:= STR(MM,2)
AA:= STR(AA,4)
RTA:= STRTRAN(RTA+MM+'/'+AA,' ','0')
RTA:= CTOD(RTA)-1
Set(_SET_DATEFORMAT, pdf)
RETURN RTA

FUNCTION INCMONTH(FECHA,MONTH)
LOCAL FF,MM:= MONTH(FECHA)+MONTH, AA:= YEAR(FECHA), DD:= DAY(FECHA), RTA:= '', pdf

if __SetCentury()
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yyyy")
else
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yy")
endif
WHILE .T.
   IF MM>12
      MM-=12
      AA++
   ElseIf MM<1
      MM+=12
      AA--
   ELSE
      EXIT
   ENDIF
ENDDO
RTA:= STRTRAN(STR(DD,2)+'/'+STR(MM,2)+'/'+STR(AA,4),' ','0')
FF:= CTOD(RTA)
IF EMPTY(FF)
   RTA:= STRTRAN('01/'+STR(MM,2)+'/'+STR(AA,4),' ','0')
   FF:= LSTDAY(CTOD(RTA))
ENDIF
Set(_SET_DATEFORMAT, pdf)
RETURN FF

FUNCTION ATOD(ADAY,INC)
LOCAL RTA, pdf

if __SetCentury()
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yyyy")
else
   pdf:= Set(_SET_DATEFORMAT, "dd/mm/yy")
endif
RTA:= CTOD('')
IF EMPTY(ADAY[1]) .or. !Rangos(ADAY[3],1,2999) .or. !Rangos(ADAY[2],1,12)
   Set(_SET_DATEFORMAT, pdf)
   RETURN RTA
ENDIF
IFNIL(@INC,.F.)
WHILE EMPTY(RTA)
   RTA:= CTOD(STR(ADAY[1],2)+'/'+STR(ADAY[2],2)+'/'+STR(ADAY[3],4))
   IF INC
      ADAY[1]:=1
      ADAY[2]++
      IF ADAY[2]>12
         ADAY[2]:=1
         ADAY[3]++
      ENDIF
   ELSE
      ADAY[1]--
   ENDIF
ENDDO
Set(_SET_DATEFORMAT, pdf)
RETURN RTA

FUNCTION DIA(F)
LOCAL RTA:= {"Domingo  ","Lunes    ","Martes   ","Miercoles","Jueves   ","Viernes  ","Sabado   "}
if Valtype(F)=='D'
   If !empty(f)
      Return Rta[dow(F)]
   else
      Return "         "
   endif
else
   If Rangos(F,1,7)
      Return Rta[F]
   else
      Return "         "
   Endif
endif

FUNCTION incTime(h,m)
local auxh,auxm
auxh:= int(h)
auxm:= h-int(h)
auxh+= int(m/60)
m:= Round((m-(60*int(m/60)))/100,2)
if auxm+m>.59
   auxm:= auxm+m-.60
   auxh++
else
   auxm+= m
endif
if auxh>=24
   auxh-=24
endif
Return Round(auxh+auxm,2)

**************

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
ndbUNLOCK()
COMMIT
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
ndbUNLOCK()
COMMIT
RETURN

**********

FUNCTION VALIFEC(X,VF)
LOCAL RTA:= .F.
IF EMPTY(X)
   GETDate()
ELSE
   RTA:= &VF
ENDIF
RETURN RTA

**********

PROCEDURE nrecu
//modo E -> encimado A -> amplio
PARAMETERS X,Y,W,Z,TITULO,MODO
CAJAS(X,Y,W,Z)
IF TITULO!=NIL
   If modo==nil
      modo:= "A"
   endif
   do case
      case modo=="A"
          @ X+1,Y+1 Say PadC(Titulo,Z-Y-1) Color cajass
          LineaHor(X+2,Y,X+2,Z)
      case modo=="E"
          @ X,Y+1 Say PadC(Titulo,Z-Y-1,"-") Color cajass
   endCase


ENDIF
RETURN

*******************************
Function nDispBox(ntop,nleft,nbottom,nright,cbox,colorfg,colorbg,rellenofg,rellenobg)
* dibuja una caja
*
local i
local straux:= SaveScreen(ntop,nleft,nbottom,nright)
ifnil(@cbox,B_SINGLE+' ')
if nIsColor()==1
   ifnil(@colorfg,15)
   ifnil(@colorbg,3)
   ifnil(@rellenofg,15)
   ifnil(@rellenobg,1)
else
   ifnil(@colorfg,7)
   ifnil(@colorbg,0)
   ifnil(@rellenofg,7)
   ifnil(@rellenobg,0)
endif
do case
   case nleft==nRight
      *xSay(subStr(cbox,8,1),ntop,nleft,colorfg,colorbg)
      straux:= stuff(straux,1,2,subStr(cbox,8,1)+chr(colorfg+(colorbg*16)))
   case nRight-nleft<2
      *xSay(subStr(cbox,1,1)+subStr(cbox,3,1),ntop,nleft,colorfg,colorbg)
      straux:= stuff(straux,1,4,subStr(cbox,1,1)+chr(colorfg+(colorbg*16))+subStr(cbox,3,1)+chr(colorfg+(colorbg*16)))
   otherwise
      *xSay(subStr(cbox,1,1)+Replicate(subStr(cbox,2,1),nRight-nleft-1)+subStr(cbox,3,1),ntop,nleft,colorfg,colorbg)
      straux:= stuff(straux,1,4+((nRight-nLeft-1)*2),subStr(cbox,1,1)+chr(colorfg+(colorbg*16))+Replicate(subStr(cbox,2,1)+chr(colorfg+(colorbg*16)),nRight-nleft-1)+subStr(cbox,3,1)+chr(colorfg+(colorbg*16)))
endcase
if ntop!=nBottom
   for i:= ntop+1 to nBottom-1
       *xSay(subStr(cbox,4,1),i,nleft,colorfg,colorbg)
       straux:= stuff(straux,(((nRight-nLeft+1)*(i-ntop))*2)+1,2,subStr(cbox,4,1)+chr(colorfg+(colorbg*16)))
       if len(cbox)==9 .and. nRight-nleft>1
          *xSay(replicate(subStr(cbox,9,1),nRight-nleft-1),i,nleft+1,rellenofg,rellenobg)
          straux:= stuff(straux,(((nRight-nLeft+1)*(i-ntop))*2)+3,(nRight-nLeft-1)*2,Replicate(subStr(cbox,9,1)+chr(rellenofg+(rellenobg*16)),nRight-nLeft-1))
       endif
       *xSay(subStr(cbox,8,1),i,nRight,colorfg,colorbg)
       straux:= stuff(straux,(((nRight-nLeft+1)*(i-ntop+1))*2)-1,2,subStr(cbox,8,1)+chr(colorfg+(colorbg*16)))
   endfor
   do case
      case nleft==nRight
         *xSay(subStr(cbox,8,1),nBottom,nleft,colorfg,colorbg)
         straux:= stuff(straux,len(straux)-1,2,subStr(cbox,8,1)+chr(colorfg+(colorbg*16)))
      case nRight-nleft<2
         *xSay(subStr(cbox,7,1)+subStr(cbox,5,1),nBottom,nleft,colorfg,colorbg)
         straux:= stuff(straux,len(straux)-3,4,subStr(cbox,7,1)+chr(colorfg+(colorbg*16))+subStr(cbox,5,1)+chr(colorfg+(colorbg*16)))
      otherwise
         *xSay(subStr(cbox,7,1)+Replicate(subStr(cbox,6,1),nRight-nleft-1)+subStr(cbox,5,1),nBottom,nleft,colorfg,colorbg)
         straux:= stuff(straux,(len(straux)-3)-((nRight-nLeft-1)*2),4+((nRight-nLeft-1)*2),subStr(cbox,7,1)+chr(colorfg+(colorbg*16))+Replicate(subStr(cbox,6,1)+chr(colorfg+(colorbg*16)),nRight-nleft-1)+subStr(cbox,5,1)+chr(colorfg+(colorbg*16)))
   endcase
endif
RestScreen(ntop,nleft,nbottom,nright,straux)
Return

******************************
Function xSay( msg, row, col, colorfg, colorbg )
*
* msg -> mesaje
* row -> fila
* col -> columna
* colorfg -> color foreground
* colorbg -> color background
*
* mcolorfg
* mcolorbg
local msgaux:= '',i,color,mcolorfg,mcolorbg,pc,pr
if nIsColor()==1
   ifnil(@colorfg,15)
   ifnil(@colorbg,1)
else
   ifnil(@colorfg,15)
   ifnil(@colorbg,0)
endif
mcolorfg:= mcolor(colorfg)
mcolorbg:= mcolor(colorbg)

ifnil(@row,row())
ifnil(@col,col())

prevdevice:= set(_SET_DEVICE,"SCREEN")
color:= mcolorfg+"/"+mcolorbg
pr:= row()
pc:= col()
DevPos( row, col )
DevOut( msg, color )
SetPos(pr,pc)
set(_SET_DEVICE,prevdevice)
/*
color:= chr(colorfg+(colorbg*16))
For i:= 1 to len(msg)
   msgaux+= subStr(msg,i,1)+color
EndFor
RestScreen(row,col,row,col+len(msg)-1,msgaux)
*/
Return Nil

Function mcolor(c)
local rta:= ""
do case
case c==0
   rta:= "N"
case c==1
   rta:= "B"
case c==2
   rta:= "G"
case c==3
   rta:= "BG"
case c==4
   rta:= "R"
case c==5
   rta:= "RB"
case c==6
   rta:= "GR"
case c==7
   rta:= "W"
case c==8
   rta:= "N+"
case c==9
   rta:= "B+"
case c==10
   rta:= "G+"
case c==11
   rta:= "BG+"
case c==12
   rta:= "R+"
case c==13
   rta:= "RB+"
case c==14
   rta:= "GR+"
case c==15
   rta:= "W+"
endcase
Return rta

procedure aError(aMsg,x,y)
LOCAL ERROR:=SaveScreen(),F:=Row(),C:=Col(),SC:=SetCursor(0)
local ml:= 40
local m
if len(aMsg)>0
	for m:= 1 to len(aMsg)
		if len(aMsg[m])>ml
			ml:= len(aMsg[m])
		endif
	endfor 
	IF X==NIL
		X:= 8
	ENDIF
	IF Y==NIL
		Y:= (maxcol()/2)-int(ml/2)
		if Y<=0
			Y:= 1
			ml:= maxcol()-2
		endif
	ENDIF
	nrecu(X,Y,X+len(aMsg)+2,Y+ml+2)
	for m:= 1 to len(aMSg)
		xSay(PadC(aMsg[m],ml),x+m,y+1,15,1)
	endfor
	xSay(PadC("*******     PRESIONE <ENTER>     *******",ml),x+len(aMsg)+1,y+1,15,1)
	While nInkey(0)<>13
	EndDo
	RESTORE SCREEN FROM ERROR
	SetCursor(SC)
	SetPos(F,C)
endif
return 

************************
PROCEDURE ERROR
PARAMETERS TEXT1,TEXT2,TEXT3,X,Y
LOCAL ERROR:=SaveScreen(),F:=Row(),C:=Col(),SC:=SetCursor(0)
LOCAL ML:= 40
ifnil(@text1,"")
ifnil(@text2,"")
ifnil(@text3,"")
if len(Text1)>ML
   ml:= len(Text1)
endif
if len(Text2)>ML
   ml:= len(Text2)
endif
if len(Text3)>ML
   ml:= len(Text3)
endif
IF X==NIL
   X:= 8
ENDIF
IF Y==NIL
   Y:= (maxcol()/2)-int(ml/2)
   if Y<=0
	Y:= 1
	ml:= maxcol()-2
   endif
ENDIF
nrecu(X,Y,X+5,Y+ml+2)
xSay(PadC(TEXT1,ml),x+1,y+1,15,1)
xSay(PadC(TEXT2,ml),x+2,y+1,15,1)
xSay(PadC(TEXT3,ml),x+3,y+1,15,1)
xSay(PadC("*******     PRESIONE <ENTER>     *******",ml),x+4,y+1,15,1)
While nInkey(0)<>13
EndDo
RESTORE SCREEN FROM ERROR
SetCursor(SC)
SetPos(F,C)
RETURN

**********

FUNCTION ncenerr(TEXTO)
LOCAL POSI
if texto==nil
   texto:=''
endif
POSI:=(21-LEN(ALLTRIM(TEXTO))/2)
RETURN SPACE(POSI)+ALLTRIM(TEXTO)


**********

* calculadora

PROCEDURE SETCAL()
PrevPosCalc:= maxcol()-20
SET KEY K_F11 TO calculadora()
RETURN

FUNCTION Calculadora()
local ll:= 20
local cc:= prevPosCalc
local rr:= 18
local lt:= 100
local scr:= savescreen()
local t:= 0
local tira:= rr-1
local minscr
local i:= 1
local pic:= getpic(ll-2,_Deci)
local oldcolor
@ rr,cc,rr+3,cc+ll box B_SINGLE+' ' color textosinv
@ tira,cc Say "¦"+replicate("^",ll-1)+"¦" color textosInv
@ rr+3,cc+1 Say "¦ F1 - Ayuda +" Color textosInv
if len(tirap)>0
   while .T.
       if tira>0
          tira--
       endif
       scroll(tira,cc,rr-1,cc+ll,1)
       @ rr-1,cc say tirap[i] color textosInv
       i++
       if i>len(tirap)
          exit
       endif
   enddo
endif
while .T.
   @ rr+2,cc+1 Say _LstVal picture pic color textosinv
   @ rr+1,cc+1 Say Space(ll-2) color textosinv
   @ rr+1,cc+1 Say _StrVal color textosInv
   t:= nInkey(0)
   Do Case
   Case t==K_ALT_A
        Save Screen To MinScr
        HR:= 2
        HC:= CC
        IF HC+26>MAXCOL()
           HC:= MAXCOL()-26
        ENDIF
        DispBox(HR,HC,HR+13,HC+26,B_DOUBLE+" ","I")
        @ HR+ 1,HC+1 SAY "END    : Finaliza       " COLOR "I"
        @ HR+ 2,HC+1 SAY "ESC    : Cancela        " COLOR "I"
        @ HR+ 3,HC+1 SAY "HOME   : Porcentaje     " COLOR "I"
        @ HR+ 4,HC+1 SAY "BS -  : Borra          " COLOR "I"
        @ HR+ 5,HC+1 SAY "PGUP   : Aumenta dec.   " COLOR "I"
        @ HR+ 6,HC+1 SAY "PGDN   : Disminuye dec. " COLOR "I"
        @ HR+ 7,HC+1 SAY "Ctrl+ : Mov.ventana    " COLOR "I"
        @ HR+ 8,HC+1 SAY "ENTER  : Totaliza       " COLOR "I"
        @ HR+ 9,HC+1 SAY "C      : 0              " COLOR "I"
        @ HR+10,HC+1 SAY "T      : Borra Tira     " COLOR "I"
        @ HR+11,HC+1 SAY "      : Ver Tira       " COLOR "I"
        @ HR+12,HC+1 SAY "I      : Imprime tira   " COLOR "I"
        nInkey(0)
        Restore Screen From MinScr
   Case chr(t)$"0123456789."
        if len(_StrVal)<ll-2
           if chr(t)=="."
              if !"."$_StrVal
                 _StrVal+= chr(t)
              endif
           else
              _StrVal+= chr(t)
           endif
        endif
        _CurVal:= val(_StrVal)
   Case chr(t)$"+"
        Do Case
        Case _LstOper=="+"
             _LstVal+= _CurVal
        Case _LstOper=="-"
             _LstVal-= _CurVal
        Case _LstOper=="*"
             _LstVal*= _CurVal
        Case _LstOper=="/"
             _LstVal/= _CurVal
        Case _LstOper==" "
             _LstVal:= _CurVal
        EndCase
        _LstOper:= chr(t)
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_CurVal,pic)+chr(t)+"¦" color textosInv
        addtira("¦"+transform(_CurVal,pic)+chr(t)+"¦",lt)
        _CurVal:= 0
        _StrVal:= ""
   Case chr(t)$"-"
        Do Case
        Case _LstOper=="+"
             _LstVal+= _CurVal
        Case _LstOper=="-"
             _LstVal-= _CurVal
        Case _LstOper=="*"
             _LstVal*= _CurVal
        Case _LstOper=="/"
             _LstVal/= _CurVal
        Case _LstOper==" "
             _LstVal:= _CurVal
        EndCase
        _LstOper:= chr(t)
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_CurVal,pic)+chr(t)+"¦" color textosInv
        addtira("¦"+transform(_CurVal,pic)+chr(t)+"¦",lt)
        _CurVal:= 0
        _StrVal:= ""
   Case chr(t)$"*"
        Do Case
        Case _LstOper=="+"
             _LstVal+= _CurVal
        Case _LstOper=="-"
             _LstVal-= _CurVal
        Case _LstOper=="*"
             _LstVal*= _CurVal
        Case _LstOper=="/"
             _LstVal/= _CurVal
        Case _LstOper==" "
             _LstVal:= _CurVal
        EndCase
        _LstOper:= chr(t)
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_CurVal,pic)+chr(t)+"¦" color textosInv
        addtira("¦"+transform(_CurVal,pic)+chr(t)+"¦",lt)
        _CurVal:= 0
        _StrVal:= ""
   Case chr(t)$"/"
        Do Case
        Case _LstOper=="+"
             _LstVal+= _CurVal
        Case _LstOper=="-"
             _LstVal-= _CurVal
        Case _LstOper=="*"
             _LstVal*= _CurVal
        Case _LstOper=="/"
             _LstVal/= _CurVal
        Case _LstOper==" "
             _LstVal:= _CurVal
        EndCase
        _LstOper:= chr(t)
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_CurVal,pic)+chr(t)+"¦" color textosInv
        addtira("¦"+transform(_CurVal,pic)+chr(t)+"¦",lt)
        _CurVal:= 0
        _StrVal:= ""
   Case chr(t)$"%" .or. t==K_HOME
        Do Case
        Case _LstOper=="+"
             _LstVal*= 1+(_CurVal/100)
        Case _LstOper=="-"
             _LstVal*= 1-(_CurVal/100)
        Case _LstOper=="*"
             _LstVal*= _CurVal/100
        Case _LstOper=="/"
             _LstVal/= _CurVal/100
        Case _LstOper==" "
             _LstVal:= _CurVal
        EndCase
        _LstOper:= " "
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_CurVal,pic)+"%¦" color textosInv
        addtira("¦"+transform(_CurVal,pic)+"%¦",lt)
        _CurVal:= _LstVal
        _StrVal:= ""
   Case chr(t)$"=" .or. t==K_ENTER
        Do Case
        Case _LstOper=="+"
             _LstVal+= _CurVal
        Case _LstOper=="-"
             _LstVal-= _CurVal
        Case _LstOper=="*"
             _LstVal*= _CurVal
        Case _LstOper=="/"
             _LstVal/= _CurVal
        Case _LstOper==" "
             _LstVal:= _CurVal
        EndCase
        _LstOper:= " "
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_CurVal,pic)+"=¦" color textosInv
        addtira("¦"+transform(_CurVal,pic)+"=¦",lt)
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_LstVal,pic)+"T¦" color textosInv
        addtira("¦"+transform(_LstVal,pic)+"T¦",lt)
        _CurVal:= _LstVal
        _StrVal:= ""
   Case t==K_BS .or. t==K_DEL
        if len(_StrVal)>0
           _StrVal:= Left(_StrVal,len(_StrVal)-1)
           _CurVal:= val(_StrVal)
        endif
   Case t==K_CTRL_A
        minscr:= savescreen(tira,cc,rr+3,cc+ll)
        restore screen from scr
        if cc>2
           cc--
        endif
        restscreen(tira,cc,rr+3,cc+ll,minscr)
   Case t==K_CTRL_S
        minscr:= savescreen(tira,cc,rr+3,cc+ll)
        restore screen from scr
        if cc+ll<78
           cc++
        endif
        restscreen(tira,cc,rr+3,cc+ll,minscr)
   Case t==K_PGUP
        if _Deci<9
           _Deci++
        endif
        pic:= getpic(ll-2,_Deci)
   Case t==K_PGDN
        if _Deci>0
           _Deci--
        endif
        pic:= getpic(ll-2,_Deci)
   Case t==K_UP
        if len(tirap)>0
           oldcolor:= setcolor(textosInv)
           achoice(if(len(tirap)>rr-1,0,tira+1),cc,rr-1,cc+ll,tirap,,,len(tirap),rr-tira-1)
           setcolor(oldcolor)
        endif
   Case upper(chr(t))$"C"
        _LstVal:= _CurVal:= 0
        _LstOper:= " "
        if tira>0
           tira--
        endif
        scroll(tira,cc,rr-1,cc+ll,1)
        @ rr-1,cc say "¦"+transform(_CurVal,pic)+"C¦" color textosInv
        addtira("¦"+transform(_CurVal,pic)+"C¦",lt)
        _StrVal:= ""
   Case upper(chr(t))$"T"
        minscr:= savescreen(rr,cc,rr+3,cc+ll)
        restore screen from scr
        restscreen(rr,cc,rr+3,cc+ll,minscr)
        tira:= rr-1
        @ tira,cc Say "¦"+replicate("^",ll-1)+"¦" color textosInv
        tirap:= {}
   Case upper(chr(t))$"I"
        if len(tirap)>0
           startprn(.F.)
           ? "+"+replicate("-",ll-1)+"+"
           for i:= 1 to len(tirap)
               ? tirap[i]
           endfor
           ? "+"+replicate("-",ll-1)+"+"
           eject
           endprn()
        endif
   Case t==K_ESC
        CLEAR TYPEAHEAD
        KEYBOARD(CHR(0))
        Exit
   Case t==K_END
        if Type(ReadVar())=="N"
           KeyBoard(CHR(K_CTRL_U)+allTrim(Str(_LstVal,10,2)))
        EndIf
        Exit
   EndCase
enddo
Restore Screen From Scr
prevPosCal:= cc
Return _LstVal

Function GetPic(ll,_Deci)
Local Rta, I
Rta:= Replicate("9",ll)
If _Deci>0
   Rta:= stuff(rta,ll-_Deci,1,".")
   For i:= ll-_Deci-4 to 1 step -4
       Rta:= stuff(rta,i,1,",")
   endfor
else
   For i:= ll-_Deci-3 to 1 step -4
       Rta:= stuff(rta,i,1,",")
   endfor
endif
if left(rta,1)==","
   Rta:= stuff(rta,1,1,"9")
endif
rta:= "@E "+rta
Return Rta

Function AddTira(str,lt)
if len(tirap)<lt
   aSize(tirap,len(tirap)+1)
else
   aDel(tirap,1)
endif
tirap[len(tirap)]:= str
Return Nil


**********

* Protector de pantalla con clave password, depende de SEGURO

PROCEDURE SETBLANKSCR()
SET KEY K_CTRL_RET TO BlankScreen()
RETURN

Function BlankScreen()
Local Scr:= SaveScreen(),cnt
do while .t.
  animapant()
  tone(250,6)
  corr=GetClave()
  if !corr
     if Confirm("CLAVE INVALIDA:",{"CONTINUAR","ABORTAR_PROGRAMA"})==2
           altc(PROCNAME(),PROCLINE(),READVAR())
        else
          loop
     endif
  endif
  exit
enddo
Restore Screen From Scr
Return

Function animapant
 local cnt,crsr
  crsr:=set(_SET_CURSOR)
  setcursor(0)
  cls
  clear typeahead
  cnt:=1
  do while inkey(1)=0
       s:=substr("¦¦ ",cnt,1)
       @0,0 say s
       @24,0 say s
       @24,79 say s
       @0,79 say s
       cnt:=++cnt%3+1
  enddo
  clear typeahead
  setcursor(crsr)
return

**********
/*
PROCEDURE GETNUMLET

   PARAMETERS numero,decimales,long1,long2,long3,relleno, R1,R2,R3,sonpesos
*/
PROCEDURE GETNUMLET(numero,decimales,long1,long2,long3,relleno, R1,R2,R3,sonpesos)
   LOCAL i,linea,iant
   LOCAL reng1
   LOCAL reng2
   LOCAL reng3
   LOCAL numant
   LOCAL dec
   LOCAL proc1000
   LOCAL pr1000ant
   LOCAL proceso
   LOCAL proc10
   LOCAL proc1
   LOCAL auxc
   LOCAL antgui
   LOCAL letra
   LOCAL posletra
   ifnil(@sonpesos,'SON PESOS: ')
   reng1 = sonpesos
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
   u16 = 'die-ci-seis'
   u17 = 'die-ci-sie-te'
   u18 = 'die-ci-o-cho'
   u19 = 'die-ci-nue-ve'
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
            //auxc   = TRANSFORM(proc100,'999')
            //linea  = linea + u&auxc + ' '
            auxc  = 'memvar->u'+TRANSFORM(proc100,'999')
            linea = linea + &auxc + ' '
      ENDCASE
      DO CASE
         CASE proc10 > 0 .AND. proc10+proc1 < 21
            proc10 = proc10 + proc1
            proc1  = 0
            //auxc   = TRANSFORM(proc10,'99')
            //linea  = linea + u&auxc + ' '
            auxc  = 'memvar->u'+TRANSFORM(proc10,'99')
            linea = linea + &auxc + ' '
         CASE proc10 = 20 .AND. proc10+proc1 < 30
            linea  = linea + 'veinti'
         CASE proc10 >= 30
            //auxc   = TRANSFORM(proc10,'99')
            //linea  = linea + u&auxc + ' '
            auxc  = 'memvar->u'+TRANSFORM(proc10,'99')
            linea = linea + &auxc + ' '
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
            //auxc  = TRANSFORM(proc1,'9')
            //linea = linea + u&auxc + ' '
            auxc  = 'memvar->u'+TRANSFORM(proc1,'9')
            linea = linea + &auxc + ' '
      ENDCASE
      DO CASE
         CASE proc1000 > 0 .AND. INT(i/2)*2 = i  .AND. i > 1
            linea = linea + 'mil '
         CASE pr1000ant >= 0 .AND. INT(i/2)*2 <> i .AND. i > 1
            //auxc = TRANSFORM(i,'9')
            //linea = linea + um&auxc
            auxc  = 'memvar->um'+TRANSFORM(i,'9')
            linea = linea + &auxc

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

   R1 = PADR(RENG1,LONG1)
   R2 = PADR(RENG2,LONG2)
   R3 = PADR(RENG3,LONG3)

RETURN

Function xToS(x)
Local Rta:= ''
Do Case
Case ValType(x)=='N'
     Rta:= Str(x)
Case ValType(x)=='C'
     Rta:= x
Case ValType(x)=='D'
     Rta:= DToC(x)
Case ValType(x)=='L'
     Rta:= If(x,'S','N')
EndCase
Return Rta

Procedure pr(P1,P2,P3)
Local Cr:= P2, Str:= '', ca:= select(), scr, ch
if !prn
   if cr
      qout(chr(13)+acentos(xTos(p1)))
      //qout(xTos(p1))
   else
      qqout(p3)
      qqout(acentos(xTos(p1)))
   endif
   return
endif
auxarea:= aPrn[len(aPrn),3] //fprint
select (auxarea)
If p1!=Nil
   Str:= xToS(P1)
EndIf
If CR .or. lastrec()==0 .or. (prow()==0 .and. pcol()==0)
   if printer==2 .and. lastrec()>0
      go bottom
      if "{\NP}"$field->linea
         if spacing<>240
            field->linea:= alltrim(field->linea)+"{spacing="+alltrim(str(spacing,10))+"}"
         endif
      else
         if spacing<>240
            field->linea:= alltrim(field->linea)+"{spacing="+alltrim(str(spacing,10))+";\N}"
         else
            field->linea:= alltrim(field->linea)+"{\N}"
         endif
      endif
   endif
   ndbAppend()
   replace linea with str
   setprc(prow()+1,len(str))
   work()
Else
   go bottom
   replace linea with left(linea,pcol())+p3+str
   setprc(prow(),pcol()+len(p3+str))
EndIf
select (ca)
Return

Function work(X)
   Local Cadena:='/-\|/'
   IfNil(@X,0)
   If X=1
     Cadena:=' '
   ElseIf X=2
     Cadena:=''
   EndIf
   __ch:= SubStr(Cadena,at(__ch,Cadena)+1,1)
   RestScreen(maxRow(),maxCol(),maxRow(),maxCol(),__ch+chr(15))
   //nInkey()
   Return .T.
Return


Function SFnt(p1,p2,p3,p4)

&& P1 Font=  0:Roman,1:San Serif
&& P2

if p1==nil
   p1:=0
endif
if p2==nil
   p2:=1
endif
if p3==nil
   if p1>1
      p3:= 42
   else
      p3:= 128
   endif
endif
if p4==nil
   p4:= 0
endif
Return Chr(27)+'k'+Chr(p1)+Chr(27)+'X'+Chr(p2)+Chr(p3)+Chr(p4)

****** atencion rutinas no compatibles con laser (las uso el Rafa) *****
Function drt()
Return Chr(27)+'P'

Function nlq()
Return Chr(27)+'x'+Chr(1)

Function Tpst(x)

Return Chr(27)+'!'+Chr(x)

Function cst(x)
Return chr(27)+'q'+chr(x)

******************

Function GetEdad2(fn,dd)
Local Rta:=0,aux
aux:= dd-fn
rta:= int(aux/365)
Return Rta

Function GetEdad(fn,dd)
Local Rta:= 0
rta:= year(dd)-year(fn)
if str(month(dd))+str(day(dd))<str(month(fn))+str(day(fn))
   rta--
endif
Return Rta

**********

Function PedirClave()

Local Buf:=SaveScreen(),Clave:=Space(5), vColor:= "X"

nRecu(10,29,13,51)
@ 11,30 Say "  Proceso con Clave  " Color "N/W"
@ 12,30 SAy " Ingrese Clave:" Get Clave Picture "@!" Color vColor
Read
Restore Screen From Buf
Return(Alltrim(Clave))

*****************************
Function GetClave(x,aMsg)

Local Buf:=SaveScreen(),Clave , vColor, R:= 0
local gl, cc:= col(), rr:= row(), bBloq, Sen:= .t.
local p_stat,l_user,psswd
gl:= getlist
getlist:= {}
if x==nil  // clave=password
   p_stat:=lnetname() // suponiendo que machine=P_Station...
   sl=select()
   SetOpenIndex(.f.)
   nuse(_sourcedbf+"/login/seg/N_Estacn",{_sourcedbf+"/login/seg/n_estac1",_sourcedbf+"/login/seg/n_estac2"},.t.,.t.,,"N_Estacn")
   SetOpenIndex(.t.)
   l_user:=N_Estacn->(CmpReturn(p_stat,{||usuario},1))
   if len(alltrim(l_user))<8
        error("Problema de seguridad 1 (GetClave)")
        rest scre from buf
        return .f.
   endif
   select N_Estacn
   use
   SetOpenIndex(.f.)
   nuse(_sourcedbf+"/login/seg/N_User",{_sourcedbf+"/login/seg/n_user1",_sourcedbf+"/login/seg/n_user2"},.t.,.t.,,"N_User")
   SetOpenIndex(.t.)
   psswd:=alltrim(N_User->(CmpReturn(l_user,{||password},1)))
   select N_user
   use
   select (sl)
   if psswd==""
        error("Problema de seguridad 2 (GetClave)")
        rest scre from buf
        return .f.
   endif
   if right(psswd,2)=chr(133)+chr(134)
         psswd=""
       else
         psswd=crip(psswd)
   endif
   bBloq:= {|| iF(AllTrim(Clave)!=psswd,R++,R:= 4), iF(R!=4,Tono(),Nil),R==4 }
   Clave:= Space(10)
   X:= {Space(10)}
   vColor:= "X"
   sen:= .f.
else
   bBloq:= {|| iF(aScan(x, bCondi )==0,R++,R:= 4), iF(R!=4,Tono(),Nil),R==4 }
   IF VALTYPE(X)=='C'
      X:= {X}
   ENDIF
   Clave:=Space(Len(x[1]))
   if Clave==""
      getlist:= gl
      Return .T.
   EndIf
   If Upper(GetEnv("DEBUG"))=="ON"
      vColor:= Edicion
      Clave:= x[1]
   Else
      vColor:= "X"
   EndIf
endif

if aMsg!=Nil
   nRecu(maxRow()-5-Len(aMsg),int((maxCol()-maxLen(aMsg))/2)-3,maxRow()-4,int((maxCol()+maxLen(aMsg))/2)+3)
   for r:= 1 to len(aMsg)
       @ maxRow()-5-Len(aMsg)+r,int((maxCol()-maxLen(aMsg))/2) Say PadC(AllTrim(aMsg[r]),maxLen(aMsg)) color textosInv
   endfor
endif

r:= 0
nRecu(10,29,13,48+Len(x[1]))
bCondi:= {|xx| AllTrim(Clave)==AllTrim(xx) }
@ 11,30 Say PadC("Proceso con Clave",18+len(x[1])) Color cajass
@ 12,30 Say " Ingrese Clave:" Color textosInv Get Clave Valid Eval(bBloq) Picture "@K@!" Color vColor
Read
Restore Screen From Buf
getlist:= gl
setpos(rr,cc)
If LastKey()==27
   if len(x)==1
      Return .F.
   else
      Return 0
   endif
EndIf
if len(x)==1
   if sen
      Return aScan(x, bCondi )>0
   else
      Return AllTrim(Clave)==psswd
   endif
else
   Return aScan(x, bCondi )
endif
Return Nil

**********

* Funcion para actualizar movimentos de caja
* Codi....: Código de la cuenta
* Fechas..: Fecha del movimiento
* de,ha...: Créditos y/o débitos del movimento
* mNota...: Nota Explicativa del movimiento
* mNro_op.: N£mero de orden de pago involucrada
* mNro_Rec: N£mero de recibo involucrado
* Modif...: Si es una modificación o un Alta de movimiento de caja

Function ActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno,nrotraspaso)

**********

Local vDE:= vHA:= 0, codi2:= codi, fec2:= fechas, I,vFec

** Automa no su usa
ifnil(@xinterno,0)
ifnil(@nrotraspaso,0)

If Modif
   vDE:= Car_Caja->Debe
   vHA:= Car_Caja->Haber
   codi2:= Car_Caja->codigo
   fec2:= Car_Caja->fecha
   xInterno:= car_caja->interno
EndIf
SELE ing_egr
SET ORDER TO 1
if valtype(codi2)=="N"
   codaux2:= STR(codi2,3)
else
   codaux2:= codi2
endif
if valtype(codi)=="N"
   codaux:= STR(codi,3)
else
   codaux:= codi
endif
if dbSEEK(codaux2+DTOS(fec2),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA ingresos WITH ingresos-vDE,;
      egresos  WITH egresos-vHA,;
      codigo   With Codi2,;
      fecha    With Fec2
ndbUNLOCK()
if dbSEEK(codaux+DTOS(fechas),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA ingresos WITH ingresos+DE,;
      egresos  WITH egresos+HA,;
      codigo   With Codi,;
      fecha    With Fechas
ndbUNLOCK()
SELE tot_caja
SET ORDER TO 1
If dbSEEK(DTOS(fec2),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA impdebe  WITH impdebe-vDE,;
      imphaber WITH imphaber-vHA,;
      fecha    WITH fec2
ndbUNLOCK()
If dbSEEK(DTOS(fechas),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA impdebe  WITH impdebe+de,;
      imphaber WITH imphaber+ha,;
      fecha    WITH fechas
ndbUNLOCK()
SELE car_caja
If Modif
   nRLOCK()
Else
   ndbAppend()
   Replace Traspaso with nrotraspaso
EndIf
Repla Interno   With xInterno
REPLA debe      WITH de
REPLA haber     WITH ha
REPLA codigo    WITH codi
REPLA fecha     WITH fechas
REPLA Nota      With mNota
REPLA Nro_Op    With mNro_op
Replace Nro_Rec   With Str(mNro_Rec,8)
If fechaA<>Nil
  Replace fechaAcre WITH fechaA
Endif
ndbUNLOCK()
For I:= 1 To 2
   vfec:= if(i==1,fechas,fec2)
   SELE car_caja
   dbsetorder("feccaj")
   //SET ORDER TO 2
   dbSEEK(DTOS(vfec),.F.)
   STORE 0 TO sumad,sumah
   DO WHILE !Eof() .and. fecha==vFec
       sumad=sumad+debe
       sumah=sumah+haber
       SKIP
   ENDDO
   SELE tot_caja
   SET ORDER TO 1
   dbSEEK(DTOS(vFec),.T.)
   If Eof()
      SKIP-1
      salaldi=saldoaldia
      nDBAPPEND()
      REPLA fecha WITH vFec,impdebe WITH sumad,imphaber WITH sumah,;
            saldoaldia WITH (salaldi+sumad-sumah)
      ndbUnLock()
   ELSE
      If fecha==vFec
         nRLOCK()
      Else
         ndbAppend()
      EndIf
      REPLA fecha With vFec,;
            impdebe WITH sumad,imphaber WITH sumah
       ndbUNLOCK()
       SKIP-1
       salll=saldoaldia
       SKIP
       DO WHILE !EOF()
           nRLOCK()
           REPLA saldoaldia WITH (salll+impdebe-imphaber)
           ndbunLock()
           salll=saldoaldia
           SKIP
       ENDDO
   ENDIF
   if Fechas==fec2
      exit
   endif
EndFor
COMMIT
Return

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

*******************
FUNCTION XHELP
PARAMETERS PARAM1,PARAM2,PARAM3
LOCAL SCR
IF PARAM2=0
  RETURN .T.
ENDIF
SET KEY 28 TO NADA
SET KEY K_F10 TO MODIFICAM
PRIVATE AREAC,NOMBRE,CAMPOS,TIPO,LONGI,DECI,AREASEL,COLORA,FILA,COLUMNA,CLAVANT,NAL,CUR
COLORA=SETCOLOR()
CUR=SETCURSOR()
SAVE SCREEN TO SCR
AREAC=LTRIM(STR(SELECT()))
FILA=ROW()
COLUMNA=COL()
clavant=0
do Case
Case clav1
   clavant:= 1
   clave3()
Case clav2
   clavant:= 2
   clave3()
Case clav3
   clavant:= 3
   clave3()
Case clav4
   clavant:= 4
   clave3()
EndCase

IF !FILE("help.dbf")
  aStru:= {}
  aAdd(aStru,{ 'CODIGO     ','C',20,0 })
  aAdd(aStru,{ 'TEXTO      ','M',10,0 })
  DBCREATE("HELP",aStru)
  SetOpenIndex(.f.)
  NUSE("HELP",,.F.,.T.)
  SetOpenIndex(.t.)
  INDEX ON CODIGO TO HELP
  nUSE()
ENDIF
SetOpenIndex(.f.)
NUSE('HELP',{'HELP'},.T.,.T.)
SetOpenIndex(.t.)
SEEK PARAM1
nRECU(9,1,20,77)
@ 22,0 CLEAR TO 24,79
@ 22,0 TO 24,79
IF FOUND()
  @ 20,64 SAY "F10-MODIFICA"
  SET CURSOR OFF
  NAL=.T.
  MEMOEDIT(TEXTO,10,2,19,76,.F.)
  SET CURSOR ON
ELSE
  NAL=.F.
  CO=CONFIRM('DESEA INGRESAR ALGUNA AYUDA?',{' SI ',' NO '})
  IF CO=1
    MODIFICAM()
  ENDIF
ENDIF
nUSE()
SELECT &AREAC
*SET KEY 28 TO HELP
SET KEY K_F10 TO
SETCURSOR(CUR)
DO CASE
 CASE CLAVANT=1
   CLAVE1()
 CASE CLAVANT=2
   CLAVE2()
 CASE CLAVANT=3
   CLAVE3()
 CASE CLAVANT=4
   CLAVE4()
ENDCASE
RESTORE SCREEN FROM SCR
SETPOS(FILA,COLUMNA)
RETURN .T.

********************
FUNCTION MODIFICAM
SET KEY K_F10 TO
IF !FOUND()
  NDBAPPEND()
  REPLACE CODIGO WITH PARAM1
  ndbunLock()
  COMMIT
ENDIF
SET CURSOR ON
NRLOCK()
REPLACE TEXTO WITH MEMOEDIT(TEXTO,10,2,19,76,.T.,"EDITMEMO")
ndbunLock()
COMMIT
SET CURSOR OFF
SET KEY K_F10 TO MODIFICAM
IF NAL
  KEYBOARD(CHR(27))
ENDIF
RETURN

**********

PROCEDURE DATOS_EMP(dirs)
if dirs==nil
   dirs:=""
endif
if type("ENV")!="C"
   ENV:= "1"
endif
if val(env)==0
   ENV:= "1"
endif
SetOpenIndex(.f.)
nuse(dirs+"MAE_SUC",{dirs+"MAE_SUC1",dirs+"MAE_SUC2"},.T.)
SetOpenIndex(.t.)
DBSEEK(VAL(ENV),.T.)
IF FOUND()
  NUMSUC=MAE_SUC->NUMSUC
  EMPRESA=MAE_SUC->EMPRESA
  DIRECCION=MAE_SUC->DIRECCION
  MDIRECCION=DIRECCION
  TELEFONO=MAE_SUC->TELEFONO
  DIGITO=MAE_SUC->DIGITO
ENDIF
nuse()
RETURN

**********

PROCEDURE GETDATOSEMP(SUC)
LOCAL NAREA:= SELECT()
SetOpenIndex(.f.)
nuse("MAE_SUC",{"MAE_SUC1","MAE_SUC2"},.T.,.T.)
SetOpenIndex(.t.)
DBSEEK(SUC,.T.)
IF FOUND()
  NUMSUC=MAE_SUC->NUMSUC
  EMPRESA=MAE_SUC->EMPRESA
  DIRECCION=MAE_SUC->DIRECCION
  TELEFONO=MAE_SUC->TELEFONO
  DIGITO=MAE_SUC->DIGITO
ENDIF
nuse()
SELECT (NAREA)
RETURN

******************** Rutinas Del Nuevo  A U T O P R O G  *********************

********** Funcion de Ayuda de Visualizacion Tablas 1 a 1

Function Ver(zCampos,zBase,zIndices,zRetorna,zRelacion,ValActual,zX,zY,zW,zZ,zOrden,zAlta,zBaja,zRestauraPos)

Local   zPantalla:=SaveScreen(0,0,MaxRow(),MaxCol()),zColor:=SetColor(),zRActual:=Recno(),;
        zLecturaPend:=GetList,zDatos:=zDatos2:={},zDenominacion:='',zBuscar:=ValActual,;
        zBaseOrig:=Select(),zOrdenOrig:=IndexOrd(),zCant:=Len(zCampos),zFila,zRenglon
Private zCampo[zCant],zDenom[zCant],zFormato[zCant],zTipo[zCant],zCuando[zCant],zRespuesta:=.T.
Private zNomIndi[Len(zIndices)],zDenIndi[Len(zIndices)],zOrdIndi[Len(zIndices)],zActivo:=1,zBusca:=""
Private zXx:=zX,zYy:=zY,zWw:=zW,zZz:=zZ,zValida:="",vAgregando:=.F.,vActual:=0
Private vzAlta:=zAlta,vzBaja:=zBaja,GetList:={}

If zRestauraPos==NIL
  RestauraPos:=.F.
Else
  RestauraPos:=zRestauraPos
Endif
Select(zBase)
DbSetOrder(Iif(zOrden==NIL,1,zOrden))
If !Empty(ValActual) .And. dBSeek(ValActual,.F.)
  Set Confirm On
  zDenominacion:=&zRelacion
  GetList:=zLecturaPend
  Select(zBaseOrig)
  If !Empty(Alias())
    DbSetOrder(zOrdenOrig)
    If RestauraPos
      DbGoTo(zRActual)
    Endif
  Endif
  SetColor(zColor)
  RestScreen(0,0,MaxRow(),MaxCol(),zPantalla)
  If (!zInColu .And. !zInSitu) .Or. zMostrar
    If zModificar
      @ Row(),Col() Say "-"           Color nGetColor(6)
      @ Row(),Col() Say zDenominacion Color nGetColor(6)
    Else
      @ Row(),Col() Say "-"           Color nGetColor(6)
      @ Row(),Col() Say zDenominacion Color nGetColor(6)
    Endif
  Endif
  Return(zDenominacion)
Else
  If zMostrar
    GetList:=zLecturaPend
    Select(zBaseOrig)
    If !Empty(Alias())
      DbSetOrder(zOrdenOrig)
      If RestauraPos
        DbGoTo(zRActual)
      Endif
    Endif
    SetColor(zColor)
    RestScreen(0,0,MaxRow(),MaxCol(),zPantalla)
    Return('')
  EndIf
Endif
For zFila=1 To zCant
  zRenglon=zCampos[zFila]
  zDatos:=&zRenglon
  zTipo[zFila]:=zDatos[3]
  If zTipo[zFila]!='X'
    zRenglon=zCampos[zFila]
    zDatos:=&zRenglon
    zCampo[zFila]:=zDatos[1]
    zDenom[zFila]:=Alltrim(zDatos[2])
    zCuando[zFila]:=zDatos[4]
    zFormato[zFila]:=zDatos[5]
  Endif
EndFor
For zFila=1 To Len(zIndices)
  zRenglon=zIndices[zFila]
  zDatos2:=&zRenglon
  If Len(zDatos2)=2
    zDenIndi[zFila]:=zDatos2[1]
    zNomIndi[zFila]:=zDatos2[2]
    zOrdIndi[zFila]:=zFila
  Else
    zDenIndi[zFila]:=zDatos2[1]
    zNomIndi[zFila]:=zDatos2[2]
    zOrdIndi[zFila]:=Val(zDatos2[3])
  Endif
EndFor
Cajas(zX,zY,zW,zZ)
LineaHor(zW-2,zY,zW-2,zZ)
@ zW-1,zY+1 Say zDenIndi[zActivo]
Do Case
Case zAlta<>Nil .And. zAlta .And. zBaja<>Nil .And. zBaja
  Informar({'F1:','Ayuda','F2:','Orden','F3:','Borrar','F4:','Agregar','ENTER:','Selecciona','ESC:','Finaliza'})
Case zAlta<>Nil .And. zAlta
  Informar({'F1:','Ayuda','F2:','Orden','F4:','Agregar','ENTER:','Selecciona','ESC:','Finaliza'})
Case zBaja<>Nil .And. zBaja
  Informar({'F1:','Ayuda','F2:','Orden','F3:','Borrar','ENTER:','Selecciona','ESC:','Finaliza'})
OtherWise
  Informar({'F1:','Ayuda','F2:','Ordenamiento','ENTER:','Selecciona','ESC:','Finaliza'})
EndCase
SetColor(Tablas)
Set Cursor Off
DbSetOrder(zOrdIndi[zActivo])
DbGoTop()
zInColu:=.T.
vAgregando:=.F.
zInColu:=.T.
DbEdit(zX+1,zY+1,zW-3,zZ-1,zCampo,"Verpropia",zFormato,zDenom,"--","¦")
zInColu:=.F.
Set Cursor On
Set Confirm On
If !Empty(zRetorna) .And. zRespuesta
  If ValType(&(zRetorna))=="N"
    Keyboard(Chr(K_CTRL_U)+Alltrim(Str(&zRetorna))+CHR(13)+KeyPen())
  ElseIf ValType(&(zRetorna))=="C"
    Keyboard(Chr(K_CTRL_U)+Alltrim(&zRetorna)+CHR(13)+KeyPen())
  ElseIf ValType(&(zRetorna))=="D"
    Keyboard(Chr(K_CTRL_U)+Dtoc(&zRetorna)+CHR(13)+KeyPen())
  Endif
  zDenominacion:=&zRelacion
Endif
GetList:=zLecturaPend
Select(zBaseOrig)
If !Empty(Alias())
  DbSetOrder(zOrdenOrig)
  If RestauraPos
    Go zRActual
  Endif
EndIF
SetColor(zColor)
RestScreen(0,0,MaxRow(),MaxCol(),zPantalla)
Return('')

********** Funcion Interna De La Funcion Ver()

Function VerPropia(zMode,zPos)

Local zColu:=col(),zFila:=Row(),zAuxi:="",zKey:=LastKey(),zFor:=0,;
      zFormatoaVer:=zFormato[zPos]

Private zSeValida:=zCuando[zPos],zCamAct:=zCampo[zPos]

MostrarBusca()
SetPos(zColu,zFila)
Do Case
Case zMode==DE_IDLE
  Return(DE_CONT)
Case zMode==DE_EMPTY
  If vzAlta<>Nil .And. vzAlta
    Keyboard(Chr(K_F4))
    Return(DE_CONT)
  Endif
  error('No Hay Datos')
  Keyboard(Chr(K_ESC))
  Return(DE_ABORT)
Case zKey==K_F3 .And. vzBaja<>Nil .And. vzBaja
  If Confirm("Confirma la Baja del registro",{" Si "," No "})==1
    nRlock()
    Delete
    ndbunLock()
  Endif
  Return(DE_REFRESH)
Case zKey==K_F4 .And. vzAlta<>Nil .And. vzAlta
  nDbAppend()
  Set Key K_UP   To Nada()
  Set Key K_DOWN To Nada()
  Set Key K_PGUP To Nada()
  Set Key K_PGDN To Nada()
  vActual:=Recno()
  Set Cursor On
  vAgregando:=.T.
  Keyboard(Chr(K_CTRL_HOME)+Chr(K_ENTER))
  Return(DE_CONT)
Case vAgregando
  While .T.
    If Type(zCamAct)=="N" .Or. Type(zCamAct)=="C" .Or. Type(zCamAct)=="D"
      If Type(zCamAct)=="N" .And. Empty(&zCamAct)
        zValor1:=0
        vRecAct:=Recno()
        vOrdAct:=zActivo
        zActivo:=1
        While zActivo<=Len(zDenIndi)
          DbSetOrder(zOrdIndi[zActivo])
          If ValType(&(IndexKey()))=="N" .And. Upper(Alltrim(IndexKey()))=Upper(Alltrim(zCamAct))
            DbGoBottom()
            zValor1:=&(IndexKey())+1
          Endif
          zActivo++
        Enddo
        zActivo:=vOrdAct
        DbSetOrder(zOrdIndi[zActivo])
        DbGoTo(vRecAct)
        If zValor1<>0
          nRlock()
          Replace &zCamAct With zValor1
          ndbunLock()
        Endif
      Endif
      If zKey<>K_ENTER
       Keyboard(Chr(zKey)+KeyPen())
      Endif
      Set Key K_UP   To
      Set Key K_DOWN To
      Set Key K_PGUP To
      Set Key K_PGDN To
      nRlock()
      @ zFila,zColu Get &zCamAct Picture zFormatoaVer Valid Controlayuda()
      Read
      Set Key K_UP   To Nada()
      Set Key K_DOWN To Nada()
      Set Key K_PGUP To Nada()
      Set Key K_PGDN To Nada()
      If LastKey()=27
        If Confirm("Confirma la alta efectuada",{" Si "," No "})<>1
          DbGoTo(vActual)
          nRlock()
          Delete
          ndbunLock()
          DbGoTop()
        Endif
        Set Key K_UP   To
        Set Key K_DOWN To
        Set Key K_PGUP To
        Set Key K_PGDN To
        vAgregando:=.F.
        Set Cursor Off
        Clear TypeAhead
      Endif
      ndbunLock()
    Endif
    Keyboard(Chr(K_RIGHT))
    Return(DE_REFRESH)
  Enddo
Case zKey==K_ESC
  zRespuesta:=.F.
  Return(DE_ABORT)
Case zKey==K_ENTER
  zRespuesta:=.T.
  Return(DE_ABORT)
Case IsDigit(Chr(zKey)) .Or. IsAlpha(Chr(zKey)) .Or. Chr(zKey)$" ./<>,!@#$%^&*()_-=+}{Ñó"
  zAuxi:=zBusca+Chr(zKey)
  Busqueda(zAuxi)
  Return(DE_CONT)
Case zKey==K_BS
  zBusca:=Left(zBusca,Len(zBusca)-1)
  Busqueda(zBusca)
  Return(DE_CONT)
Case zKey==K_F2 .And. Indexord()<>0
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  zBusca:=''
  zActivo++
  If zActivo>Len(zDenIndi)
    zActivo:=1
  Endif
  DbSetOrder(zOrdIndi[zActivo])
  Return(DE_REFRESH)
EndCase
Return(DE_CONT)

**********

Function Controlayuda()

If &zSeValida
  vRecAct:=Recno()
  vOrdAct:=zActivo
  zActivo:=1
  ValoraBus:=&zCamAct
  While zActivo<=Len(zDenIndi)
    DbSetOrder(zOrdIndi[zActivo])
    If Upper(Alltrim(IndexKey()))=Upper(Alltrim(zCamAct))
      If DbSeek(ValoraBus,.F.) .And. vRecAct<>Recno()
        zActivo:=vOrdAct
        DbSetOrder(zOrdIndi[zActivo])
        DbGoTo(vRecAct)
        Error("No se permiten claves repetidas","Verifique.......!")
        Return(.F.)
      Endif
    Endif
    zActivo++
  Enddo
  zActivo:=vOrdAct
  DbSetOrder(zOrdIndi[zActivo])
  DbGoTo(vRecAct)
  Return(.T.)
Else
  Return(.F.)
Endif

**********

Function BuscarClave(Clave)

Do Case
Case ValType(Clave)=="N" .And. ValType(&(IndexKey()))=="N"
  DbSeek(Clave,.F.)
Case ValType(Clave)=="N" .And. ValType(&(IndexKey()))=="C"
  DbSeek(Str(Clave,Len(&(IndexKey()))),.F.)
OtherWise
  DbSeek(Clave,.F.)
EndCase
Return

**********
********** Funcion de ABM de Bases de Datos InSitu En Tabla.

Function AbmInSitu(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ,pSen,pOculto,pImpresion,zFKey,pNoTabla,zTitulo,zBloque)

* pNoTabla : logico, desactiva la tecla F9 para edicion estilo formulario
* pNoTabla : codebloq, activa la tecla F9 para edicion estilo form y le proporciona
*            un codebloq de salida
* pNoTabla : array, el segundo elemeto es el codebloq de salida y el primero es
*            un logico que indica si entra derecho a la tabla

Local   zColor:=SetColor(),zRenglon,;
        zDatos:=zDatos2:=zDatos3:={},zEstado:=ReadExit(),zLecturap:=GetList,zModifPrev:= zModif, rta, I,;
        _OldEstoy:=_EstoyEnTabla

Private zBaseOrig:=Alias(),zOrdenOrig:=IndexOrd(),zFila,zCant:=Len(zCampos)
Private zCampo[zCant],zDenom[zCant],zFormato[zCant],zTipo[zCant],zCuando[zCant]
Private zCampo2[zCant],zDenom2[zCant],zFormato2[zCant],zTipo2[zCant],zCuando2[zCant],zValores2[zCant],zValida2[zCant]
Private zValida[zCant],zValores[zCant],zBusqueda:=.F.,zRespuesta:=.T.,zBusca:=""
Private zNomIndi[Len(zIndices)],zDenIndi[Len(zIndices)],zActivo:=1,zCont:=1
Private zControlIndi[Len(zIndices)],zCuentaIndi[Len(zIndices)],zOrdIndi[Len(zIndices)],zControlAbm[4]
Private zXx:=zX,zYy:=zY,zWw:=zW,zZz:=zZ,zCantVer:=0
Private zSen:=pSen,zOculto:=pOculto,zInSitu:=.T.,zImprime[zCant],zImpriSen:= .f.
Private zImpresion:= pImpresion,zPrintOn:= .f.
Private zFunc:= zFKey
Private zAKey:={}
Private zAFunc:= {}
Private zNoTabla,zTabla:= .f.
Private zBloqueCod:= zBloque

ifNil(@zFunc,{})
ifNil(@zImpresion,{})
ifNil(@pNoTabla,".T.")
ifNil(@zTitulo,"")
zEntraTabla:= .f.
zSalidaTabla:= nil
zModif:= .f.
Keyboard(chr(0))
nInkey()
do case
case ValType(pNoTabla)='B'
     zSalidaTabla:= pNoTabla
     pNoTabla:=".F."
case ValType(pNoTabla)='A'
     zSalidaTabla:= pNoTabla[2]
     zEntraTabla:= .t.
     pNoTabla:=".F."
     //entro en la tabla
     If !Eof()
       KeyBoard chr(K_F9)
     Else
       KeyBoard chr(K_F4)
     Endif
case ValType(pNoTabla)="L"
 If pNoTabla
    pNoTabla:=".T."
  Else
    pNoTabla:=".F."
  Endif
EndCase
zNoTabla:=pNoTabla
If zSen=Nil
  zSen:=".T."
Else
  If ValType(pSen)="L"
    If pSen
      zSen:=".T."
    Else
      zSen:=".F."
    Endif
  Endif
Endif
If zOculto=Nil
  zOculto:=".F."
Else
  If ValType(pOculto)="L"
    If pOculto
      zOculto:=".T."
    Else
      zOculto:=".F."
    Endif
  Else
    zOculto:=pOculto
  Endif
Endif
GetList:={}
Set Key K_F1 To
zInSitu:=.T.
Ins:=.T.
_EstoyEnTabla=.f.
For zFila=1 To zCant
  zRenglon=zCampos[zFila]
  zDatos:=&zRenglon
  If zDatos[2]<>'X'
    if zDatos[2]=="B"
       zCampo2[zFila]:='if('+zDatos[1]+',"'+subStr(Upper(Alltrim(zDatos[4])),1,1)+'","'+subStr(Upper(Alltrim(zDatos[4])),2,1)+'")'
       zCampo[zCont]:= 'if('+zDatos[1]+',"'+subStr(Upper(Alltrim(zDatos[4])),1,1)+'","'+subStr(Upper(Alltrim(zDatos[4])),2,1)+'")'
       zTipo[zCont]:=zDatos[2]
       zTipo2[zFila]:=zDatos[2]
       zCuando[zCont]:=Alltrim(zDatos[3])
       zCuando2[zFila]:=Alltrim(zDatos[3])
       zValida[zCont]:= "zValorCamp$'"+Upper(Alltrim(zDatos[4]))+"'"
       zValida2[zFila]:= "zValorCamp$'"+Upper(Alltrim(zDatos[4]))+"'"
       zRenglon=zDescris[zFila]
       zDatos2:=&zRenglon
       zDenom[zCont]:=Alltrim(zDatos2[1])
       zDenom2[zFila]:=Alltrim(zDatos2[1])
       zValores[zCont]:=zDatos2[2]
       zValores2[zFila]:=zDatos2[2]
       zFormato[zCont]:=zDatos2[3]
       zFormato2[zFila]:=zDatos2[3]
       zCont++
       zCantVer++
    else
       zCampo2[zFila]:=zDatos[1]
       zCampo[zCont]:=zDatos[1]
       zTipo[zCont]:=zDatos[2]
       zTipo2[zFila]:=zDatos[2]
       zCuando[zCont]:=Alltrim(zDatos[3])
       zCuando2[zFila]:=Alltrim(zDatos[3])
       zValida[zCont]:=Alltrim(zDatos[4])
       zValida2[zFila]:=Alltrim(zDatos[4])
       zRenglon=zDescris[zFila]
       zDatos2:=&zRenglon
       zDenom[zCont]:=Alltrim(zDatos2[1])
       zDenom2[zFila]:=Alltrim(zDatos2[1])
       zValores[zCont]:=zDatos2[2]
       zValores2[zFila]:=zDatos2[2]
       zFormato[zCont]:=zDatos2[3]
       zFormato2[zFila]:=zDatos2[3]
       zCont++
       zCantVer++
    endif
  Else
    zCampo2[zFila]:=zDatos[1]
    zTipo2[zFila]:=zDatos[2]
    zCuando2[zFila]:=Alltrim(zDatos[3])
    zValida2[zFila]:=Alltrim(zDatos[4])
    zRenglon=zDescris[zFila]
    zDatos2:=&zRenglon
    zDenom2[zFila]:=Alltrim(zDatos2[1])
    zValores2[zFila]:=zDatos2[2]
    zFormato2[zFila]:=zDatos2[3]
  Endif
  if len(zDatos)<5
    zImprime[zFila]:= 0
  else
    if &(zDatos[5])
       zImprime[zFila]:= 1
    else
       zImprime[zFila]:= 0
    endif
  endif
EndFor
If !Empty(zIndices)
  For zFila=1 To Len(zIndices)
    zRenglon=zIndices[zFila]
    zDatos3:=&zRenglon
    If Len(zDatos3)=5
      zDenIndi[zFila]:=zDatos3[1]
      zNomIndi[zFila]:=zDatos3[2]
      zControlIndi[zFila]:=zDatos3[3]
      zCuentaIndi[zFila]:=zDatos3[4]
      zOrdIndi[zFila]:=Val(zDatos3[5])
    Else
      zDenIndi[zFila]:=zDatos3[1]
      zNomIndi[zFila]:=zDatos3[2]
      zControlIndi[zFila]:=zDatos3[3]
      zCuentaIndi[zFila]:=zDatos3[4]
      zOrdIndi[zFila]:=zFila
    Endif
  EndFor
  DbSetOrder(zOrdIndi[1])
Endif
If Empty(zControl)
  zControlAbm[1]:=".T."
  zControlAbm[2]:=".T."
  zControlAbm[3]:=".T."
  zControlAbm[4]:=".T."
Else
  For zFila=1 To 4
    If ValType(zControl[zFila])="L"
      If zControl[zFila]
        zControlAbm[zFila]:=".T."
      Else
        zControlAbm[zFila]:=".F."
      Endif
    Else
      zControlAbm[zFila]:=zControl[zFila]
    Endif
  Endfor
Endif
Cad:={}
If !Empty(zIndices)
  aAdd(Cad,'F1:')
  aAdd(Cad,'Busca')
Endif
If Len(zIndices)>1
  aAdd(Cad,'F2:')
  aAdd(Cad,'Orden')
Endif
If Upper(Alltrim(zControlAbm[3]))<>".F."
  aAdd(Cad,'F3:')
  aAdd(Cad,'Borra')
Endif
If Upper(Alltrim(zControlAbm[1]))<>".F."
  aAdd(Cad,'F4:')
  aAdd(Cad,'Alta')
Endif
For zFila:= 1 to zCant
  If zImprime[zFila]>0
    aAdd(Cad,'F5:')
    aAdd(Cad,'Imprime')
    zImpriSen:= .T.
    Exit
  Endif
EndFor
For zFila:= 1 to len(zFunc)
  aAdd(Cad,zFunc[zFila,1])
  aAdd(Cad,zFunc[zFila,2])
  aAdd(zAKey,zFunc[zFila,3])
  aAdd(zAFunc,zFunc[zFila,4])
endfor
if !(&zNoTabla)
   aAdd(Cad,'F9:')
   aAdd(Cad,'Tabla')
   zTabla:= .t.
endif
aAdd(Cad,'Esc:')
aAdd(Cad,'Fin')
Private zNoExit:=.T.
While zNoExit
  Private zPantalla:=SaveScreen()
  zNoExit:=.F.
  Informar(Cad)
  SetColor(Tablas)
  ReadExit(.T.)
  If !&(zOculto)
    cajas(zXx,zYy,zWw,zZz)
    @ zXx,zYy+1 Say PadC(zTitulo,zZz-zYy-1,"-") Color Cajass
    LineaHor(zWw-2,zYy,zWw-2,zZz)
  Endif
  Informar(Cad)
  DbEdit(zXx+1,zYy+1,Iif(Empty(zIndices) .And. &(zOculto),zWw,zWw-3),zZz-1,zCampo,"AbmInPropia",zFormato,zDenom,"--","¦")
  Restore Screen From zPantalla
Enddo
ReadExit(zEstado)
Select(zBaseOrig)
DbSetOrder(zOrdenOrig)
SetColor(zColor)
zInSitu:=.F.
Ins:=.T.
GetList:=zLecturap
rta:= zModif
zModif:= zModifPrev
Return rta

********** Funcion Interna De La Funcion ABM In Situ().

Function AbmInPropia(zMode,zPos,zEstado)

Local zCamAct:=zCampo[zPos],zColu:=col(),zFila:=Row(),zKey:=LastKey(),;
      zCuandoSe:=zCuando[zPos],zSelecta:=0,zAuxi:="",zFormatoaVer:=zFormato[zPos],;
      zTipoCamp:=zTipo[zPos],zSeValida:=zValida[zPos],zClave,zaClaves:= {},Ind2,valAux,ca,op,bBlock

If zMode==1 .Or. zMode==4
  go RecNo()
EndIf
If zBloqueCod!=Nil
   Eval(zBloqueCod,zMode,zPos)
EndIf
If !Empty(zDenIndi)
  zaClaves:={}
  zClave:=&(IndexKey(zActivo))
  For Ind2:=1 To Len(zDenIndi)
    aAdd(zaClaves,&(IndexKey(Ind2)))
  EndFor
Endif
If !&(zOculto)
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
Endif
If zBusqueda
  MostrarBusca()
ElseIf !Empty(zDenIndi)
  @ zWw-1,zYy+1 Say "Orden Por: "+AllTrim(zDenIndi[zActivo]) Color(TextosInv)
Endif
SetPos(zFila,zColu)
If zMode==DE_EMPTY .and. !zEntraTabla
  Keyboard(Chr(K_F4))
Endif
Do Case
Case (op:= aScan(zAKey,ZKey)) > 0 .and. zMode>0
  Set Cursor On
  bBlock:= &("{|| "+zAFunc[op]+" }")
  Eval(bBlock)
  Set Cursor Off
  Return 2
Case LastKey()=K_ALT_LEFT  .and. zMode>0
  zNoExit:=.T.
  If zYy>0
    zYy-=2
  Endif
  If zZz>zYy
    zZz-=2
  Endif
  If zZz-zYy<6
    zNoExit:=.F.
  EndIf
  KeyBoard(Chr(K_LEFT)+Chr(K_RIGHT))
  Return(DE_ABORT)
Case LastKey()=K_ALT_RIGHT .and. zMode>0
  zNoExit:=.T.
  If zYy<zZz .And. zYy<MaxCol()-1
     zYy+=2
  Endif
  If zZz<MaxCol()
    zZz+=2
  Endif
  If zZz-zYy<6
    zNoExit:=.F.
  EndIf
  KeyBoard(Chr(K_LEFT)+Chr(K_RIGHT))
  Return(DE_ABORT)
Case LastKey()=K_ALT_UP  .and. zMode>0
  zNoExit:=.T.
  If zXx>0
    zXx-=2
  Endif
  If zWw>zXx+6
    zWw-=2
  EndIf
  KeyBoard(Chr(K_LEFT)+Chr(K_RIGHT))
  Return(DE_ABORT)
Case LastKey()=K_ALT_DOWN .and. zMode>0
  zNoExit:=.T.
  If zXx<MaxRow()-2 .And. zWw-zXx>6
    zXx+=2
  Endif
  If zWw<MaxRow()-2
    zWw+=2
  EndIf
  KeyBoard(Chr(K_LEFT)+Chr(K_RIGHT))
  Return(DE_ABORT)
Case LastKey()=K_ALT_PGUP .and. zMode>0
  zNoExit:=.T.
  If zXx>0
    zXx-=2
  Endif
  If zWw<MaxRow()-2
    zWw+=2
  EndIf
  If zYy>0
    zYy-=2
  Endif
  If zZz<MaxCol()
    zZz+=2
  Endif
  KeyBoard(Chr(K_LEFT)+Chr(K_RIGHT))
  Return(DE_ABORT)
Case LastKey()=K_ALT_PGDN .and. zMode>0
  zNoExit:=.T.
  If zZz>zYy
    zZz-=2
  Endif
  If zZz-zYy<6
    zNoExit:=.F.
  EndIf
  If zYy<zZz .And. zYy<MaxCol()-1
     zYy+=2
  Endif
  If zZz-zYy<6
    zNoExit:=.F.
  EndIf
  If zWw>zXx+6
    zWw-=2
  EndIf
  If zXx<MaxRow()-2 .And. zWw-zXx>6
    zXx+=2
  Endif
  KeyBoard(Chr(K_LEFT)+Chr(K_RIGHT))
  Return(DE_ABORT)
  zNoExit:=.T.
Case (zTipoCamp=="L"  .Or. (Type(zTipoCamp)="UI" .And. &(zTipoCamp)="L")) .And. LastKey()<>K_LEFT .And. Ins
  If zPos=Len(zCampo)
     Keyboard(Chr(K_LEFT))
  Else
     Keyboard(Chr(K_RIGHT))
  EndIf
  Return(DE_CONT)
Case (zTipoCamp=="L" .Or. (Type(zTipoCamp)="UI" .And. &(zTipoCamp)="L")) .And. LastKey()==K_LEFT .And. Ins
  If zPos>1
    Keyboard(Chr(K_LEFT))
    Return(DE_CONT)
  Else
    Keyboard(Chr(K_RIGHT))
    Return(DE_CONT)
  Endif
Case zMode==DE_IDLE
  Return(DE_CONT)
Case zKey==K_ESC .And. zBusqueda
  zBusqueda:=.F.
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  @ zWw-1,zYy+1 Say "Orden Por: "+AllTrim(zDenIndi[zActivo]) Color(TextosInv)
  Return(DE_CONT)
Case zKey==K_ESC
  zRespuesta:=.F.
  Return(DE_ABORT)
Case zBusqueda
  Do Case
  Case IsDigit(Chr(zKey)) .Or. IsAlpha(Chr(zKey)) .Or. Chr(zKey)$"-=_ )(*&^%$#@!?/>.<,:;+*\|`~{[}]Ñó"
    zAuxi:=zBusca+Chr(zKey)
    Busqueda(zAuxi)
    Return(DE_CONT)
  Case zKey==K_BS
    zBusca:=Left(zBusca,Len(zBusca)-1)
    Busqueda(zBusca)
    Return(DE_CONT)
  Case zKey==K_ENTER
    zBusqueda:=.F.
    @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
    @ zWw-1,zYy+1 Say "Orden Por: "+AllTrim(zDenIndi[zActivo]) Color(TextosInv)
    Return(DE_CONT)
  EndCase
Case IsDigit(Chr(zKey)) .Or. IsAlpha(Chr(zKey)) .Or. zKey=K_ENTER  .And. (zMode<>DE_EMPTY .And. !Bof())
  If zKey<>K_ENTER
    Keyboard(Chr(zKey)+KeyPen())
  Endif
  If zTipoCamp$'MB'
    Set Cursor On
    Do Case
    Case Type(zCamAct)=="UI"
      Res:=&zCuandoSe
      Clear TypeAhead
    Case (Type(zCamAct)=="N" .Or. Type(zCamAct)=="C" .Or. Type(zCamAct)=="D") .and. ztipocamp=="M"
      if &(zSen)
         nRlock()
         valaux:= &zCamAct
         @ zFila,zColu Get &zCamAct Picture zFormatoaVer  When &zCuandoSe  Valid VerClave(zSeValida,zaClaves,zCamAct,valAux)  Color "W/N" //Color(Edicion)
         Read
         If ReadKey()=15 .And. LastKey()<>K_ENTER
           Clear TypeAhead
         Endif
         zModif:= valAux!=&zCamAct
         ndbunLock()
      Else
        Clear TypeAhead
        Return(DE_REFRESH)
      Endif
    Case (Type(zCamAct)=="L" .or. zTipoCamp=='B') .and. &(zSen)
      If zTipoCamp=='B'
         nRlock()
         zCamAct2:= allTrim(strTran(zCamAct,"if(",""))
         zCamAct2:= left(zCamAct2,len(zCamAct2)-9)
         valaux:= &zCamAct2
         zValorCamp:= &zCamAct
         @ zFila,zColu Get zValorCamp Picture "!" When &zCuandoSe  Valid VerClave(zSeValida,zaClaves,zCamAct2,valaux)  Color(Edicion)
         Read
         If ReadKey()=15 .And. LastKey()<>K_ENTER
           Clear TypeAhead
         Endif
         if zValorCamp==subStr(zSeValida,-3,1)
            replace &zCamAct2 with .t.
         else
            replace &zCamAct2 with .f.
         endif
         zModif:= valAux!=&zCamAct2
         ndbunLock()
      else
         nRlock()
         valaux:= &zCamAct
         If &zCamAct
           zValorCamp="S"
         Else
           zValorCamp="N"
         Endif
         @ zFila,zColu Get zValorCamp Picture "!" When &zCuandoSe  Valid VerClave(zSeValida,zaClaves,zCamAct,valaux)  Color(Edicion)
         Read
         If ReadKey()=15 .And. LastKey()<>K_ENTER
           Clear TypeAhead
         Endif
         If zValorCamp="S"
           Replace &zCamAct With .T.
         Else
           Replace &zCamAct With .F.
         Endif
         zModif:= valAux!=&zCamAct
         ndbunLock()
      endif
    Case Type(zCamAct)=="M" .and. ztipocamp=="M"
      PrepMemo(zCamAct,15,10,21,77,zDenom[zPos],zSen)
      zModif:= .t.
    OtherWise
      Keyboard(Chr(K_RIGHT)+KeyPen())
    Endcase
    Set Cursor Off
    Do Case
    Case LastKey()==K_UP
      Keyboard(Chr(K_UP)+KeyPen())
    Case LastKey()==K_DOWN
      Keyboard(Chr(K_DOWN)+KeyPen())
    Case LastKey()==K_ENTER .Or. IsDigit(Chr(LastKey())) .Or. IsAlpha(Chr(LastKey()))
      If zCantVer==zPos
        Keyboard(Chr(K_CTRL_HOME)+Chr(K_DOWN)+KeyPen())
      Else
        Keyboard(Chr(K_RIGHT)+KeyPen())
      Endif
    OtherWise
      Keyboard(Chr(K_RIGHT)+KeyPen())
    EndCase
    If !Empty(zDenIndi) .And. zClave==&(IndexKey(zActivo))
      Return(DE_CONT)
    Else
      Return(DE_REFRESH)
    Endif
  Else
    Keyboard(Chr(K_RIGHT)+KeyPen())
    Return(DE_CONT)
  Endif
Case zKey==K_F1 .And. !Empty(zDenIndi)
  zBusqueda:=.T.
  zBusca:=''
  MostrarBusca()
  Return(DE_CONT)
Case zKey==K_F2 .And. !Empty(zDenIndi)
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  zActivo++
  If zActivo>Len(zDenIndi)
    zActivo:=1
  Endif
  OrdSetFocus(zOrdIndi[zActivo])
  zBusca:=''
  @ zWw-1,zYy+1 Say "Orden Por: "+AllTrim(zDenIndi[zActivo]) Color(TextosInv)
  Return(DE_REFRESH)
Case zKey==K_F3 .And. &(zControlAbm[3])
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  @ zWw-1,zYy+1 Say "Seleccione: " Color(TextosInv)
  Setcolor(Menues)
  @ zWw-1,zYy+14 Prompt " BORRAR "
  @ zWw-1,zYy+23 Prompt " CANCELAR "
  Menu to zSelecta
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  If zSelecta==1
    If &(zControlAbm[4])
      zModif:= .t.
      nRlock()
      Delete
      ndbunLock()
      Skip
      Return(DE_REFRESH)
    Endif
  Endif
  Return(DE_CONT)
Case (chr(zKey)==chr(K_F4) .Or. zMode==2 .Or. zMode==DE_EMPTY) .And. &(zControlAbm[1])
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  @ zWw-1,zYy+1 Say "Seleccione: " Color(TextosInv)
  Setcolor(Menues)
  @ zWw-1,zYy+14 Prompt " AGREGAR "
  @ zWw-1,zYy+23 Prompt " CANCELAR "
  Set Key K_UP To Cancelar()
  Set Key K_PGUP To Cancelar()
  Set Key K_DOWN To Inactibidad()
  Set Key K_PGDN To Inactibidad()
  Menu to zSelecta
  Set Key K_UP To
  Set Key K_DOWN To
  Set Key K_PGUP To
  Set Key K_PGDN To
  Clear TypeAhead
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  If zSelecta==1
    zModif:= .t.
    If !Empty(zDenIndi)
      DbSetOrder(zOrdIndi[zActivo])
      zActivo:=zOrdIndi[zActivo]
    Endif
    If !Empty(zDenIndi) .And. ValType(&(IndexKey()))=="N" .And. zCuentaIndi[zActivo]
      DbGoBottom()
      zValor:=&(IndexKey())+1
      nDBappend()
      Replace &(IndexKey()) With zValor
      @ zWw-1,zYy+1 Say "Orden Por: "+AllTrim(zDenIndi[zActivo]) Color(TextosInv)
    Else
      nDBappend()
    Endif
    For zFila=1 To zCant
      zValor:=zValores2[zFila]
      If !Empty(zValor)
        zRemplazo:=zCampo2[zFila]
        Replace &zRemplazo With zValor
      Endif
    Endfor
    zR:=&(zControlAbm[2])
    Keyboard(Chr(K_CTRL_HOME)+Chr(K_ENTER))
  Endif
  If !Empty(zDenIndi)
    DbSetOrder(zOrdIndi[zActivo])
    @ zWw-1,zYy+1 Say "Orden Por: "+AllTrim(zDenIndi[zActivo]) Color(TextosInv)
  Endif
  ndbunLock()
  Return(DE_REFRESH)
Case chr(zKey)==chr(K_F5) .And. zImpriSen .and. zMode!=DE_EMPTY
  zPrintOn:= .T.
  zExcep:={}
  Set Cursor On
  ca:= select()
  rr:= recno()
  iscr:=savescreen()
  if len(zImpresion)>0
    zTitulo:= Array(len(zImpresion))
    zmaxtitu:= 0
    For i:= 1 to len(zImpresion)
      zTitulo[i]:=zImpresion[i,1,2]
      If zmaxtitu<len(zTitulo[i])
        zmaxtitu:=len(zTitulo[i])
      Endif
    Endfor
    Cajas(5,72-zmaxtitu-1,6+len(zTitulo),73)
    zopcion:= aChoice(6,72-zmaxtitu,5+len(zTitulo),72,zTitulo)
    restore screen from iscr
    if zOpcion==0
      Set Cursor Off
      select (ca)
      go rr
      zPrintOn:= .f.
      return 1
    endif
    Cajas(5,5,22,75)
    zTitulo:= AllTrim(zTitulo[zOpcion])
    @ 5,6 Say "¦"+zTitulo+"+" Color Cajass
    aimpre:= zImpresion[zOpcion]
    zTituPrin:= allTrim(aImpre[1,1])
    zModoImpre:= &(aImpre[1,4])
    zExcep:= aImpre[1,5]
    preorder:= indexord()
    dbSetOrder(aImpre[1,3])
    zGet:= .f.
    zSeek:= Nil
    zWhile:= ""
    zPosGet:= 6
    tCondi:= {}
    tVCond:= {}
    if type('aImpre[2]')=="A"
      // desde
      __Desde:= &(aImpre[2,5])
      @ zPosGet,6 Say aImpre[2,1] Get __Desde Picture aImpre[2,2] When &(aImpre[2,3]) Valid &(aImpre[2,4])
      zGet:= .t.
      zSeek:= aImpre[2,6]
      zPosGet++
      aAdd(tCondi, {AllTrim(aImpre[2,1]),aImpre[2,2],'__Desde'})
    endif
    if type('aImpre[3]')=="A"
      //hasta
      __Hasta:= &(aImpre[3,5])
      @ zPosGet,6 Say aImpre[3,1] Get __Hasta Picture aImpre[3,2] When &(aImpre[3,3]) Valid &(aImpre[3,4])
      zGet:= .t.
      zWhile:= aImpre[3,6]
      zPosGet++
      aAdd(tCondi, {AllTrim(aImpre[3,1]),aImpre[3,2],'__Hasta'})
    endif
    zForCondi:= ''
    __Condi:= array(len(aImpre)-3)
    if type('aImpre[4]')=="A"
      //condicion 1
      __Condi[1]:= &(aImpre[4,5])
      @ zPosGet,6 Say aImpre[4,1] Get __Condi[1] Picture aImpre[4,2] When &(aImpre[4,3]) Valid &(aImpre[4,4])
      zGet:= .t.
      zPosGet++
      zForCondi+= aImpre[4,6]
      aAdd(tCondi, {AllTrim(aImpre[4,1]),aImpre[4,2],'__Condi[1]'})
    endif
    if type('aImpre[5]')=="A"
      //condicion 2
      __Condi[2]:= &(aImpre[5,5])
      @ zPosGet,6 Say aImpre[5,1] Get __Condi[2] Picture aImpre[5,2] When &(aImpre[5,3]) Valid &(aImpre[5,4])
      zGet:= .t.
      zPosGet++
      zForCondi+= ' .and. '+aImpre[5,6]
      aAdd(tCondi, {AllTrim(aImpre[5,1]),aImpre[5,2],'__Condi[2]'})
    endif
    if type('aImpre[6]')=="A"
      //condicion 3
      __Condi[3]:= &(aImpre[6,5])
      @ zPosGet,6 Say aImpre[6,1] Get __Condi[3] Picture aImpre[6,2] When &(aImpre[6,3]) Valid &(aImpre[6,4])
      zGet:= .t.
      zPosGet++
      zForCondi+= ' .and. '+aImpre[6,6]
      aAdd(tCondi, {AllTrim(aImpre[6,1]),aImpre[6,2],'__Condi[3]'})
    endif
    if type('aImpre[7]')=="A"
      //condicion 4
      __Condi[4]:= &(aImpre[7,5])
      @ zPosGet,6 Say aImpre[7,1] Get __Condi[4] Picture aImpre[7,2] When &(aImpre[7,3]) Valid &(aImpre[7,4])
      zGet:= .t.
      zPosGet++
      zForCondi+= ' .and. '+aImpre[7,6]
      aAdd(tCondi, {AllTrim(aImpre[7,1]),aImpre[7,2],'__Condi[4]'})
    endif
    if type('aImpre[8]')=="A"
      //condicion 5
      __Condi[5]:= &(aImpre[8,5])
      @ zPosGet,6 Say aImpre[8,1] Get __Condi[5] Picture aImpre[8,2] When &(aImpre[8,3]) Valid &(aImpre[8,4])
      zGet:= .t.
      zPosGet++
      zForCondi+= ' .and. '+aImpre[8,6]
      aAdd(tCondi, {AllTrim(aImpre[8,1]),aImpre[8,2],'__Condi[5]'})
    endif
    if type('aImpre[9]')=="A"
      //condicion 6
      __Condi[6]:= &(aImpre[9,5])
      @ zPosGet,6 Say aImpre[9,1] Get __Condi[6] Picture aImpre[9,2] When &(aImpre[9,3]) Valid &(aImpre[9,4])
      zGet:= .t.
      zPosGet++
      zForCondi+= ' .and. '+aImpre[9,6]
      aAdd(tCondi, {AllTrim(aImpre[9,1]),aImpre[9,2],'__Condi[6]'})
    endif
    if zGet
      Read
      if lastkey()==27
        restore screen from iscr
        Set Cursor Off
        select (ca)
        dbSetOrder(PreOrder)
        go rr
        zPrintOn:= .f.
        return 1
      endif
      if zSeek!=NIL
        dbSeek(&zSeek,.t.)
      else
        go top
      endif
    endif
  else
    preorder:= indexord()
    zForCondi:=""
    zTitulo:=""
    zTituPrin:=""
    zWhile:=""
    zModoImpre:= "N" // puede ser "N" o "C"
    tCondi:= {}
    go top
 endif
 if empty(zForCondi)
    zForCondi:= '.T.'
 endif
 zTituImp1:= ''
 zTituImp2:= ''
 zTituImp3:= ''
 zTituImp4:= ''
 if zImpriSen
   For zFila:=1 to zCant
     if zImprime[zFila]>0 .and. aScan(zExcep,zFila)==0
       zTitTmp1:= ''
       zTitTmp2:= ''
       zTitTmp3:= ''
       zTitTmp4:= ''
       zTitTemp:= zDenom2[zFila]
       zContador:= 1
       while .t.
         zComa:= At(';',zTitTemp)
           if zComa>0
             store left(zTitTemp,zComa-1) to &("zTitTmp"+NTRIM(zContador))
             zTitTemp:= SubStr(zTitTemp,zComa+1)
           else
             store zTitTemp to &("zTitTmp"+NTRIM(zContador))
             exit
           endif
           zContador++
         endDo
         zMax:= Len(Transform(&(zCampo2[zFila]),zFormato2[zFila]))
         For I:= 1 to 4
           if Len(&("zTitTmp"+NTRIM(I)))>zMax
             zMax:= Len(&("zTitTmp"+NTRIM(I)))
           endif
         EndFor
         zTituImp1+= PadR(zTitTmp1,zMax+1)
         zTituImp2+= PadR(zTitTmp2,zMax+1)
         zTituImp3+= PadR(zTitTmp3,zMax+1)
         zTituImp4+= PadR(zTitTmp4,zMax+1)
         zImprime[zFila]:= zMax
       endif
     EndFor
   EndIf
   zhoja:= 1
   StartPrn()
   While !Eof() .and. if(empty(zWhile),.T.,&zWhile>=if(valtype(&zWhile)=='C',left(&(indexkey()),len(&zWhile)),&(indexkey())))
     if &zForCondi
       tituInSitu()
       if zModoImpre=="C"
         SetComp(.t.)
       else
         SetComp(.f.)
       endif
       pvez:= .t.
       ?
       For zFila:=1 to zCant
         if zImprime[zFila]>0 .and. aScan(zExcep,zFila)==0
           if pvez
             pvez:= .f.
           else
             ?? "¦"
           endif
           ?? PadR(Transform(&(zCampo2[zFila]),zFormato2[zFila]),zImprime[zFila])
         endif
       EndFor
       if zModoImpre=="C"
         SetComp(.f.)
       else
         SetComp(.f.)
      endif
    Endif
    Skip
  EndDo
  Eject
  EndPrn(,,,,,,.t.)
  select (ca)
  dbSetOrder(PreOrder)
  go rr
  restore screen from iscr
  Set Cursor Off
  zPrintOn:= .f.
  Return(DE_CONT)
Case chr(zKey)==chr(K_F9) .and. zTabla
  retver:=VerEnTabla(zaClaves,zPos,zSalidaTabla)
  Return(retver)
EndCase
Return(DE_CONT)

**********

Function TituInSitu()

local i

if zHoja==1 .or. PRow()>60
   if zHoja>1
      Eject
   endif
   if zModoImpre=="C"
      SetComp(.t.)
   else
      SetComp(.f.)
   endif
   ? PadL("Hoja Nº "+NTRIM(zHoja++),Len(zTituImp1))
   if zModoImpre=="C"
      SetComp(.f.)
   else
      SetComp(.f.)
   endif
   zAuxTit:= allTrim(zTituPrin)
   While !empty(allTrim(zAuxTit))
      if at(";",zAuxTit)>0
         ? Left(zAuxTit,at(";",zAuxTit)-1)
         zAuxTit:= SubStr(zAuxTit,at(";",zAuxTit)+1)
      else
         ? zAuxTit
         exit
      endif
   EndDo
   if !Empty(AllTrim(zTitulo))
      ?
      ? nNegrita(AllTrim(zTitulo))
      ?
   endIf
   For i:= 1 to len(tCondi)
       ? nNegrita(tCondi[i,1]),nNegrita(Transform(&(tCondi[i,3]),tCondi[i,2]))
   EndFor
   if len(tCondi)>0
      ?
   endif
   if zModoImpre=="C"
      SetComp(.t.)
   else
      SetComp(.f.)
   endif
   ? Replicate("-",Len(zTituImp1))
   if !Empty(zTituImp1)
      ? zTituImp1
   endif
   if !Empty(zTituImp2)
      ? zTituImp2
   endif
   if !Empty(zTituImp3)
      ? zTituImp3
   endif
   if !Empty(zTituImp4)
      ? zTituImp4
   endif
   ? Replicate("-",Len(zTituImp1))
   if zModoImpre=="C"
      SetComp(.f.)
   else
      SetComp(.f.)
   endif
endif
Return Nil


**********

Function MostrarBusca()

@ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
@ zWw-1,zYy+1 Say "Buscar "+AllTrim(zDenIndi[zActivo])+"= " Color(TextosInv)
@ zWw-1,zYy+Len(Alltrim(zDenIndi[zActivo]))+9 Say zBusca Color(TextosInv)
@ zWw-1,zYy+Len(Alltrim(zDenIndi[zActivo]))+9+Len(zBusca) Say "¦" Color(SubStr(TextosInv,At(TextosInv,'/')-1,1)+"*/W")
Return

**********

Function Busqueda(zAuxi)

Local zClave,zActual:=Recno()

Do Case
  Case ValType(&(IndexKey()))=="C"
    DbSeek(Upper(zAuxi),.T.)
    zClave:=&(IndexKey())
    If Upper(Left(zClave,Len(zAuxi)))==Upper(zAuxi)
      zBusca:=zAuxi
    Else
      Tone(100)
      Go zActual
    Endif
  Case ValType(&(IndexKey()))=="N"
    For zFor=1 To Len(Str((&(IndexKey()))))
      dBSeek(Val(zAuxi+Replicate("0",zFor-1)),.T.)
      zClave:=&(IndexKey())
      If Left(Alltrim(Str(zClave)),Len(zAuxi))==zAuxi
        zBusca:=zAuxi
        MostrarBusca()
        Return
      Endif
    Endfor
    Tone(100)
    Go zActual
EndCase
MostrarBusca()
Return

**********

Function Cancelar()
Keyboard(Chr(K_ESC)+Chr(K_RIGHT)+Chr(K_LEFT))
Return

**********

Function Inactibidad()
Return

**********

Function VerClave(zSeValida,zaClaves,zCamAct,valaux)

Local zActual:=Recno(),Ind,zClave1

If &zSeValida
  For Ind:= 1 to Len(zNomIndi)
     DbSetOrder(zOrdIndi[Ind])
     zClave1:=&(IndexKey(zOrdIndi[Ind]))
     If zControlIndi[zOrdIndi[Ind]] .and. zaClaves[zOrdIndi[Ind]]<>zClave1 .And. DbSeek(zClave1,.F.) .And. zActual<>Recno()
       Go zActual
       replace &zCamAct with valaux
       DbSetOrder(zOrdIndi[zActivo])
       error('La Clave Ingresada ya Existe','Verifique....!','Escape Cancela.')
       Return(.F.)
     elseiF zControlIndi[zOrdIndi[Ind]] .and. Empty(zClave1) .and. upper(AllTrim(zCamAct))$upper(IndexKey(Ind))
       Go zActual
       replace &zCamAct with valaux
       DbSetOrder(zOrdIndi[zActivo])
       error('No Se Permiten Claves Nulas','Verifique....!','Escape Cancela.')
       Return(.F.)
     Endif
  EndFor
  Go zActual
  if Len(zOrdIndi)>0
     DbSetOrder(zOrdIndi[zActivo])
  endif
  Return(.T.)
Else
  Go zActual
  replace &zCamAct with valaux
  Return(.F.)
Endif

********** Funcion de ABM de Bases de Datos InSitu En Columna.

Function Abm2InColu(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ,zBloque)

Local   zPantalla:=SaveScreen(0,0,MaxRow(),MaxCol()),zColor:=SetColor(),zRenglon,;
        zDatos:=zDatos2:=zDatos3:={},zEstado:=ReadExit()
Private zBaseOrig:=Alias(),zOrdenOrig:=IndexOrd(),zFila,zCant:=Len(zCampos)
Private zCampo[zCant],zDenom[zCant],zFormato[zCant],zTipo[zCant],zCuando[zCant]
Private zValida[zCant],zValores[zCant],zBusqueda:=.F.,zRespuesta:=.T.,zBusca:=""
Private zNomIndi[Len(zIndices)],zDenIndi[Len(zIndices)],zActivo:=1,zCont:=1
Private zControlIndi[Len(zIndices)],zCuentaIndi[Len(zIndices)],zControlAbm[4]
Private zXx:=zX,zYy:=zY,zWw:=zW,zZz:=zZ,zCampo2[zCant]
Private zBloqueCod:= zBloque

zInSitu:=.T.
For zFila=1 To zCant
  zRenglon=zCampos[zFila]
  zDatos:=&zRenglon
  If zDatos[2]<>'X'
    zCampo[zCont]:=zDatos[1]
    zTipo[zCont]:=zDatos[2]
    zCuando[zCont]:=Alltrim(zDatos[3])
    zValida[zCont]:=Alltrim(zDatos[4])
    zRenglon=zDescris[zFila]
    zDatos2:=&zRenglon
    zDenom[zCont]:=zDatos2[1]
    zValores[zCont]:=Alltrim(zDatos2[2])
    zFormato[zCont]:=zDatos2[3]
    zCont++
  Else
    zCampo2[zFila]:=zDatos[1]
  Endif
EndFor
If !Empty(zIndices)
  For zFila=1 To Len(zIndices)
    zRenglon=zIndices[zFila]
    zDatos3:=&zRenglon
    zDenIndi[zFila]:=zDatos3[1]
    zNomIndi[zFila]:=zDatos3[2]
    zControlIndi[zFila]:=zDatos3[3]
    zCuentaIndi[zFila]:=zDatos3[4]
  EndFor
  DbSetOrder(1)
Endif
If Empty(zControl)
  For zFila=1 To 4
    zControlAbm[zFila]:=.F.
  EndFor
Else
  zControlAbm:=zControl
Endif
DbGoTop()
cajas(zX,zY,zW,zZ)
LineaHor(zW-4,zY,zW-4,zZ)
LineaHor(zW-2,zY,zW-2,zZ)
LineaVer(zW-4,zY+40,zW-2,zY+40)
If !Empty(zIndices)
  Informar({'F1:','Busca','F2:','Ordenamiento','F3:','Borrar','F4:','Agregar','ENTER:','Modifica','ESC:','Fin'})
Else
  Informar({'F3:','Borrar','F4:','Agregar','ENTER:','Modifica','ESC:','Fin'})
Endif
SetColor(Tablas)
ReadExit(.T.)
DbEdita2(zX+1,zY+1,zW-3,zZ-1,zCampo,zFormato,zDenom)
ReadExit(zEstado)
Select(zBaseOrig)
DbSetOrder(zOrdenOrig)
SetColor(zColor)
RestScreen(0,0,MaxRow(),MaxCol(),zPantalla)
zInSitu:=.F.
Return(zRespuesta)

********** Funcion Interna De La Funcion ABM In Colu().

Function DbEdita2(zX,zY,zW,zZ,zCampo,zFormato,zDenom,zIndices)

Local zMode:=zTecla:=zOp:=1,zFila:=zLong:=0,zActual:=Recno(),zModifPrev:= zModif,rta
Private zCant:=Len(zDenom),zDescris[zCant],zPosTope:=0,zTope:=pos:=1,zOpcion:=1,;
        zTopeVent:=zLineas:=zFila:=0,zAjuste:=.F.,zBX:=Zx,zBY:=zY,zBW:=zW,zBZ:=zZ
zModif:= .f.
SetCursor(0)
zLineas:=zBW-zBX-1
If zCant>=zBW-zBX
  zAjuste:=.T.
Endif
If zBusqueda
  MostrarBusca()
ElseIf !Empty(zIndices)
  @ zWw-1,zYy+1 Say Space(zZz-zYy-1) Color(TextosInv)
  @ zWw-1,zYy+1 Say "Orden Por: "+AllTrim(zDenIndi[zActivo]) Color(TextosInv)
Endif
@ zWw-3,zYy+1 Say Space(zZz-zYy-1) Color(Menues)
@ zBW,zBY Say "OPCIONES:" Color(TeclasPract)
Do While .T.
  zActual:=Recno()
  @ zBW,zBY+10 Say "SIGUIENTE" Color(Menues)
  @ zBW,zBY+20 Say "ANTERIOR" Color(Menues)
  @ zBW,zBY+29 Say "MODIFICAR" Color(Menues)
  Do Case
  Case zOpcion==1
    @ zBW,zBY+10 Say "SIGUIENTE" Color(SubStr(Menues,At(',',Menues)+1,10))
  Case zOpcion==2
    @ zBW,zBY+20 Say "ANTERIOR" Color(SubStr(Menues,At(',',Menues)+1,10))
  Case zOpcion==3
    @ zBW,zBY+29 Say "MODIFICAR" Color(SubStr(Menues,At(',',Menues)+1,10))
  EndCase
  zMode:=4
  Mostrar()
  zTecla:=nInkey(0)
  If zTecla==K_ENTER .And. zOpcion==3
    zMode:=4
  Endif
  If zTecla==K_CTRL_HOME
    Pos:=1
    zTope:=1
    zMode:=4
    zOpcion:=4
  Endif
  If zTecla==K_ENTER .And. zOpcion==2
    DbSkip(-1)
    If Bof()
      error('Este es El Primer Registro','Existente.')
      Go zActual
    Endif
    Loop
  Endif
  If zTecla==K_ENTER .And. zOpcion==1
    DbSkip()
    If Eof()
      error('Este es El Ultimo Registro','Existente.')
      Go zActual
    Endif
    Loop
  Endif
  If zTecla==K_UP
    zArriba()
  Endif
  If zTecla==K_LEFT .And. zOpcion>1
    zOpcion-=1
  Endif
  If zTecla==K_RIGHT .And. zOpcion<3
    zOpcion+=1
  Endif
  If zTecla==K_DOWN
    zAbajo()
  Endif
  zQueHace:=AbmInPropia(zMode,pos)
  Do Case
  Case zQueHace==1 .Or. zQueHace==2 .Or. zQueHace==3
    If Lastkey()=K_ENTER
      zAbajo()
      Clear TypeAhead
    Endif
    Loop
  Case zQueHace==0
    Exit
  EndCase
Enddo
SetCursor(1)
rta:= zModif
zModif:= zModifPrev
Return rta

**********

Function Muestra(zCampoaVer,zFormatoaVer)

Do Case
Case Type(zCampoaVer)=='C'
  Return(&zCampoaVer)
Case Type(zCampoaVer)=='N'
  Return(Transform(&zCampoaver,zFormatoaver))
Case Type(zCampoaVer)=='D'
  Return(Dtoc(&zCampoaVer))
Case Type(zCampoaVer)=='L'
  If &zCampoaVer
    Return("S")
  Else
    Return("N")
  Endif
Case Type(zCampoaVer)=='M'
  Return('TEXTO LARGO')
Endcase

**********

Function Mostrar()

For zFila:=0 TO zLineas-1
  If zFila<zCant-1
    @ zFila+zBx,zBy Say zDenom[zTope+zFila]+": " Color(Menues)
    If zOpcion<>3
      @ Row(),Col() Say Left(Muestra(zCampo[zTope+zFila],zFormato[zTope+zFila]),zBz-zBy-Len(zDenom[zTope+zFila])) Color(TextosInv2)
    Else
      @ Row(),Col() Say Left(Muestra(zCampo[zTope+zFila],zFormato[zTope+zFila]),zBz-zBy-Len(zDenom[zTope+zFila])) Color(TextosInv)
    Endif
    @ Row(),Col() Say Space(zBz-Col()+1) Color(Tablas)
  Else
    @ zFila+zBx,zBy Say Space(zBz-zBy+1) Color(Tablas)
  Endif
EndFor
If zTope+zLineas<zCant .And. zAjuste
  @ zBw-2,zBz+1 Say Chr(25) Color(cajass)
Else
  @ zBw-2,zBz+1 Say "¦" Color(cajass)
Endif
If zTope>1 .And. zAjuste
  @ zBx,zBz+1 Say Chr(24) Color(cajass)
Else
  @ zBx,zBz+1 Say "¦" Color(cajass)
Endif
If zOpcion=3
  @ zBx+Pos-zTope,zBy+Len(zDenom[Pos])+2 Say Muestra(zCampo[Pos],zFormato[Pos]) Color(Edicion)
Endif
SetPos(zBx+Pos-zTope,zBy+Len(zDenom[Pos])+2)
Return

**********

Function zArriba()

If Pos==1
  While nInkey(0)==K_UP
  Enddo
  Return
Else
  If zOpcion<>3
    If zTope>1
      zTope-=1
      Pos:=zTope
    Endif
  Else
    Pos-=1
  Endif
Endif
If Pos<zTope
  zTope-=1
Endif
Mostrar()
Return

**********

Function zAbajo()

If Pos=zCant-1
  While nInkey(0)==K_DOWN
  Enddo
  Return
Else
  If zOpcion<>3
    If zTope+zLineas<zCant
      zTope+=1
      Pos:=zTope
    Endif
  Else
    Pos+=1
  Endif
Endif
If Pos>zTope+zLineas-1
  zTope+=1
Endif
Mostrar()
Return

**********  Funciones de Dibujo Basicas

Function cajas(zX,zY,zW,zZ,zTitulo)

Local zColor:=SetColor()
if !prn
   @ zX+1,zY+1,zW+1,zZ+1 BOX "  ¦¦¦¦¦  " Color(Sombras)
   @ zX,zY To zW,Zz Color(cajass)
   SetColor(TextosInv)
   @ zX+1,zY+1 Clear To zW-1,Zz-1
   If zTitulo<>Nil
     @ zX+1,zY+1 Say PadC(zTitulo,zZ-zY-1) Color "W+/W"
     LineaHor(zX+2,zY,zX+2,zZ)
   Endif
   SetColor(zColor)
   Return
endif
if niscolor()==1
   nDispBox(zX+1,zY+1,zW+1,zZ+1,"  ¦¦¦¦¦¦ ",1,0) //sombras
else
   nDispBox(zX+1,zY+1,zW+1,zZ+1,"  ¦¦¦¦¦¦ ",7,0) //sombras
endif
nDispBox(zX,zY,zW,Zz) // cajass
Return

**********

Function LineaHor(zX,zY,zW,zZ)

Local zColor:=SetColor()

SetColor(cajass)
@ zX,zY Clear To zW,Zz
@ zX,zY To zW,Zz
@ zX,zY Say "+"
@ zW,Zz Say "¦"
SetColor(zColor)
Return

**********

Function LineaVer(zX,zY,zW,zZ)

Local zColor:=SetColor()

SetColor(cajass)
@ zX,zY Clear To zW,Zz
@ zX,zY To zW,Zz
@ zX,zY Say "-"
@ zW,Zz Say "-"
SetColor(zColor)
Return

**********

Function Informar(zDatos,zFila)

Local zColor:=SetColor(),zEspacios:={},F:=1,zLargo:={{"",0}},i:= 1

If Pcount()<2
  zFila=MaxRow()
EndIf
While F<=Len(zDatos)
  If len(zLargo[i,1]+Alltrim(zDatos[F])+Alltrim(zDatos[F+1])+" ")<maxcol()-2
    zLargo[i,1]+=Alltrim(zDatos[F])+Alltrim(zDatos[F+1])+" "
  Else
    zLargo[i,2]:=F-1
    i++
    aAdd(zLargo,{"",0})
    zLargo[i,1]+=Alltrim(zDatos[F])+Alltrim(zDatos[F+1])+" "
  Endif
  F+=2
EndDo
if i>1
   zLargo[i,2]:=F-1-zLargo[i-1,2]
else
   zLargo[i,2]:=Len(zDatos)
endif
zFila:= zFila-len(zLargo)+1
for i:= 1 to len(zLargo)
    aAdd(zEspacios,((MaxCol()-2)-Len(zLargo[i,1]))/(zLargo[i,2]/2)/2)
    If zEspacios[i]<1
       zEspacios[i]:=1
    Endif
endfor
i:= 1
F:=1
Say(Replicate(' ',80),zFila,0,mensajes)
SetPos(zFila,0)
zLargo:= {{"",0}}
While F<=Len(zDatos)
  SetColor(Mensajes)
  if col()+len(Space(zEspacios[i])+Alltrim(zDatos[F])+Alltrim(zDatos[F+1]))>maxcol()-2
     i++
     zFila++
     Say(Replicate(' ',80),zFila,0,mensajes)
     SetPos(zFila,0)
  endif
  @ Row(),Col() Say Replicate(' ',zEspacios[i]) Color(Mensajes)
  @ Row(),Col() Say Alltrim(zDatos[F]) Color(TeclasPract)
  @ Row(),Col() Say Alltrim(zDatos[F+1]) Color(Mensajes)
  //@ Row(),Col() Say Replicate(' ',zEspacios[i]) Color(Mensajes)
  F+=2
EndDo
SetColor(zColor)
Return

**********

Function Informar2(zDatos,zFila)

Local zColor:=SetColor(),zEspacios:=0,F:=1,zLargo:=""

If Pcount()<2
  zFila=MaxRow()
EndIf
@ zFila,0 Say Replicate(" ",MaxCol()+1) Color(Mensajes)
While F<=Len(zDatos)
  zLargo+=Alltrim(zDatos[F])+Alltrim(zDatos[F+1])+" "
  F+=2
EndDo
zEspacios=(MaxCol()-Len(zLargo))/(Len(zDatos)/2)/2
If zEspacios<1
  zEspacios=1
Endif
F:=1
SetPos(zFila,0)
zLargo:=""
While F<=Len(zDatos)
  SetColor(Mensajes)
  @ Row(),Col() Say Space(zEspacios) Color(Mensajes)
  @ Row(),Col() Say Alltrim(zDatos[F]) Color(TeclasPract)
  @ Row(),Col() Say Alltrim(zDatos[F+1]) Color(Mensajes)
  @ Row(),Col() Say Space(zEspacios) Color(Mensajes)
  F+=2
EndDo
SetColor(zColor)
Return

**********

Function Error2(Tex1,Tex2,Tex3)

Error(Tex1,Tex2,Tex3)
Return

**********

Function PrepMemo(zCamAct,zX,zY,zW,zZ,zTitu,zSen)

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

cajas(zX,zY,zW,zZ)
@ zX,zY+5 Say Alltrim(zTitu)
Informar({'CRTL+W:','Grabar Información','Flechas:','Mover Cursor','ESC:','Fin'})
nRLock()
Replace &zCamAct With MemoEdit(&zCamAct,zX+1,zY+1,zW-1,zZ-1,&(zSen),"EDITMEMO")
ndbunLock()
RestScreen(0,0,MaxRow(),MaxCol(),buf)
Return

**********

Function EditMemo( nMode )
Do Case
   Case nMode = ME_INIT
        Return( ME_DEFAULT )
   Case nMode = ME_IDLE
        Return( ME_DEFAULT )
   Case nMode = ME_UNKEYX
        Do Case
           Case LastKey()= K_ESC
                If Confirm("Desea Salvar los cambios?",{"Si","No"})== 1
                   Return( K_CTRL_W )
                EndIf
        EndCase
    OtherWise
        Return( ME_DEFAULT )
EndCase

**********

Function Colores()
Local nColor:= nIsColor()
Do Case
Case nColor==1
         cajass:="W+/BG"
         Tablas:="W+/B,W+/W,,,N+/W"
         Mensajes:="W+/B"
         TeclasPract:="W+/BG"
         Textos:="W/N"
         TextosInv:="W+/B"
         TextosInv2:="W+/W"
         Fondos:="B+/N"
         Sombras:="B/N"
         Menues:="BG+/BG,W+/R"
         Edicion:="B/W,W+/R,,,W+/W"
         MenuSel:="W+/R"
         MenuTxt:="W+/B"
         MenuLet:="BG+/B"
         TextosInv3:="W+/W"
Case nColor==2
         cajass:="w/n/w/n/w/n"
         Tablas:="w/n/w/n/w/n"
         Mensajes:="n/w,n/w,"
         TeclasPract:="w/n/w/n,w/n"
         Textos:="w/n/w/n/w/n"
         TextosInv:="n/w/w/n/w/n"
         TextosInv2 :="n/W,n/w,/w/n"
         Fondos:="w/n/w/n/w/n"
         Sombras:="w/n/w/n/w/n"
         Menues:="w/n/w/n/w/n"
         Edicion:="n/w/n/w/n/w"
         MenuSel:="I"
         MenuTxt:="W/N"
         MenuLet:="W+/N"
         TextosInv3:="w/n/w/n/w/n"
EndCase
zInSitu:=.F.
Ins:=.F.
zMostrar:=.F.
zInColu:=.F.
zModificar:=.F.
Return

**********

Function ColorMono

cajass:="w/n/w/n/w/n"
Tablas:="w/n/w/n/w/n"
Mensajes:="n/w,n/w,"
TeclasPract:="w/n/w/n,w/n"
Textos:="w/n/w/n/w/n"
TextosInv:="n/w/w/n/w/n"
TextosInv2 :="n/W,n/w,/w/n"
Fondos:="w/n/w/n/w/n"
Sombras:="w/n/w/n/w/n"
Menues:="w/n/w/n/w/n"
Edicion:="n/w/n/w/n/w"
MenuSel:="I"
MenuTxt:="W/N"
MenuLet:="W+/N"

Ins:=.F.
zMostrar:=.F.
zInColu:=.F.
zModificar:=.F.
zInSitu:=.F.

Colores()

Return

**********

Function AbmInTemp3(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ,Cod1,Cod2,zCondicion,pSen,pOculto,pImpresion,zFKey,pNoTabla,zTitulo,zBloque)

Local Nombre:=Left(GetNomDbfAux("Temp",OrdBagExt()),8),Area:=Select(),Actual,Cont:=0,;
      li:=IndexLst(),or:=indexOrd()
local pa:= {'',''}      

Private Ccod1:=Cod1
pa:= GetPath()
DbSeek(Cod1,.T.)
Actual:=Recno()
If zCondicion==Nil
  condi:="!Eof() .and. Ccod1="+Cod2
Else
  condi:=zCondicion
Endif
Index On &Cod2 To (Nombre) While &condi
For cont:=1 to len(li)
  dbSetIndex(pa[2]+lower(li[cont]))
endFor
Go Top
AbmInSitu(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ,pSen,pOculto,pImpresion,zFKey,pNoTabla,zTitulo,zBloque)
Go Actual
close index
For cont:= 1 to len(li)
  dbSetIndex(pa[2]+lower(li[cont]))
EndFor
dbSetOrder(or)
fErase(nombre+OrdBagExt())
Return

**********

Function IndexLst()

local rta:= {},i:=1

While .T.
  If Empty(OrdName(i))
    Exit
  Else
    aAdd(rta,OrdName(i))
  Endif
  I++
Enddo
Return Rta

**********

Function IndexCount()

local i:=1

While .T.
  If Empty(OrdName(i))
    Exit
  Endif
  I++
Enddo
Return i-1

**********

Function AbmInTemp4(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ,Cod1,Cod2)

Local Nombre:=Left(GetNomDbfAux("Temp"),8),Area:=Select(),Actual,Cont:=0

DbSeek(Cod1,.T.)
Actual:=Recno()
While !Eof() .And. Cod1=&Cod2
  Skip
  Cont++
Enddo
Go Actual
Copy To (Nombre) Next Cont
SetOpenIndex(.f.)
nUse(Nombre,{},,.t.)
SetOpenIndex(.t.)
AbmInSitu(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ)
Select &Area
If DbSeek(Cod1,.T.)
  While !Eof() .And. Cod1=&Cod2
    nRlock()
    Delete
    ndbunLock()
    Skip
  Enddo
Endif
Select (Nombre)
nUse()
Select (Area)
nFlock()
Append From (Nombre)
ndbunLock()
FErase (Nombre)
Return

**********

Function LastOrder()

Local f:=1

While !Empty(IndexKey(f))
   F++
EndDo
Return F-1

**********

Function AbmInTemp(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ,Cod1,Cod2,noTabla)

Local Nombre:=Left(GetNomDbfAux("Temp"),8),Area:=Select(),Actual,Cont:=0,aStru,AreaAux,aField,sd,Modi
Local aIndTemp:={},i,aux,zIndices2:= {},ctrl1,ctrl2,rta
aStru:= dbstruct()
aAdd(aStru,{"__REG","N",7,0})
dbCreate(Nombre,aStru)
SetOpenIndex(.f.)
nUse(Nombre,{},.f.,.t.)
SetOpenIndex(.t.)
AreaAux:= Select()
For I:= 1 to len(zIndices)
    aux:= &(zIndices[I])
    aAdd(aIndTemp,Left(GetNomDbfAux("ITmp",OrdBagExt()),8))
    Index On &(aux[2]) To (aIndTemp[i]+OrdBagExt())
    aux[2]:=aIndTemp[i]
    aAdd(zIndices2,'{"'+aux[1]+'","'+aux[2]+'",'+if(aux[3],'.t.','.f.')+','+if(aux[4],'.t.','.f.')+'}')
EndFor
SetOpenIndex(.f.)
nUse(Nombre,aIndTemp,.f.,.f.)
SetOpenIndex(.t.)
Select (Area)
DbSeek(Cod1,.T.)
Actual:=Recno()
While !Eof() .And. Cod1=&Cod2
  aField:= GetAField2()
  aAdd(aField,RecNo())
  Select (AreaAux)
  PutAField2(aField,1)
  Select (Area)
  Work()
  Skip
Enddo
Select (AreaAux)
go Top
clear typeahead
modi:=AbmInSitu(zCampos,zDescris,zIndices2,zControl,zX,zY,zW,zZ,,,,,noTabla)
Select (AreaAux)
sd:=Set(11,.f.) // set deleted off
If lastrec()>0
  rta:= 0
  While rta==0
     rta:=Confirm("Confirma?",{"Si","No"})
  EndDo
  if rta==1
    Go Top
    While !Eof()
      aField:= GetAField2()
      Select (Area)
      if !Empty(aField[Len(aField)])
        go aField[Len(aField)]
        PutAField2(aField,0)
        if (AreaAux)->(deleted())
          nRLock()
          delete
          ndbunLock()
        endif
      Else
        If !(AreaAux)->(deleted())
          PutAField2(aField,1)
        endif
      endif
      Select (AreaAux)
      Work()
      Skip
    Enddo
  Endif
Endif
Set(_SET_DELETED,sd)
Select (AreaAux)
nUse()
Select (Area)
FErase(Nombre+'.dbf')
For I:= 1 To len(aIndTemp)
   FErase(aIndTemp[i]+OrdBagExt())
EndFor
Return modi

**********

Function ConsuInTemp(zCampos,zDescris,zIndices,zControl,zX,zY,zW,zZ,Cod1,Cod2)

Local Nombre:=Left(GetNomDbfAux("Temp"),8),Area:=Select(),Actual,Cont:=0

DbSeek(Cod1,.T.)
Actual:=Recno()
While !Eof() .And. Cod1=&Cod2
  Skip
  Cont++
Enddo
Go Actual
Copy To (Nombre) Next Cont
SetOpenIndex(.f.)
nUse(Nombre,{},,.t.)
SetOpenIndex(.t.)
AbmInSitu(zCampos,zDescris,{},{.F.,.F.,.F.,.F.},zX,zY,zW,zZ,".F.")
nUse()
Erase (Nombre)
Return

Function saymsg(amsg,time)
local l:= 0
local c:= 0
local i
local j
local scr:= savescreen()
local x,y
for i:= 1 to len(amsg)
    l+= len(amsg[i])
    for j:= 1 to len(amsg[i]) 
	if c<len(amsg[i,j])
	    c:= len(amsg[i,j])
	endif
    endfor
endfor
if c>maxcol()-2
    c:= maxcol()-2
endif
if l>maxrow()-2
    l:= maxrow()-2
endif
x:= round((maxrow()/2)-((l+2)/2),0)
y:= round((maxcol()/2)-((c+2)/2),0)
cajas(x,y,x+l+1,y+c+1)
l:= 1
for i:= 1 to len(amsg)
    for j:= 1 to len(amsg[i]) 
	xSay(PadC(amsg[i,j],c),x+l,y+1,15,1)
	l++
    endfor
endfor
if time==nil
    While nInkey(0)<>13
    EndDo
else
    nInkey(time)
endif
restore screen from scr
return 


**********

Function ErrorT(Tex1,Tex2,Tex3)

Local scr:= saveScreen(8,19,13,61),Text1:=Iif(Tex1==Nil,"",Tex1),Text2:=Iif(Tex2==Nil,"",Tex2),Text3:=Iif(Tex3==Nil,"",Tex3)
cajas(8,19,12,60)
xSay(PadC(Text1,39),09,20,15,1)
xSay(PadC(Text2,39),10,20,15,1)
xSay(PadC(Text3,39),11,20,15,1)
nInkey(3)
restScreen(8,19,13,61,scr)
Return

**********

Function ErrorZ(Tex1,Tex2,Tex3)
Local Ancho:=4
If Tex2=Nil
  Ancho-=2
ElseIf Tex3=Nil
  Ancho--
EndIf
cajas(8,19,8+Ancho,60)
xSay(PadC(Tex1,39),09,20,15,1)
If Tex2<>Nil
  xSay(PadC(Tex2,39),10,20,15,1)
  If Tex3<>Nil
    xSay(PadC(Tex3,39),11,20,15,1)
  EndIf
EndIf
Return


**********

Function KeyPen()

Local Cad:='',Ultima:=LastKey()

While !Empty(NextKey())
  Cad+=Chr(nInkey())
Enddo
Return(Cad)

**********

Function nGetColor(x)
Do Case
Case x==1
     Return cajass
Case x==2
     Return Tablas
Case x==3
     Return Mensajes
Case x==4
     Return TeclasPract
Case x==5
     Return Textos
Case x==6
     Return TextosInv
Case x==7
     Return TextosInv2
Case x==8
     Return Fondos
Case x==9
     Return Sombras
Case x==10
     Return Menues
Case x==11
     Return Edicion
Case x==12
     Return MenuSel
Case x==13
     Return MenuTxt
Case x==14
     Return MenuLet
Case x==15
     Return TextosInv3
EndCase
Return SetColor()

Function nIsColor()
local rta,nMonitor:= Upper(GetEnv("MONITOR"))
do case
case nMonitor=="COLOR"
     rta:= 1
case nMonitor=="MONO"
     rta:= 2
OtherWise
     rta:= 2
EndCase
Return Rta

static func altc(cProc,nLine,cVar)
local sdevi,scons,sprin,sfile,i,x
if type('settext()')=='UI'
   x:= &('settext()')
   set(_SET_CONSOLE,.t.)
endif
dbCommitAll()
sdevi:= Set(_SET_DEVICE,"PRINTER")
scons:= Set(_SET_CONSOLE,.f.)
sprin:= Set(_SET_PRINTER,.t.)
sfile:= Set(_SET_PRINTFILE,"Error.Doc",.t.)
qOut('Fecha:',myDate(),'Hora:',time(),"Estación:",lnetname())
qOut('Descripción.: Abortar programa')
qOut('Operación...: Alt-C')
qOut('Proceso.....:',cProc)
qOut('Linea.......:',nLine)
qOut('Variable....:',cVar )
i := 2
while ( !Empty(ProcName(i)) )
        qOut("Llamado por", Trim(ProcName(i)) + ;
                "(" + NTRIM(ProcLine(i)) + ")  ")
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
qOut('Descripción.: Abortar programa')
qOut('Operación...: Alt-C')
qOut('Proceso.....:',cProc)
qOut('Linea.......:',nLine)
qOut('Variable....:',cVar )
i := 2
while ( !Empty(ProcName(i)) )
      qOut("Llamado por", Trim(ProcName(i)) + ;
           "(" + NTRIM(ProcLine(i)) + ")  ")
      i++
end
nInkey(0)
ErrorLevel(1)
quit

Return nil


/***
*   DefError()
*/
static func DefError(e)
local i, cMessage, aOptions, nChoice,qq,sdevi,scons,sprin,sfile,x,sprow,spcol

    // by default, division by zero yields zero
    if ( e:genCode == EG_ZERODIV )
        return (0)
    end

    // for network open error, set NETERR() and subsystem default
    if ( e:genCode == EG_OPEN .and. e:osCode == 32 .and. e:canDefault )

        NetErr(.t.)
        return (.f.)                                    // NOTE

    end

    if ( e:genCode == EG_OPEN .and. e:osCode == 6313 .and. e:subcode == 7003 .and. e:subSystem=='DBFNTXAX' )
      //agregado para el control de aperturas de ads

      NetErr(.t.)
      return (.f.)

    endif


    // for lock error during APPEND BLANK, set NETERR() and subsystem default
    if ( e:genCode == EG_APPENDLOCK .and. e:canDefault )

        NetErr(.t.)
        return (.f.)                                    // NOTE

    end

    if dbfAutom .and. (e:subSystem=='BASE' .and. e:subCode==1002)
       xUse(UPPER(e:OPERATION+'.dbf'),,.t.)
       return (.t.)
    endif

    if type('settext()')=='UI'
       x:= &('settext()')
       set(_SET_CONSOLE,.t.)
    endif

    if !(e:subSystem=="TERM" .and. e:subcode==0)
       // si no es error de impresora lo registro en error doc
       sPRow:= PRow()
       sPCol:= PCol()
       sdevi:= Set(_SET_DEVICE,"PRINTER")
       scons:= Set(_SET_CONSOLE,.f.)
       sprin:= Set(_SET_PRINTER,.t.)
       sfile:= Set(_SET_PRINTFILE,"Error.Doc",.t.)
       qOut('Fecha:',myDate(),'Hora:',time(),"Estación:",lnetname())
       qOut('Error Nº....:',e:gencode)
       qOut('DOS Error Nº:',e:osCode)
       qOut('Descripción.:',e:description)
       qOut('Programa....:',e:filename)
       qOut('Operación...:',e:operation)
       qq:= {'Minimo','Leve','Grave','Catastrófico'}
       qOut('Daño posible:',qq[e:severity+1])
       qOut('SubCódigo...:',e:subcode)
       qOut('Subsistema..:',e:subSystem)
       qOut('Reintentos..:',e:tries)
       i := 2
       while ( !Empty(ProcName(i)) )
           qOut("Llamado por", Trim(ProcName(i)) + ;
                           "(" + NTRIM(ProcLine(i)) + ")  ")
           i++
       end
       qOut(Replicate('-',80))
       Set(_SET_DEVICE,sdevi)
       Set(_SET_CONSOLE,scons)
       Set(_SET_PRINTER,sprin)
       Set(_SET_PRINTFILE,sfile,.t.)
       SetPrc(sPRow,sPCol)
    endif

    // build error message
    cMessage := ErrorMessage(e)

    // build options array
    aOptions := {}

    if (e:canRetry)
       AAdd(aOptions, "Reintenta")
    end

    if (e:canDefault) .and. Upper(GetEnv("DEBUG"))=="ON"
       AAdd(aOptions, "Ignora")
    end

    AAdd(aOptions, "Finaliza")


    // put up alert box
    nChoice := 0
    while ( nChoice == 0 )

    if ( Empty(e:osCode) )
       nChoice := Alert( cMessage, aOptions )

    else
       nChoice := Alert( cMessage + ;
                         ";(DOS Error " + NTRIM(e:osCode) + ")", ;
                         aOptions )
    end


    if ( nChoice == NIL )
       exit
    end

end


if ( !Empty(nChoice) )

    // do as instructed
    if ( aOptions[nChoice] == "Finaliza" )
       dbCommitAll()
       Set(_SET_CONSOLE,.T.)
       Set(_SET_PRINTER,.F.)
       Set(_SET_PRINTFILE,'')
       if ( Empty(e:osCode) )
          qOut(cMessage)
       else
          qOut(cMessage)
          qOut("(DOS Error " + NTRIM(e:osCode) + ")")
       end
       i := 2
       while ( !Empty(ProcName(i)) )
          qOut("Llamado por", Trim(ProcName(i)) + ;
          "(" + NTRIM(ProcLine(i)) + ")  ")
          i++
       end
       nInkey(0)
       Break(e)

    elseif ( aOptions[nChoice] == "Reintenta" )
           return (.t.)

        elseif ( aOptions[nChoice] == "Ignora" )
               return (.f.)

        end

    end

    // give up
    ErrorLevel(1)
    QUIT

return (.f.)


/***
*   ErrorMessage()
*/
static func ErrorMessage(e)
local cMessage,printError

    // start error message
        cMessage := if( e:severity > ES_WARNING, "Error ", "Atención " )

    // add subsystem name if available
    if ( ValType(e:subsystem) == "C" )
                // manejo de error de impresora
                cMessage += e:subsystem()
                printerror:= e:subsystem()=="TERM"
    else
        cMessage += "???"
    end


    // add subsystem's error code if available
    if ( ValType(e:subCode) == "N" )
        cMessage += ("/" + NTRIM(e:subCode))
                if printerror
                   printerror:= e:subCode()==0
                endif
    else
        cMessage += "/???"
    end


    // add error description if available
    if ( ValType(e:description) == "C" )
        cMessage += ("  " + e:description)
    end


    // add either filename or operation
    if ( !Empty(e:filename) )
        cMessage += (": " + e:filename)

    elseif ( !Empty(e:operation) )
        cMessage += (": " + e:operation)

    end

        if printError
           cMessage:= "ERROR DE IMPRESORA"
        endif


return (cMessage)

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

Function MenDesde(msg1,msg2,msg3)

ifnil(@msg1,"")
ifnil(@msg2,"Espere un momento.")
ifnil(@msg3,"")
tPantalla:=SaveScreen()
ErrorZ(msg1,msg2,msg3)
Return

**********

Function MenHasta()

Restore Screen From tPantalla
Return

***********

Function SAY(msg, r, c, color)

local pr,pc
pr:= row()
pc:= col()
if r==nil
   r:=row()
endif
if c==nil
   c:=col()+1
endif
if color == nil
   color := textosinv
endif
setpos(r,c)
devout(msg,color)
setPos(pr,pc)
Return nil

**********

Function nInkey(x)
local rta:= 0,bAct,prnOld:= prn
local xsec
local xfec:= date()

If x==nil
   hb_idlestate()
   rta:= Inkey()
Else
   if x==0
      while nextkey()==0
         hb_idlestate()
      enddo
      rta:= inkey()
   else
      xsec:= second()+x
      while nextkey()==0 .and. second()<=xsec
          if xfec<>date()
	     exit
	  endif
          hb_idlestate()
      enddo
      rta:= inkey()
   endif
Endif
if (bAct:= SetKey(rta)) != NIL
   prn:= .f.
   SetKey(rta, nil)
   Eval(bAct, ProcName(), ProcLine(), ReadVar())
   SetKey(rta, bAct)
   prn:= prnold
   Return 0
endif
Return rta

**********

Function Abajo(Cant)

Local F,Cad2:="Chr(24)"

For F:=1 To Cant-1
  Cad2+="+Chr(24)"
EndFor
Keyboard(&Cad2+KeyPen())
Return(.T.)

**********

Function Izquierda(Cant)

Local F,Cad2:="Chr(19)"

For F:=1 To Cant-1
  Cad2+="+Chr(19)"
EndFor
Keyboard(&Cad2+KeyPen())
Return(.T.)

**********

Function Derecha(Cant)

Local F,Cad2:="Chr(4)"

For F:=1 To Cant-1
  Cad2+="+Chr(4)"
EndFor
Keyboard(&Cad2+KeyPen())
Return(.T.)

**********

Function Rangos(val,min,max,bError)

local rta:= .f.
do case
case valtype(val)=="N"
	do case
	case min==nil .and. max==nil
	   rta:= .f.
	case min==nil
	   rta:= round(val,5)<=round(max,5)
	case max==nil
	   rta:= round(val,5)>=round(min,5)
	otherwise
	   rta:= round(val,5)>=round(min,5) .and. round(val,5)<=round(max,5)
	endcase
otherwise
	do case
	case min==nil .and. max==nil
	   rta:= .f.
	case min==nil
	   rta:= val<=max
	case max==nil
	   rta:= val>=min
	otherwise
	   rta:= val>=min .and. val<=max
	endcase
endcase
if !rta .and. bError!=Nil
   Eval(bError)
endif
Return rta

**************************

Function kbd(x)

keyboard xtos(x)
return nil

*************************

Function EnTabla()

// devuelve .t. si el programa esta en un VerEnTabla
return _EstoyEnTabla

****************
* Ver en tabla *
****************

***********

Function VerEnTabla(zaClaves,zPos,SalidaTabla)

Local Long,Max:=1,Buf:=SaveScreen(),GetList:={},oGet,oc
Local cad:= {},_OldEstoy,zFila

aAdd(Cad,'Enter:')
aAdd(Cad,'Confirma')
aAdd(Cad,'PgUp:')
aAdd(Cad,'Ant.')
aAdd(Cad,'PgDn:')
aAdd(Cad,'Sig.')
For zFila:= 1 to len(zFunc)
  aAdd(Cad,zFunc[zFila,1])
  aAdd(Cad,zFunc[zFila,2])
endfor
aAdd(Cad,'Esc:')
aAdd(Cad,'Fin')

Informar(Cad)

_OldEstoy:=_EstoyEnTabla
_EstoyEnTabla=.t.
Long:=0
For F:=1 To Len(zCampo)
  If zDenom[F]!=nil .and. Len(Alltrim(zDenom[F]))>Max
    Max:=Len(Alltrim(zDenom2[F]))
    Long++
  Endif
EndFor
For F:=1 To Len(zCampo)
  if zDenom[F]!=nil
     if zTipo[f]!="B"
        zCam:= zCampo[f]
     else
        zCam:= allTrim(strTran(zCampo[f],"if(",""))
        zCam:= left(zCam,len(zCam)-9)
     endif
     do case
     case zTipo[f]=='B'
        si:= subStr(zValida[f],-3,1)
        no:= subStr(zValida[f],-2,1)
        __va:= nil
        bBloque:= &('{|newVal| __va:= if(newval==nil,__va,newval),if(newVal==nil,if(Field->'+zCam+',"'+si+'","'+no+'"),if(Field->'+zCam+':=(newVal=="'+si+'"),"'+si+'","'+no+'"))}')
        oGet:=GetNew(Row(),Col()+1,bBloque,AllTrim(zCam),"!",Edicion)
        oGet:Cargo:={Left(Alltrim(zDenom[F])+Replicate(".",80),Max)+":","M",zaClaves}
        if zCuando[f]!=nil
           oGet:preBlock  := &('{|| '+zCuando[F]+' }')
        endif
        oGet:postBlock := &('{|| if(__va==nil,.t.,__va$"'+si+no+'")}')
     case type(zCam)=='UI' .and. zTipo[f]=='L'
        oGet:=GetNew(Row(),Col()+1,fBloqueGet(zCampo,F),AllTrim(zCam),AllTrim(zFormato[F]),Edicion)
        oGet:Cargo:={Left(Alltrim(zDenom[F])+Replicate(".",80),Max)+":","V",zaClaves}
        if zCuando[f]!=nil
           oGet:preBlock  := &('{|| '+zCuando[F]+' }')
        endif
        if zValida[f]!=nil
           oGet:postBlock := &('{|| '+zValida[F]+' }')
        endif
     case type(zCam)=='UI' .and. zTipo[f]=='M'
        oGet:=GetNew(Row(),Col()+1,fBloqueGet(zCampo,F),AllTrim(zCam),AllTrim(zFormato[F]),Edicion)
        oGet:Cargo:={Left(Alltrim(zDenom[F])+Replicate(".",80),Max)+":","F",zaClaves}
        if zCuando[f]!=nil
           oGet:preBlock  := &('{|| '+zCuando[F]+' }')
        endif
        if zValida[f]!=nil
           oGet:postBlock := &('{|| '+zValida[F]+' }')
        endif
     otherwise
        oGet:=GetNew(Row(),Col()+1,aBloqueGet(zCampo,F),AllTrim(zCam),AllTrim(zFormato[F]),Edicion)
        oGet:Cargo:={Left(Alltrim(zDenom[F])+Replicate(".",80),Max)+":","M",zaClaves}
        if zCuando[f]!=nil
           oGet:preBlock  := &('{|| '+zCuando[F]+' }')
        endif
        if zValida[f]!=nil
           oGet:postBlock := &('{|| '+zValida[F]+' }')
        endif
     endCase
     aAdd(GetList,oGet)
  endif
Endfor
oc:= SetCursor(1)
ppp:= zPos
While .t.
     ReadTabla(GetList,@ppp)
     do case
     case lastkey()==K_DOWN .or. lastkey()==K_ENTER .or. lastkey()==K_PGDN
        if salidaTabla!=Nil .and. lastkey()==K_ENTER
           if Eval( salidaTabla )==.T.
              SetCursor(oc)
              Clear TypeAhead
              Restore Screen From Buf
              _EstoyEnTabla:=_OldEstoy
              Return 0
           else

              KeyBoard chr(K_ENTER)
              InKey()
           endif
        endif
        Skip
        if Eof()
           Tone(300)
           Skip -1
        endif
        if lastkey()==K_ENTER .or. lastkey()==K_DOWN
           ppp:= 1
        endif
     case lastkey()==K_UP .or. lastkey()==K_PGUP
        Skip -1
        if BOF()
           Tone(300)
        endif
        if lastkey()==K_UP
           ppp:= 1
        endif
     case lastkey()==27 .or. lastkey()==K_CTRL_END
        exit
     endcase
EndDo
SetCursor(oc)
Clear TypeAhead
Restore Screen From Buf
_EstoyEnTabla:=_OldEstoy
Return 2

**********

Static Function aBloqueGet(aMatriz,X)
Return FieldWBlock(aMatriz[x],Select())

**********
Static Function fBloqueGet(aMatriz,X)
local  bBloq:= &('{|| '+aMatriz[x]+' }')
Return ({|| Eval(bBloq)})

**********

Function ReadTabla(getList,zPos)
Local rr,cc,ll,ww,n,oGet,oldColor
Local aSavGetSysVars,posMax,posMin,cargo,xCol,nPos:= zPos

redibuja:= .f.

   if Empty(getList)
      SETPOS( MAXROW() - 1, 0 )
      RETURN (.F.)
   endif

   // Preserve state variables
   aSavGetSysVars := nClearGetSysVars()

   ww:= 70
   cc:= 5

   ll:= min(len(getList),maxRow()-10)
   rr:= round((maxrow()/2)-(ll/2),0)
   posMin:= 1
   posMax:= ll
   nRecu(rr,cc,rr+ll+1,cc+ww)
   xCol:= 0
   For n:= 1 to ll
       oGet:= getList[n]
       Cargo:=oGet:cargo
       @ rr+n,cc+1 Say Cargo[1]
       oGet:Row:= rr+n
       oGet:Col:= Col()+1
       xCol:= Col()+1
       oGet:Display()
   EndFor
   For n:= ll+1 to len(GetList)
       oGet:= getList[n]
       oGet:Col:= xCol
   EndFor

   // Preserve state variables
   aSavGetSysVars := nClearGetSysVars()

   // Set these for use in SET KEYs
   scReadProcName := PROCNAME( 1 )
   snReadProcLine := PROCLINE( 1 )

   // Set initial GET to be read
   IF !( VALTYPE( nPos ) == "N" .AND. nPos > 0 )
      nPos := Settle( Getlist, 0 )
      if nPos!=0
         zPos:= nPos
      endif
   else
      snLastExitState:= GE_DOWN
   ENDIF
   if nPos>0 .and. (nPos>posMax .or. nPos<posMin)
      //Redibujar
      if nPos>posMax
         oldColor:=setColor(textosinv)
         scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-posMax)
         setColor(oldColor)
         rrr:= rr+ll+len(getlist)-nPos
         For n:= len(GetList) to 1 step -1
             oGet:= getList[n]
             oGet:Row:= rrr
             rrr--
         EndFor
         For n:= PosMax+1 to nPos
             oGet:= getList[n]
             Cargo:= oGet:Cargo
             @ oGet:Row,cc+1 Say Cargo[1]
             oGet:Display()
         EndFor
         posMax:= nPos
         posMin:= posMax-ll+1
      else
         oldColor:=setColor(textosinv)
         scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-PosMin)
         setColor(oldColor)
         rrr:= rr-nPos+2
         For n:= 1 to len(GetList)
             oGet:= getList[n]
             oGet:Row:= rrr
             rrr++
         EndFor
         For n:= nPos to PosMin-1
             oGet:= getList[n]
             Cargo:= oGet:Cargo
             @ oGet:Row,cc+1 Say Cargo[1]
             oGet:Display()
         EndFor
         posMin:= nPos
         posMax:= posMin+ll-1
      endif
   endif

   WHILE !( nPos == 0 )

      // Get next GET from list and post it as the active GET
      PostActGet( oGet := GetList[ nPos ] )

      // Read the GET
      IF ( VALTYPE( oGet:reader ) == "B" )
         EVAL( oGet:reader, oGet )    // Use custom reader block
      ELSE
         nRLock()
         nGetReader( oGet )            // Use standard reader
         ndbunLock()
      ENDIF

      // Move to next GET based on exit condition
      nPos := Settle( GetList, nPos )
      if nPos!=0
         zPos:= nPos
      endif
      do case
      case nPos>0 .and. (nPos>posMax .or. nPos<posMin)
         //Redibujar
         if nPos>posMax
            oldColor:=setColor(textosinv)
            scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-posMax)
            setColor(oldColor)
            rrr:= rr+ll+len(getlist)-nPos
            For n:= len(GetList) to 1 step -1
                oGet:= getList[n]
                oGet:Row:= rrr
                rrr--
            EndFor
            For n:= PosMax+1 to nPos
                oGet:= getList[n]
                Cargo:= oGet:Cargo
                @ oGet:Row,cc+1 Say Cargo[1]
                oGet:Display()
            EndFor
            posMax:= nPos
            posMin:= posMax-ll+1
         else
            oldColor:=setColor(textosinv)
            scroll(rr+1,cc+1,rr+ll,cc+ww-1,nPos-PosMin)
            setColor(oldColor)
            rrr:= rr-nPos+2
            For n:= 1 to len(GetList)
                oGet:= getList[n]
                oGet:Row:= rrr
                rrr++
            EndFor
            For n:= nPos to PosMin-1
                oGet:= getList[n]
                Cargo:= oGet:Cargo
                @ oGet:Row,cc+1 Say Cargo[1]
                oGet:Display()
            EndFor
            posMin:= nPos
            posMax:= posMin+ll-1
         endif
      case redibuja

         For n:= PosMin to PosMax
             oGet:= getList[n]
             Cargo:= oGet:Cargo
             @ oGet:Row,cc+1 Say Cargo[1]
             oGet:Display()
         EndFor
         redibuja:= .f.

      endcase
   ENDDO


   // Restore state variables
   nRestoreGetSysVars( aSavGetSysVars )

   // S'87 compatibility
   SETPOS( MAXROW() - 1, 0 )

   RETURN ( slUpdated )

********************
STATIC FUNCTION Settle( GetList, nPos )

   LOCAL nExitState

   IF ( nPos == 0 )
      nExitState := GE_DOWN
   ELSE
      nExitState := GetList[ nPos ]:exitState
   ENDIF

   IF ( nExitState == GE_ESCAPE .or. nExitState == GE_WRITE )
      RETURN ( 0 )               // NOTE
   ENDIF

   IF !( nExitState == GE_WHEN )
      // Reset state info
      snLastPos := nPos
      slBumpTop := .F.
      slBumpBot := .F.
   ELSE
      // Re-use last exitState, do not disturb state info
      nExitState := snLastExitState
   ENDIF

   //
   // Move
   //
   DO CASE
   CASE ( nExitState == GE_UP )
      nPos--

   CASE ( nExitState == GE_DOWN )
      nPos++

   CASE ( nExitState == GE_TOP )
      nPos       := 1
      slBumpTop  := .T.
      nExitState := GE_DOWN

   CASE ( nExitState == GE_BOTTOM )
      nPos       := LEN( GetList )
      slBumpBot  := .T.
      nExitState := GE_UP

   CASE ( nExitState == GE_ENTER )
      nPos++

   CASE ( nExitState == GE_REDRAW )
      nExitState := GE_REDRAW
      Redibuja:= .t.

   ENDCASE

   //
   // Bounce
   //
   IF ( nPos == 0 )                       // Bumped top
      IF ( !ReadExit() .and. !slBumpBot )
         slBumpTop  := .T.
         nPos       := snLastPos
         nExitState := GE_DOWN
      ENDIF

   ELSEIF ( nPos == len( GetList ) + 1 )  // Bumped bottom
      IF ( !ReadExit() .and. !( nExitState == GE_ENTER ) .and. !slBumpTop )
          slBumpBot  := .T.
          nPos       := snLastPos
          nExitState := GE_UP
      ELSE
          nPos := 0
      ENDIF
   ENDIF

   // Record exit state
   snLastExitState := nExitState

   IF !( nPos == 0 )
      GetList[ nPos ]:exitState := nExitState
   ENDIF

   RETURN ( nPos )

******************
STATIC PROCEDURE PostActGet( oGet )

   GetActive( oGet )
   ReadVar( nGetReadVar( oGet ) )

   ShowScoreBoard()

   RETURN

******************
STATIC FUNCTION nGetReadVar( oGet )

   LOCAL cName := UPPER( oGet:name )
   LOCAL i

   // The following code includes subscripts in the name returned by
   // this FUNCTIONtion, if the get variable is an array element
   //
   // Subscripts are retrieved from the oGet:subscript instance variable
   //
   // NOTE: Incompatible with Summer 87
   //
   IF !( oGet:subscript == NIL )
      FOR i := 1 TO LEN( oGet:subscript )
     cName += "[" + LTRIM( STR( oGet:subscript[i] ) ) + "]"
      NEXT
   END

   RETURN ( cName )


*****************
STATIC FUNCTION nClearGetSysVars()

   LOCAL aSavSysVars[ GSV_COUNT ]

   // Save current sys vars
   aSavSysVars[ GSV_KILLREAD ]     := slKillRead
   aSavSysVars[ GSV_BUMPTOP ]      := slBumpTop
   aSavSysVars[ GSV_BUMPBOT ]      := slBumpBot
   aSavSysVars[ GSV_LASTEXIT ]     := snLastExitState
   aSavSysVars[ GSV_LASTPOS ]      := snLastPos
   aSavSysVars[ GSV_ACTIVEGET ]    := GetActive( NIL )
   aSavSysVars[ GSV_READVAR ]      := ReadVar( "" )
   aSavSysVars[ GSV_READPROCNAME ] := scReadProcName
   aSavSysVars[ GSV_READPROCLINE ] := snReadProcLine

   // Re-init old ones
   slKillRead      := .F.
   slBumpTop       := .F.
   slBumpBot       := .F.
   snLastExitState := 0
   snLastPos       := 0
   scReadProcName  := ""
   snReadProcLine  := 0
   slUpdated       := .F.

   RETURN ( aSavSysVars )


***************************

STATIC PROCEDURE nRestoreGetSysVars( aSavSysVars )

   slKillRead      := aSavSysVars[ GSV_KILLREAD ]
   slBumpTop       := aSavSysVars[ GSV_BUMPTOP ]
   slBumpBot       := aSavSysVars[ GSV_BUMPBOT ]
   snLastExitState := aSavSysVars[ GSV_LASTEXIT ]
   snLastPos       := aSavSysVars[ GSV_LASTPOS ]

   GetActive( aSavSysVars[ GSV_ACTIVEGET ] )

   ReadVar( aSavSysVars[ GSV_READVAR ] )

   scReadProcName  := aSavSysVars[ GSV_READPROCNAME ]
   snReadProcLine  := aSavSysVars[ GSV_READPROCLINE ]

   RETURN

*********************

STATIC PROCEDURE ShowScoreboard()

   LOCAL nRow
   LOCAL nCol

   IF ( SET( _SET_SCOREBOARD ) )
      nRow := ROW()
      nCol := COL()

      SETPOS( SCORE_ROW, SCORE_COL )
      DISPOUT( IF( SET( _SET_INSERT ), NationMsg(_GET_INSERT_ON),;
                   NationMsg(_GET_INSERT_OFF)) )
      SETPOS( nRow, nCol )
   ENDIF

   RETURN

********************
PROCEDURE nGetReader( oGet )

   // Read the GET if the WHEN condition is satisfied
   IF ( nGetPreValidate( oGet ) )

      if oGet:Cargo[2]=='M'

         // Activate the GET for reading
         oGet:setFocus()

         WHILE ( oGet:exitState == GE_NOEXIT )

            // Check for initial typeout (no editable positions)
            IF ( oGet:typeOut )
               oGet:exitState := GE_ENTER
            ENDIF

            // Apply keystrokes until exit
            WHILE ( oGet:exitState == GE_NOEXIT )
               nGetApplyKey( oGet, nInkey( 0 ) )
            ENDDO

            // Disallow exit if the VALID condition is not satisfied
            IF ( !nGetPostValidate( oGet ) )
               oGet:exitState := GE_NOEXIT
            ENDIF
         ENDDO

         // De-activate the GET
         oGet:killFocus()

      ELSE

         // Activate the GET for reading
         oGet:setFocus()

         WHILE ( oGet:exitState == GE_NOEXIT )

            // Check for initial typeout (no editable positions)
            IF ( oGet:typeOut )
               oGet:exitState := GE_ENTER
            ENDIF

            // Apply keystrokes until exit
            WHILE ( oGet:exitState == GE_NOEXIT )
               fGetApplyKey( oGet, nInkey( 0 ) )
            ENDDO

            // Disallow exit if the VALID condition is not satisfied
            IF ( !nGetPostValidate( oGet ) )
               oGet:exitState := GE_NOEXIT
            ENDIF
         ENDDO

         // De-activate the GET
         oGet:killFocus()


      ENDIF

   ENDIF

   RETURN

***************

PROCEDURE nGetApplyKey( oGet, nKey )

   LOCAL cKey
   LOCAL bKeyBlock
   LOCAL op

   // Check for SET KEY first
   IF !( ( bKeyBlock := setkey( nKey ) ) == NIL )
      nGetDoSetKey( bKeyBlock, oGet )
      RETURN                           // NOTE
   ENDIF

   DO CASE
   CASE (op:= aScan(zAKey,nKey)) > 0
      bBlock:= &("{|| "+zAFunc[op]+" }")
      Eval(bBlock)
      oGet:exitState := GE_REDRAW
      RETURN

   CASE ( nKey == K_UP )
      oGet:exitState := GE_UP

   CASE ( nKey == K_SH_TAB )
      oGet:exitState := GE_UP

   CASE ( nKey == K_DOWN )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_TAB )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_ENTER )
      if VerClaveTabla( oGet )

         oGet:exitState := GE_ENTER

      endif

   CASE ( nKey == K_ESC )
      IF ( SET( _SET_ESCAPE ) )

         oGet:undo()
         oGet:exitState := GE_ESCAPE

      ENDIF

   CASE ( nKey == K_PGUP )
      oGet:exitState := GE_WRITE

   CASE ( nKey == K_PGDN )
      oGet:exitState := GE_WRITE

   CASE ( nKey == K_CTRL_HOME )
      oGet:exitState := GE_TOP


   CASE ( nKey == K_CTRL_END )
      oGet:exitState := GE_BOTTOM

   CASE ( nKey == K_INS )
      SET( _SET_INSERT, !SET( _SET_INSERT ) )
      ShowScoreboard()

   CASE ( nKey == K_UNDO )
      oGet:undo()

   CASE ( nKey == K_HOME )
      oGet:home()

   CASE ( nKey == K_END )
      oGet:end()

   CASE ( nKey == K_RIGHT )
      oGet:right()

   CASE ( nKey == K_LEFT )
      oGet:left()

   CASE ( nKey == K_CTRL_RIGHT )
      oGet:wordRight()

   CASE ( nKey == K_CTRL_LEFT )
      oGet:wordLeft()

   CASE ( nKey == K_BS )
      oGet:backSpace()

   CASE ( nKey == K_DEL )
      oGet:delete()

   CASE ( nKey == K_CTRL_T )
      oGet:delWordRight()

   CASE ( nKey == K_CTRL_Y )
      oGet:delEnd()

   CASE ( nKey == K_CTRL_BS )
      oGet:delWordLeft()

   OTHERWISE

      IF ( nKey >= 32 .AND. nKey <= 255 )

         cKey := CHR( nKey )

         IF ( oGet:type == "N" .AND. ( cKey == "." .OR. cKey == "," ) )
            oGet:toDecPos()
         ELSE

           IF ( SET( _SET_INSERT ) )
              oGet:insert( cKey )
           ELSE
              oGet:overstrike( cKey )
           ENDIF

           IF ( oGet:typeOut )
              IF ( SET( _SET_BELL ) )
                 ?? CHR(7)
              ENDIF

              IF ( !SET( _SET_CONFIRM ) )
                 oGet:exitState := GE_ENTER
              ENDIF
           ENDIF

         ENDIF

      ENDIF

   ENDCASE

   RETURN

*****************

Function VerClaveTabla(oGet)

Local zActual:=Recno(),Ind,zClave1,zaClaves:=oGet:Cargo[3]

  oGet:assign()
  For Ind:= 1 to Len(zNomIndi)
     DbSetOrder(zOrdIndi[Ind])
     zClave1:=&(IndexKey(zOrdIndi[Ind]))
     If zControlIndi[zOrdIndi[Ind]] .and. zaClaves[zOrdIndi[Ind]]<>zClave1 .And. DbSeek(zClave1,.F.) .And. zActual<>Recno()
       Go zActual
       oGet:Undo()
       DbSetOrder(zOrdIndi[zActivo])
       error('La Clave Ingresada ya Existe','Verifique....!','Escape Cancela.')
       Return(.F.)
     elseiF zControlIndi[zOrdIndi[Ind]] .and. Empty(zClave1) .and. upper(AllTrim(oGet:name))$upper(IndexKey(Ind))
       Go zActual
       oGet:Undo()
       DbSetOrder(zOrdIndi[zActivo])
       error('No Se Permiten Claves Nulas','Verifique....!','Escape Cancela.')
       Return(.F.)
     Endif
  EndFor
  Go zActual
  if Len(zOrdIndi)>0
     DbSetOrder(zOrdIndi[zActivo])
  endif
  Return(.T.)

***************
PROCEDURE fGetApplyKey( oGet, nKey )

   LOCAL cKey
   LOCAL bKeyBlock
   LOCAL op
   MEMVAR bBlock

   // Check for SET KEY first
   IF !( ( bKeyBlock := setkey( nKey ) ) == NIL )
      nGetDoSetKey( bKeyBlock, oGet )
      RETURN                           // NOTE
   ENDIF

   DO CASE
   CASE (op:= aScan(zAKey,nKey)) > 0
      bBlock:= &("{|| "+zAFunc[op]+" }")
      Eval(bBlock)
      oGet:exitState := GE_REDRAW
      RETURN
   CASE ( nKey == K_UP )
      oGet:exitState := GE_UP

   CASE ( nKey == K_SH_TAB )
      oGet:exitState := GE_UP

   CASE ( nKey == K_DOWN )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_TAB )
      oGet:exitState := GE_DOWN

   CASE ( nKey == K_ENTER )

      EVAL( oGet:preBlock, oGet )
      oGet:exitState := GE_ENTER

   CASE ( nKey == K_ESC )
      IF ( SET( _SET_ESCAPE ) )

          oGet:undo()
          oGet:exitState := GE_ESCAPE

      ENDIF

   CASE ( nKey == K_PGUP )
      oGet:exitState := GE_WRITE

   CASE ( nKey == K_PGDN )
      oGet:exitState := GE_WRITE

   CASE ( nKey == K_CTRL_HOME )
      oGet:exitState := GE_TOP


   CASE ( nKey == K_CTRL_END )
      oGet:exitState := GE_BOTTOM


   CASE ( nKey == K_INS )
      SET( _SET_INSERT, !SET( _SET_INSERT ) )
      ShowScoreboard()

   OTHERWISE

      Tone(300)

   ENDCASE

   RETURN

*******************
FUNCTION nGetPreValidate( oGet )

   LOCAL lSavUpdated
   LOCAL lWhen := .T.

   do case
   case oGet:Cargo[2]=='M'

      IF !( oGet:preBlock == NIL )

         lSavUpdated := slUpdated

         lWhen := EVAL( oGet:preBlock, oGet )

         oGet:display()

         ShowScoreBoard()
         slUpdated := lSavUpdated

      ENDIF

      IF ( slKillRead )

         lWhen := .F.
         oGet:exitState := GE_ESCAPE       // Provokes ReadModal() exit

      ELSEIF ( !lWhen )

         oGet:exitState := GE_WHEN         // Indicates failure

      ELSE

         oGet:exitState := GE_NOEXIT       // Prepares for editing

      END

      RETURN ( lWhen )

   case oGet:Cargo[2]=='V'

      lSavUpdated := slUpdated

      lWhen := .F.

      oGet:display()

      ShowScoreBoard()

      slUpdated := lSavUpdated

      IF ( slKillRead )

         lWhen := .F.
         oGet:exitState := GE_ESCAPE       // Provokes ReadModal() exit

      ELSEIF ( !lWhen )

         oGet:exitState := GE_WHEN         // Indicates failure

      ELSE

         oGet:exitState := GE_NOEXIT       // Prepares for editing

      END

      RETURN ( lWhen )

   case oGet:Cargo[2]=='F'

      lSavUpdated := slUpdated

      oGet:display()

      ShowScoreBoard()

      slUpdated := lSavUpdated

      IF ( slKillRead )

         lWhen := .F.
         oGet:exitState := GE_ESCAPE       // Provokes ReadModal() exit

      ELSEIF ( !lWhen )

         oGet:exitState := GE_WHEN         // Indicates failure

      ELSE

         oGet:exitState := GE_NOEXIT       // Prepares for editing

      END

      RETURN ( lWhen )

   endCase


***********

FUNCTION nGetPostValidate( oGet )

   LOCAL lSavUpdated
   LOCAL lValid := .T.


   IF ( oGet:exitState == GE_ESCAPE )
      RETURN ( .T. )                   // NOTE
   ENDIF

   IF ( oGet:badDate() )
      oGet:home()
      nDateMsg()
      ShowScoreboard()
      RETURN ( .F. )                   // NOTE
   ENDIF

   // If editing occurred, assign the new value to the variable
   IF ( oGet:changed )
      oGet:assign()
      slUpdated := .T.
   ENDIF

   // Reform edit buffer, set cursor to home position, redisplay
   oGet:reset()

   // Check VALID condition if specified
   IF !( oGet:postBlock == NIL )

      lSavUpdated := slUpdated

      // S'87 compatibility
      SETPOS( oGet:row, oGet:col + LEN( oGet:buffer ) )

      lValid := EVAL( oGet:postBlock, oGet )

      // Reset S'87 compatibility cursor position
      SETPOS( oGet:row, oGet:col )

      ShowScoreBoard()
      oGet:updateBuffer()

      slUpdated := lSavUpdated

      IF ( slKillRead )

         oGet:exitState := GE_ESCAPE      // Provokes ReadModal() exit
         lValid := .T.

      ENDIF
   ENDIF

   RETURN ( lValid )


***********

PROCEDURE nGetDoSetKey( keyBlock, oGet )

   LOCAL lSavUpdated

   // If editing has occurred, assign variable
   IF ( oGet:changed )
      oGet:assign()
      slUpdated := .T.
   ENDIF

   lSavUpdated := slUpdated

   EVAL( keyBlock, scReadProcName, snReadProcLine, ReadVar() )

   ShowScoreboard()
   oGet:updateBuffer()

   slUpdated := lSavUpdated

   IF ( slKillRead )
      oGet:exitState := GE_ESCAPE      // provokes ReadModal() exit
   ENDIF

   RETURN

****************

STATIC PROCEDURE nDateMsg()

   LOCAL nRow
   LOCAL nCol

   IF ( SET( _SET_SCOREBOARD ) )

      nRow := ROW()
      nCol := COL()

      SETPOS( SCORE_ROW, SCORE_COL )
      DISPOUT( NationMsg(_GET_INVD_DATE) )
      SETPOS( nRow, nCol )

      WHILE ( NEXTKEY() == 0 )
      END

      SETPOS( SCORE_ROW, SCORE_COL )
      DISPOUT( SPACE( LEN( NationMsg(_GET_INVD_DATE) ) ) )
      SETPOS( nRow, nCol )

   ENDIF

   RETURN

*******  Por favor no borrar

FUNCTION color
   PARAMETER x,y,mensaje,color
   @ x,y SAY mensaje color (color)
RETURN(.T.)


**********

Function GetPrinter()

//devuelve el valor de la static PRINTER
return Printer

**********

Function SetEstado(nEstado)

If nEstado==Nil
  Return(Estado)
Else
  Estado:=nEstado
EndIf
Return

******** CONTINUA EN:   R U T I N A S . P R G ********
