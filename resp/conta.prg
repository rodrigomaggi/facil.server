*********************************************************
* PROGRAMA : CONTA.PRG                                  *
* OBJETIVO : ADMINISTRACION DEL SISTEMA CONTABLE        *
*********************************************************
#include "inkey.ch"
#include "print.ch"
Procedure main()
cantvent:= 4
prdev:=.t.
filetxt:=" "
setfec(K_F12)
setcal(K_F11)
tirap:={}
_curval:=0
_lstval:=0
_lstoper:=" "
_deci:=2
_strval:=""
senal=.f.
flag=.t.
empresa=""
store 0 to debe,haber,saldo
store date() to fecha1,fecha2
movi=Space(8)
PUBLIC clipper,popu1,popup2,popup3,popup4,entro,retorno,iniciar,men,l,auxi,auxintx,empresa,cod_empre,codigos
SET WRAP ON
SET MESSAGE TO 22 CENTER
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

CARRED(.F.)

nUSE("puertos",{"puertos1"},.T.,.t.)
__laser:= GetPrn("LASER")
pLaser:= __laser //+upper(alltrim(lnetname()))+".PRN"
if upper(alltrim(lnetname()))$"^:10.0^:13.0^:14.0^"
   pLaser:= "hp1600" 
endif
if upper(alltrim(lnetname()))$"^:11.0^:15.0^"
   pLaser:= "xerox3125"
endif

prndef(pLaser)

COLORMONO()
CLEAR
ventana(1,0,4,40)
ventana(1,43,4,78)
@ 22,00 TO 24,79

color(00,00,'Oprima <ESC> para Salir','W+')
color(02,46,'    SISTEMA DE CONTABILIDAD  ','W+')
@ 03,46 SAY '    - MENU PRINCIPAL -       '
@ 02,1 SAY "   FACIL S.A.                " Color "W+"
@ 06,00 CLEAR TO 20,79
@ 22,0 TO 24,79
@ 06,00 TO 08,79
SELE 1            
nuse("mae_diar",{"mdasient","mdfecha","mdcuenta","mdfecasi"},.t.)
SELE 2
nUse("mae_cuen",{"mccodigo","mcdenom","mccaja"},.t.)
SET DATE FRENCH
SET SCOREBOARD OFF
SELECT 7
nUSE("mae_emp",{"em_codig","em_denom"},.t.)
BORRAAUX()
IF GetClave('ASPO')
  SET COLOR TO
  EMPRESA()
  WHILE FLAG
    SAVE SCREEN TO PANT_BLANCA
    PRINCIPAL()
    IF MAE_EMP->(LASTREC())>1
       EMPRESA()
    ELSE
       EXIT
    ENDIF
  ENDDO
ENDIF
close data
CLEAR
RETURN

******************************
PROCEDURE EMPRESA
CLAVE3()
SELECT 7
IF LASTREC()=0
  ABMEMP()
ENDIF
IF LASTREC()>1
   AYU=AYUDA2("CODIGO       EMPRESA      ","EM_CODIGO+'³'+EM_DENOM",,"MAE_EMP",2)
ELSE
   AYU:= .T.
ENDIF
IF !AYU
  FLAG=.F.
  RETURN
ENDIF
EMPRESA=EM_DENOM
COD_EMPRE=EM_CODIGO
CODIGOS=EM_CODCAJ
@3,1 Say EM_Direcc
RETURN


******************************
PROCEDURE PRINCIPAL
while .t.
  clave1()
  if senal
    keyb chr(13)
    senal = .f.
  endif
  @ 07,06 prompt 'PLAN DE CUENTAS'
  @ 07,29 prompt 'ASIENTOS'
  @ 07,48 prompt 'LIBROS'
  @ 07,65 prompt 'VARIOS'
  menu to opcion
  do case
  case opcion = 0
     exit
  case opcion = 1
    PLANES()
  case opcion = 2
    ASIENTO()
  case opcion = 3
    LIBROS()
  case opcion = 4
    VARIOS()
 endcase
enddo
RETURN

*******************************************
PROCEDURE PLANES
  while .t.
    clave2()
    @ 8,2,15,24 box 'ÂÄÂ³ÙÄÀ³ '
    @ 9,3 prompt  ' ABM PLAN DE CUENTAS ' mess ''
    @ 10,3 prompt ' MOVIMIENTOS CUENTAS ' mess ''
    @ 11,3 prompt ' LISTADO P. CUENTAS  ' mess  ''
    @ 12,3 prompt ' COMPARACION CTAS*PER' mess  ''
    @ 13,3 prompt ' ESTADISTICAS INCREM.' mess  ''
    @ 14,3 prompt ' COMPARACION CUENTAS ' mess  ''
    menu to opcion1
    clave3()
    save screen to pantalla
    do case
       case opcion1 = 0
            rest screen from pant_blanca
            exit
       case opcion1 = 1 .AND. GetClave("CON1")
            PLAN()
       case opcion1 = 2 .AND. GetClave("CON1")
            MOVIPLAN()
       case opcion1 = 3
            LISTPLAN()
       case opcion1 = 4
            CompCta(1)
       case opcion1 = 5
            CompCta(2)
       case opcion1 = 6
            CompCta(3)
    endcase
  enddo
RETURN

*****************************************
PROCEDURE ASIENTO
  while .t.
  comando='menu2'
  clave2()
    @ 8,22,10,44 box 'ÂÄÂ³ÙÄÀ³ '
    @ 9,23 prompt  '    ABM ASIENTOS     ' mess ''
    menu to opcion1
    clave3()
    save screen to pantalla
    do case
       case opcion1 = 0
            rest screen from pant_blanca
            exit
       case opcion1 = 1
            ASIEN()
    endcase
  enddo
RETURN

*****************************************
PROCEDURE LIBROS
  while .t.
  clave2()
    @ 8,42,14,59 box 'ÂÄÂ³ÙÄÀ³ '
    @ 9,43 prompt  '  LIBRO DIARIO  ' mess ''
    @ 10,43 prompt '  LIBRO MAYOR   ' mess  ''
    @ 11,43 prompt ' SUMAS Y SALDOS ' mess  ''
    @ 12,43 prompt ' RESUMEN SALDOS ' mess ''
    @ 13,43 prompt '  BALANCE FINAL ' mess ''
    menu to opcion1
    clave3()
    save screen to pantalla
    do case
       case opcion1 = 0
            rest screen from pant_blanca
            exit
       case opcion1 = 1
            LSTLIBRO()
       case opcion1 = 2
            LIBMAY()
       case opcion1 = 3
            SUMAS()
       case opcion1 = 4
            SALDOS()
       case opcion1 = 5
            BALANCE()
    endcase
  enddo
RETURN

*************************************

PROCEDURE VARIOS
  while .t.
  clave2()
    @ 8,59,13,75 box 'ÂÄÂ³ÙÄÀ³ '
    @ 9,60 prompt  ' ABM EMPRESAS ' mess ''
    @ 10,60 prompt '   LISTADOS   ' mess ''
    @ 11,60 prompt ' RENUMERACION ' mess ''
    @ 12,60 prompt '   INDICES    ' mess ''
    menu to opcion1
    clave3()
    save screen to pantalla
    do case
       case opcion1 = 0
            rest screen from pant_blanca
            exit
       case opcion1 = 1 .and. GetClave('NODARCLAVE')
            @ 06,00 TO 08,79
            ABMEMP()
       case opcion1 = 2 .and. GetClave('NODARCLAVE')
            LISEMP()
       case opcion1 = 3 .AND. GetClave('ORDE')
            SEDER()
       case opcion1 = 4
            INDICES()
    endcase
  enddo
RETURN

***************************************

FUNCTION VERCOD
LOCAL REC:=RECNO()
DBSEEK(MC_EMPRE+MC_CODIGO,.F.)
ALGO=MC_CODIGO
SKIP
IF ALGO=MC_CODIGO
  ERROR('CODIGO DUPLICADO','VERIFIQUE')
  GO REC
  RETURN .F.
ENDIF
GO REC
RETURN .T.

***************************************
PROCEDURE MOVIPLAN
SAVE SCREEN TO MOPLAN
select 4
auxi=GETNOMDBFAUX("plan")
MO=LEFT(auxi,8)
STORE "   " TO E1,E2
@ 14,10 to 17,65 double
@ 15,12 say "DESDE : " GET E1 PICT "999" VALID VALEMP1()
@ 16,12 say "HASTA : " GET E2 PICT "999" VALID VALEMP2()
READ
IF LASTKEY()=27
  REST SCREEN FROM MOPLAN
  RETURN
ENDIF
SELECT 2
DBSEEK(E1,.F.)
IF !FOUND()
  ERROR('NO EXISTE PLAN')
  RETURN
ENDIF
DBSEEK(E2,.F.)
IF FOUND()
  ERROR('YA EXISTE PLAN DE CUENTAS')
ENDIF
@ 23,1 CLEAR TO 23,78
@ 23,1 SAY "SELECCIONE:"
@ 23,24 PROMPT " CONFIRMA "
@ 23,44 PROMPT " CANCELAR "
MENU TO OP
IF LASTKEY()=27
  OP=2
ENDIF
IF OP=1
  SELECT 2
  DBSEEK(E1,.F.)
  COPY TO (AUXI) WHILE MC_EMPRE=E1
  SELECT 4
  NUSE(AUXI,{},.F.)
  REPLACE ALL MC_EMPRE WITH E2
  DBCLOSEAREA()
  SELECT 2
  APPEND FROM (AUXI)
  ALERT('MOVIMIENTO REALIZADO')
ENDIF
REST SCREEN FROM MOPLAN
RETURN

**************************************
FUNCTION VALEMP1
IF EMPTY(e1) .AND. LASTKEY()=13
  AYUDA2("CODIGO       EMPRESA      ","EM_CODIGO+'³'+EM_DENOM",,"MAE_EMP",2)
  E1=MAE_EMP->EM_CODIGO
ENDIF
RETURN(nexist(E1,'Mae_Emp',1,15,26,'EM_Denom','Empresa Inexistente',.f.))

**************************************
FUNCTION VALEMP2
IF EMPTY(e2) .AND. LASTKEY()=13
  AYUDA2("CODIGO       EMPRESA      ","EM_CODIGO+'³'+EM_DENOM",,"MAE_EMP",2)
  E2=MAE_EMP->EM_CODIGO
ENDIF
RETURN(nexist(E2,'Mae_Emp',1,16,26,'EM_Denom','Empresa Inexistente',.f.))

****************************************
PROCEDURE listplan
NIVEL=0
ni=0
CUENTA=""
jota=0
@ 12,6,16,18 box 'ÂÄÂ³ÙÄÀ³ '
@ 13,7 prompt '   TOTAL   ' mess ''
@ 14,7 prompt '  GRUPOS   ' mess  ''
@ 15,7 prompt '  NIVELES  ' mess  ''
menu to opcion2
do case
  case opcion2 = 0
    rest screen from pantalla
    return
  case opcion2 = 2
       Select 2
       Set filter to MC_IMPU="N" .and. MC_EMPRE=COD_EMPRE
       @ 15,15 TO 17,77
       @ 16,16 SAY "GRUPO N§: " GET cuenta PICT "@!" valid validcuenta()
       read
       if lastkey()=27
         rest screen from pantalla
         return
       endif
       niveles()
       Set filter to
  case opcion2 = 3
       @ 15,34 TO 19,55 double
       @ 17,38 SAY "NIVEL N§ : " GET ni PICT "9" valid ni>0 .and. ni<7
       read
       if lastkey()=27
         rest screen from pantalla
         return
       endif
endcase
WHILE .T.
    STORE .F. TO iniciar
    STORE SPACE(1) TO tecla
    STORE 0 TO fila,hoja
    STORE date() TO fecha1,fecha2
    startprn(,1)
    encplancuen()
    SELE mae_cuen
    SET ORDER TO 1
    IF !DBSEEK(COD_EMPRE,.T.)
      ERROR('ERROR EN PLAN DE CUENTAS','VERIFIQUE')
      RETURN
    ENDIF
    WHILE !EOF() .AND. MC_EMPRE=COD_EMPRE
      IF CONDICION()
        prnplancuen()
        IF PROW() > 60
            eject
            encplancuen()
        ENDIF
        IF EOF()
            EXIT
        ENDIF
      ENDIF
      SKIP
    ENDDO
    EJECT
    endprn()
    EXIT
ENDDO
REST SCREEN FROM pantalla
RETURN

******************************
PROCEDURE CONDICION
do case
  case OPCION2=1
    RETURN .T.
  case OPCION2=2
    IF MC_CODIGO<CUENTA .or. SUBSTR(mc_codigo,1,jota)>SUBSTR(cuenta,1,jota)
      RETURN .F.
    ELSE
      RETURN .T.
    ENDIF
  case OPCION2=3
    IF SUBSTR(mc_codigo,((ni+1)*3)-2,2)<>"00"
      RETURN .F.
    ELSE
      RETURN .T.
    ENDIF
endcase
RETURN .F.


******************************
PROCEDURE NIVELES
sen=.t.
jota=16
i=1
while sen
  IF SUBSTR(cuenta,jota,2)<>"00"
    nivel=7-i
    sen=.f.
    jota=jota+4
  else
    i=i+1
  endif
  jota=jota-3
  if jota<2
    sen=.f.
    jota=2
  endif
enddo
RETURN

******************************
PROCEDURE encplancuen
hoja=hoja+1
?
? nExpande(Space(5)+"PLAN DE CUENTAS CONTABLES")
? nNegrita(space(16)+EMPRESA)
? "FECHA :"+dtoc(DATE())+"                           HOJA Nro.:"+" "+STR(hoja,3)
? REPLICATE('Ä',80)
? " CODIGO          CUENTA                                  IMPUTABLE "
? REPLICATE('Ä',80)
?
RETURN

******************************
PROCEDURE prnplancuen
if mae_cuen->mc_impu="S"
  imput='SI'
else
  imput='NO'
endif
pp=20
for i=16 to 1 step -3
  IF SUBSTR(mae_cuen->mc_codigo,i,2)<>"00"
    pp=pp+2
  endif
next i
? padr(mae_cuen->mc_codigo+"  "+replicate(">",(pp-20)/2)+Space(pp-20)+mae_cuen->mc_denom,60),imput
RETURN

******************************************
PROCEDURE ABMEMP

Local Campos:={'{"EM_CODIGO           ","M",".T.         ",".T.         "}',;
               '{"EM_DENOM            ","M",".T.         ",".T.         "}',;
               '{"EM_ASIENTO          ","M",".T.         ",".T.         "}',;
               '{"EM_CODCAJ           ","M",".T.         ",".T.         "}'}


Local Descris:={'{"CODI                     ",""         ,"@!"       }',;
                '{"EMPRESA                  ",""         ,"@!"       }',;
                '{"ASIENTO                  ",""         ,"9999999"  }',;
                '{"COD CAJA?                ",""         ,"@!"       }'}

Local Indices:={'{"Codigo De Empresa       ","EM_CODIGO",.T.,.T.}',;
                '{"Denominaci¢n            ","EM_DENOM",.T.,.T.}'}
*Local Indices:={'{"Codigo De Empresa       ","EM_CODIGO"}',;
*                '{"Denominaci¢n            ","EM_DENOM"}'}

Select 7
rec=recno()
AbmInSitu(Campos,Descris,Indices,{},9,0,22,MaxCol()-1)
*AbmInSitu(Campos,Descris,Indices,9,0,22,MaxCol()-1)
go rec
EMPRESA=EM_DENOM
COD_EMPRE=EM_CODIGO
CODIGOS=EM_CODCAJ
return

************************************
PROCEDURE lisemp

SELE 7
rec=recno()
GO TOP
hoja=1
STARTPRN(,1)
WHILE .T.
    @ 02,00 SAY "Listado de Empresas al:"
    @ 02,23 SAY DTOC(DATE())
    @ 02,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
    @ 04,00 SAY REPLICATE("-",80)
    @ 05,24 SAY "CODIGO       EMPRESA"
    @ 06,00 SAY REPLICATE("-",80)
    fila=8
    soda=0
    WHILE soda=0
        @ fila,25 SAY em_codigo
        @ fila,33 SAY em_denom
        fila=fila+1
        @ fila,00 SAY " "
        IF fila>65
            soda=1
            hoja=hoja+1
        ENDIF
        SKIP
        IF EOF()
            ENDPRN()
            GO REC
            RETURN
        ENDIF
    ENDDO
ENDDO
RETURN

****************************************
PROCEDURE SEDER
SAVE SCREEN TO PANTSED
@ 23,1 CLEAR TO 23,78
@ 23,1 SAY "SELECCIONE:"
@ 23,20 PROMPT " REORDENA NUMERACION "
@ 23,50 PROMPT " CANCELAR "
MENU TO OP
IF LASTKEY()=27
  OP=2
ENDIF
IF OP=1
  @ 13,18 TO 15,48 DOUBLE
  INDI=1
  @ 14,20 SAY "1§ ASIENTO N§" GET INDI PICT "9999999" VALID INDI>=0
  READ
  IF LASTKEY()<>27
    SELECT MAE_DIAR
    SET ORDER TO 2
    GO TOP
    NFLOCK()
    WHILE !EOF()
      IF MD_EMPRE==COD_EMPRE
         ASIANT=MD_ASIENTO
         REPLACE MD_ASIENTO WITH INDI
         SKIP
         IF ASIANT<>MD_ASIENTO
           INDI++
         ENDIF
      ELSE
         SKIP
      ENDIF
    ENDDO
    UNLOCK
    SET ORDER TO 1
    @ 13,18 CLEAR TO 15,48
    SELECT 7
    NFLOCK()
    REPLACE MAE_EMP->EM_ASIENTO WITH INDI-1
    UNLOCK
    ALERT("RENUMERACION TERMINADA")
  ENDIF
ENDIF
RESTORE SCREEN FROM PANTSED
RETURN

**************************************
PROCEDURE INDICES
select 7
rec=recno()
CLOSE ALL
nUSE("mae_diar",{},.f.)
pack
INDEX ON md_empre+str(md_asiento,7) TO mdasient
INDEX ON md_empre+DTOS(md_fecha) TO mdfecha
INDEX ON md_empre+md_cuenta+DTOS(md_fecha)+STR(md_asiento) TO mdcuenta
INDEX ON md_empre+DTOS(md_fecha)+STR(md_asiento) TO mdfecasi

nUse("mae_cuen",{},.f.)
pack
INDEX ON mc_empre+mc_codigo TO mccodigo
INDEX ON mc_denom TO mcdenom
INDEX ON mc_empre+mc_caja TO mccaja

nuse("mae_emp",{},.f.)
pack
INDEX ON em_codigo TO em_codigo
INDEX ON em_denom to em_denom

SELE 1            
nuse("mae_diar",{"mdasient","mdfecha","mdcuenta","mdfecasi"},.t.)
SELE 2
nUse("mae_cuen",{"mccodigo","mcdenom","mccaja"},.t.)
SELECT 7
nUSE("mae_emp",{"em_codig","em_denom"},.t.)
ALERT("INDEXACION TERMINADA")
go rec
RETURN

**************************************
*procedure cambia_menos
*rest screen from pant_blanca
*keyb chr(27)
*opcion = opcion - 1
*if opcion < 1
*opcion = 4
*endif
*senal = .t.
*return
*
******************************************
*procedure cambia_mas
*rest screen from pant_blanca
*keyb chr(27)
*opcion = opcion + 1
*if opcion > 4
*opcion = 1
*endif
*senal = .t.
*return
*
*****************************************
*procedure nada
*return
*
*
*****************************************
*procedure enter
*keyb chr(13)
*return
*
*****************************************
*procedure clave1
* set key 4 to
* set key 19 to
* set key 5 to nada
* set key 24 to enter
*return
*
*****************************************
*procedure clave2
*   set key 5 to
*   set key 24 to
*   set key 19 to cambia_menos
*   set key 4 to cambia_mas
*return
*
*****************************************
*procedure clave3
*   set key 19 to
*   set key 4 to
*   set key 5 to
*   set key 24 to
*return
*
*****************************************
*procedure clave4
*   set key 19 to nada
*   set key 4 to  nada
*   set key 5 to
*   set key 24 to
*return
*
*********************************************

**********

Procedure CompCta(Cod)

Local Pant:=SaveScreen()

SELECT 2
SET FILTER TO MC_IMPU="S" .AND. MC_EMPRE=COD_EMPRE
astru:={}
aAdd(aStru,{ 'AC_CUENTA  ','C',17,0})
aAdd(aStru,{ 'Canti1     ','N',13,2})
aAdd(aStru,{ 'Canti2     ','N',13,2})
aAdd(aStru,{ 'Canti3     ','N',13,2})
aAdd(aStru,{ 'Canti4     ','N',13,2})
aAdd(aStru,{ 'Canti5     ','N',13,2})
auxi=GETNOMDBFAUX("auxi")
MOVI=LEFT(auxi,8)
DBCREATE(auxi,aStru)
Select 5
nUse(auxi,{},.f.,.t.)
auxarea:= select()
DECLARE ZCAMPOS[4]
ZCAMPOS[1]="AC_CUENTA"
ZCAMPOS[2]="GetDenom()"
DECLARE ZDESCRI[4]
ZDESCRI[1]="CODIGO"
ZDESCRI[2]="CUENTA"
DECLARE ZTIPO[4]
ZTIPO[1]="99.99.99.99.99.99"
ZTIPO[2]=space(30)
For I=1 to 30
  Append Blank
EndFor
DbGoTop()
nRecu(9,0,20,52)
DBEDIT(10,1,19,51,ZCAMPOS,"FUNCompCta",ZTIPO,ZDESCRI,"ÂÄ","³")
Dele All for Empty(AC_Cuenta)
Pack
If Eof()
  nUse()
  fErase (Auxi)
  Restore Screen From Pant
  Return
EndIf
nRecu(9,55,20,79)
@10,59 Say 'Per¡odos...' Color 'I'
STORE CTOD(" ") TO feco1d,feco1h,feco2d,feco2h,feco3d,feco3h,feco4d,feco4h,feco5d,feco5h
@ 11,56 SAY "1§:" GET feco1d Valid !Empty(feco1d)
@ 11,69 Say '-' GET feco1h Valid LastKey()=K_UP .or. (!Empty(feco1h) .and. feco1d<=feco1h)
@ 12,56 TO 12,78
@ 13,56 SAY "2§:" GET feco2d Valid LastKey()=K_UP .or. (!Empty(feco2d))
@ 13,69 Say '-' GET feco2h Valid LastKey()=K_UP .or. (!Empty(feco2h) .and. feco2d<=feco2h)
@ 14,56 TO 14,78
@ 15,56 SAY "3§:" GET feco3d Valid LastKey()=K_UP .or. (!Empty(feco3d))
@ 15,69 Say '-' GET feco3h Valid LastKey()=K_UP .or. (!Empty(feco3h) .and. feco3d<=feco3h)
@ 16,56 TO 16,78
@ 17,56 SAY "4§:" GET feco4d Valid LastKey()=K_UP .or. (!Empty(feco4d))
@ 17,69 Say '-' GET feco4h Valid LastKey()=K_UP .or. (!Empty(feco4h) .and. feco4d<=feco4h)
@ 18,56 TO 18,78
@ 19,56 SAY "5§:" GET feco5d Valid LastKey()=K_UP .or. (!Empty(feco5d))
@ 19,69 Say '-' GET feco5h Valid LastKey()=K_UP .or. (!Empty(feco5h) .and. feco5d<=feco5h)
READ
IF LASTKEY()=27
  If !Empty(Feco1d) .and. !Empty(Feco1h)
    If Alert('Cancelar operaci¢n!!!',{'No','Si'})=2
      nUse()
      fErase (Auxi)
      Restore Screen From Pant
      RETURN
    EndIf
  Else
      nUse()
      fErase (Auxi)
      Restore Screen From Pant
      Return
  EndIf
ENDIF
mae_diar->(DbSetOrder(3))
Select(AuxArea)
While !Eof()
  Select mae_diar
  If DbSeek(Cod_Empre+(AuxArea)->Ac_Cuenta,.f.)
    While MD_Cuenta=(AuxArea)->Ac_Cuenta
      For I=1 To 5
        FechaD:=('Feco'+AllTrim(Str(I))+'D')
        FechaH:=('Feco'+AllTrim(Str(I))+'H')
        If MD_Fecha>=&FechaD .and. MD_Fecha<=&FechaH
          Campo:='Canti'+AllTrim(Str(i))
          Replace (AuxArea)->&Campo With (AuxArea)->&Campo+MD_Debe-MD_Haber
        EndIf
      EndFor
      Skip
    EndDo
  EndIf
  Select (AuxArea)
  Skip
EndDo
Totales:={0,0,0,0,0}
DbGoTop()
StartPrn(,1)
Hoja:=1
While !Eof()
  Titu_CompCta(Cod)
  SetComp(.T.)
  ?GetDenom()+' '
  For i:=1 To 5
    FechaD:=('Feco'+AllTrim(Str(I))+'D')
    FechaH:=('Feco'+AllTrim(Str(I))+'H')
    if !Empty(&FechaD)
      Campo:='Canti'+AllTrim(Str(i))
      ??Str(&Campo,13,2)+' '+If(I<>1 .or. Cod=3,Str(VerPorc(I,Cod,1),8,2)+'%  ',Space(11))
      Totales[I]+=&Campo
    EndIf
  EndFor
  SetComp(.F.)
  Skip
EndDo
SetComp(.t.)
?Space(33)+Replicate('-',121)
?'           Totales ->'
SetComp(.t.)
??Space(10)
For I:=1 To 5
  FechaD:=('Feco'+AllTrim(Str(I))+'D')
  FechaH:=('Feco'+AllTrim(Str(I))+'H')
  if !Empty(&FechaD)
    ??Str(Totales[I],13,2)+' '+If(I<>1 .AND. Cod<>3,Str(VerPorc(I,Cod,2),8,2)+'%  ',Space(11))
  EndIf
EndFor
?Space(33)+Replicate('-',121)
SetComp(.f.)
Eject
EndPrn(,,,,,,.t.)
nUse()
fErase (Auxi)
Restore Screen From Pant
Return

*********

FUNCTION FUNCompCta(MODE,POS)
PRIVATE CAMACT,SALVA,DIF,PO,A,nRecno
CAMACT=ZCAMPOS[POS]
nRecNo:= RecNo()
DO CASE
CASE MODE < 4
   RETURN 1
CASE LASTKEY()=27
   RETURN(0)
CASE LASTKEY()=7        &&  BORRAR
   REPLACE ac_cuenta WITH space(17)
   KEYBOARD(CHR(19))
   RETURN(2)
CASE POS==1
   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   XX=ROW()
   YY=COL()
   WHILE .T.
     Sp:= '³'
     SET CURSOR ON
     SET COLOR TO W/N
     SET INTENSITY OFF
     @ XX,YY GET &CAMACT pict ztipo[pos]
     READ
     SET INTENSITY ON
     SET CURSOR OFF
     VARCOD=(movi)->ac_cuenta
     if !Empty(VarCod)
        rrr:= RecNo()
        Go Top
        Locate For ac_Cuenta==VarCod .and. RecNo()!=rrr
        if Found()
           Error("Cuenta ya ingresada","Verifique!!!")
           Go rrr
           REPLACE ac_cuenta WITH space(17)
           Loop
        endif
        Go rrr
     EndIF
     SELECT mae_cuen
     IF DBSEEK(COD_EMPRE+VARCOD,.F.) .AND. mae_cuen->MC_IMPU="S"
       SELECT (movi)
       REPLACE ac_cuenta WITH mae_cuen->mc_codigo
       KeyBoard Chr(24)+Chr(19)
       RETURN(2)
     ELSE
       SP:= "³"
       T:= "C¢digo            Cuenta              "
       V:= "MC_CODIGO+SP+MC_DENOM"
       if Ayuda2(T,V,,'mae_cuen',2)
          SELECT (movi)
          REPLACE ac_cuenta WITH mae_cuen->mc_codigo
          KeyBoard chr(13)+Chr(24)+Chr(19)
          Loop
       else
          SELECT (movi)
          Loop
       endif
     ENDIF
     EXIT
   ENDDO
CASE POS==2
   IF EMPTY(&(ZCAMPOS[1]))
      KEYBOARD CHR(K_CTRL_HOME)
   ELSE
      KEYBOARD CHR(K_RIGHT)
   ENDIF
   RETURN 1
ENDCASE
RETURN 2

**********

Function VerPorc(I,Cod,Sena)
Local Rta,rr
If Sena=1
  Campo:='Canti'+AllTrim(Str(i))
  If Cod=1
    If I=1
      Return 0
    EndIf
    Cantidad:=Canti1
  ElseIf Cod=2
    If I=1
      Return 0
    EndIf
    Cantidad:='Canti'+AllTrim(Str(i-1))
    Cantidad:=&Cantidad
  ElseIf Cod=3
    If (AuxArea)->(Recno())=1
      Return 0
    Else
      RR:=Recno()
      DbGoto(1)
      Cantidad:='Canti'+AllTrim(Str(i))
      Cantidad:=&Cantidad
      DbGoto(RR)
    EndIf
  EndIf
ElseIf Sena=2
  Campo:='Totales[i]'
  If Cod=1
    If I=1
      Return 0
    EndIf
    Cantidad:='Totales[1]'
    Cantidad:=&Cantidad
  ElseIf Cod=2
    If I=1
      Return 0
    EndIf
    Cantidad:='Totales[I-1]'
    Cantidad:=&Cantidad
  ElseIf Cod=3
    Return 0
  EndIf
EndIf
If &Campo=0 .and. cantidad=0
  Rta:=0
ElseIF &Campo<>0 .AND. cantidad=0
  Rta:=99.99
ElseIF &Campo=0 .AND. cantidad<>0
  Rta:=-99.99
Else
  Rta:=(((&Campo/Cantidad)-1)*100)
EndIf
Return Rta

**********

Function GetDenom()
Return(mae_cuen->(CmpReturn(Cod_Empre+(AuxArea)->AC_Cuenta,{ || MC_Denom},1,.f.)))

*********

Procedure Titu_CompCta(Cod)

If Prow()>60 .or. Hoja=1
  If Cod=1
    ?nExpande('Comparaci¢n de incrementos * Per¡odo')
  ElseIf Cod=2
    ?nExpande('Incrementos entre Per¡odos')
  ElseIf Cod=3
    ?nExpande('Porcentajes de incrementos * Cuenta')
  EndIf
  ?nNegrita(Empresa)+Space(18)+'Fecha emisi¢n:'+Dtoc(Date())+'    Hoja:'+Str(Hoja++,3)
  SetComp(.t.)
  ?Replicate('-',154)
  ?'Cuenta'+Space(27)
  For I:=1 To 5
    FechaD:=('Feco'+AllTrim(Str(I))+'D')
    FechaH:=('Feco'+AllTrim(Str(I))+'H')
    If !Empty(&FechaD)
      ??Dtoc(&FechaD)+'-'+Dtoc(&FechaH)+'        '
    EndIf
  EndFor
  ?Replicate('-',154)
  SetComp(.f.)
EndIf
Return

**********
