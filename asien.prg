#include "print.ch"
#include "inkey.ch"
Procedure asien()
auxil1()
SELECT 5
nUSE(auxi,,.F.)
TOTDEBE=0
TOTHABER=0
ASIEN=0
FECHA=DATE()
EXPLI=SPACE(30)
SAVE SCREEN TO BUF
ZX=10
ZY=0
ZW=21
ZZ=79
ZTAM=4
DECLARE ZCAMPOS[4]
IF CODIGOS="N"
  ZCAMPOS[1]="AC_CUENTA"
  Index On if(Empty(ac_Debe+ac_Haber),if(!Empty(ac_Cuenta),'C','D'),if(!Empty(ac_Debe),'A','B'))+str(RecNo(),5) To (left(auxi,8))
ELSE
  ZCAMPOS[1]="AC_CAJA"
  Index On if(Empty(ac_Debe+ac_Haber),if(!Empty(ac_Caja),'C','D'),if(!Empty(ac_Debe),'A','B'))+str(RecNo(),5) To (left(auxi,8))
ENDIF
ZCAMPOS[2]="FUNDENOM()"
ZCAMPOS[3]="AC_DEBE"
ZCAMPOS[4]="AC_HABER"
DECLARE ZDESCRI[4]
ZDESCRI[1]="CODIGO"
ZDESCRI[2]="CUENTA"
ZDESCRI[3]="DEBE"
ZDESCRI[4]="HABER"

DECLARE ZTIPO[4]
IF CODIGOS="N"
  ZTIPO[1]="99.99.99.99.99.99"
ELSE
  ZTIPO[1]="999"
ENDIF
ZTIPO[2]=space(30)
ZTIPO[3]="99999999.99"
ZTIPO[4]="99999999.99"
SELECT 2
SET FILTER TO MC_IMPU="S" .AND. MC_EMPRE=COD_EMPRE
DO WHILE LASTKEY()<>27
  ING_ASI()
ENDDO
CLOSE(MOVI)
FERASE(MOVI+'.DBF')
FERASE(MOVI+'.NTX')
SELECT 2
SET FILTER TO
RESTORE SCREEN FROM BUF
RETURN

FUNCTION FUNDENOM()
LOCAL RTA:= AC_DENOM
DO CASE
CASE AC_DEBE+AC_HABER==0
   RTA:= RTA+'     '
CASE AC_HABER==0
   RTA:= RTA+'     '
CASE AC_DEBE==0
   RTA:= '   A '+RTA
ENDCASE
RETURN RTA

********************************************
PROCEDURE AUXIL1
  astru:={}
  aAdd(aStru,{ 'AC_CUENTA  ','C',17,0})
  aAdd(aStru,{ 'AC_DENOM   ','C',30,0})
  aAdd(aStru,{ 'AC_DEBE    ','N',11,2})
  aAdd(aStru,{ 'AC_HABER   ','N',11,2})
  aAdd(aStru,{ 'AC_CAJA    ','C',3,0})
  auxi=GETNOMDBFAUX("auxi")
  MOVI=LEFT(auxi,8)
  DBCREATE(auxi,aStru)
return

***************************************
PROCEDURE ING_ASI
FIN:= .F.
@ ZX-1,ZY CLEAR TO ZW,ZZ
@ ZX,ZY TO ZW,ZZ DOUBLE
@ ZW+1,0 CLEAR TO ZW+3,ZZ
@ ZW+1,0 TO ZW+3,ZZ DOUBLE
if codigos == "N"
   @ ZW+2,47 SAY "SALDOS:"
else
   @ ZW+2,41 SAY "SALDOS:"
endif
@ 06,00 TO 08,79
SELECT 7
ASIEN=MAE_EMP->EM_ASIENTO+1
@ 9,05 SAY "ASIENTO N " GET ASIEN PICT "9999999" VALID ASIEN>0 .AND. ASIEN<=EM_ASIENTO+1
READ
IF LASTKEY()=27
  RETURN
ENDIF
SELECT mae_diar
SET ORDER TO 1
IF DBSEEK(COD_EMPRE+STR(ASIEN,7),.F.)
  ALTA:= .F.
  @ 9,25 SAY "FECHA : "+DTOC(MD_FECHA)
  SELECT 5
  ZAP
  MODI_ASIEN()
  SP:= '³'
  IIMPRITOT()
  @ ZW+2,2 SAY "EXPLICACION : "+EXPLI
  if getclave("4982")
     balancea:= .f.
     editarasiento()
     if balancea
        //DBEDIT(ZX+1,ZY+1,ZW-1,ZZ-1,ZCAMPOS,"FUNASI",ZTIPO,ZDESCRI,"ÂÄ","³")
        opp:= confirm("Seleccione:",{"Graba","Borra","Cancela Operacion"})
     else
        opp:= confirm("Seleccione:",{"Borra","Cancela Operacion"})
	if opp>0
	   opp++
	endif
     endif
     do case
     case opp==1
        GRABA(asien)
     case opp==2
        BORRA(ASIEN)
     Endcase
  else
     balancea:= .f.
     editarasiento(.f.)
  endif
ELSE
  ALTA:= .T.
  IF DBSEEK(COD_EMPRE+STR(ASIEN-1,7),.F.)
     VFEC:= MD_FECHA
  ELSE
     VFEC:= CTOD('')
  ENDIF
  IF !EMPTY(VFEC)
     @ 9,55 SAY "ULTIMO ASIENTO: "+DTOC(VFEC) COLOR "W+"
  ENDIF
  @ 9,25 SAY "FECHA : " GET FECHA VALID !EMPTY(FECHA) .AND. (FECHA>=VFEC .or. getclave("9187")) .AND. FECHA<=DATE()
  READ
  IF LASTKEY()==27
     RETURN
  ENDIF
  SELECT 5
  zap
  for i=1 to 30
    append blank
  next
  go top
  SP:= '³'
  /*
  KEYBOARD(CHR(255))
  DBEDIT(ZX+1,ZY+1,ZW-1,ZZ-1,ZCAMPOS,"FUNASI",ZTIPO,ZDESCRI,"ÂÄ","³")
  */
  EXPLI=SPACE(30)
  balancea:= .f.
  editarasiento()
  if balancea
     GRABA()
  else
     Error("Asiento no grabado")
  endif
ENDIF
RETURN

Function whenHaber()
Local C:=RECNO()
local td
local th
if ac_debe==0 .and. ac_haber==0
   go top
   SUM ALL ac_debe,ac_haber TO TD,TH FOR !EMPTY(AC_CUENTA)
   GO C
   if abs(td-th)>=0.01
      nrlock()
      replace ac_haber with abs(td-th)
      balancea:= .t.
   endif   
endif
Return .t.

Function editarasiento(editar)
local aDatos:= {}
ifnil(@editar,.t.)

if editar
   IF CODIGOS="N"
      aAdd(aDatos,{"CODIGO" ,"M","AC_CUENTA"         ,"99.99.99.99.99.99"  ,".T.","AyudaCuenta()"               ,Nil   })
   else
      aAdd(aDatos,{"CODIGO" ,"M","AC_CAJA"         ,"999"  ,".T.","AyudaCuenta()"               ,Nil   })
   endif   
   aAdd(aDatos,{"CUENTA"     ,"V","FUNDENOM()"     ,"@!S"       ,".T.",".T." ,Nil   })
   aAdd(aDatos,{"DEBE"       ,"M","AC_DEBE"        ,"9999999.99",".T.",".T." ,Nil   })
   aAdd(aDatos,{"HABER"      ,"M","AC_HABER"       ,"9999999.99","whenhaber()",".T." ,Nil   })
else
   IF CODIGOS="N"
      aAdd(aDatos,{"CODIGO" ,"M","AC_CUENTA"         ,"99.99.99.99.99.99"  ,".T.",".F."               ,Nil   })
   else
      aAdd(aDatos,{"CODIGO" ,"M","AC_CAJA"         ,"999"  ,".T.",".F."               ,Nil   })
   endif   
   aAdd(aDatos,{"CUENTA"     ,"V","FUNDENOM()"     ,"@!"     ,".T.",".F." ,Nil   })
   aAdd(aDatos,{"DEBE"       ,"M","AC_DEBE"        ,"9999999.99",".T.",".F." ,Nil   })
   aAdd(aDatos,{"HABER"      ,"M","AC_HABER"       ,"9999999.99",".T.",".F." ,Nil   })
endif   

abmTabla(ZX+1,ZY,ZW-1,ZZ,aDatos,2,,,,,{|| iimpritot()})
if balancea .and. editar
   @ ZW+2,2 SAY "EXPLICACION :" GET EXPLI PICT "@!"
   READ
endif
Return

Function AyudaCuenta()
local rta:= .f.
local varcod
     Sp:= '³'
     VARCOD=(movi)->ac_cuenta
     if !Empty(VarCod)
        rrr:= RecNo()
        Go Top
        Locate For ac_Cuenta==VarCod .and. RecNo()!=rrr
        if Found()
           Error("Cuenta ya ingresada","Verifique!!!")
           Go rrr
           REPLACE ac_cuenta WITH space(17),;
                   ac_caja WITH space(3),;
                   ac_denom WITH SPACE(30)
           return .f.
        endif
        Go rrr
     EndIF
     SELECT mae_cuen
     IF DBSEEK(COD_EMPRE+VARCOD,.F.) .AND. mae_cuen->MC_IMPU="S"
       SELECT (movi)
       REPLACE ac_cuenta WITH mae_cuen->mc_codigo,;
               ac_caja WITH mae_cuen->mc_caja,;
               ac_denom WITH mae_cuen->mc_denom
       rta:= .t.
     ELSE
       SP:= "³"
       T:= "C¢digo            Cuenta              "
       V:= "MC_CODIGO+SP+MC_DENOM"
       if Ayuda2(T,V,,'mae_cuen',2)
          SELECT (movi)
          REPLACE ac_cuenta WITH mae_cuen->mc_codigo,;
          ac_caja WITH mae_cuen->mc_caja,;
          ac_denom WITH mae_cuen->mc_denom
	  rta:= .f.
       else
          SELECT (movi)
       endif
     ENDIF
Return rta



FUNCTION FUNASI
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A,nRecno
CAMACT=ZCAMPOS[POS]
nRecNo:= RecNo()
Go 1
If !Empty(&(zCampos[1]))
  if Empty(ac_Debe) .and. TotDebe+TotHaber>0
     Return 2
  else
     Go nRecNo
  endif
Else
  Go nRecNo
EndIf
if Empty(&(zCampos[1])) .and. RecNo()>1
   Skip -1
   if !Empty(&(zCampos[1]))
      Skip
   else
      Return 2
   endif
endif
iimpritot()
DO CASE
CASE MODE < 4 .AND. !FIN
   RETURN 1
CASE LASTKEY()=27 .OR. FIN
   FIN:= .F.
   IIMPRITOT()
   IF ROUND(TOTDEBE,2)!=ROUND(TOTHABER,2)
     if ALERT('LOS SALDOS NO CONCUERDAN;VERIFIQUE!!!',{'Contin£a','Cancela'})==1
        RETURN(1)
     Else
        RETURN(0)
     EndIf
   ENDIF
   IF TOTDEBE+TOTHABER==0
      RETURN(0)
   ENDIF
   Set Cursor On
   @ ZW+2,2 SAY "EXPLICACION :" GET EXPLI PICT "@!"
   READ
   Set Cursor Off
   if LastKey() != 27
      RETURN(0)
   else
      @ ZW+2,2 SAY "              "+Space(30)
      if codigos == "N"
         @ ZW+2,47 SAY "SALDOS:"
      else
         @ ZW+2,41 SAY "SALDOS:"
      endif
      Return(1)
   endif
CASE LASTKEY()=7        &&  BORRAR
   REPLACE ac_cuenta WITH space(17),;
           ac_caja WITH space(3),;
           ac_denom WITH SPACE(30),;
           ac_debe WITH 0,;
           ac_haber WITH 0
   KEYBOARD(CHR(19))
   IIMPRITOT()       &&   CALCULA Y MUESTRA TOTAL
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
           REPLACE ac_cuenta WITH space(17),;
                   ac_caja WITH space(3),;
                   ac_denom WITH SPACE(30)
           Loop
        endif
        Go rrr
     EndIF
     SELECT mae_cuen
     IF DBSEEK(COD_EMPRE+VARCOD,.F.) .AND. mae_cuen->MC_IMPU="S"
       SELECT (movi)
       IF TOTHABER=0
         REPLACE ac_cuenta WITH mae_cuen->mc_codigo,;
                 ac_caja WITH mae_cuen->mc_caja,;
                 ac_denom WITH mae_cuen->mc_denom
         KEYBOARD (CHR(4)+CHR(4))
       ELSE
         REPLACE ac_cuenta WITH mae_cuen->mc_codigo,;
                 ac_caja WITH mae_cuen->mc_caja,;
                 ac_denom WITH mae_cuen->mc_denom
         If Empty(ac_Debe+ac_haber)
            if totdebe-tothaber>0
               REPLACE ac_haber WITH totdebe-tothaber
               KEYBOARD (CHR(4)+CHR(4)+CHR(4))
            else
               REPLACE ac_debe WITH tothaber-totdebe
               KEYBOARD (CHR(4)+CHR(4))
            endif
         Else
            If Empty(ac_haber)
               KEYBOARD (CHR(4)+CHR(4))
            Else
               KEYBOARD (CHR(4)+CHR(4)+CHR(4))
            EndIf
         EndIf
       ENDIF
       IIMPRITOT()
       RETURN(2)
     ELSE
       SP:= "³"
       T:= "C¢digo            Cuenta              "
       V:= "MC_CODIGO+SP+MC_DENOM"
       if Ayuda2(T,V,,'mae_cuen',2)
          SELECT (movi)
          REPLACE ac_cuenta WITH mae_cuen->mc_codigo
          KeyBoard chr(13)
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
CASE POS==3 .AND. EMPTY(AC_HABER)
   IF EMPTY(&(ZCAMPOS[1]))
      KEYBOARD CHR(K_CTRL_HOME)
      RETURN 1
   ENDIF
   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   @ XX,YY GET &CAMACT pict ztipo[pos]
   READ
   SET INTENSITY ON
   SET CURSOR OFF
   IF LASTKEY()==27
      RETURN 1
   ENDIF
   IIMPRITOT()
   FIN:= ROUND(TOTDEBE,2)==ROUND(TOTHABER,2) .AND. TOTDEBE+TOTHABER>0
   IF EMPTY(&CAMACT) .AND. RECNO()>1
      IF TOTDEBE-TOTHABER>0
         REPLACE AC_HABER WITH TOTDEBE-TOTHABER
         KEYBOARD CHR(K_RIGHT)
         RETURN 2
      ELSE
         REPLACE AC_DEBE WITH TOTHABER-TOTDEBE
         KEYBOARD CHR(K_CTRL_HOME)+CHR(K_DOWN)
         RETURN 2
      ENDIF
   ELSEIF EMPTY(&CAMACT)
      RETURN 1
   ELSE
      KEYBOARD CHR(K_CTRL_HOME)+CHR(K_DOWN)
      RETURN 2
   ENDIF
CASE POS==4 .AND. RECNO()>1 .AND. EMPTY(AC_DEBE)
   IF EMPTY(&(ZCAMPOS[1]))
      KEYBOARD CHR(K_CTRL_HOME)
      RETURN 1
   ENDIF
   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ELSE
     IF EMPTY(&CAMACT)
        IF TOTDEBE-TOTHABER>0
           REPLACE AC_HABER WITH TOTDEBE-TOTHABER
        ELSE
           REPLACE AC_DEBE WITH TOTHABER-TOTDEBE
        ENDIF
     ENDIF
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   @ XX,YY GET &CAMACT pict ztipo[pos]
   READ
   SET INTENSITY ON
   SET CURSOR OFF
   IF LASTKEY()==27
      RETURN 1
   ENDIF
   IIMPRITOT()
   FIN:= ROUND(TOTDEBE,2)==ROUND(TOTHABER,2) .AND. TOTDEBE+TOTHABER>0
   IF EMPTY(&CAMACT)
      KEYBOARD CHR(K_LEFT)
      RETURN 1
   ELSE
      KEYBOARD CHR(K_CTRL_HOME)+CHR(K_DOWN)
      RETURN 2
   ENDIF
ENDCASE
RETURN 2

*************************************
PROCEDURE IIMPRITOT()
Local C:=RECNO()
local a
local b
go top
SUM ALL ac_debe,ac_haber TO TOTDEBE,TOTHABER FOR !EMPTY(AC_CUENTA)
GO C
A=ROW()
B=COL()
if codigos == "N"
   @ zw+2,ZZ-25 SAY TOTDEBE PICTURE "99999999.99"
   @ zw+2,ZZ-11 SAY TOTHABER PICTURE "99999999.99"
else
   @ zw+2,ZZ-31 SAY TOTDEBE PICTURE "99999999.99"
   @ zw+2,ZZ-17 SAY TOTHABER PICTURE "99999999.99"
endif
SETPOS(A,B)
balancea:= abs(totdebe-tothaber)<0.01 .and. totdebe<>0 
RETURN


*************************

PROCEDURE RECU
PARAMETERS X,Y,W,Z

SET COLOR TO
@ X+1,Y+1,W+1,Z+1 BOX "  °°°°°  "
@ X,Y TO W,Z DOUBLE
SET COLOR TO
RETURN

*********************************
PROCEDURE MODI_ASIEN
Local nAstBlanco
SELECT 5
ZAP
SELECT 1
EXPLI=MD_EXPLICA
ASIANT=MD_ASIENTO
DO WHILE !EOF() .AND. ASIANT=MD_ASIENTO
   SELECT 2
   set orde to 1
   DBSEEK(COD_EMPRE+mae_diar->MD_CUENTA,.F.)
   IF FOUND()
     SELECT 5
     APPEND BLANK
     REPLACE AC_CUENTA WITH mae_diar->MD_CUENTA,;
             AC_CAJA WITH mae_diar->MD_CAJA,;
             AC_DENOM WITH mae_cuen->MC_DENOM,;
             AC_DEBE WITH mae_diar->MD_DEBE,;
             AC_HABER WITH mae_diar->MD_HABER
     nAstBlanco =+ 1
   ENDIF
   SELECT 1
   SKIP
ENDDO
SELECT 5
for i=nAstBlanco+1 to 30
    append blank
next
GO TOP
RETURN

***********************************
PROCEDURE GRABA(xasi)
IF TOTDEBE+TOTHABER=0 .OR. ROUND(TOTDEBE,2)!=ROUND(TOTHABER,2)
  RETURN
ENDIF
@ zw+2,1 CLEAR TO zw+2,78
@ zw+2,1 SAY "SELECCIONE:"
@ zw+2,24 PROMPT " GRABAR ASIENTO "
@ zw+2,44 PROMPT " CANCELAR "
MENU TO OP
IF LASTKEY()=27
  OP=2
ENDIF
IF OP=1
  if xasi==nil
     SELECT 7
     NRLOCK()
     REPLACE EM_ASIENTO WITH EM_ASIENTO+1
     ASIEN=EM_ASIENTO
     UNLOCK
  else
     asien= xasi
     //borro asiento
     SELECT mae_diar
     SET ORDER TO 1
     IF DBSEEK(COD_EMPRE+STR(ASIEN,7),.F.)
        xASIANT=MD_ASIENTO
        DO WHILE !EOF() .AND. xASIANT=MD_ASIENTO
           nrlock()
           dbdelete()
           dbunlock()
           SKIP
        ENDDO
     endif
  endif
  SELECT 5
  GO TOP
  DO WHILE !EOF()
    IF !EMPTY(AC_CUENTA) .AND. !EMPTY(AC_DEBE+AC_HABER)
      SELECT 1
      NDBAPPEND()
      REPLACE MD_EMPRE WITH COD_EMPRE,;
              MD_ASIENTO WITH ASIEN,;
              MD_FECHA WITH FECHA,;
              MD_CUENTA WITH (MOVI)->AC_CUENTA,;
              MD_CAJA WITH (MOVI)->AC_CAJA,;
              MD_DEBE WITH (MOVI)->AC_DEBE,;
              MD_HABER WITH (MOVI)->AC_HABER,;
              MD_EXPLICA WITH EXPLI
      UNLOCK
    ENDIF
    SELECT 5
    SKIP
  ENDDO
  SELECT 7
  ALERT("ASIENTO N§ "+ALLTRIM(STR(EM_ASIENTO,7))+";GRABADO")
ENDIF
RETURN

***********************************
PROCEDURE BORRA(xasi)
 asien= xasi
 //borro asiento
 SELECT mae_diar
 SET ORDER TO 1
 IF DBSEEK(COD_EMPRE+STR(ASIEN,7),.F.)
    xASIANT=MD_ASIENTO
    DO WHILE !EOF() .AND. xASIANT=MD_ASIENTO
       nrlock()
       dbdelete()
       dbunlock()
       SKIP
    ENDDO
 endif
 SELECT 7
 ALERT("ASIENTO N§ "+ALLTRIM(STR(ASIEN,7))+";BORRADO")
RETURN
