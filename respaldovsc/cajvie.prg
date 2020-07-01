*PROGRAMA   : CAJA.PRG

#Include "Inkey.ch"
#Include "Print.ch"

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

__CtaAntiPrv:= 907
__CtaChqTer:= 902
__CtaChqDev:= 903
__RetIBRPrv:= 908
Set SCORE OFF
SET WRAP ON
SET DATE FRENCH
SET DELETE ON
CarRed()
ColorMono()
borraAux()
ExeCaja()
Restore Screen From Buf
Return

**********

Function ExeCaja()

Local opMenu:= 1, Scr
CLEAR
SET MESSAGE TO 23 CENTER
PAU=0
ENCO="NO"
ELEC=0
sp:= '³'
filetxt:=' '
SETFEC(K_F12)
SETCAL(K_F11)
TiraP:= {}
_curval:= 0
_lstval:= 0
_lstoper:= " "
_Deci:= 2
_StrVal:= ""
PrDev:=.T.
NUMSUC=0
EMPRESA="     F A M A  S.R.L.       "
EMPRESA2='  Olmos 20 2§ Sub - Cba. '
DIRECCION='  Olmos 20 2§ Sub - Cba. '
MDIRECCION=""
TELEFONO=""
DIGITO=""
MCUIT=""
MINGBRU=""
MUNICI=""
DO cajas WITH 1,0,4,42
DO cajas WITH 1,45,4,78
color(2,5,empresa,'W+')
color(3,8,empresa2,'W+')
@ 22,00 TO 24,79

SET DELETE ON
color(00,00,'Oprima <ESC> para Salir','W+')
color(02,46,'   MODULO GENERAL > TESORERIA < ','W+')
@ 03,46 SAY '      - MENU PRINCIPAL -        '

@ 06,00 CLEAR TO 20,79
@ 22,0 TO 24,79
@ 06,00 TO 08,79
@ 23,02 CLEAR TO 23,77

Save Screen To Scr
DO WHILE .T.
   Restore Screen From Scr
   @ 07,01 PROMPT ' CARGA '
   @ 07,08 PROMPT ' SUB-DIARIOS '
   @ 07,22 PROMPT ' CUENTAS '
   @ 07,32 PROMPT ' CONSULTAS '
   @ 07,44 PROMPT ' CAJA '
   @ 07,51 PROMPT ' ORD/PAGO '
   @ 07,61 PROMPT ' CH/DE 3§ '
   @ 07,71 PROMPT ' BANCOS '
   MENU TO opMenu
   DO CASE
      CASE OpMenu = 1
        SELE 1
        nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
        SELE 2
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 3
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 4
        nUSE("ing_egr",{"cofeie"},.T.)
        SELE 5
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        SELE 6
        nUSE("ctacteba",{"codbancte","fecbancte","CTABANFEC"},.T.)
        DO ingmov
        close database
      CASE OpMenu = 2
        SELE 1
        nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
        SELE 2
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 3
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 4
        nUSE("ing_egr",{"cofeie"},.T.)
        SELE 5
        nUSE("tot_ineg",{"totcoin"},.T.)
        DO WHILE .T.
             pc1= 1
             @ 09,10 TO 13,23
             @ 10,12 PROMPT ' INGRESOS '
             @ 12,12 PROMPT ' EGRESOS  '
             MENU TO pc1
             IF LASTKEY()=27
                 @ 09,10 CLEAR TO 13,23
                 close database
                 EXIT
             ENDIF
             DO CASE
                 CASE pc1= 1
                     STORE 0 TO ingr
                     STORE 1 TO egr
                     DO lstsubin
                     ingr=1
                     LOOP
                 CASE pc1= 2
                     STORE 0 TO egr
                     STORE 1 TO ingr
                     DO lstsubin
                     egr=1
                     LOOP
            ENDCASE
        ENDDO
      CASE OpMenu = 3
         SELE 1
         nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
         SELE 2
         nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
         SELE 3
         nUSE("tot_caja",{"fectot"},.T.)
         SELE 4
         nUSE("ing_egr",{"cofeie"},.T.)
         SELE 5
         nUSE("tot_ineg",{"totcoin"},.T.)
         SELE 6
         nUSE("tab_cta",{"codcta"},.T.)
         DO conceptos
         close database
      CASE OpMenu = 4
         SELE 1
         nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
         SELE 2
         nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
         SELE 3
         nUSE("tot_caja",{"fectot"},.T.)
         SELE 4
         nUSE("ing_egr",{"cofeie"},.T.)
         SELE 6
         nUSE("ctacteba",{"codbancte","fecbancte","CTABANFEC"},.T.)
         SELE 7
         nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
         SELE 8
         nUSE("tab_cta",{"codcta"},.T.)
         DO conscaja
         close database
      CASE OpMenu = 5
         SELE 1
         nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
         SELE 2
         nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
         SELE 3
         nUSE("tot_caja",{"fectot"},.T.)
         SELE 4
         nUSE("ing_egr",{"cofeie"},.T.)
         SELE 5
         nUSE("tot_ineg",{"totcoin"},.T.)
         DO lstcaja2
         close database
      CASE OpMenu = 6
        SELE 2
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 7
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 8
        nUSE("ing_egr",{"cofeie"},.T.)
        SELE 9
        nUSE("nro_OP",{},.T.)
        SELE 10
        nUSE("ord_pag",{"nop","fecop"},.T.)
        SELE 11
        nUSE("bancos",{"tocodban","denoban"},.T.)
        SELE 12
        nUSE("mae_bank",{"ctaban","nroche","vtoch","opfil","emich"},.T.)
        SELE 13
        nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
        SELE 14
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        SELE 15
        nUSE("cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop"},.T.)
        armoop()
        close database
      CASE OpMenu = 7
        SELE 1
        nUSE("cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop"},.T.)
        SELE 2
        nUSE("mae_cli",{"Mae_Cli1","Mae_Cli2"},.T.)
        SELE 3
        nUSE("mae_prov",{"proveed","denompro"},.T.)
        SELE 4
        nUSE("bancos",{"tocodban","denoban"},.T.)
        SELE 5
        nUSE("mov_reci",{"nrec","fecrec","op_codr"},.T.)
        SELE 7
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        SELE 8
        nUSE("COT_DOLA",{},.T.)
        SELE 9
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 10
        nUSE("ing_egr",{"cofeie"},.T.)
        SELE 11
        // no usar
        SELE 12
        nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
        SELE 13
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 14
        nUSE("tot_ineg",{"totcoin"},.T.)
        Sele 15
        // no usar
        DO chequester
        close database
    CASE OpMenu = 8
        SELE 1
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        SELE 2
        nUSE("mae_bank",{"ctaban","nroche","vtoch","opfil","emich"},.T.)
        SELE 3
        nUSE("mae_prov",{"proveed","denompro"},.T.)
        SELE 4
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 5
        nUSE("ctacteba",{"codbancte","fecbancte","CTABANFEC"},.T.)
        SELE 6
        nUSE("bancos",{"tocodban","denoban"},.T.)
        SELE 7
        nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
        SAVE SCREEN TO panco
        pc1= 1
        DO WHILE .T.
             Restore Screen From panco
             @ 09,59 TO 18,79
             @ 10,60 PROMPT ' CUENTAS BANCARIAS ' MESSAGE ' Altas, Bajas y Modificaciones de Ctas Bancarias '
             @ 11,60 PROMPT ' ABM DE BANCOS     ' MESSAGE ' Altas, Bajas y Modificaciones de Bancos '
             @ 12,60 PROMPT ' MODIFICAR CHEQUES ' MESSAGE ' Bajas y Modificaciones de Cheques '
             @ 13,60 PROMPT ' CONSULTAS VARIAS  ' MESSAGE ' Consultas de Cheques Propios Emitidos '
             @ 14,60 PROMPT ' FECHA VENCIMIENTO ' MESSAGE ' Modificaci¢n de Fechas de Vencimientos '
             @ 15,60 PROMPT ' LISTADOS          ' MESSAGE ' Listados de Cheques Propios Emitidos '
             @ 16,60 PROMPT ' CTA.CTE.BANCARIA  ' MESSAGE ' Actualizaci¢n de Cuentas Corrientes Bancarias '
             MENU TO pc1
             IF LASTKEY()=27
                 RESTORE SCREEN FROM PANCO
                 close database
                 EXIT
             ENDIF
             DO CASE
                 CASE pc1= 1
                     Buf2:=SaveScreen() 
                     GO BOTTOM
                     bannro=SPACE(5)
                     DO WHILE .T.
                         @ 12,15 Clear To 19,79
                         @ 12,15 To 19,79
                         Denom:=Space(25)
                         CodCaja:=0
                         confi=" "
                         SET CONFIRM ON
                         @ 13,16 SAY "C¢digo de Banco :" GET bannro PICT "@!" Valid AyuCuenta(bannro,.T.)
                         READ
                         IF LASTKEY()=27
                             RESTORE SCREEN FROM BUF2
                             EXIT
                         ENDIF
                         SELE 1
                         SET ORDER TO 1
                         SEEK bannro
                         IF !EOF()
                             opi2 = 1
                             @ 23,02 CLEAR TO 23,77
                             @ 23,02 PROMPT ' MODIFICACION '
                             @ 23,17 PROMPT ' BAJAS '
                             MENU TO opi2
                             IF LASTKEY()=27
                                 @ 23,02 CLEAR TO 23,77
                                 LOOP
                             ENDIF
                             DO CASE
                                 CASE opi2 = 1
                                     CodCaja:=Tb_CodCaja
                                     Denom:=Tb_Denom
                                     nRLOCK()
                                     @ 15,16 SAY "Descripci¢n               :" GET Tb_Denom PICT "@!"
                                     @ 16,16 SAY "Corresp. a Cta. de Caja N§:" GET Tb_CodCaja PICT "999" Valid Ver2Caja(tb_codcaja)
                                     READ
                                     UNLOCK
                                     @ 18,16 SAY "Confirma la Modificaci¢n (S/N) " GET confi  PICT "@!" Valid Confi="S" .Or. Confi="N" 
                                     READ
                                     IF confi="N" .Or. LastKey()=27
                                       nRLOCK()
                                       REPLA tb_codigo WITH bannro,tb_denom WITH Denom,tb_codcaja WITH CodCaja
                                       COMMIT
                                       UNLOCK
                                     ENDIF
                                 CASE opi2 = 2
                                     nRLock()
                                     @ 15,16 SAY "Descripci¢n               : "+tb_denom
                                     @ 16,16 SAY "Corresp. a Cta. de Caja N§: "+STR(tb_CodCaja,3)
                                     confi=" "
                                     @ 18,21 SAY "Confirma la Baja (S/N) "   GET confi  PICT "@!" Valid Confi="S" .Or. Confi="N"
                                     READ
                                     IF LASTKEY()=27 .OR. confi<>"S"
                                       unlock
                                       EXIT
                                     ELSE
                                       DELE
                                     ENDIF
                                     unlock
                             ENDCASE
                         ELSE
                             @ 15,16 SAY "Descripci¢n               :" GET Denom  PICT "@!"
                             @ 16,16 SAY "Corresp. a Cta. de Caja N§:" GET CodCaja PICT "999" Valid Ver2Caja(CodCaja)
                             READ
                             @ 18,16 SAY "Confirma la Alta (S/N) "   GET confi  PICT "@!" Valid Confi="S" .Or. Confi="N"
                             READ
                             IF LASTKEY()=27
                                 LOOP
                             ELSE
                                 IF confi="S"
                                     ndbAppend()
                                     REPLA tb_codigo WITH bannro,tb_denom WITH Denom,tb_codcaja WITH CodCaja
                                     unlock
                                     COMMIT
                                 ENDIF
                             ENDIF
                         ENDIF
                     ENDDO
                     Restore Screen From Buf2
                 CASE pc1 = 2
                     AbmBanco()
                 CASE pc1 = 3
                     If PedirClave()=="4554"
                       AbmPropios()
                     Endif
                 CASE pc1 = 4
                     consbanc()
                 CASE pc1 = 5
                     modichpro()
                 CASE pc1 = 6
                     listbanc()
                 CASE pc1 = 7
                     bancocte()
            ENDCASE
        ENDDO
      OTHERWISE
        SET MESSAGE TO 23 CENTER
        RESTORE SCREEN FROM scr
        RETURN
   ENDCASE
ENDDO
@ 23,01 CLEAR TO 23,78
RETURN

**********

Function AbmCheques()

Local Buf:=SaveScreen(),xx

Select Mae_Bank
Set Order To 2
Che:=Left(GetNomDbfAux("MOV"),8)
Copy Stru to (Che)
Use (Left(che,8)) Exclusive New
xx:= Select()
Zap
For F=1 To 200 
  ndbAppend()
Next
Fec=Date()
Recu(9,26,11,53)
@ 10,27 Say "FECHA DE CARGA:" Get Fec
Read 
CargaPro()
Delete All For Empty(NroCheque)
Go Top
If Eof()
  Restore Screen From Buf
  select (xx)
  nUse()
  fErase(che+'.dbf')
  Return
Endif
Po=1
Recu(12,19,15,58)
@ 13,23 Say "  CONFIRMA LA CARGA DE CHEQUES? "
@ 14,33 Prompt "  SI  "
@ 14,42 Prompt "  NO  "
Menu To Po
Restore Screen From Buf
If Po==2 .Or. LastKey()==27
  select (xx)
  nUse()
  fErase(che+'.dbf')
  Return
Endif
Replace All fecemision With Fec
DbCloseArea()
Select Mae_Bank
Append From (Left(Che,8))
Unlock
fErase(che+'.dbf')
Return 

**********

Function CargaPro()

Local Campos:={'{"NroCheque      ","M",".T.       ","ExisChe(NroCheque)  "}',;
               '{"NroCtaBan      ","M","SePuede() ","AyuCuenta(NroCtaBan)"}',;
               '{"VtoCheque      ","M","PonFecha()",".T.                 "}',;
               '{"ImporteChe     ","M","SePuede() ",".T.                 "}',;
               '{"Proveedor      ","M","SePuede() ","AyuProve(Proveedor) "}',;
               '{"Nroop          ","M","SePuede() ",".T.                 "}'}

Local Descris:={'{"CHEQUE                   ","","@!"        }',;
                '{"CUENTA                   ","","@!"        }',;
                '{"VENCIMIENTO              ","","99/99/9999"}',;
                '{"IMPORTE                  ","","99,999.99 "}',;
                '{"PROVEEDOR                ","","9999"      }',;
                '{"ORD.PAGO                 ","","9999"      }'}

AbmInSitu(Campos,Descris,{},{},9,0,22,78)
Return     

**********

Function ExisChe(Cheque)

Mae_Bank->(DbSeek(Cheque,.F.))
If Mae_Bank->(Found())
  Error('Este Cheque ya se Cargo','Verifique....!')
  Return(.F.)
Else   
  Return(.T.)
Endif

**********

Function SePuede()

If Empty(NroCheque)
  Return(.F.)
Else
  Return(.T.)
Endif

**********

Function AyuProve(Prov)

Local Campos:={'{"Mpr_CodPro            ","C¢digo                  ","L",".T.         ","999"}',;
               '{"Mpr_Denom             ","Nombre Proveedor        ","L",".T.         ","@!"}'}

Local Indices:={'{"C¢digo             ","Proveed "}',;
                '{"Nombre de Proveedor","DenomPro"}'}

Return(!Empty(Ver(Campos,'Mae_Prov',Indices,'Mpr_CodPro','Mpr_Denom',Prov,0,40,10,78)))

**********

Function PonFecha()

If Empty(NroCheque)
  Return(.F.)
Else
  Replace VtoCheque With Date()
  Return(.T.) 
Endif

**********

Function AbmPropios()

Local Campos:={'{"NroCheque      ","M",".T.       ",".T.                 "}',;
               '{"NroCtaBan      ","M","SePuede() ","AyuCuenta(NroCtaBan)"}',;
               '{"VtoCheque      ","M","PonFecha()",".T.                 "}',;
               '{"ImporteChe     ","M","SePuede() ",".T.                 "}',;
               '{"Proveedor      ","M","SePuede() ","AyuProve(Proveedor) "}',;
               '{"Nroop          ","M","SePuede() ",".T.                 "}',;
               '{"Firma          ","M","SePuede() ",".T.                 "}',;
               '{"Acreditado     ","M","SePuede() ","VerSioNo(Acreditado)"}'}

Local Descris:={'{"CHEQUE                   ","","@!"        }',;
                '{"CUENTA                   ","","@!"        }',;
                '{"VENCIMIENTO              ","","99/99/9999"}',;
                '{"IMPORTE                  ","","99,999.99" }',;
                '{"PROVEEDOR                ","","9999"      }',;
                '{"ORD.PAGO                 ","","9999"      }',;
                '{"FIRMA                    ","","@!"        }',;
                '{"ACREDITADO               ","","!"         }'}

Local Indices:={'{"Numero de cheque       ","NroChe ",.T.,.T.}',;
                '{"Cuenta + Vencimiento   ","CtaBan ",.F.,.F.}',;
                '{"Vencimiento de cheque  ","VtoCh  ",.F.,.F.}'}

Local Controles:={.T.,.T.,.F.,.F.}                

Select Mae_Bank
Set Index To nroche,ctaban,vtoch,opfil,emich
AbmInSitu(Campos,Descris,indices,Controles,9,0,22,78)
Set Index To ctaban,nroche,vtoch,opfil,emich
Return     

**********

Function VerSioNo(Campo)

If Campo<>"S" .And. Campo<>"N"
  Return(.F.)
Else
  Return(.T.)
Endif


****************************

PROCEDURE ingmov

SAVE SCREEN TO BUF
@ 10,01 CLEAR TO 20,77
@ 9,0 TO 21,79
codi:=0
fec:=Date()
STORE SPACE(60) TO notaexp
SET CONFIRM ON
@ 10,03 SAY "Fecha de la Caja ->" GET fec
@ 11,00 SAY "Ã"
@ 11,79 SAY "´"
@ 11,01 TO 11,78
READ
fecacred=fec
IF LASTKEY()=27
    RESTORE SCREEN FROM BUF
    RETURN
ENDIF
DO WHILE .T.
    @ 11,01 TO 11,78
    @ 22,00 TO 24,79
    SET COLOR TO
    STORE 0 TO c_debe,c_haber
    STORE " " TO conf
    SELE 3
    SET ORDER TO 1
    dbSEEK(DTOS(fec),.T.)
    if fecha==fec
       ideb:= impdebe
       ihab:= imphaber
    else
       ideb:= 0
       ihab:= 0
    endif
    @ 23,01 SAY "INGRESOS ->"
    @ 23,13 SAY ideb PICT "@E 9,999,999.99"
    @ 22,26 SAY "Â"
    @ 23,26 SAY "³"
    @ 24,26 SAY "Á"
    @ 23,28 SAY "EGRESOS ->"
    @ 23,39 SAY ihab PICT "@E 9,999,999.99"
    @ 22,52 SAY "Â"
    @ 23,52 SAY "³"
    @ 24,52 SAY "Á"
    @ 23,53 SAY "SALDO AL DIA"
    skip -1
    salant:= saldoaldia
    @ 23,67 SAY salant+ideb-ihab PICT "@E 9,999,999.99"
    @ 12,03 SAY "C¢digo de la Cuenta ->" GET codi PICT "999" VALID VERCAJA(@codi)
    READ 
    IF LASTKEY()=27
        RESTORE SCREEN FROM BUF
        EXIT
    ENDIF
    SELE tab_caja
    SET ORDER TO 1
    dbSEEK(STR(codi,3),.F.)
    IF EOF()
        error('NUMERO DE CUENTA INEXISTENTE','VERIFIQUE!!!')
        EXIT
    ELSE
        SELE tab_banc
        SET ORDER TO 2
        DBSEEK(STR(codi,3),.f.)
        IF EOF()
            cdcom=1
        ELSE
            cdcom=0
        ENDIF
        SELE tab_caja
        @ 14,03 SAY "Ingresos de CAJA ->" GET c_debe PICT "9,999,999.99"
        @ 16,03 SAY "Egresos de CAJA  ->" GET c_haber PICT "9,999,999.99"
        @ 18,03 SAY "NOTA EXPLICATIVA ->" GET notaexp PICT "@!@S30"
        imput="S"
        IF cdcom=0
            fecacred=fec
            @ 15,54 TO 19,76 DOUBLE
            @ 16,55 SAY "Fecha de Acreditaci¢n"
            @ 17,55 TO 17,75
            @ 18,62 GET fecacred
            @ 20,03 SAY "Cuenta Bancaria N§ "+RTRIM(e->tb_codigo)+" - Imputa a Caja (S/N) :"
            @ 20,53 GET imput PICT "@!" VALID imput$'SN'
        ENDIF
        @ 20,55 SAY "Confirma Carga (S/N):" GET conf PICT "@!" VALID conf$'SN'
        READ
        IF LASTKEY()=27
            @ 12,01 CLEAR TO 20,77
            LOOP
        ENDIF
        IF conf="S"
            If imput="S"
               ActuCaja(codi,fec,c_debe,c_haber,notaexp,0,0,.F.,.F.,fecacred)
            endif
            IF cdcom=0
               SELE ctacteba
               ndbAppend()
               REPLA codigo WITH codi,fecha WITH fecacred,debe WITH c_debe,;
                     haber WITH c_haber,nota WITH notaexp
               unLock
               COMMIT
            ENDIF
        ENDIF
    ENDIF
    @ 23,01 CLEAR TO 23,78
    @ 12,01 CLEAR TO 20,77
ENDDO
RETURN

**********************************

PROCEDURE conscaja

@ 23,01 CLEAR TO 23,78

DO WHILE .T.
    ph1= 1
    @ 09,29 TO 18,49
    @ 10,30 PROMPT ' MOVIMIENTOS       ' MESSAGE ' Movimientos de Caja '
    @ 11,30 PROMPT ' LIBRO MAYOR       ' MESSAGE ' Libros Mayor '
    @ 12,30 PROMPT ' SUMA SALDOS       ' MESSAGE ' Recomposici¢n de saldos de Tesoreria   '
    @ 13,30 PROMPT ' TOTAL DEBE-HABER  ' MESSAGE ' Saldo total de TESORERIA en un per¡odo '
    @ 14,30 PROMPT ' CUENTA/C BANCARIA ' MESSAGE ' C/C de Cuentas Bancarias               '
    @ 15,30 PROMPT ' AJUSTE CUENTA/C.B.'
    @ 16,30 PROMPT ' CONCILIACION C/C  ' MESSAGE ' Conciliacion de la Cuenta Corriente Bancaria '
    @ 17,30 PROMPT ' RESUMEN CONCILIAC.' MESSAGE ' Conciliacion de la Cuenta Corriente Bancaria '
    MENU TO ph1
    IF LASTKEY()=27
        @ 09,29 CLEAR TO 18,49
        EXIT
    ENDIF
    DO CASE
        CASE ph1= 1
            movcons()
        CASE ph1= 2
            lstmayor()
        CASE ph1= 3
            sumacaja()
        CASE ph1= 4
            totadeha()
        CASE ph1= 5
            LstMayor2()
        CASE ph1= 6 .And. GetClave("2345") 
            AbmFecAcre()
        CASE ph1= 7 .And. GetClave("2345") 
            Save Screen To Buff
            FechaCuenta:=Date()
            FechaFinCuenta:=Date()
            CodCuenta:=0
            Cod:="     "
            Cajas(14,15,18,65)
            @ 15,16 Say "Fecha de Inicio:" Get FechaCuenta
            @ 16,16 Say "Fecha de Hasta :" Get FechaFinCuenta
            @ 17,16 Say "Cuenta Bancaria:" Get Cod Picture "!!!!!" Valid  AyuCuenta(Cod)
            Read
            If LastKey()=27
              Restore Screen From Buff
              Loop
            EndIf
            Tab_Banc->(DbSeek(Cod,.F.))
            CodCuenta:=Tab_Banc->Tb_CodCaja
            AbmConcilia()
            Restore Screen From Buff
        CASE ph1= 8 .And. GetClave("2345") 
            LstMayor3()
    ENDCASE
ENDDO
RETURN

**********************

Function AbmFecAcre()

Local Buf:=SaveScreen()

Local Campos:={'{"Codigo                 ","M",".F.         ","Ver2Caja(Codigo)"}',;
               '{"Left(Denomi(Codigo),19)","L",".F.         ",".T.             "}',;
               '{"Debe                   ","M",".F.         ",".T.             "}',;
               '{"Haber                  ","M",".F.         ",".T.             "}',;
               '{"Nota                   ","M",".T.         ",".T.             "}',;
               '{"FechaAcre              ","M",".T.         ",".T.             "}'}
 
Local Descris:={'{"Cod.          ",""  ,"999"      }',;
                '{"Concepto      ",""  ,"@!"       }',;  
                '{"Ingresos      ",""  ,"999999.99"}',;  
                '{"Egresos       ",""  ,"999999.99"}',;  
                '{"Nota          ",""  ,"@S22"     }',;  
                '{"Fecha;Acredit.",""   ,""        }'}  

Local Indices:={'{"Fecha del Movimiento  ","Car_Caj1",.T.,.T.,"2"}',;
                '{"Codigo                ","Cod_Caj" ,.T.,.T.,"1"}'}

Local Controles:={.F.,.F.,.F.,.F.}                

Private Fec1:=Date()

Select Car_Caja
AbmInSitu(Campos,Descris,Indices,Controles,8,0,22,MaxCol()-1)

**********

Function Denomi(Codigo)

Tab_Caja->(DbSeek(Str(Codigo,3),.F.))
Return(Tab_Caja->Concepto)

**********************

Function AbmConcilia()

Local Campos:={'{"FechaAcre              ","M","CambiaEst() ",".T.             "}',;
               '{"Codigo                 ","M","CambiaEst() ",".T.             "}',;
               '{"Left(Denomi(Codigo),19)","L","CambiaEst() ",".T.             "}',;
               '{"Debe                   ","M","CambiaEst() ",".T.             "}',;
               '{"Haber                  ","M","CambiaEst() ",".T.             "}',;
               '{"Nota                   ","M","CambiaEst() ",".T.             "}',;
               '{"Ok()                   ","M","CambiaEst() ",".T.             "}'}
 
Local Descris:={'{"Fecha;Acredit.",""   ,""        }',;  
                '{"Cod           ",""  ,"999"      }',;
                '{"Concepto      ",""  ,"@!"       }',;  
                '{"Ingresos      ",""  ,"999999.99"}',;  
                '{"Egresos       ",""  ,"999999.99"}',;  
                '{"Nota          ",""  ,"@S20"     }',;  
                '{"Ok            ",""  ,""         }'}                  

Local Indices:={'{"Fecha del Movimiento  ","Car_Caj1",.T.,.T.}',;
                '{"Codigo                ","Cod_Caj" ,.T.,.T.}'}

Local Controles:={.F.,.F.,.F.,.F.}               

Local Buf:=SaveScreen() 

Private Fec1:=Date(),Primero:=SaldoAnt:=SaldoFin:=SaldoCon:=0

Select Car_Caja
DbSetOrder(6)
DbSeek(Str(CodCuenta,3),.T.)
Primero:=Recno()
SaldoAnt:=SaldoFin:=SaldoCon:=0
While FechaAcre<FechaCuenta .And. Codigo=CodCuenta .And. !Eof()
  If Concilia="S"
    SaldoAnt=SaldoAnt-debe+haber
  Endif
  Skip
Enddo
While FechaAcre<=FechaFinCuenta .And. Codigo=CodCuenta .And. !Eof()
  SaldoFin=SaldoFin-debe+haber
  If Concilia="S"
    SaldoCon=SaldoCon-debe+haber
  Endif
  Skip
Enddo
Cajas(4,42,8,78)
@ 5,43 Say "Saldo al "+DtoC(FechaCuenta)   +"   : "+Str(Saldoant,12,2)
@ 6,43 Say "Saldo al "+DtoC(FechaFinCuenta)+"   : "+Str(Saldoant+SaldoFin,12,2)
@ 7,43 Say "Saldo al Conciliado : "                +Str(Saldoant+SaldoCon,12,2)
AbmInTemp3(Campos,Descris,Indices,Controles,9,0,22,MaxCol()-1,Str(CodCuenta,3)+DtoS(FechaCuenta),"DtoS(FechaAcre)","Str(Codigo,3)+DtoS(FechaAcre)<=Str(CodCuenta,3)+DtoS(FechaFinCuenta)")
Restore Screen From buf
Return

**********

Function CambiaEst()

Local Row:=Row(),Col:=Col(),Actual:=Recno()

nRlock()
If Concilia="S"
  Replace Concilia With "N"
Else
  Replace Concilia With "S"
Endif
Go Top
SaldoCon:=0
While FechaAcre<FechaFinCuenta .And. Codigo=CodCuenta .And. !Eof()
  If Concilia="S"
    SaldoCon=SaldoCon-debe+haber
  Endif
  Skip
Enddo
@ 7,43 Say "Saldo Conciliado    : " +Str(Saldoant+SaldoCon,12,2)
DbGoto(Actual)
SetPos(Row,Col)
Izquierda(1)
Return(.F.)

**********

Function Ok()

Return (Iif(Concilia="S","û"," "))

**********

PROCEDURE movcons

SET DELETED ON
color(0,0,'Oprima <ESC> para Menu Anterior','W+')
@ 02,46 SAY '  MENU DE CONSULTAS TESORERIA '
SAVE SCREEN TO pant6
@ 03,46 SAY 'C O N S U L T A  POR  F E C H A '
DO WHILE .T.
    fech=Date()
    @ 09,27 TO 11,58 DOUBLE
    @ 10,29 SAY "FECHA MOVIMIENTO :" GET fech
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM pant6
        @ 09,27 CLEAR TO 11,77
        EXIT
    ENDIF
    SELE 1
    SET ORDER TO 2
    SEEK DTOS(fech)
    IF EOF()
        err_msg(23,01,'!!! SIN CARGAS PARA ESTA FECHA [OPRIMA UNA TECLA] !!!',0)
        LOOP
    ELSE
        DO WHILE .T.
            fila=10
            @ 06,00 CLEAR
            DO porfe
            IF LASTKEY()=27
                RESTORE SCREEN FROM pant6
                EXIT
            ENDIF
            SKIP
        ENDDO
    ENDIF
ENDDO
RETURN

******************************

PROCEDURE porfe

SELE 1
DECLARE campos[1],titulo[1]
campos[1] = ' STR(codigo,3)+" ³ "+STR(debe,10,2)+" ³ "+STR(haber,10,2)+" ³ "+DTOC(fecha)+"  ³  "+nota '
SET COLOR TO /W
titulo[1] = ' C¢d.  INGRESOS     EGRESOS    FECHA MOVTO.     NOTA EXPLICATIVA '
SET COLOR TO
pant7= SAVESCREEN(06,00,24,79)
@ 06,00 TO 24,79 DOUBLE
DBEDIT(07,01,23,78,campos,' ','',titulo)
RESTSCREEN(06,00,24,79,pant7)
IF LASTKEY()=27
    RETURN
ELSE
    @ 06,00 TO 08,79
    opi2 = 1
    @ 07,10 PROMPT ' MODIFICA MOVIMIENTO '
    @ 07,33 PROMPT ' ELIMINA MOVIMIENTO '
    @ 07,55 PROMPT ' VUELVE A CONSULTA '
    MENU TO opi2
    IF LASTKEY()=27
        RESTORE SCREEN FROM pant7
        RETURN
    ENDIF
    DO CASE
      CASE opi2 = 1
          @ 09,02 TO 23,79 DOUBLE
          codi=codigo
          fechas=fecha
          @ 10,03 SAY "Fecha de la Caja ->" GET fechas
          @ 12,03 SAY "C¢digo de Cuenta :" GET codi PICT "999"
          READ
          SELE 2
          SET ORDER TO 1
          SEEK STR(codi,3)
          IF EOF()
              err_msg(22,04,'NUMERO DE CUENTA INEXISTENTE > REINGRESE < [OPRIMA UNA TECLA]',0)
              RESTORE SCREEN FROM pant7
              RETURN
          ELSE
              @ 12,45 SAY concepto
          ENDIF
          SELE tab_banc
          SET ORDER TO 2
          DBSEEK(STR(codi,3),.f.)
          IF EOF()
              cdcom=1
          ELSE
              cdcom=0
          ENDIF
          SELE 1
          de=debe
          ha=haber
          notas=nota
          mNro_op=Nro_Op
          mNro_Rec=Val(Nro_Rec)
          @ 14,03 SAY "Ingresos :" GET de PICT "9,999,999.99"
          @ 16,03 SAY "Egresos :" GET ha PICT "9,999,999.99"
          @ 18,03 SAY "Nota Explicativa :" GET notas PICT "@!@S30"
          READ
          IF LASTKEY()=27
              RESTORE SCREEN FROM pant7
              Return
          ENDIF
          fecacred=FechaAcre
          IF cdcom=0
            @ 15,54 TO 19,76 DOUBLE
            @ 16,55 SAY "Fecha de Acreditaci¢n"
            @ 17,55 TO 17,75
            @ 18,62 GET fecacred
            read
            IF LASTKEY()=27
              RESTORE SCREEN FROM pant7
              Return
            ENDIF
          ENDIF
          ActuCaja(codi,fechas,de,ha,Notas,mNro_op,mNro_Rec,.T.,.F.,Fecacred)
          @ 09,02 CLEAR TO 21,79
          @ 09,02 TO 23,79 DOUBLE
          Select Car_caja
          RETURN
      CASE opi2 = 2
          @ 09,02 TO 23,79 DOUBLE
          codi=codigo
          fechas=Fecha
          Notas=Nota
          mNro_op=Nro_Op
          mNro_Rec=Val(Nro_Rec)
          @ 10,03 SAY "Fecha de la Caja ->"+DTOC(fecha)
          @ 12,03 SAY "C¢digo de Cuenta :"+STR(codigo,3)
          @ 14,03 SAY "Ingresos :"+STR(debe,10,2)
          @ 16,03 SAY "Egresos :"+STR(haber,10,2)
          @ 18,03 SAY "Nota Explicativa :"+left(nota,30)
          confbaj=" "
          SET CONFIRM ON
          @ 20,50 SAY "Confirma Baja :" GET confbaj PICT "@!" VALID confbaj$'S/N'
          READ
          IF LASTKEY()=27
              @ 09,00 CLEAR
              RESTORE SCREEN FROM pant6
          ENDIF
          SET CONFIRM OFF
          IF confbaj="S"
              ActuCaja(codi,fechas,0,0,Notas,mNro_op,mNro_Rec,.T.,.F.)
              RETURN
          ENDIF
      CASE opi2 = 3
          RETURN
    ENDCASE
ENDIF
RETURN

**************************

PROCEDURE lstcaja

SAVE SCREEN TO caja90
DO WHILE .T.
    fech=DATE()
    @ 09,27 TO 11,58 DOUBLE
    @ 10,29 SAY "FECHA MOVIMIENTO :" GET fech
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM caja90
        @ 09,27 CLEAR TO 11,77
        RETURN
    ENDIF
    SELE 1
    SET ORDER TO 2
    SEEK DTOS(fech)
    IF EOF()
        err_msg(23,01,'!!! SIN CARGAS PARA ESTA FECHA [OPRIMA UNA TECLA] !!!',0)
        LOOP
    ELSE
        EXIT
    ENDIF
ENDDO
STORE 1 TO hoja
STARTPRN()
DO WHILE .T.
    @ 00,00 SAY CHR(18)+CHR(14)+"           PLANILLA DE TESORERIA "
    @ 02,00 SAY EMPRESA+CHR(18)
    @ 03,00 SAY "Fecha de Emision :"+DTOC(DATE())
    @ 04,00 SAY "Fecha de Caja :"+DTOC(fech)
    @ 04,67 SAY "N§ HOJA :"+STR(hoja,2)
    @ 05,00 SAY REPLICATE("-",80)
    @ 06,00 SAY CHR(15)+"Cod.  D e s c r i p c i o n          D E B E      Cod.  D e s c r i p c i o n              H A B E R               NOTA EXPLICATIVA      "+CHR(18)
    @ 07,00 SAY REPLICATE("-",80)+CHR(15)
    fila=7
    soda=0
    DO WHILE soda=0
        fila=fila+1
        faros=0
        DO WHILE faros=0
            fila=fila+1
            IF fila>67
                faros=1
                soda=1
                fila=1
                hoja=hoja+1
            ELSE
                IF debe#0
                    @ fila,00 SAY STR(codigo,3)
                    SELE 2
                    SET ORDER TO 1
                    SEEK STR(a->codigo,3)
                    ?? " "+concepto
                    SELE 1
                    ?? " "+Transform(debe,"@E 9,999,999.99")
                    ?? Space(60)+nota
                ELSE
                    @ fila,52 SAY STR(codigo,3)
                    SELE 2
                    SET ORDER TO 1
                    SEEK STR(a->codigo,3)
                    ?? " "+concepto
                    SELE 1
                    ?? " "+transform(haber,"@E 9,999,999.99")
                    ?? "        "+nota 
                ENDIF
                SELE 1
                SKIP
                IF EOF() .OR. fecha#fech
                    SELE 3
                    SET ORDER TO 1
                    dbSEEK(DTOS(fech),.t.)
                    fila=fila+1
                    @ fila,00 SAY CHR(18)+REPLICATE("-",80)
                    fila=fila+1
                    if fecha==fech
                       deb=impdebe
                       hab=imphaber
                    else
                       deb=0
                       hab=0
                    endif
                    @ fila,00 SAY CHR(15)+"Total ingresos del Dia :"
                    @ fila,26 SAY deb PICT "@E 9,999,999.99"
                    @ fila,51 SAY "Total Egresos del Dia  :"
                    @ fila,75 SAY hab PICT "@E 9,999,999.99"
                    fila=fila+1
                    @ fila,01 SAY "Saldo Anterior ........:"
                    SELE 3
                    SKIP-1
                    salant=ROUND((saldoaldia),2)
                    @ fila,26 SAY salant PICT "@E 9,999,999.99"
                    @ fila,50 SAY "Saldo del Dia .........:"
                    saldia=ROUND((salant+deb-hab),2)
                    @ fila,75 SAY saldia PICT "@E 9,999,999.99"
                    fila=fila+1
                    suming=ROUND((salant+deb),2)
                    sumegr=ROUND((saldia+hab),2)
                    @ fila,01 SAY "Sumas Iguales .........:"
                    @ fila,26 SAY suming PICT "@E 9,999,999.99"
                    @ fila,50 SAY "Sumas Iguales .........:"
                    @ fila,75 SAY sumegr PICT "@E 9,999,999.99"
                    EJECT
                    *ENDPRN(,,9,,30)
                    ENDPRN()
                    RESTORE SCREEN FROM caja90
                    SET DELETED ON
                    RETURN
                ENDIF
            ENDIF
        ENDDO
    ENDDO
ENDDO
@ 18,46 CLEAR TO 20,71
RETURN

**************************

PROCEDURE lstcaja2

SAVE SCREEN TO caja90
DO WHILE .T.
    fech=DATE()
    @ 09,27 TO 11,58 DOUBLE
    @ 10,29 SAY "FECHA MOVIMIENTO :" GET fech
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM caja90
        @ 09,27 CLEAR TO 11,77
        RETURN
    ENDIF
    SELE 1
    SET ORDER TO 2
    SEEK DTOS(fech)
    IF EOF()
        err_msg(23,01,'!!! SIN CARGAS PARA ESTA FECHA [OPRIMA UNA TECLA] !!!',0)
        LOOP
    ELSE
        EXIT
    ENDIF
ENDDO
tmp:= GetNomDbfAux("CAJ")
Copy To (tmp) While fecha==fech
Use (tmp) New
Index On codigo to (left(tmp,8))
Go top
nArea:= Select()
STORE 1 TO hoja
STARTPRN()
tdebe:= thaber:= 0
DO WHILE !Eof()
    if hoja==1 .or. prow()>60
       if hoja>1
          eject
       endif
       ? nExpande("           PLANILLA DE TESORERIA ")
       ? nExpande(EMPRESA)
       ?
       ? "Fecha de Emision :"+DTOC(DATE())
       ? "Fecha de Caja :"+DTOC(fech)
       ? Space(50)+"N§ HOJA :"+STR(hoja++,2)
       ? REPLICATE("-",80)
       SetComp(.t.)
       ? "Cod.  D e s c r i p c i o n          D E B E      H A B E R      NOTA EXPLICATIVA      "
       SetComp(.f.)
       ? REPLICATE("-",80)
    endif
    Select tab_caja
    Set Order To 1
    IF dbSeek(STR((nArea)->codigo,3),.f.)
       Acu:= Acu_Dia
    else
       Acu:= .f.
    endif
    xconce:=Concepto
    Select (nArea)
    if Acu
       codAnt:= codigo
       xDebe:= xHaber:= 0
       While !Eof() .and. codigo==codAnt
          xDebe+=Debe
          xHaber+=Haber
          mNota:= Nota
          Skip
       EndDo
    Else
       xDebe:= Debe
       xHaber:= Haber
       codAnt:= Codigo
       mNota:= Nota
       Skip
    EndIf
    SetComp(.t.)
    ? STR(codAnt,3)+'-'+xConce+"   "+Transform(xdebe,"@E 9,999,999.99")+"   "+Transform(xHaber,"@E 9,999,999.99")+"  "+if(acu,"",mNota)
    SetComp(.f.)
    tDebe+=xDebe
    tHaber+=xHaber
EndDo
SELE 3
SET ORDER TO 1
dbSEEK(DTOS(fech),.t.)
SKIP-1
salant=ROUND((saldoaldia),2)
saldia=ROUND((salant+tdebe-thaber),2)
suming=ROUND((salant+tdebe),2)
sumegr=ROUND((saldia+thaber),2)
? REPLICATE("-",80)
? "Total ingresos del Dia :"+Transform(tdebe,"@E 9,999,999.99") +"³ Total Egresos del Dia :"+Transform(tHaber,"@E 9,999,999.99")
? "Saldo Anterior ........:"+Transform(salant,"@E 9,999,999.99")+"³ Saldo del Dia ........:"+Transform(saldia,"@E 9,999,999.99")
? "Sumas Iguales .........:"+Transform(suming,"@E 9,999,999.99")+"³ Sumas Iguales ........:"+Transform(sumegr,"@E 9,999,999.99")
EJECT
ENDPRN()
Select (nArea)
nUse()
FErase(tmp)
FErase(left(tmp,8)+'.ntx')
Select 1
RESTORE SCREEN FROM caja90
SET DELETED ON
RETURN

***************************

PROCEDURE lstmayor

fecha_1=Date()
fecha_2=Date()
DO mayori
RETURN

****************************

PROCEDURE mayori
local palo

De:=Ha:=0
SAVE SCREEN TO palo
Codi:=0
@ 11,2 CLEAR TO 16,65
@ 11,2 TO 16,65
@ 12,03 SAY "C¢digo de la Cuenta  :" GET codi PICT "999" VALID VERCAJA(@codi)
@ 13,03 SAY "DESDE FECHA          :" GET fecha_1 Valid !empty(fecha_1)
@ 14,03 SAY "HASTA FECHA          :" GET fecha_2 Valid fecha_2>=fecha_1
READ
Nrocta:=Codi
IF LASTKEY()=27
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
SELE 2
SET ORDER TO 1
SEEK STR(nrocta,3)
IF EOF()
    err_msg(23,23,'CUENTA INEXISTENTE <OPRIMA UNA TECLA>',0)
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
fila=01
StartPrn()
SELE 1
SET ORDER TO 1
SEEK STR(nrocta,3)
STORE 1+fila to fila
STORE 0 to tala,salga,salult
DO WHILE fecha<fecha_1 .AND. codigo=nrocta
    salult=salult-debe+haber
    SKIP
ENDDO
saldo=salult
SELE 1
SET ORDER TO 1
SEEK STR(nrocta,3)
STORE 0 TO tolo,pri
DO WHILE tolo=0
    @ fila,12 SAY CHR(18)+CHR(14)+" >> L I B R O   M A Y O R <<"
    fila=fila+2
    @ fila,01 SAY CHR(18)+"Empresa :"+EMPRESA
    @ fila,40 SAY "Fechas :"
    @ fila,49 SAY DTOC(fecha_1)+" AL "+DTOC(fecha_2)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,10 SAY "CUENTA ->"
    @ fila,25 SAY CHR(15)+CHR(14)+STR(b->codigo,3)+" - "+b->concepto+CHR(20)+CHR(18)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,00 SAY chr(15)+"Dia Mes A¤o               Nota Explicativa   "
    @ fila,75 SAY"     Debe        Haber       Saldo "+chr(18)
    fila=fila+1
    @ fila,00 SAY REPLI("-",80)
    fila=fila+2
    IF pri=0
        setComp(.t.)
        @ fila,50 SAY "SALDO ULTIMA MAYORIZACION AL "+DTOC(fecha_1-1)+" INCLUSIVE"+" "+Transform(salult,"@E 9,999,999.99")
        setComp(.f.)
        ?
        fila=fila+1
        pri=1
    ENDIF
    tala=0
    DO WHILE tala=0
        IF codigo=nrocta .AND. (fecha>=fecha_1 .AND. fecha<=fecha_2)
            STORE (saldo+haber-debe) to saldo
            setComp(.t.)
            ? DTOC(fecha)+"   "+nota+" "+Transform(haber,"@E 9,999,999.99")+" "+Transform(debe,"@E 9,999,999.99")+" "+Transform(saldo,"@E 9,999,999.99")
            setComp(.f.)
            de=de+debe
            ha=ha+haber
            fila=fila+1
            IF fila>67
                fila=1
                tala=1
            ENDIF
        ENDIF
        SELE 1
        SKIP
        IF EOF() .OR. codigo<>nrocta
            STORE 1 TO tolo,tala
            @ fila,00 SAY REPLI("=",80)
            fila=fila+1
            setComp(.t.)
            @ fila,72 SAY transform(ha,"@E 9,999,999.99")+" "+Transform(De,"@E 9,999,999.99")+" "+Transform(ha-de,"@E 9,999,999.99")
            setComp(.f.)
            fila=fila+1
            Eject
            EndPrn(,,11,,10)
        ELSE
            LOOP
        ENDIF
    ENDDO
ENDDO
RESTORE SCREEN FROM palo
RETURN

***************************

PROCEDURE lstmayor2

local palo
fecha_1=Date()
fecha_2=Date()
De:=Ha:=0
SAVE SCREEN TO palo
Codi:=0
@ 11,2 CLEAR TO 16,65
@ 11,2 TO 16,65
@ 12,03 SAY "C¢digo de la Cuenta  :" GET codi PICT "999" VALID VERCAJA(@codi)
@ 13,03 SAY "DESDE FECHA          :" GET fecha_1 Valid !empty(fecha_1)
@ 14,03 SAY "HASTA FECHA          :" GET fecha_2 Valid fecha_2>=fecha_1
READ
Nrocta:=Codi
IF LASTKEY()=27
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
SELE 2
SET ORDER TO 1
DbSEEK(STR(nrocta,3),.F.)
IF EOF()
    err_msg(23,23,'CUENTA INEXISTENTE <OPRIMA UNA TECLA>',0)
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
fila=01
StartPrn()
SELE 1
SET ORDER TO 6
SEEK STR(nrocta,3)
STORE 1+fila to fila
STORE 0 to tala,salga,salult
DO WHILE fechaAcre<fecha_1 .AND. codigo=nrocta
    salult=salult-debe+haber
    SKIP
ENDDO
saldo=salult
SELE 1
SET ORDER TO 6
SEEK STR(nrocta,3)
STORE 0 TO tolo,pri
DO WHILE tolo=0
    @ fila,0 SAY CHR(18)+CHR(14)+"CUENTA CORRIENTE BANCARIA"
    fila=fila+2
    @ fila,01 SAY CHR(18)+"Empresa :"+EMPRESA
    @ fila,40 SAY "Fechas :"
    @ fila,49 SAY DTOC(fecha_1)+" AL "+DTOC(fecha_2)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,10 SAY "CUENTA ->"
    @ fila,25 SAY CHR(15)+CHR(14)+STR(b->codigo,3)+" - "+b->concepto+CHR(20)+CHR(18)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,00 SAY chr(15)+"Dia Mes A¤o               Nota Explicativa   "
    @ fila,75 SAY"     Debe        Haber       Saldo "+chr(18)
    fila=fila+1
    @ fila,00 SAY REPLI("-",80)
    fila=fila+2
    IF pri=0
        setComp(.t.)
        @ fila,50 SAY "SALDO ULTIMA MAYORIZACION AL "+DTOC(fecha_1-1)+" INCLUSIVE"+" "+Transform(salult,"@E 9,999,999.99")
        setComp(.f.)
        ?
        fila=fila+1
        pri=1
    ENDIF
    tala=0
    DO WHILE tala=0
        IF codigo=nrocta .AND. (fechaAcre>=fecha_1 .AND. fechaAcre<=fecha_2)
            STORE (saldo+haber-debe) to saldo
            setComp(.t.)
            ? DTOC(fechaAcre)+"   "+nota+" "+Transform(haber,"@E 9,999,999.99")+" "+Transform(debe,"@E 9,999,999.99")+" "+Transform(saldo,"@E 9,999,999.99")
            setComp(.f.)
            de=de+debe
            ha=ha+haber
            fila=fila+1
            IF fila>67
                fila=1
                tala=1
            ENDIF
        ENDIF
        SELE 1
        SKIP
        IF EOF() .OR. codigo<>nrocta
            STORE 1 TO tolo,tala
            Fila++
            @ fila,00 SAY REPLI("=",80)
            Fila++
            SetComp(.t.)
            @ fila,72 SAY transform(ha,"@E 9,999,999.99")+" "+Transform(De,"@E 9,999,999.99")+" "+Transform(ha-de,"@E 9,999,999.99")
            setComp(.f.)
            fila=fila+1
            Eject
            EndPrn(,,11,,10)
        ELSE
            LOOP
        ENDIF
    ENDDO
ENDDO
RESTORE SCREEN FROM palo
RETURN

***************************

PROCEDURE lstmayor3

local palo
fecha_1=Date()
fecha_2=Date()
De:=Ha:=0
SAVE SCREEN TO palo
Codi:=0
@ 10,2 CLEAR TO 16,65
@ 10,2 TO 16,65
@ 11,03 SAY "Conciliaci¢n Cuenta/C. Bancaia"
@ 12,03 SAY "C¢digo de la Cuenta  :" GET codi Pict "999" VALID VerCaja(@codi)
@ 13,03 SAY "Desde Fecha          :" GET fecha_1 Valid !empty(fecha_1)
@ 14,03 SAY "Hasta Fecha          :" GET fecha_2 Valid fecha_2>=fecha_1
READ
Nrocta:=Codi
IF LASTKEY()=27
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
SELE 2
SET ORDER TO 1
DbSEEK(STR(nrocta,3),.F.)
IF EOF()
    err_msg(23,23,'CUENTA INEXISTENTE <OPRIMA UNA TECLA>',0)
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
fila=01
StartPrn()
SELE 1
SET ORDER TO 6
SEEK STR(nrocta,3)
STORE 1+fila to fila
STORE 0 to tala,salga,salult
DO WHILE fechaAcre<fecha_1 .AND. codigo=nrocta
  If Concilia="S"
    salult=salult-debe+haber
  Endif
  SKIP
ENDDO
saldo=salult
SELE 1
SET ORDER TO 6
SEEK STR(nrocta,3)
STORE 0 TO tolo,pri
DO WHILE tolo=0
    @ fila,0 SAY CHR(18)+CHR(14)+"CONCILIACION CUENTA CORRIENTE BANCARIA"
    fila=fila+2
    @ fila,01 SAY CHR(18)+"Empresa :"+EMPRESA
    @ fila,40 SAY "Fechas :"
    @ fila,49 SAY DTOC(fecha_1)+" AL "+DTOC(fecha_2)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,10 SAY "CUENTA ->"
    @ fila,25 SAY CHR(15)+CHR(14)+STR(b->codigo,3)+" - "+b->concepto+CHR(20)+CHR(18)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,00 SAY chr(15)+"Dia Mes A¤o               Nota Explicativa   "
    @ fila,75 SAY"     Debe        Haber       Saldo "+chr(18)
    fila=fila+1
    @ fila,00 SAY REPLI("-",80)
    fila=fila+2
    IF pri=0
        setComp(.t.)
        @ fila,50 SAY "SALDO ULTIMA MAYORIZACION AL "+DTOC(fecha_1-1)+" INCLUSIVE"+" "+Transform(salult,"@E 9,999,999.99")
        setComp(.f.)
        ?
        fila=fila+1
        pri=1
    ENDIF
    tala=0
    DO WHILE tala=0
        IF codigo=nrocta .AND. (fechaAcre>=fecha_1 .AND. fechaAcre<=fecha_2) .And. Concilia="S"
            STORE (saldo+haber-debe) to saldo
            setComp(.t.)
            ? DTOC(fechaAcre)+"  "+nota+" "+Transform(haber,"@E 9,999,999.99")+" "+Transform(debe,"@E 9,999,999.99")+" "+Transform(saldo,"@E 9,999,999.99")+" û"
            setComp(.f.)
            de=de+debe
            ha=ha+haber
            fila=fila+1
            IF fila>67
                fila=1
                tala=1
            ENDIF
        ENDIF
        SELE 1
        SKIP
        IF EOF() .OR. codigo<>nrocta
            STORE 1 TO tolo,tala
            Fila++
            @ fila,00 SAY REPLI("=",80)
            Fila++
            SetComp(.t.)
            @ fila,72 SAY transform(ha,"@E 9,999,999.99")+" "+Transform(De,"@E 9,999,999.99")+" "+Transform(ha-de,"@E 9,999,999.99")
            setComp(.f.)
            fila=fila+1
            Eject
            EndPrn(,,11,,10)
        ELSE
            LOOP
        ENDIF
    ENDDO
ENDDO
RESTORE SCREEN FROM palo
RETURN

*******************************

PROCEDURE lstsubin

SAVE SCREEN TO estcaja
STORE 0 TO a1,a2,a3,a4,a5,a6,a7,a8,a9,a10,a11,a12,a13,a14,a15,a16,a17,a18
STORE 0 TO a19,a20,a21,a22,a23,a24,a25,a26,a27,a28,a29,a30,a31,ttotal,hoja,Linea
IF egr=0
    SET COLOR TO /W
    @ 10,12 SAY " EGRESOS "
    SET COLOR TO
ENDIF
DO WHILE .T.
   @ 12,05 CLEAR TO 16,28
   @ 12,05 TO 16,28 DOUBLE
   Fec:=Fec1:=Date()
   @ 13,07 SAY "Desde Fecha:" GET fec
   @ 15,07 SAY "Hasta Fecha:" GET fec1
   READ
   IF LASTKEY()=27
      RESTORE SCREEN FROM estcaja
      RETURN
   ENDIF
   DO procsub
   SET COLOR TO
   tecla=" "
   startprn()
   subdiaing()
   linea=7
   SELE tot_ineg
   SET ORDER TO 1
   GO TOP
   DO WHILE !EOF()
        IF linea>60
            subdiaing()
            linea=7
        ENDIF
        linea=linea+1
        @ linea,00 SAY CHR(18)+REPLI(".",133)
        linea=linea+1
        @ linea,00 SAY CHR(15)
        SELE tab_caja
        SET ORDER TO 1
        SEEK STR(tot_ineg->codigo,3)
        @ linea,00 SAY STR(codigo,3)+"-"+concepto
        SELE tot_ineg
        @ linea,038 SAY uno                 PICT "@E 9,999,999.99"
        @ linea,054 SAY dos                 PICT "@E 9,999,999.99"
        @ linea,070 SAY tres                PICT "@E 9,999,999.99"
        @ linea,086 SAY cuatro              PICT "@E 9,999,999.99"
        @ linea,102 SAY cinco               PICT "@E 9,999,999.99"
        @ linea,118 SAY seis                PICT "@E 9,999,999.99"
        @ linea,134 SAY siete               PICT "@E 9,999,999.99"
        @ linea,150 SAY ocho                PICT "@E 9,999,999.99"
        @ linea,166 SAY nueve               PICT "@E 9,999,999.99"
        @ linea,182 SAY diez                PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,038 SAY once                PICT "@E 9,999,999.99"
        @ linea,054 SAY doce                PICT "@E 9,999,999.99"
        @ linea,070 SAY trece               PICT "@E 9,999,999.99"
        @ linea,086 SAY catorce             PICT "@E 9,999,999.99"
        @ linea,102 SAY quince              PICT "@E 9,999,999.99"
        @ linea,118 SAY diesiseis           PICT "@E 9,999,999.99"
        @ linea,134 SAY diesisiete          PICT "@E 9,999,999.99"
        @ linea,150 SAY diesiocho           PICT "@E 9,999,999.99"
        @ linea,166 SAY diesinueve          PICT "@E 9,999,999.99"
        @ linea,182 SAY veinte              PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,038 SAY veintiuno           PICT "@E 9,999,999.99"
        @ linea,054 SAY veintidos           PICT "@E 9,999,999.99"
        @ linea,070 SAY veintitres          PICT "@E 9,999,999.99"
        @ linea,086 SAY veinticuat          PICT "@E 9,999,999.99"
        @ linea,102 SAY veinticinc          PICT "@E 9,999,999.99"
        @ linea,118 SAY veintiseis          PICT "@E 9,999,999.99"
        @ linea,134 SAY veintisiet          PICT "@E 9,999,999.99"
        @ linea,150 SAY veintiocho          PICT "@E 9,999,999.99"
        @ linea,166 SAY veintinuev          PICT "@E 9,999,999.99"
        @ linea,182 SAY treinta             PICT "@E 9,999,999.99"
        @ linea,198 SAY treintaiun          PICT "@E 9,999,999.99"
        a1=a1+uno
        a2=a2+dos
        a3=a3+tres
        a4=a4+cuatro
        a5=a5+cinco
        a6=a6+seis
        a7=a7+siete
        a8=a8+ocho
        a9=a9+nueve
        a10=a10+diez
        a11=a11+once
        a12=a12+doce
        a13=a13+trece
        a14=a14+catorce
        a15=a15+quince
        a16=a16+diesiseis
        a17=a17+diesisiete
        a18=a18+diesiocho
        a19=a19+diesinueve
        a20=a20+veinte
        a21=a21+veintiuno
        a22=a22+veintidos
        a23=a23+veintitres
        a24=a24+veinticuat
        a25=a25+veinticinc
        a26=a26+veintiseis
        a27=a27+veintisiet
        a28=a28+veintiocho
        a29=a29+veintinuev
        a30=a30+treinta
        a31=a31+treintaiun
        tt=uno+dos+tres+cuatro+cinco+seis+siete+ocho+nueve+diez
        aa=once+doce+trece+catorce+quince+diesiseis+diesisiete+diesiocho+diesinueve+veinte
        cc=veintiuno+veintidos+veintitres+veinticuat+veinticinc+veintiseis+veintisiet+veintiocho+veintinuev+treinta+treintaiun
        ttotal=tt+aa+cc
        @ linea,215 SAY ttotal              PICT "@E 9,999,999.99"
        SKIP
    ENDDO
    linea=linea+1
    @ linea,00 SAY CHR(18)+REPLI(".",133)
    linea=linea+1
    IF linea>60
        subdiaing()
        linea=7
    ENDIF
    @ linea,000 SAY CHR(15)
    @ linea,000 SAY "TOTALES GENERALES "
    @ linea,038 SAY a1                  PICT "@E 9,999,999.99"
    @ linea,054 SAY a2                  PICT "@E 9,999,999.99"
    @ linea,070 SAY a3                  PICT "@E 9,999,999.99"
    @ linea,086 SAY a4                  PICT "@E 9,999,999.99"
    @ linea,102 SAY a5                  PICT "@E 9,999,999.99"
    @ linea,118 SAY a6                  PICT "@E 9,999,999.99"
    @ linea,134 SAY a7                  PICT "@E 9,999,999.99"
    @ linea,150 SAY a8                  PICT "@E 9,999,999.99"
    @ linea,166 SAY a9                  PICT "@E 9,999,999.99"
    @ linea,182 SAY a10                 PICT "@E 9,999,999.99"
    linea=linea+1
    @ linea,038 SAY a11                 PICT "@E 9,999,999.99"
    @ linea,054 SAY a12                 PICT "@E 9,999,999.99"
    @ linea,070 SAY a13                 PICT "@E 9,999,999.99"
    @ linea,086 SAY a14                 PICT "@E 9,999,999.99"
    @ linea,102 SAY a15                 PICT "@E 9,999,999.99"
    @ linea,118 SAY a16                 PICT "@E 9,999,999.99"
    @ linea,134 SAY a17                 PICT "@E 9,999,999.99"
    @ linea,150 SAY a18                 PICT "@E 9,999,999.99"
    @ linea,166 SAY a19                 PICT "@E 9,999,999.99"
    @ linea,182 SAY a20                 PICT "@E 9,999,999.99"
    linea=linea+1
    @ linea,038 SAY a21                 PICT "@E 9,999,999.99"
    @ linea,054 SAY a22                 PICT "@E 9,999,999.99"
    @ linea,070 SAY a23                 PICT "@E 9,999,999.99"
    @ linea,086 SAY a24                 PICT "@E 9,999,999.99"
    @ linea,102 SAY a25                 PICT "@E 9,999,999.99"
    @ linea,118 SAY a26                 PICT "@E 9,999,999.99"
    @ linea,134 SAY a27                 PICT "@E 9,999,999.99"
    @ linea,150 SAY a28                 PICT "@E 9,999,999.99"
    @ linea,166 SAY a29                 PICT "@E 9,999,999.99"
    @ linea,182 SAY a30                 PICT "@E 9,999,999.99"
    @ linea,198 SAY a31                 PICT "@E 9,999,999.99"
    tt=a1+a2+a3+a4+a5+a6+a7+a8+a9+a10+a11+a12+a13+a14+a15+a16+a17+a18+a19+a20
    aa=a21+a22+a23+a24+a25+a26+a27+a28+a29+a30+a31
    ttotal=tt+aa
    @ linea,215 SAY ttotal              PICT "@E 9,999,999.99"
    linea=linea+1
    @ linea,00 SAY CHR(18)+REPLI(".",133)
    linea=linea+1
    EXIT
ENDDO
linea=linea+1
eject
endprn()
RESTORE SCREEN FROM estcaja
RETURN

***********************
PROCEDURE subdiaing

hoja=hoja+1
@ 00,00 SAY CHR(18)
IF ingr=0
    @ 00,018 SAY CHR(14)+">> S U B - D I A R I O     I N G R E S O S  <<"+CHR(18)
ELSE
    IF egr=0
        @ 00,018 SAY CHR(14)+">> S U B - D I A R I O     E G R E S O S    <<"+CHR(18)
    ENDIF
ENDIF
@ 02,000 SAY CHR(14)+CHR(15)+EMPRESA+CHR(18)+CHR(20)
@ 02,115 SAY "HOJA: "+STR(hoja,2)
@ 03,000 SAY "Contabilizado desde "+chr(14)+chr(15)+DTOC(fec)+CHR(18)+CHR(20)+" hasta "+chr(14)+chr(15)+DTOC(fec1)
@ 03,055 SAY "PERIODO : "+SUBSTR(DTOC(fec),4,2)+"/"+SUBSTR(DTOC(fec),7,2)
@ 03,097 SAY CHR(18)+CHR(20)+"FECHA DE EMISION : "+DTOC(DATE())
@ 04,000 SAY REPLI(".",133)
@ 05,000 SAY "CUENTAS/DIAS                1        2        3         4        5        6         7        8         9       10                    "
@ 06,000 SAY "                           11       12       13        14       15       16        17       18        19       20                    "
@ 07,000 SAY "                           21       22       23        24       25       26        27       28        29       30        31    TOTAL "
RETURN

***************************
PROCEDURE procsub

feca=fec
SELE 2
SET ORDER TO 2
GO TOP
DO WHILE .T.
     SELE car_caja
     SET ORDER TO 3
     dbSEEK(STR(tab_caja->codigo,3)+DTOS(feca),.f.)
     imp=0
     cod=tab_caja->codigo
     DO WHILE codigo=cod .AND. fecha=feca .AND. !EOF()
         IF ingr=0
             imp=imp+car_Caja->debe
         ELSE
             IF egr=0
                 imp=imp+car_Caja->haber
             ENDIF
         ENDIF
         SELE Car_caja
         SKIP
     ENDDO
     IF imp#0    && .AND. !EOF()
         SELE tot_ineg
         SET ORDER TO 1
         dbSEEK(STR(tab_caja->codigo,3),.F.)
         IF EOF()
             ndbappend()
             REPLA codigo WITH tab_caja->codigo
             COMMIT
             unlock
         ENDIF
         SELE tot_ineg
         nRLock()
         DO CASE
             CASE DAY(feca)=1
                 REPLA uno WITH uno+imp
             CASE DAY(feca)=2
                 REPLA dos WITH dos+imp
             CASE DAY(feca)=3
                 REPLA tres WITH tres+imp
             CASE DAY(feca)=4
                 REPLA cuatro WITH cuatro+imp
             CASE DAY(feca)=5
                 REPLA cinco WITH cinco+imp
             CASE DAY(feca)=6
                 REPLA seis WITH seis+imp
             CASE DAY(feca)=7
                 REPLA siete WITH siete+imp
             CASE DAY(feca)=8
                 REPLA ocho WITH ocho+imp
             CASE DAY(feca)=9
                 REPLA nueve WITH nueve+imp
             CASE DAY(feca)=10
                 REPLA diez WITH diez+imp
             CASE DAY(feca)=11
                 REPLA once WITH once+imp
             CASE DAY(feca)=12
                 REPLA doce WITH doce+imp
             CASE DAY(feca)=13
                 REPLA trece WITH trece+imp
             CASE DAY(feca)=14
                 REPLA catorce WITH catorce+imp
             CASE DAY(feca)=15
                 REPLA quince WITH quince+imp
             CASE DAY(feca)=16
                 REPLA diesiseis WITH diesiseis+imp
             CASE DAY(feca)=17
                 REPLA diesisiete WITH diesisiete+imp
             CASE DAY(feca)=18
                 REPLA diesiocho WITH diesiocho+imp
             CASE DAY(feca)=19
                 REPLA diesinueve WITH diesinueve+imp
             CASE DAY(feca)=20
                 REPLA veinte WITH veinte+imp
             CASE DAY(feca)=21
                 REPLA veintiuno WITH veintiuno+imp
             CASE DAY(feca)=22
                 REPLA veintidos WITH veintidos+imp
             CASE DAY(feca)=23
                 REPLA veintitres WITH veintitres+imp
             CASE DAY(feca)=24
                 REPLA veinticuat WITH veinticuat+imp
             CASE DAY(feca)=25
                 REPLA veinticinc WITH veinticinc+imp
             CASE DAY(feca)=26
                 REPLA veintiseis WITH veintiseis+imp
             CASE DAY(feca)=27
                 REPLA veintisiet WITH veintisiet+imp
             CASE DAY(feca)=28
                 REPLA veintiocho WITH veintiocho+imp
             CASE DAY(feca)=29
                 REPLA veintinuev WITH veintinuev+imp
             CASE DAY(feca)=30
                 REPLA treinta WITH treinta+imp
             CASE DAY(feca)=31
                 REPLA treintaiun WITH treintaiun+imp
             COMMIT
             unlock
         ENDCASE
     ENDIF
     feca=feca+1
     IF feca>fec1
         SELE tab_caja
         SKIP
         IF EOF()
             EXIT
         ELSE
             feca=fec
             ttotal=0
         ENDIF
     ENDIF
ENDDO
RETURN

*****************************
PROCEDURE chequester

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

DO WHILE .T.
    pc1= 1
    DO RECU WITH 09,60,17,77
    @ 10,62 PROMPT ' ALTA CHEQUES '
    @ 11,62 PROMPT ' CONSULTA     '
    @ 12,62 PROMPT ' LISTADOS     '
    @ 13,62 PROMPT ' MODIFICACION '
    @ 14,62 PROMPT ' DEPOSITOS    '
    @ 15,62 PROMPT ' DEVUELTOS    '
    @ 16,62 PROMPT ' CAMBIO CHEQ. '
    MENU TO pc1
    IF LASTKEY()=27
        close database
        Restore Screen From Buf
        EXIT
    ENDIF
    DO CASE
        CASE pc1= 1
            DO cargacheq
        CASE pc1= 2
            cons=1
            DO armado
            cons=0
        CASE pc1= 3
            list=1
            DO armado1
            list=0
        CASE pc1= 4
            SET CONFIRM ON
            SAVE SCREEN
            DO RECU WITH 10,35,12,56
            clav="    "
            SET COLOR TO W/N,N/N
            @ 11,36 SAY "Clave Ingreso :" GET clav PICT "@!"
            READ
            RESTORE SCREEN
            SET COLOR TO
            IF LASTKEY()=27
                LOOP
            ENDIF
            IF clav="4554"
                DO MODICHEQ
            ELSE
                @ 12,43 CLEAR TO 14,65
                LOOP
            ENDIF
        CASE pc1= 5
            SET CONFIRM ON
            SAVE SCREEN
            DO RECU WITH 10,35,12,56
            clav="    "
            SET COLOR TO W/N,N/N
            @ 11,36 SAY "Clave Ingreso :" GET clav PICT "@!"
            READ
            RESTORE SCREEN
            SET COLOR TO
            IF LASTKEY()=27
                LOOP
            ENDIF
            IF clav="0000"
                DO cargadep
            ELSE
                @ 12,43 CLEAR TO 14,65
                LOOP
            ENDIF
        CASE pc1= 6
            SET CONFIRM ON
            SAVE SCREEN
            DO RECU WITH 10,35,12,58
            clav="    "
            SET COLOR TO W/N,N/N
            @ 11,36 SAY "Clave Ingreso :" GET clav PICT "@!"
            READ
            RESTORE SCREEN
            SET COLOR TO
            IF LASTKEY()=27
                LOOP
            ENDIF
            IF clav="1212"
                DO cargadev
            ELSE
                @ 12,43 CLEAR TO 14,65
                LOOP
            ENDIF
        CASE pc1= 7
            SET CONFIRM ON
            SAVE SCREEN
            DO RECU WITH 10,35,12,58
            clav="      "
            SET COLOR TO W/N,N/N
            @ 11,36 SAY "Clave Ingreso :" GET clav PICT "@!"
            READ
            RESTORE SCREEN
            SET COLOR TO
            IF LASTKEY()=27
                LOOP
            ENDIF
            IF clav="CAMBIO"
                CAMBIO()
            ELSE
                @ 10,35 CLEAR TO 12,58
                LOOP
            ENDIF
    ENDCASE
ENDDO
RETURN

***************************

PROCEDURE cargacheq

SAVE SCREEN TO BUF2
CHE = Left(GETNOMDBFAUX("CHT"),8)
creache1(11,CHE)
ZAP
FOR F=1 TO 50
  ndbAPPEND()
NEXT
FEC1=DATE()
DO RECU WITH 9,26,11,53
@ 10,27 SAY "FECHA DE CARGA:" GET FEC1
READ
IF LASTKEY()=27
    RESTORE SCREEN FROM buf2
ENDIF
IF !CARGAC()
  Select 11
  nUse()
  FErase(Che+'.dbf')
  RETURN
ENDIF
PO=1
DO RECU WITH 12,19,15,58
@ 13,23 SAY "  CONFIRMA LA CARGA DE CHEQUES? "
@ 14,33 PROMPT "  SI  "
@ 14,42 PROMPT "  NO  "
MENU TO PO
RESTORE SCREEN FROM BUF2
IF PO=2 .OR. LASTKEY()=27
  Select 11
  nUse()
  FErase(Che+'.dbf')
  RETURN
ENDIF
SELECT 11
DELETE ALL FOR importe_ch=0
GO TOP
DO WHILE !Eof()
  SELECT CHEQ_TER
  NDBAPPEND()
  REPLA cliente WITH &CHE->cliente,;
        nrocheque WITH &CHE->nrocheque,;
        codbanco WITH &CHE->codbanco,;
        vtocheque WITH &CHE->vtocheque,;
        cond_cheq WITH &CHE->cond_cheq,;
        importe_ch WITH &CHE->importe_ch,;
        fechacarga WITH FEC1
        UNLOCK
  Select tab_caja
  Set Order to 1
  if dbSeek(str(__ctachqter,3),.f.)
     acu:= acu_dia
     if !acu
        nNota:= "COBRO CH/3§:"+&CHE->NROCHEQUE+'-'+&CHE->CODBANCO+'-'+str(&CHE->CLIENTE)
     else
        nNota:= "CHEQUES DE TERCEROS DIA:"+DTOC(FEC1)
     endif
     ActuCaja(__ctachqter,fec1,0,&CHE->importe_ch,nNota,0,0,.F.,.F.)
  else
     Error("PROBLEMAS CON CHEQUES:"+&CHE->NROCHEQUE,"VERIFIQUE!!!")
  endif
  SELECT 11
  SKIP
ENDDO  
COMMIT
RESTORE SCREEN FROM BUF2
Select 11
nUse()
FErase(Che+'.dbf')
RETURN
  
FUNCTION CARGAC()

NOMBRE=LEFT(CHE,8)
SELECT (NOMBRE)
GO TOP
TCHEQUE=0
SAVE SCREEN TO BUF
ZX=9
ZY=0
ZW=16
ZZ=79
ZTAM=6
PIC="999999.99"
DECLARE ZCAMPOS[9]
ZCAMPOS[1]="CODBANCO"
ZCAMPOS[2]="NOMBANCO"
ZCAMPOS[3]="CLIENTE"
ZCAMPOS[4]="NROCHEQUE"
ZCAMPOS[5]="VTOCHEQUE"
ZCAMPOS[6]="COND_CHEQ"
ZCAMPOS[7]="IMPORTE_CH"
ZCAMPOS[8]="IMPORTE_CH"
ZCAMPOS[8]="NROFACTURA"
DECLARE ZDESCRI[9]
ZDESCRI[1]="Cod"
ZDESCRI[2]="Nombre Banco"
ZDESCRI[3]="Clie"
ZDESCRI[4]="N£m. Cheque"
ZDESCRI[5]="Fecha"
ZDESCRI[6]="T"
ZDESCRI[7]="Importe"
ZDESCRI[8]="Factura"

DECLARE ZTIPO[9]
ZTIPO[1]="999"
ZTIPO[2]="XXXXXXXXXXXXXXXX"
ZTIPO[3]="99999999"
ZTIPO[4]="XXXXXXXXXX"
ZTIPO[5]="99/99/9999"
ZTIPO[6]="9"
ZTIPO[7]="999999.99"
ZTIPO[8]="X9999999"
DO CHEQUEDB WITH ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF

*************************

PROCEDURE CHEQUEDB
PARAMETERS X,Y,W,Z,CCAMPOS,DDESCRI,TIPO,TAM
LOCAL xx, yy

SP:= '³'
SIGO=.T.
@ 23,3 SAY "        DELETE: Borra Item.                         ESC: Finaliza.  "
@ X,Y TO W,Z DOUBLE
@ W+1,Z-20 CLEAR TO W+4,Z
@ W+1,Z-20 TO W+4,Z DOUBLE
@ W+2,Z-19 SAY "TOTAL:"
@ W+3,Z-19 SAY "DIAS :"
SET KEY 27 TO
KEYBOARD(CHR(19))
DBEDIT(X+1,Y+1,W-1,Z-1,CCAMPOS,"RAFACHEQ",TIPO,DDESCRI)
RETURN

**************************

FUNCTION RAFACHEQ
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE LASTKEY()=19
   DO I2IMPRITOT
CASE LASTKEY()=27       &&  ESCAPE
   SIGO=.F.
   RETURN(0)
CASE LASTKEY()=7        &&  BORRAR
   REPLACE CODBANCO   WITH "   ",;
           NOMBANCO   WITH SPACE(20),;
           CLIENTE    WITH 0,;
           NROCHEQUE  WITH SPACE(10),;
           VTOCHEQUE  WITH CTOD("  /  /  "),;
           COND_CHEQ  WITH " ",;
           IMPORTE_CH WITH 0,;
           NROFACTURA WITH SPACE(8)
   KEYBOARD(CHR(19))
   DO I2IMPRITOT       &&   CALCULA Y MUESTRA TOTAL
   RETURN(2)
CASE LASTKEY()==32 .OR. ((LASTKEY()>=65 .AND. LASTKEY()<=90) .OR. (LASTKEY()>=97 .AND. LASTKEY()<=122) .OR. LASTKEY()=13 .OR. LASTKEY()=K_INS .OR. (LASTKEY()>=48 .AND. LASTKEY()<=57))

*                            (APRIETO TECLA O ENTER)
*              VERIFICA QUE HACER SEGUN DONDE ESTE (  POS=1 A 7)

   IF POS=1 .AND. CODBANCO="   " .AND. LASTKEY()=13
     SELECT BANCOS
     SET ORDER TO 2
     X=0
     Y=48
     W=16
     Z=78
     TAM=2
     PASO=0
     DECLARE CAMPOS[2]
     CAMPOS[1]="DENOMBANCO"
     CAMPOS[2]="CODBANCO"
     DECLARE DESCRI[2]
     DESCRI[1]="Descripci¢n de Banco"
     DESCRI[2]="C¢digo"
     DECLARE TIPO[2]
     TIPO[1]="XXXXXXXXXXXXXXXXX"
     TIPO[2]="999"
     TIT="¨Nombre? :"
     DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
     ELEC=0
     IF ENCO="SI"
       SET ORDER TO 1
       SELECT (NOMBRE)
       REPLACE CODBANCO WITH BANCOS->CODBANCO
       KEYBOARD(CHR(13))
       BIEN=.T.
     ELSE
       SET ORDER TO 1
       SELECT (NOMBRE)
       REPLACE CODBANCO WITH "   "
     ENDIF
   ENDIF

   IF POS=2
     KEYBOARD(CHR(4))
     RETURN(1)
   ENDIF

   IF POS=4 .AND. EMPTY(VTOCHEQUE)
     REPLACE VTOCHEQUE WITH DATE()
   ENDIF

*                                EDITA CAMPO

   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   DO WHILE .T.
     Sp:= '³'
     @ XX,YY GET &CAMACT VALID VERDOC()
     READ
     IF LASTKEY()=27
       LOOP
     ENDIF
     EXIT
   ENDDO
   SET INTENSITY ON
   SET CURSOR OFF

*                 CONTROLES DESPUES DE LA LECTURA

   IF POS=1                     &&  BUSCA CODIGO
     VARCODBAN=CODBANCO
     SELECT BANCOS
     DBSEEK(VARCODBAN,.F.)
     IF FOUND()
       SELECT (NOMBRE)
       REPLACE CODBANCO WITH VARCODBAN,;
               NOMBANCO WITH BANCOS->DENOMBANCO,;
               CLIENTE    WITH 0,;
               NROCHEQUE  WITH SPACE(10),;
               VTOCHEQUE  WITH CTOD("  /  /  "),;
               COND_CHEQ  WITH " ",;
               IMPORTE_CH WITH 0,;
               NROFACTURA WITH SPACE(8)
       KEYBOARD(CHR(4)+CHR(4))
     ELSE
       SELECT (NOMBRE)
       REPLACE CODBANCO   WITH "   ",;
               NOMBANCO   WITH SPACE(20),;
               CLIENTE    WITH 0,;
               NROCHEQUE  WITH SPACE(10),;
               VTOCHEQUE  WITH CTOD("  /  /  "),;
               COND_CHEQ  WITH " ",;
               IMPORTE_CH WITH 0,;
               NROFACTURA WITH SPACE(8)
       DO I2IMPRITOT
     ENDIF
     RETURN(1)
   ENDIF

   IF POS>=2 .AND. POS<=5
     KEYBOARD(CHR(4))
     RETURN(1)
   ENDIF

   IF POS=3
     VARCODCLI=CODCLI
     SELECT MAE_CLI
     DBSEEK(VARCODCLI,.F.)
     IF FOUND()
       SELECT CHEQ_TER
       KEYBOARD(CHR(4))
     ENDIF
     SELECT CHEQ_TER
     KEYBOARD(CHR(13))
     RETURN(1)
   ENDIF
      
   IF POS=6
     IF COND_CHEQ<'1' .OR. COND_CHEQ>'5'        
       SAVE SCREEN TO CHE1
       DO RECU WITH 10,50,16,67
       TIPOCH=1
       @ 11,51 PROMPT "END.-PORTADOR   "
       @ 12,51 PROMPT "END.-A LA ORDEN "
       @ 13,51 PROMPT "PROP.-PORTADOR  "
       @ 14,51 PROMPT "PROP.-A LA ORDEN"
       @ 15,51 PROMPT "DOCUTOS A COBRAR"
       MENU TO TIPOCH
       RESTORE SCREEN FROM CHE1
       REPLACE COND_CHEQ WITH STR(TIPOCH,1,0)
     ENDIF  
     KEYBOARD(CHR(4))
   ENDIF
   
   IF POS=7
     KEYBOARD(CHR(4))
     RETURN(1)
   ENDIF  

   IF POS=8
     KEYBOARD(CHR(19)+CHR(19)+CHR(19)+CHR(19)+CHR(19)+CHR(19)+CHR(19)+CHR(24)) && VUELVE EL CURSOR
     DO I2IMPRITOT       &&   CALCULA Y MUESTRA TOTAL
     RETURN(1)
   ENDIF

ENDCASE
RETURN(1)

******************

PROCEDURE I2IMPRITOT

C=RECNO()
SUM ALL IMPORTE_CH TO TCHEQUE
TOTALCHEQ=TCHEQUE
GO TOP
CONT=0
DIAS=0
DO WHILE !EOF()
  IF !EMPTY(VTOCHEQUE)
    CONT=CONT+1
    DIAS=DIAS+(VTOCHEQUE-DATE())
  ENDIF
  SKIP
ENDDO
CHEQDIAS=DIAS/CONT    
GO C
A=ROW()
B=COL()
@ 18,Z-10 SAY TOTALCHEQ PICTURE PIC
@ 19,Z-06 SAY CHEQDIAS PICTURE "999.9"
@ A,B SAY ""
RETURN

******************

FUNCTION VERDOC

DO CASE
CASE  POS<>8 .AND. POS<>3 .AND. POS<>4 .AND. POS<>11 .AND. POS<>12
  RETURN(.T.)
CASE POS=3
  zInSitu:=.T.
  Res:=VerCliente(CLIENTE)
  zInSitu:=.F.
  Return(Res)
CASE POS=4
  IF NOMBRE="CHEQ_TER"
    RETURN(.T.)
  ENDIF
  VARCODCHE=NROCHEQUE
  SELECT CHEQ_TER
  SET ORDER TO 2
  DBSEEK(ALLTRIM(VARCODCHE),.F.)
  IF FOUND()
    SELECT (NOMBRE)
    RETURN(.F.)
  ENDIF
  SELECT (NOMBRE)
  RETURN(.T.)
CASE POS=8
  RETURN(.T.)
CASE POS=11
  IF EMPTY(DEPOS_CTA)
    AA=ROW()
    BB=COL()
    SELECT TAB_BANC
    X=0
    Y=38
    W=16
    Z=78
    DECLARE CAMPOS[3]
    CAMPOS[1]="TB_CODIGO"
    CAMPOS[2]="TB_DENOM"
    CAMPOS[3]="TB_CODCAJA"
    DECLARE DESCRI[3]
    DESCRI[1]="N£m. Cuenta"
    DESCRI[2]="Banco"
    DESCRI[3]="Caja"
    DECLARE TIPO[3]
    TIPO[1]="XXXXXXXXXX"
    TIPO[2]="xxxxxxxxxxxxxxxxxxxx"
    TIPO[3]="999"
    TIT="¨N£mero de Cuenta?:"
    DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
    ELEC=0
    @ AA,BB SAY ""
    IF ENCO="SI"
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH TAB_BANC->TB_CODIGO
      RETURN(.T.)
    ELSE
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH SPACE(10)
      KEYBOARD(CHR(4))
      RETURN(.T.)
    ENDIF
  ELSE
    VARNROCUENTA=DEPOS_CTA
    SELECT TAB_BANC
    DBSEEK(VARNROCUENTA,.F.)
    IF FOUND()
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH TAB_BANC->TB_CODIGO
    ELSE
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH SPACE(12)
    ENDIF
    RETURN(.T.)
  ENDIF
CASE POS=12
  IF EMPTY(COD_PROVEE)
    AA=ROW()
    BB=COL()
    SELECT MAE_PROV
    X=0
    Y=38
    W=16
    Z=78
    DECLARE CAMPOS[2]
    CAMPOS[1]="MPR_DENOM"
    CAMPOS[2]="MPR_CODPRO"
    DECLARE DESCRI[2]
    DESCRI[1]="Denominaci¢n"
    DESCRI[2]="C¢digo"
    DECLARE TIPO[2]
    TIPO[1]="xxxxxxxxxxxxxxxxxxxx"
    TIPO[2]="9999"
    TIT="¨Prveedor?:"
    SET ORDER TO 2
    DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
    SET ORDER TO 1
    ELEC=0
    @ AA,BB SAY ""
    IF ENCO="SI"
      SELECT (NOMBRE)
      REPLACE COD_PROVEE WITH MAE_PROV->MPR_CODPRO
      RETURN(.T.)
    ELSE
      SELECT (NOMBRE)
      REPLACE COD_PROVEE WITH 0
      KEYBOARD(CHR(4))
      RETURN(.T.)
    ENDIF
  ELSE
    VARPROV=COD_PROVEE
    SELECT MAE_PROV
    DBSEEK(VARPROV,.F.)
    IF FOUND()
      SELECT (NOMBRE)
      REPLACE COD_PROVEE WITH MAE_PROV->MPR_CODPRO
    ELSE
      SELECT (NOMBRE)
      REPLACE COD_PROVEE WITH 0
    ENDIF
    RETURN(.T.)
  ENDIF
ENDCASE
******************************

PROCEDURE modicheq

CHETMP:= GetNomDbfAux("MDCH")
ASTR:= {}
ASTR:= CHEQ_TER->(DBSTRUCT())
AADD(ASTR,{"RECNO","N",7,0})
DBCREATE(CHETMP,ASTR)
SELE 15
nUse(chetmp,{},.f.)
index on recno to (left(chetmp,8))
SELECT CHEQ_TER
SET ORDER TO 2
GO TOP
TCHEQUE=0
SAVE SCREEN TO BUF
ZX=9
ZY=0
ZW=21
ZZ=79
ZTAM=9
PIC="999999.99"
DECLARE ZCAMPOS[15]
ZCAMPOS[1]="CODBANCO"
ZCAMPOS[2]="FOMBANCO()"
ZCAMPOS[3]="CLIENTE"
ZCAMPOS[4]="NROCHEQUE"
ZCAMPOS[5]="VTOCHEQUE"
ZCAMPOS[6]="COND_CHEQ"
ZCAMPOS[7]="IMPORTE_CH"
ZCAMPOS[8]="NROFACTURA"
ZCAMPOS[9]="FECHACARGA"
ZCAMPOS[10]="NRORECIBO"
ZCAMPOS[11]="DEPOS_CTA"
ZCAMPOS[12]="COD_PROVEE"
ZCAMPOS[13]="EGRESO_CHE"
ZCAMPOS[14]="NRO_OP"
ZCAMPOS[15]="EST()"

DECLARE ZDESCRI[15]
ZDESCRI[1]="Cod"
ZDESCRI[2]="Nombre Banco"
ZDESCRI[3]="Clie"
ZDESCRI[4]="N£m. Cheque"
ZDESCRI[5]="Fecha"
ZDESCRI[6]="T"
ZDESCRI[7]="Importe"
ZDESCRI[8]="Factura"
ZDESCRI[9]="F. Carga"
ZDESCRI[10]="Recibo"
ZDESCRI[11]="Cuenta B."
ZDESCRI[12]="Prov."
ZDESCRI[13]="F. Egreso"
ZDESCRI[14]="Orden Pag."
ZDESCRI[15]="Estado"

DECLARE ZTIPO[15]
ZTIPO[1]="999"
ZTIPO[2]="XXXXXXXXXXXXXXXX"
ZTIPO[3]="9999"
ZTIPO[4]="XXXXXXXXXX"
ZTIPO[5]="99/99/9999"
ZTIPO[6]="9"
ZTIPO[7]="999999.99"
ZTIPO[8]="X9999999"
ZTIPO[9]="99/99/9999"
ZTIPO[10]="@!"
ZTIPO[11]="@!"
ZTIPO[12]="9999"
ZTIPO[13]="99/99/9999"
ZTIPO[14]="9999"
ZTIPO[15]="@!"

DO CHEQUEABM WITH ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM
RESTORE SCREEN FROM BUF
GO TOP
Select (15)
Go Top
ELI:= 0
IF !EOF()
   ELI:= CONFIRM('CONFIRMA MODIFICACIONES:',{'SI','NO'})
ENDIF
While !Eof() .AND. ELI>0
   af1:= GetAField()
   Select cheq_ter
   go (15)->recno
   af2:= GetAField()
   IF ELI==1
      For I:= 1 To len(af2)
          if af1[i,1]!=af2[i,1]
             Do Case
             Case FieldName(I)=='FECHACARGA'
                  ActuCaja(__ctachqter,cheq_ter->fechacarga,0,cheq_ter->importe_ch,"MODIFICACION CHEQ."+CHEQ_TER->NROCHEQUE,0,0,.F.,.F.)
                  ActuCaja(__ctachqter,(15)->fechacarga,(15)->importe_ch,0,"MODIFICACION CHEQ."+CHEQ_TER->NROCHEQUE,0,0,.F.,.F.)
                  EXIT
             Case FieldName(I)=='IMPORTE_CH'
                  ActuCaja(__ctachqter,cheq_ter->fechacarga,0,cheq_ter->importe_ch,"MODIFICACION CHEQ."+CHEQ_TER->NROCHEQUE,0,0,.F.,.F.)
                  ActuCaja(__ctachqter,(15)->fechacarga,(15)->importe_ch,0,"MODIFICACION CHEQ."+CHEQ_TER->NROCHEQUE,0,0,.F.,.F.)
                  EXIT
             OtherWise
                  ERROR("MODIFICAR IMPUTACIONES EN CAJA")
             EndCase
          endif
      EndFor
   ELSE
      NRLOCK()
      PUTAFIELD(AF1,0)
      UNLOCK
   ENDIF
   Select 15
   Skip
EndDo
(15)->(nUse())
FErase(chetmp)
FErase(left(chetmp,8)+'.ntx')
COMMIT
RETURN .T.

*************************

PROCEDURE CHEQUEABM
PARAMETERS X,Y,W,Z,CCAMPOS,DDESCRI,TIPO,TAM
LOCAL xx, yy

SP:= '³'
SIGO=.T.
@ 23,3 SAY "                    F2: BUSCA    F3: BAJA    ESC: FINALIZA     "
@ X,Y TO W,Z DOUBLE
NOMBRE="CHEQ_TER"
KEYBOARD(CHR(19))
DBEDIT(X+1,Y+1,W-1,Z-1,CCAMPOS,"RAFAABMCHEQ",TIPO,DDESCRI)
RETURN

**************************

FUNCTION RAFAABMCHEQ
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE

CASE MODE=0  
   RETURN(1)
CASE MODE=1  
   RETURN(1)
CASE MODE=2  
   RETURN(1)
CASE LASTKEY()=27       &&  ESCAPE  
   RETURN(0)
CASE LASTKEY()=-2 
   SET COLOR TO W/N
   SALVA=SAVESCREEN(10,20,12,55)
   DO WHILE .T.
     @ 10,20 TO 12,53 DOUBLE
     @ 11,21 PROMPT " SELECCIONE: "
     @ 11,34 PROMPT " BORRAR "
     @ 11,42 PROMPT " FINALIZAR "
     CLEAR TYPEAHEAD
     MENU TO PO
     RESTSCREEN(10,20,12,55,SALVA)
     IF PO=1
       LOOP
     ENDIF
     IF PO=2
       BUSCAR=NROCHEQUE
       NRLOCK()
       DELETE
       UNLOCK
       DBSEEK(BUSCAR,.T.)
       RETURN(2)
     ENDIF
     KEYBOARD(CHR(19)+CHR(4))
     RETURN(1)
   ENDDO
CASE LASTKEY()=-1
   SET COLOR TO W/N
   SALVA=SAVESCREEN(10,20,12,55)
   SET CURSOR ON
   @ 10,20 CLEAR TO 12,53
   @ 10,20 TO 12,53 DOUBLE
   BUSCAR=NROCHEQUE
   @ 11,21 SAY "BUSCAR CHEQUE=" GET BUSCAR 
   READ
   SET CURSOR OFF
   DBSEEK(BUSCAR,.F.)
   RESTSCREEN(10,20,12,55,SALVA)
   KEYBOARD(CHR(19)+CHR(4))
   RETURN(2)  
CASE LASTKEY()==32 .OR. ((LASTKEY()>=65 .AND. LASTKEY()<=90) .OR. (LASTKEY()>=97 .AND. LASTKEY()<=122) .OR. LASTKEY()=13 .OR. LASTKEY()=K_INS .OR. (LASTKEY()>=48 .AND. LASTKEY()<=57))

*                            (APRIETO TECLA O ENTER)
*              VERIFICA QUE HACER SEGUN DONDE ESTE (  POS=1 A 7)

   IF POS=1 .AND. CODBANCO="   " .AND. LASTKEY()=13
     SELECT BANCOS
     SET ORDER TO 2
     X=0
     Y=48
     W=16
     Z=78
     TAM=2
     PASO=0
     DECLARE CAMPOS[2]
     CAMPOS[1]="DENOMBANCO"
     CAMPOS[2]="CODBANCO"
     DECLARE DESCRI[2]
     DESCRI[1]="Descripci¢n de Banco"
     DESCRI[2]="C¢digo"
     DECLARE TIPO[2]
     TIPO[1]="XXXXXXXXXXXXXXXXX"
     TIPO[2]="999"
     TIT="¨Nombre? :"
     DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
     ELEC=0
     IF ENCO="SI"
       SET ORDER TO 1
       SELECT CHEQ_TER
       NRLOCK()
       REPLACE CODBANCO WITH BANCOS->CODBANCO
       UNLOCK
       KEYBOARD(CHR(13))
       BIEN=.T.
     ELSE
       SET ORDER TO 1
       SELECT CHEQ_TER
       NRLOCK()
       REPLACE CODBANCO WITH "   "
       UNLOCK
     ENDIF
   ENDIF

   IF POS=2
     KEYBOARD(CHR(4))
     RETURN(1)
   ENDIF

   IF POS=15 .AND. LASTKEY()=13
     NRLOCK()
     REPLACE DEV_CHE WITH !DEV_CHE
     UNLOCK
     KEYBOARD(CHR(19)+CHR(4))
     RETURN(1)
   ENDIF

*                                EDITA CAMPO

   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   CLAVE:=&(INDEXKEY(INDEXORD()))
   DO WHILE .T.
     IF !(15)->(DBSEEK(CHEQ_TER->(RECNO()),.F.))
        AF:= CHEQ_TER->(GETAFIELD())
        AADD(AF,{RECNO(),NIL})
        (15)->(PUTAFIELD(AF,1))
     ENDIF
     NRLOCK()
     @ XX,YY GET &CAMACT VALID VERDOC()
     READ
     UNLOCK
     EXIT
   ENDDO
   SET INTENSITY ON
   SET CURSOR OFF

*                 CONTROLES DESPUES DE LA LECTURA

   IF POS=1                     &&  BUSCA CODIGO
     VARCODBAN=CODBANCO
     SELECT BANCOS
     DBSEEK(VARCODBAN,.F.)
     IF FOUND()
       SELECT CHEQ_TER
       NRLOCK()
       REPLACE CODBANCO WITH VARCODBAN
       UNLOCK
       KEYBOARD(CHR(4)+CHR(4))
     ENDIF
     RETURN(1)
   ENDIF

   IF POS>=2 .AND. POS<=13
     KEYBOARD(CHR(4))
   ENDIF

   IF POS=4
     IF CLAVE==&(INDEXKEY(INDEXORD()))
       RETURN(1)
     ELSE
       RETURN(2)
     ENDIF
   ENDIF
      
   IF POS=6
     IF COND_CHEQ<'1' .OR. COND_CHEQ>'5'        
       SAVE SCREEN TO CHE1
       DO RECU WITH 10,50,16,67
       TIPOCH=1
       @ 11,51 PROMPT "END.-PORTADOR   "
       @ 12,51 PROMPT "END.-A LA ORDEN "
       @ 13,51 PROMPT "PROP.-PORTADOR  "
       @ 14,51 PROMPT "PROP.-A LA ORDEN"
       @ 15,51 PROMPT "DOCUTOS A COBRAR"
       MENU TO TIPOCH
       RESTORE SCREEN FROM CHE1
       NRLOCK()
       REPLACE COND_CHEQ WITH STR(TIPOCH,1,0)
       UNLOCK
     ENDIF  
     KEYBOARD(CHR(4))
   ENDIF
   
   IF POS>=7 .AND. POS<=8
     KEYBOARD(CHR(4))
     RETURN(1)
   ENDIF  

   IF POS=14
     KEYBOARD(CHR(K_CTRL_U)) && VUELVE EL CURSOR
     RETURN(1)
   ENDIF

ENDCASE
RETURN(1)

************************

FUNCTION FOMBANCO 
VARCODBAN=CODBANCO
SELECT BANCOS
DBSEEK(VARCODBAN,.F.)
IF FOUND()
  SELECT CHEQ_TER
  RETURN(BANCOS->DENOMBANCO)
ELSE
  SELECT CHEQ_TER
  RETURN(SPACE(16))
ENDIF

************************

PROCEDURE cargadep

SAVE SCREEN TO BUF2
CHE = Left(GETNOMDBFAUX("CHT"),8)
creache1(11,CHE)
ZAP
FOR F=1 TO 200 
  ndbAPPEND()
NEXT
FEC1=DATE()
DO RECU WITH 9,26,11,53
@ 10,27 SAY "FECHA DE EGRESO:" GET FEC1
READ 
IF !CARGAD()
  Select 11
  nUse()
  FErase(Che+'.dbf')
  RETURN
ENDIF
SAVE SCREEN TO BUF9
PO=1
DO RECU WITH 12,18,15,59
@ 13,22 SAY " CONFIRMA LOS DEPOSITOS EFECTUADOS? "
@ 14,33 PROMPT "  SI  "
@ 14,42 PROMPT "  NO  "
MENU TO PO
IF PO=2 .OR. LASTKEY()=27
  RESTORE SCREEN FROM BUF2
  Select 11
  nUse()
  FErase(Che+'.dbf')
  RETURN
ENDIF
SELECT 11
DELETE ALL FOR importe_ch=0
GO TOP
DO WHILE !Eof()
  SELECT CHEQ_TER
  SET ORDER TO 2
  DBSEEK(ALLTRIM(11->NROCHEQUE),.F.)
  IF FOUND() 
    NRLOCK()
    REPLA egreso_che WITH Date(),;
          depos_cta WITH &CHE->depos_cta
    UNLOCK
    Select tab_banc
    Set Order to 1
    if dbSeek(&che->depos_cta,.f.)
       codcaj:= tb_codCaja
       Select tab_caja
       Set Order To 1
       if dbSeek(Str(codcaj,3),.f.)
          acu:= acu_dia
          if !acu
             nNota:= 'DEPOS:'+&CHE->NROCHEQUE+'-'+&CHE->CODBANCO+'-'+&CHE->DEPOS_CTA
          else
             nNota:= "DEPOS.CHEQUES DE TERCEROS DIA:"+DTOC(FEC1)
          endif
          ActuCaja(codcaj,Date(),0,&CHE->importe_ch,nNota,0,0,.F.,.F.)
       else
          DO ERROR WITH "NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!"
       endif
       codcaj:= __ctachqter
       Select tab_caja
       Set Order To 1
       if dbSeek(Str(codcaj,3),.f.)
          acu:= acu_dia
          if !acu
             nNota:= 'DEPOS:'+&CHE->NROCHEQUE+'-'+&CHE->CODBANCO+'-'+&CHE->DEPOS_CTA
          else
             nNota:= "DEPOS.CHEQUES DE TERCEROS DIA:"+DTOC(FEC1)
          endif
          ActuCaja(codcaj,Date(),&CHE->importe_ch,0,nNota,0,0,.F.,.F.)
       else
          DO ERROR WITH "NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!"
       endif
    else
       DO ERROR WITH "NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!"
    endif
  ELSE
    DO ERROR WITH "NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!"
  ENDIF
  SELECT 11
  SKIP
ENDDO  
COMMIT
RESTORE SCREEN FROM BUF2
Select 11
nUse()
FErase(Che+'.dbf')
RETURN
  
FUNCTION CARGAD()

NOMBRE=LEFT(CHE,8)
SELECT (NOMBRE)
GO TOP
TCHEQUE=0
SAVE SCREEN TO BUF
ZX=9
ZY=0
ZW=16
ZZ=79
ZTAM=6
PIC="999999.99"
DECLARE ZCAMPOS[6]
ZCAMPOS[1]="NROCHEQUE"
ZCAMPOS[2]="CODBANCO"
ZCAMPOS[3]="VTOCHEQUE"
ZCAMPOS[4]="COND_CHEQ"
ZCAMPOS[5]="IMPORTE_CH"
ZCAMPOS[6]="DEPOS_CTA"
DECLARE ZDESCRI[6]
ZDESCRI[1]="N£m. Cheque"
ZDESCRI[2]="Cod"
ZDESCRI[3]="Vencim."
ZDESCRI[4]="T"
ZDESCRI[5]="Importe"
ZDESCRI[6]="¨Cuenta?"
DECLARE ZTIPO[6]
ZTIPO[1]="XXXXXXXXXX"
ZTIPO[2]="999"
ZTIPO[3]="99/99/9999"
ZTIPO[4]="9"
ZTIPO[5]="999999.99"
ZTIPO[6]="@!"
DO CHEQUEDBD WITH ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM
RESTORE SCREEN FROM BUF
SELECT 11
DELETE ALL FOR importe_ch=0
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     

*************************

PROCEDURE CHEQUEDBD
PARAMETERS X,Y,W,Z,CCAMPOS,DDESCRI,TIPO,TAM
LOCAL xx, yy

SP:= '³'
SIGO=.T.
@ 23,3 SAY "        DELETE: Borra Item.                         ESC: Finaliza.  "
@ X,Y TO W,Z DOUBLE
SET KEY 27 TO
KEYBOARD(CHR(19))
DBEDIT(X+1,Y+1,W-1,Z-1,CCAMPOS,"RAFADCHEQ",TIPO,DDESCRI)
RETURN

**************************

FUNCTION RAFADCHEQ
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE mode=0
   RETURN(1)
CASE mode=1
   RETURN(1)
CASE mode=2
   RETURN(1)
CASE LASTKEY()=27       &&  ESCAPE  
   SIGO=.F.
   RETURN(0)
CASE LASTKEY()=7        &&  BORRAR
   REPLACE CODBANCO   WITH "   ",;
           NROCHEQUE  WITH SPACE(10),;
           VTOCHEQUE  WITH CTOD("  /  /  "),;
           COND_CHEQ  WITH " ",;
           IMPORTE_CH WITH 0,;
           DEPOS_CTA  WITH SPACE(10)
   KEYBOARD(CHR(19))
   RETURN(2)
CASE LASTKEY()==32 .OR. ((LASTKEY()>=65 .AND. LASTKEY()<=90) .OR. (LASTKEY()>=97 .AND. LASTKEY()<=122) .OR. LASTKEY()=13 .OR. LASTKEY()=K_INS .OR. (LASTKEY()>=48 .AND. LASTKEY()<=57))

*                            (APRIETO TECLA O ENTER)
*              VERIFICA QUE HACER SEGUN DONDE ESTE (  POS=1 A 7)

   IF POS=2 
     KEYBOARD(CHR(4)+CHR(4)+CHR(4)+CHR(4))
     RETURN(1)
   ENDIF   
          
   IF POS=3 
     KEYBOARD(CHR(4)+CHR(4)+CHR(4))
     RETURN(1)
   ENDIF          

   IF POS=4 
     KEYBOARD(CHR(4)+CHR(4))
     RETURN(1)
   ENDIF          

   IF POS=5 
     KEYBOARD(CHR(4))
     RETURN(1)
   ENDIF          

   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   DO WHILE .T.
     Sp:= '³'
     @ XX,YY GET &CAMACT VALID VERDOC2() 
     READ
     IF LASTKEY()=27
       LOOP
     ENDIF
     EXIT
   ENDDO
   SET INTENSITY ON
   SET CURSOR OFF 

   IF POS=6
     KEYBOARD(CHR(19)+CHR(19)+CHR(19)+CHR(19)+CHR(19)+CHR(19)+CHR(24)) && VUELVE EL CURSOR
     RETURN(1)
   ENDIF

ENDCASE
RETURN(1)

*******************

FUNCTION VERDOC2

DO CASE
CASE POS<>1 .AND. POS<>6
  RETURN(.T.)
CASE POS=1 
  VARCODCHE=NROCHEQUE
  ACT=RECNO()
  VARVAL=NROCHEQUE
  GO TOP
  LOCATE FOR NROCHEQUE=VARVAL .AND. RECNO()<>ACT  
  IF FOUND() .AND. VARVAL<>"   "
    CLEAR TYPEAHEAD 
    DO ERROR WITH "ESTE CHEQUE YA ESTA REGISTRADO","",""
    GO ACT
    RETURN(.F.)
  ENDIF
  GO ACT
  SELECT CHEQ_TER
  SET ORDER TO 2
  DBSEEK(VARCODCHE,.F.)
  DO CASE
    CASE FOUND() .AND. !EMPTY(DEPOS_CTA)
      ERROR("ESTE CHEQUE FIGURA COMO","DEPOSITADO. ","VERIFIQUE.....!")
      SELECT (NOMBRE)
      REPLACE NROCHEQUE WITH SPACE(12)
      RETURN(.T.)
    CASE FOUND() .AND. !EMPTY(EGRESO_CHE)
      ERROR("ESTE CHEQUE FIGURA COMO","EGRESADO. ","VERIFIQUE.....!")
      SELECT (NOMBRE)
      REPLACE NROCHEQUE WITH SPACE(12)
      RETURN(.T.)
    CASE FOUND()
      SELECT (NOMBRE)
      REPLACE CODBANCO WITH CHEQ_TER->CODBANCO
      REPLACE IMPORTE_CH WITH CHEQ_TER->IMPORTE_CH
      REPLACE COND_CHEQ WITH CHEQ_TER->COND_CHEQ
      REPLACE VTOCHEQUE WITH CHEQ_TER->VTOCHEQUE    
      KEYBOARD(CHR(4)+CHR(4)+CHR(4)+CHR(4)+CHR(4))
      RETURN(.T.)
    OTHERWISE   
      SELECT (NOMBRE)
      REPLACE NROCHEQUE WITH SPACE(12)
      RETURN(.T.)
  ENDCASE
CASE POS=6
  IF EMPTY(DEPOS_CTA)
    AA=ROW()
    BB=COL()
    SELECT TAB_BANC
    X=0
    Y=38
    W=16
    Z=78
    DECLARE CAMPOS[3]
    CAMPOS[1]="TB_CODIGO"
    CAMPOS[2]="TB_DENOM"
    CAMPOS[3]="TB_CODCAJA"
    DECLARE DESCRI[3]
    DESCRI[1]="N£m. Cuenta"
    DESCRI[2]="Banco"
    DESCRI[3]="Caja"
    DECLARE TIPO[3]
    TIPO[1]="XXXXXXXXXX"
    TIPO[2]="xxxxxxxxxxxxxxxxxxxx"
    TIPO[3]="999"
    TIT="¨N£mero de Cuenta?:"
    DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
    ELEC=0
    @ AA,BB SAY ""
    IF ENCO="SI"
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH TAB_BANC->TB_CODIGO
      RETURN(.T.)
    ELSE
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH SPACE(10)
      KEYBOARD(CHR(4))
      RETURN(.T.)
    ENDIF
  ELSE
    VARNROCUENTA=DEPOS_CTA
    SELECT TAB_BANC
    DBSEEK(VARNROCUENTA,.F.)
    IF FOUND()
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH TAB_BANC->TB_CODIGO
    ELSE
      SELECT (NOMBRE)
      REPLACE DEPOS_CTA WITH SPACE(12)
    ENDIF
    RETURN(.T.)
  ENDIF
ENDCASE
RETURN

***************************

PROCEDURE cargadev

SAVE SCREEN TO BUF2
CHE = GetNomDbfAux("CHT")
CUEN="CUEN1111"
creache1(11,CHE)
ZAP
FOR F=1 TO 200 
  ndbAPPEND()
NEXT
FEC1=DATE()
DO RECU WITH 9,24,11,55
@ 10,25 SAY "FECHA DE DEVOLUCION:" GET FEC1
READ 
IF !CARGAVDEV()
  Select 11
  nUse()
  FErase(Che+'.dbf')
  RETURN
ENDIF
SAVE SCREEN TO BUF9
PO=1
DO RECU WITH 12,18,15,59
@ 13,20 SAY "CONFIRMA LAS DEVOLUCIONES EFECTUADAS? "
@ 14,33 PROMPT "  SI  "
@ 14,42 PROMPT "  NO  "
MENU TO PO
IF PO=2 .OR. LASTKEY()=27
  RESTORE SCREEN FROM BUF2
  Select 11
  nUse()
  FErase(Che+'.dbf')
  RETURN
ENDIF
SELECT 11
DELETE ALL FOR importe_ch=0
GO TOP
DO WHILE !Eof()
  SELECT CHEQ_TER
  SET ORDER TO 2
  DBSEEK(ALLTRIM((11)->NROCHEQUE),.F.)
  IF FOUND() 
    NRLOCK()
    REPLA egreso_che WITH Fec1,;
          dev_che WITH .T.
    UNLOCK
    Select tab_caja
    Set Order to 1
    if dbSeek(str(__ctachqdev,3),.f.)
       acu:= acu_dia
       if !acu
          nNota:= "DEVOL CH/3§:"+(11)->NROCHEQUE+'-'+(11)->CODBANCO+'-'+str((11)->CLIENTE)
       else
          nNota:= "DEVOLUC.CH./3§ DIA:"+DTOC(FEC1)
       endif
       ActuCaja(__ctachqdev,fec1,0,(11)->importe_ch,nNota,0,0,.F.,.F.)
    else
       Error("PROBLEMAS CON CHEQUES:"+(11)->NROCHEQUE,"VERIFIQUE!!!")
    endif
  ELSE
    DO ERROR WITH "NO SE PUDO REGISTRAR EL CHEQUE N:",(11)->NROCHEQUE+".","VERIFIQUE..............!"
  ENDIF
  SELECT 11
  SKIP
ENDDO  
COMMIT
RESTORE SCREEN FROM BUF2
Select 11
nUse()
FErase(Che+'.dbf')
RETURN
  
FUNCTION CARGAVDEV()

NOMBRE=LEFT(CHE,8)
SELECT (NOMBRE)
GO TOP
TCHEQUE=0
SAVE SCREEN TO BUF
ZX=9
ZY=0
ZW=16
ZZ=79
ZTAM=6
PIC="999999.99"
DECLARE ZCAMPOS[6]
ZCAMPOS[1]="NROCHEQUE"
ZCAMPOS[2]="CODBANCO"
ZCAMPOS[3]="VTOCHEQUE"
ZCAMPOS[4]="COND_CHEQ"
ZCAMPOS[5]="IMPORTE_CH"
ZCAMPOS[6]="COD_PROVEE"
DECLARE ZDESCRI[6]
ZDESCRI[1]="N£m. Cheque"
ZDESCRI[2]="Cod"
ZDESCRI[3]="Vencim."
ZDESCRI[4]="T"
ZDESCRI[5]="Importe"
ZDESCRI[6]="Proveed."
DECLARE ZTIPO[6]
ZTIPO[1]="XXXXXXXXXX"
ZTIPO[2]="999"
ZTIPO[3]="99/99/9999"
ZTIPO[4]="9"
ZTIPO[5]="999999.99"
ZTIPO[6]="9999"
DO CHEQUEDEV WITH ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     

*************************

PROCEDURE CHEQUEDEV
PARAMETERS X,Y,W,Z,CCAMPOS,DDESCRI,TIPO,TAM
LOCAL xx, yy

SP:= '³'
SIGO=.T.
@ 23,3 SAY "        DELETE: Borra Item.                         ESC: Finaliza.  "
@ X,Y TO W,Z DOUBLE
*@ W+1,Z-20 CLEAR TO W+4,Z
*@ W+1,Z-20 TO W+4,Z DOUBLE
*@ W+2,Z-19 SAY "TOTAL:"
*@ W+3,Z-19 SAY "DIAS :"
SET KEY 27 TO
KEYBOARD(CHR(19))
DBEDIT(X+1,Y+1,W-1,Z-1,CCAMPOS,"RAFAVCHEQ",TIPO,DDESCRI)
RETURN

**************************

FUNCTION RAFAVCHEQ
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE mode=0
   RETURN(1)
CASE mode=1
   RETURN(1)
CASE mode=2
   RETURN(1)
CASE LASTKEY()=27       &&  ESCAPE  
   SIGO=.F.
   RETURN(0)
CASE LASTKEY()=7        &&  BORRAR
   REPLACE CODBANCO   WITH "   ",;
           NROCHEQUE  WITH SPACE(10),;
           VTOCHEQUE  WITH CTOD("  /  /  "),;
           COND_CHEQ  WITH " ",;
           IMPORTE_CH WITH 0,;
           COD_PROVEE WITH 0
   KEYBOARD(CHR(19))
   RETURN(2)
CASE LASTKEY()==32 .OR. ((LASTKEY()>=65 .AND. LASTKEY()<=90) .OR. (LASTKEY()>=97 .AND. LASTKEY()<=122) .OR. LASTKEY()=13 .OR. LASTKEY()=K_INS .OR. (LASTKEY()>=48 .AND. LASTKEY()<=57))

*                            (APRIETO TECLA O ENTER)
*              VERIFICA QUE HACER SEGUN DONDE ESTE (  POS=1 A 7)

   IF POS=2 
     KEYBOARD(CHR(19))
     RETURN(1)
   ENDIF   
          
   IF POS=3 
     KEYBOARD(CHR(19)+CHR(19))
     RETURN(1)
   ENDIF          

   IF POS=4 
     KEYBOARD(CHR(19)+CHR(19)+CHR(19))
     RETURN(1)
   ENDIF          

   IF POS=5 
     KEYBOARD(CHR(19)+CHR(19)+CHR(19)+CHR(19))
     RETURN(1)
   ENDIF          

   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   DO WHILE .T.
     Sp:= '³'
     @ XX,YY GET &CAMACT VALID VERDOC4() 
     READ
     IF LASTKEY()=27
       LOOP
     ENDIF
     EXIT
   ENDDO
   SET INTENSITY ON
   SET CURSOR OFF 

   IF POS=1
     KEYBOARD(CHR(24)) && VUELVE EL CURSOR
     RETURN(1)
   ENDIF

ENDCASE
RETURN(1)

*******************

FUNCTION VERDOC4

DO CASE
CASE POS<>1 .AND. POS<>6
  RETURN(.T.)
CASE POS=1 
  VARCODCHE=NROCHEQUE
  ACT=RECNO()
  VARVAL=NROCHEQUE
  GO TOP
  LOCATE FOR NROCHEQUE=VARVAL .AND. RECNO()<>ACT  
  IF FOUND() .AND. VARVAL<>"   "
    CLEAR TYPEAHEAD 
    DO ERROR WITH "ESTE CHEQUE YA ESTA REGISTRADO","",""
    GO ACT
    RETURN(.F.)
  ENDIF
  GO ACT
  SELECT CHEQ_TER
  SET ORDER TO 2
  DBSEEK(VARCODCHE,.F.)
  DO CASE
    CASE FOUND() .AND. !EMPTY(DEPOS_CTA)
      ERROR("ESTE CHEQUE FIGURA COMO","DEPOSITADO. ","VERIFIQUE.....!")
      SELECT (NOMBRE)
      REPLACE NROCHEQUE WITH SPACE(12)
      RETURN(.T.)
    CASE FOUND() .AND. !EMPTY(EGRESO_CHE)
      ERROR("ESTE CHEQUE FIGURA COMO","EGRESADO. ","VERIFIQUE.....!")
      SELECT (NOMBRE)
      REPLACE NROCHEQUE WITH SPACE(12)
      RETURN(.T.)
    CASE FOUND()
      SELECT (NOMBRE)
      REPLACE CODBANCO WITH CHEQ_TER->CODBANCO
      REPLACE IMPORTE_CH WITH CHEQ_TER->IMPORTE_CH
      REPLACE COND_CHEQ WITH CHEQ_TER->COND_CHEQ
      REPLACE VTOCHEQUE WITH CHEQ_TER->VTOCHEQUE    
      KEYBOARD(CHR(4)+CHR(4)+CHR(4)+CHR(4)+CHR(4))
      RETURN(.T.)
    OTHERWISE   
      SELECT (NOMBRE)
      REPLACE NROCHEQUE WITH SPACE(12)
      RETURN(.T.)
  ENDCASE
ENDCASE
RETURN

***************************

PROCEDURE armado

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

paso=0
cond=" "
@ 14,59 CLEAR TO 20,75
DO RECU WITH 14,59,20,75
DO WHILE .T.
    pc2= 1
    @ 15,61 PROMPT ' POR CLIENTE '
    @ 16,61 PROMPT ' POR CHEQUES '
    @ 17,61 PROMPT ' VENCIMIENTO '
    @ 18,61 PROMPT ' PORT./PPIOS '
    @ 19,61 PROMPT ' POR EGRESOS '
    MENU TO pc2
    IF LASTKEY()=27
        EXIT
    ENDIF
    DO CASE
        CASE pc2=1
            DO clifec
        CASE pc2=2
            DO porcheq
        CASE pc2=3
            DO porvto
        CASE pc2=4
            DO porcondic
        CASE pc2=5
            DO poregreso
    ENDCASE
ENDDO
RESTORE SCREEN FROM BUF
RETURN

**************************

PROCEDURE clifec

SAVE SCREEN TO panta600
DO WHILE .T.
    @ 16,20 CLEAR TO 19,78
    @ 16,20 TO 20,78
    clie=0
    fec=DATE()
    fec1=DATE()
    Select Mae_cli
    @ 17,21 SAY "C¢digo de Cliente : " GET clie PICT "99999999" VALID VerCliente(clie)
    READ
    IF LASTKEY()=27
        EXIT
    ENDIF
    sen=0
    SELE 1
    SET ORDER TO 1
    DBSEEK(STR(clie,8),.T.)
    IF EOF()
        Error('NO HAY CHEQUES ENTREGADOS POR ESTE','CLIENTE EN ESTA FECHA','Verifique.......!')
        sen=1
        LOOP
    ENDIF
    CreaTemp("Clie==Cliente")
    EXIT
ENDDO
SET COLOR TO
RESTORE SCREEN FROM panta600
RETURN

**************************
PROCEDURE porcheq

SAVE SCREEN TO panta600
DO WHILE .T.
    @ 17,50 CLEAR TO 19,78
    @ 17,50 TO 19,78 DOUBLE
    cheq=SPACE(10)
    fec=DATE()
    SET CONFIRM ON
    @ 18,52 SAY "N§ de Cheque : " GET cheq PICT "@!"
    READ
    SET CONFIRM OFF
    IF LASTKEY()=27
        EXIT
    ENDIF
    sen=0
    SELE 1
    SET ORDER TO 2
    SEEK cheq
    IF EOF()
        error('NO HAY CHEQUES ENTREGADOS','CON ESE NUMERO','VERIFIQUE....!')
        sen=1
        LOOP
    ENDIF
    paso=3
    CreaTemp("Cheq==Nrocheque")
    EXIT
ENDDO
SET COLOR TO
RESTORE SCREEN FROM panta600
RETURN

**************************
PROCEDURE porvto

SAVE SCREEN TO panta600
DO WHILE .T.
    @ 18,50 CLEAR TO 20,78
    @ 18,50 TO 22,78 DOUBLE
    fec=DATE()
    fec1=DATE()
    SET CONFIRM ON
    @ 19,52 SAY "1§ Fecha de Vto.:" GET fec
    @ 20,51 TO 20,77
    @ 21,52 SAY "2§ Fecha de Vto.:" GET fec1
    READ
    SET CONFIRM OFF
    IF LASTKEY()=27
        RESTORE SCREEN FROM panta600
        EXIT
    ENDIF
    sen=0
    SELE 1
    SET ORDER TO 3
    DbSEEK(DTOS(fec),.T.)
    IF EOF()
        error(,'SIN VENCIMIENTOS PARA ESTA FECHA','VERIFIQUE.....!')
        @ 23,2 CLEAR TO 23,78
        sen=1
        LOOP
    ENDIF
    paso=1
    CreaTemp("VTOCHEQUE>=FEC .AND. VTOCHEQUE<=FEC1 .AND. !DEV_CHE .AND. EMPTY(EGRESO_CHE)")
    EXIT
ENDDO
SET COLOR TO
RESTORE SCREEN FROM panta600
RETURN

**************************

PROCEDURE poregreso

SAVE SCREEN TO panta600
DO WHILE .T.
    @ 18,50 CLEAR TO 20,78
    @ 18,50 TO 22,78 DOUBLE
    fec=DATE()
    fec1=DATE()
    SET CONFIRM ON
    @ 19,52 SAY "1§ Fecha Egreso :" GET fec
    @ 20,51 TO 20,77
    @ 21,52 SAY "2§ Fecha Egreso :" GET fec1
    READ
    SET CONFIRM OFF
    IF LASTKEY()=27
        RESTORE SCREEN FROM panta600
        EXIT
    ENDIF
    sen=0
    SELE 1
    SET ORDER TO 4
    DBSEEK(DTOS(fec),.T.)
    IF EOF()
        error('SIN MOVIMIENTOS PARA ESTAS FECHA')
        sen=1
        LOOP
    ENDIF
    paso=1
    CreaTemp("EGRESO_CHE>=FEC .AND. EGRESO_CHE<=FEC1")
    EXIT
ENDDO
SET COLOR TO
RESTORE SCREEN FROM panta600
RETURN

**************************

PROCEDURE porcondic

SAVE SCREEN TO panta600
DO WHILE .T.
    @ 16,50 CLEAR TO 22,78
    @ 16,50 TO 22,78 
    fec=DATE()
    fec1=DATE()
    cond=" "
    SET CONFIRM ON
    @ 17,52 SAY "1§ Fecha de Vto.:" GET fec
    @ 18,51 TO 18,77
    @ 19,52 SAY "2§ Fecha de Vto.:" GET fec1
    @ 20,51 TO 20,77
    @ 21,52 SAY "Condici¢n (1-5) :" GET cond PICT "@!" VALID cond$'12345'
    READ
    SET CONFIRM OFF
    IF LASTKEY()=27
        RESTORE SCREEN FROM panta600
        EXIT
    ENDIF
    sen=0
    SELE 1
    SET ORDER TO 3
    DBSEEK(DTOS(fec),.T.)
    IF EOF()
        errOR('SIN VENCIMIENTOS PARA ESTA FECHA')
        sen=1
        LOOP
    ENDIF
    paso=2
    CreaTemp("VTOCHEQUE>=FEC .AND. VTOCHEQUE<=FEC1 .AND. COND_CHEQ=cond .AND. !DEV_CHE .AND. EMPTY(EGRESO_CHE)")
    EXIT
ENDDO
SET COLOR TO
RESTORE SCREEN FROM panta600
RETURN

************************************
PROCEDURE armado1

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

paso=0
DO WHILE .T.
    pca2=1
    @ 09,42 CLEAR TO 19,58
    DO RECU WITH 09,42,21,58
    @ 10,44 PROMPT ' FEC. CARGA  '
    @ 11,44 PROMPT ' POR CHEQUES '
    @ 12,44 PROMPT ' VENCIMIENTO '
    @ 13,44 PROMPT ' PORT./PPIOS '
    @ 14,44 PROMPT ' POR EGRESOS '
    @ 15,44 PROMPT ' DEPOSITOS   '
    @ 16,44 PROMPT ' PROVEEDORES '
    @ 17,44 PROMPT ' VENC.TOTALES'
    @ 18,44 PROMPT ' DEVOLUCIONES'
    @ 19,44 PROMPT ' CLIENTES C/U'
    @ 20,44 PROMPT ' CLIENTES TOT'
    MENU TO pca2
    IF LASTKEY()=27
        EXIT
    ENDIF
    DO CASE
        CASE pca2=6
            DO LISTADEP
            LOOP
       CASE pca2=7
            DO LISTAPROV
            LOOP
       CASE pca2=8
            DO LISTAVENCI
            LOOP
       CASE pca2=9
            DO LISTADEVO
            LOOP
       CASE pca2=1 .OR. pca2=3 .OR. pca2=5
            STORE date() TO fecha1,fecha2
            SAVE SCREEN TO BUF2
            @ 17,44 CLEAR TO 21,60
            @ 17,44 TO 21,60
            @ 18,45 SAY "DESDE:" GET fecha1
            @ 20,45 SAY "HASTA:" GET fecha2
            READ
            RESTORE SCREEN FROM BUF
            IF LASTKEY()=27
                LOOP
            ENDIF
        CASE pca2=4
            pp=1
            SAVE SCREEN TO BUF3
            @ 10,50 CLEAR TO 16,67
            DO RECU WITH 10,50,16,67
            TIPOCH=1
            @ 11,51 PROMPT "END.-PORTADOR   "
            @ 12,51 PROMPT "END.-A LA ORDEN "
            @ 13,51 PROMPT "PROP.-PORTADOR  "
            @ 14,51 PROMPT "PROP.-A LA ORDEN"
            @ 15,51 PROMPT "DOCUTOS A COBRAR"
            MENU TO PP
            RESTORE SCREEN FROM BUF3
            MENU TO pp
            IF LASTKEY()=27
                LOOP
            ENDIF
        CASE pca2=10
            LISTACLI()
        CASE pca2=11
            LISTACLI2()
    ENDCASE
    hoja=1
    STORE 0 TO tot1,tot2,tot3,totgen
    linea=0
    listador()
    @ 17,44 CLEAR TO 21,79
ENDDO
Restore Screen From Buf
RETURN
*************************

PROCEDURE LISTADEP

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 19,79 DOUBLE
DO WHILE .T.
  CUENTA=SPACE(10)
  FEC1=DATE()
  FEC2=DATE()
  TOTAL1=0
  TOTAL2=0
  TOTAL=0
  @ 15,36 SAY "INGRESE FECHA DESDE:"GET FEC1
  @ 16,36 SAY "INGRESE FECHA HASTA:"GET FEC2
  @ 17,36 SAY "CODIGO DE CUENTA   :"GET CUENTA PICTURE "@!" VALID VERCUENTA()
  READ
  IF LASTKEY()=27
    RESTORE SCREEN FROM BUF6
    RETURN
  ENDIF
  SELECT CHEQ_TER
  SET ORDER TO 4
  DBSEEK(DTOS(FEC1),.T.)
  IF !EOF() 
    STARTPRN()
    HOJA=1
    REN=80
    DO WHILE !EOF() .AND. EGRESO_CHE<=FEC2   
      IF CONDICION()
        IF REN>75
          @ 00,00 SAY nEXPANDE("LISTADO DE CHEQUES DEPOSITADOS")
          @ 02,00 SAY "EMPRESA: "+empresa
          @ 02,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
          @ 03,00 SAY "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC2)
          IF CUENTA<>"9999999999"
            @ 04,00 SAY "Listado de Cheques Depositados en la Cuenta: "+Cuenta
          ELSE
            @ 04,00 SAY "Listado del Total de Cheques Depositados." 
          ENDIF
          @ 05,00 SAY REPLICATE("-",80)
          @ 06,00 SAY "FECHA    N§ CHEQUE   ESTADO    BANCO    IMPORTE   N§ CUENTA  NOMBRE CUENTA "
          @ 07,00 SAY REPLICATE("-",80)
          fila=8
          REN=0
          HOJA=HOJA+1
        ENDIF
        ? EGRESO_CHE," ",NROCHEQUE,EST()," ",CODBANCO,"  ",IMPORTE_CH,"  ",DEPOS_CTA
        CUENT=DEPOS_CTA
        SELECT TAB_BANC
        IF DBSEEK(CUENT,.F.)
          SELECT CHEQ_TER
          ?? "  "+TAB_BANC->TB_DENOM
        ELSE
          SELECT CHEQ_TER
        ENDIF
        REN=REN+1
        IF REN>55
          EJECT
          REN=80
        ENDIF
        TOTAL+=IMPORTE_CH
      ENDIF
      SKIP
    ENDDO
    ? REPLICATE("-",80)
    ?
    ?  " TOTALES:                                          ",TRANSFORM(TOTAL,"@E 999,999.99")
    ?
    ? REPLICATE("-",80)
    EJECT
    ENDPRN()
  ENDIF      
ENDDO

**********************************

FUNCTION CONDICION()

IF CUENTA="9999999999" .AND. !EMPTY(DEPOS_CTA)
  RETURN(.T.)
ELSE
  IF ALLTRIM(DEPOS_CTA)=ALLTRIM(CUENTA) .AND. !EMPTY(DEPOS_CTA)
    RETURN(.T.)
  ENDIF
ENDIF
RETURN(.F.)

**********************************

FUNCTION CONDICION2()

IF PROV=9999 .AND. !EMPTY(COD_PROVEE)
  RETURN(.T.)
ELSE
  IF COD_PROVEE=PROV .AND. !EMPTY(COD_PROVEE)
    RETURN(.T.)
  ENDIF
ENDIF
RETURN(.F.)

**********************************

FUNCTION VERPROVE

IF EMPTY(PROV)
  AA=ROW()
  BB=COL()
  SELECT MAE_PROV
  X=0
  Y=38
  W=16
  Z=78
  DECLARE CAMPOS[2]
  CAMPOS[1]="MPR_DENOM"
  CAMPOS[2]="MPR_CODPRO"
  DECLARE DESCRI[2]
  DESCRI[1]="Denominaci¢n"
  DESCRI[2]="C¢digo"
  DECLARE TIPO[2]
  TIPO[1]="xxxxxxxxxxxxxxxxxxxx"
  TIPO[2]="9999"
  TIT="¨Prveedor?:"
  SET ORDER TO 2
  DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
  SET ORDER TO 1
  ELEC=0
  @ AA,BB SAY ""
  IF ENCO="SI"
    SELECT CHEQ_TER
    PROV=MAE_PROV->MPR_CODPRO
    RETURN(.T.)
  ELSE
    SELECT  CHEQ_TER
    REPLACE PROV WITH 0
    RETURN(.T.)
  ENDIF
ELSE
  IF PROV=9999
    RETURN(.T.)
  ELSE
    SELECT MAE_PROV
    IF DBSEEK(PROV,.F.)
      SELECT CHEQ_TER
      RETURN(.T.)
    ELSE
      SELECT CHEQ_TER
      PROV=0
    ENDIF
  ENDIF
  RETURN(.F.)
ENDIF

******************************

FUNCTION VERCUENTA()

IF EMPTY(CUENTA)
  AA=ROW()
  BB=COL()
  SELECT TAB_BANC
  X=0
  Y=38
  W=16
  Z=78
  DECLARE CAMPOS[3]
  CAMPOS[1]="TB_CODIGO"
  CAMPOS[2]="TB_DENOM"
  CAMPOS[3]="TB_CODCAJA"
  DECLARE DESCRI[3]
  DESCRI[1]="N£m. Cuenta"
  DESCRI[2]="Banco"
  DESCRI[3]="Caja"
  DECLARE TIPO[3]
  TIPO[1]="XXXXXXXXXX"
  TIPO[2]="xxxxxxxxxxxxxxxxxxxx"
  TIPO[3]="999"
  TIT="¨N£mero de Cuenta?:"
  DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
  ELEC=0
  @ AA,BB SAY ""
  IF ENCO="SI"
    SELECT CHEQ_TER
    CUENTA=TAB_BANC->TB_CODIGO
    RETURN(.T.)
  ELSE
    SELECT CHEQ_TER
    CUENTA=SPACE(10)
    RETURN(.T.)
  ENDIF
ELSE
  IF CUENTA="9999999999"
    RETURN(.T.)
  ELSE
    SELECT TAB_BANC
    DBSEEK(CUENTA,.F.)
    IF FOUND()
      SELECT CHEQ_TER
      CUENTA=TAB_BANC->TB_CODIGO
      RETURN(.T.)
    ELSE
      SELECT CHEQ_TER
      CUENTA=SPACE(10)
    ENDIF
    RETURN(.F.)
  ENDIF
ENDIF

*******************************

PROCEDURE LISTAPROV

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 19,79 DOUBLE
DO WHILE .T.
  PROV=0
  FEC1=DATE()
  FEC2=DATE()
  TOTAL1=0
  TOTAL2=0
  TOTAL=0
  @ 15,36 SAY "INGRESE FECHA DESDE:"GET FEC1
  @ 16,36 SAY "INGRESE FECHA HASTA:"GET FEC2
  @ 17,36 SAY "CODIGO DE PROVEEDOR:"GET PROV PICTURE "9999" VALID VERPROVE()
  READ
  IF LASTKEY()=27
    RESTORE SCREEN FROM BUF6
    RETURN
  ENDIF
  SELECT CHEQ_TER
  SET ORDER TO 4
  DBSEEK(DTOS(FEC1),.T.)
  IF !EOF() 
    STARTPRN()
    HOJA=1
    REN=80
    DO WHILE !EOF() .AND. EGRESO_CHE<=FEC2    
      IF CONDICION2()
        IF REN>75
          @ 00,00 SAY nEXPANDE("CHEQUES EN PROVEEDORES")
          @ 02,00 SAY "EMPRESA: "+EMPRESA
          @ 02,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
          @ 03,00 SAY "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC2)
          IF PROV=9999
            @ 04,00 SAY "Listado del Total de Cheques en Proveedores."
          ELSE
            @ 04,00 SAY "Listado de Cheques en el Proveedor: "+STR(prov)
          ENDIF
          @ 05,00 SAY REPLICATE("-",80)
          @ 06,00 SAY "FECHA    N§ CHEQUE   ESTADO    BANCO  IMPORTE    N§ PROV   PROVEEDOR "
          @ 07,00 SAY REPLICATE("-",80)
          fila=8
          REN=0
          HOJA=HOJA+1
        ENDIF
        ? EGRESO_CHE," ",NROCHEQUE,EST()," ",CODBANCO,"  ",IMPORTE_CH," ",COD_PROVEE
        PROVEE=COD_PROVEE
        SELECT MAE_PROV
        IF DBSEEK(PROVEE,.F.)
          SELECT CHEQ_TER
          ?? " "+MAE_PROV->MPR_DENOM
        ELSE
          SELECT CHEQ_TER
        ENDIF
        REN=REN+1
        IF REN>55
          EJECT
          REN=80
        ENDIF
        TOTAL+=IMPORTE_CH
      ENDIF
      SKIP
    ENDDO
    ? REPLICATE("-",80)
    ?
    ?  " TOTALES:                                          ",TRANSFORM(TOTAL,"@E 999,999.99")
    ?
    ? REPLICATE("-",80)
    EJECT
    ENDPRN()
  ENDIF      
ENDDO

*********************************
PROCEDURE LISTAVENCI

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 18,79 DOUBLE
DO WHILE .T.
  PROV=0
  FEC1:=FEC2:=FEC3:=DATE()
  TOTALPAR=0
  TOTAL=0
  @ 15,36 SAY "INGRESE FECHA DESDE:"GET FEC1
  @ 16,36 SAY "INGRESE FECHA HASTA:"GET FEC3
  READ
  IF LASTKEY()=27
    RESTORE SCREEN FROM BUF6
    RETURN
  ENDIF
  SELECT CHEQ_TER
  SET ORDER TO 3
  DBSEEK(DTOS(FEC1),.T.)
  STARTPRN()
  IF !EOF() 
    HOJA=1
    REN=80
    FEC2=VTOCHEQUE
    DO WHILE !EOF() .AND. VTOCHEQUE<=FEC3    
      IF REN>75
        @ 00,00 SAY CHR(14)+CHR(18)+"DISPONIBILIDAD DE CHEQUES"+CHR(18)
        @ 02,00 SAY "EMPRESA: "+EMPRESA
        @ 02,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
        @ 03,00 SAY "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC3)
        @ 05,00 SAY REPLICATE("-",80)
        @ 06,00 SAY "FECHA    N§ CHEQUE          BANCO      IMPORTE        CLIENTE"
        @ 07,00 SAY REPLICATE("-",80)
        fila=8
        REN=0
        HOJA=HOJA+1
      ENDIF
      IF EMPTY(EGRESO_CHE) .AND. DEPOS_CTA='   ' .AND. COD_PROVEE=0 .AND. !DEV_CHE
        IF FEC2<>VTOCHEQUE 
          ?
          ?  " TOTAL DEL DIA :"+DTOC(FEC2)+"                             ",TRANSFORM(TOTALPAR,"@E 999,999.99")
          ?  " ACUMULADO     :                                     ",TRANSFORM(TOTAL,"@E 999,999.99")
          ?
          TOTALPAR=0 
          FEC2=VTOCHEQUE
          REN+=4
        ENDIF
        ? VTOCHEQUE,"   ",NROCHEQUE,"    ",CODBANCO,"    ",IMPORTE_CH,"  ",CLIENTE()
        REN=REN+1
        IF REN>55
          EJECT
          REN=80
        ENDIF
        TOTAL+=IMPORTE_CH
        TOTALPAR+=IMPORTE_CH
      ENDIF
      SKIP
    ENDDO
  ENDIF
  ?  " TOTAL DEL DIA :"+DTOC(FEC2)+"                             ",TRANSFORM(TOTALPAR,"@E 999,999.99")
  ?
  ? REPLICATE("-",80)
  ?
  ?  " TOTALES GENERAL :                                 ",TRANSFORM(TOTAL,"@E 999,999.99")
  ?
  ? REPLICATE("-",80)
  EJECT
  ENDPRN()
ENDDO

*********************************

PROCEDURE LISTADEVO

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 18,79 DOUBLE
DO WHILE .T.
  PROV=0
  FEC1:=FEC2:=FEC3:=DATE()
  TOTALPAR=0
  TOTAL=0
  @ 15,36 SAY "INGRESE FECHA DESDE:"GET FEC1
  @ 16,36 SAY "INGRESE FECHA HASTA:"GET FEC3
  READ
  IF LASTKEY()=27
    RESTORE SCREEN FROM BUF6
    RETURN
  ENDIF
  SELECT CHEQ_TER
  SET ORDER TO 3
  DBSEEK(DTOS(FEC1),.T.)
  STARTPRN()
  IF !EOF() 
    HOJA=1
    REN=80
    FEC2=VTOCHEQUE
    DO WHILE !EOF() .AND. VTOCHEQUE<=FEC3    
      IF REN>75
        @ 00,00 SAY CHR(14)+CHR(18)+"CHEQUES DEVUELTOS"+CHR(18)
        @ 02,00 SAY "EMPRESA: "+EMPRESA
        @ 02,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
        @ 03,00 SAY "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC3)
        @ 05,00 SAY REPLICATE("-",80)
        @ 06,00 SAY "FECHA    N§ CHEQUE          BANCO       IMPORTE           CLIENTE"
        @ 07,00 SAY REPLICATE("-",80)
        fila=8
        REN=0
        HOJA=HOJA+1
      ENDIF
      IF DEV_CHE 
        ? VTOCHEQUE,"   ",NROCHEQUE,"    ",CODBANCO,"    ",IMPORTE_CH,"  ",CLIENTE()
        REN=REN+1
        IF REN>55
          EJECT
          REN=80
        ENDIF
        TOTAL+=IMPORTE_CH
      ENDIF
      SKIP
    ENDDO
  ENDIF
  ? REPLICATE("-",80)
  ?
  ?  " TOTALES GENERAL :                                 ",TRANSFORM(TOTAL,"@E 999,999.99")
  ?
  ? REPLICATE("-",80)
  EJECT
  ENDPRN()
ENDDO

*************************

PROCEDURE encabeza

@ 00,12 SAY CHR(14) + ">> CHEQUES EN CARTERA <<" + CHR(20)
@ 02,03 SAY CHR(14) + CHR(15) + EMPRESA + CHR(20) + CHR(18)
DO CASE
    CASE pca2=1
        @ 02,26 SAY "LISTADO DE CHEQUES POR FECHA DE CARGA"
    CASE pca2=2
        @ 02,26 SAY "LISTADO TOTAL DE CHEQUES EN CARTERA"
    CASE pca2=3
        @ 02,26 SAY "LISTADO DE CHEQUES POR FECHA DE VENCIMIENTO"
    CASE pca2=4
        @ 02,26 SAY "LISTADO DE CHEQUES POR CONDICION"
    CASE pca2=5
        @ 02,26 SAY "LISTADO DE CHEQUES POR FECHA DE EGRESO"
ENDCASE
IF pca2=1 .OR. pca2=3 .OR. pca2=5
    @ 04,02 SAY "DESDE:" + DTOC(fecha1) + SPACE(5) + "HASTA:" + DTOC(fecha2)
ENDIF
@ 04,65 SAY "P g. Nro.:"
@ 04,76 SAY hoja PICT "###"
hoja=hoja+1
@ 05,00 SAY REPLICATE("_",80)
DO CASE
    CASE pca2=1
        @ 06,05 SAY CHR(15) + "Cliente                    Cheque               Banco                Vto. cheque     Cond.      Recibo      Factura      Importe" + CHR(18)
    CASE pca2=2
        @ 06,05 SAY CHR(15) + "Cliente                    Cheque               Banco                Vto. cheque     Cond.      Recibo      Factura      Importe" + CHR(18)
    CASE pca2=3
        @ 06,00 SAY "Nro. de Cheque         Banco            Vencimiento      Cond.       Importe"
    CASE pca2=4
        @ 06,05 SAY CHR(15) + "Cliente                        Cheque           Banco              Vto. cheque      Cond.      Recibo       Factura       Importe" + CHR(18)
    CASE pca2=5
        @ 06,00 SAY + CHR(15) + "Nro. de Cheque          Banco          Vencimiento    Cond.      Importe            Dpsto. Cta.         Provee.             Fec Egreso" + chr(18)
ENDCASE
@ 07,00 SAY REPLICATE("_",80)
linea=8
RETURN

**************************************************************
PROCEDURE listador

DO CASE
    CASE pca2=1
        SELE 1
        SET ORDER TO 5
        DBSEEK (dtos(fecha1),.T.)
        IF EOF() .OR. fechacarga <> fecha1
            ERROR("Fecha de inicio no v lida")
            RETURN
        ENDIF
        SELE 2
        SET ORDER TO 1
        SELE 4
        SET ORDER TO 1
    CASE pca2=2
        SELE 1
        SET ORDER TO 2
        SELE 2
        SET ORDER TO 1
        SELE 4
        SET ORDER TO 1
    CASE pca2=3
            SELE 1
            SET ORDER TO 3
            DBSEEK(dtos(fecha1),.T.)
            IF EOF() .OR. vtocheque <> fecha1
                ERROR("Fecha de inicio no v lida")
                RETURN
            ENDIF
        SELE 4
        SET ORDER TO 1
    CASE pca2=4
        SELE 1
        SET ORDER TO 5
        SELE 2
        SET ORDER TO 1
        SELE 4
        SET ORDER TO 1
    CASE pca2=5
        SELE 1
        SET ORDER TO 4
        DBSEEK(Dtos(fecha1),.T.)
        IF EOF() .OR. egreso_che <> fecha1
          ERROR("Fecha de inicio no v lida")
          RETURN
        ENDIF
        SELE 3
        SET ORDER TO 1
        SELE 4
        SET ORDER TO 1
ENDCASE
startprn()
encabeza()
detalle()
endprn()
@ 17,40 CLEAR TO 21,70
RETURN

**************************************************************
PROCEDURE detalle

DO CASE
    CASE pca2=1
        SELE 1
        SEEK dtos(fecha1)
        DO WHILE .NOT. EOF()
            SELE 1
            cli=cliente
            banco=codbanco
            SELE 2
            SEEK cli
            nombre=Nombre
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            @ linea,00 SAY CHR(15) + STR(cli) +" "+ nombre + SPACE(2) + nrocheque + SPACE(5) + banco + " " + nomban + SPACE(5) + DTOC(vtocheque) + SPACE(8) + cond_cheq + SPACE(8) + nrorecibo + SPACE(5) + nrofactura + SPACE(4) + STR(importe_ch) + CHR(18)
            linea=linea+1
            IF linea > 65
                encabeza()
            ENDIF
            do case
              case cond_cheq="1" .or. cond_cheq="3"
                tot1=tot1+importe_ch
              case cond_cheq="2" .or. cond_cheq="4"
                tot2=tot2+importe_ch
              case cond_cheq="5"
                tot3=tot3+importe_ch
            endcase
            SKIP
            IF fechacarga>fecha2
                EXIT
            ENDIF
        ENDDO
        IF linea > 57
            encabeza()
        ENDIF
        @ linea+1,00 SAY REPLICATE("_",80)
        linea=linea+5
        @ linea,10 SAY "Cheques al portador: "
        @ linea,50 SAY tot1 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 9,999,999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 9,999,999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
    CASE pca2=2
        SELE 1
        SET ORDER TO 2
        GO TOP
        DO WHILE !EOF()
            cli=cliente
            banco=codbanco
            SELE 2
            SEEK cli
            nombre=Nombre
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            @ linea,00 SAY CHR(15) + STR(cli) +" "+ nombre + SPACE(2) + nrocheque + SPACE(5) + banco + " " + nomban + SPACE(5) + DTOC(vtocheque) + SPACE(8) + cond_cheq + SPACE(8) + nrorecibo + SPACE(5) + nrofactura + SPACE(4) + STR(importe_ch) + CHR(18)
            linea=linea+1
            IF linea > 65
                encabeza()
            ENDIF
            do case
              case cond_cheq="1" .or. cond_cheq="3"
                tot1=tot1+importe_ch
              case cond_cheq="2" .or. cond_cheq="4"
                tot2=tot2+importe_ch
              case cond_cheq="5"
                tot3=tot3+importe_ch
            endcase
            SKIP
        ENDDO
        IF linea > 57
            encabeza()
        ENDIF
        @ linea+1,00 SAY REPLICATE("_",80)
        linea=linea+5
        @ linea,10 SAY "Cheques al portador: "
        @ linea,50 SAY tot1 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 9,999,999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 9,999,999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
    CASE pca2=3
        SELE 1
        SET ORDER TO 3
        SEEK dtos(fecha1)
        DO WHILE .NOT. EOF()
            banco=codbanco
            SELE 4
            SET ORDER TO 1
            SEEK banco
            nomban=denombanco
            SELE 1
            If !Dev_Che .AND. Empty(Egreso_Che) 
              @ linea,00 SAY nrocheque + SPACE(6) + banco +" " + nomban + SPACE(6) + DTOC(vtocheque) + SPACE(10) + cond_cheq + SPACE(9) + STR(importe_ch)
              linea=linea+1
              do case
                case cond_cheq="1" .or. cond_cheq="3"
                  tot1=tot1+importe_ch
                case cond_cheq="2" .or. cond_cheq="4"
                  tot2=tot2+importe_ch
                case cond_cheq="5"
                  tot3=tot3+importe_ch
              endcase
            Endif
            IF linea > 65
                encabeza()
            ENDIF
            SKIP
            IF vtocheque>fecha2
                EXIT
            ENDIF
        ENDDO
        IF linea > 57
            encabeza()
        ENDIF
        @ linea+1,00 SAY REPLICATE("_",80)
        linea=linea+5
        @ linea,10 SAY "Cheques al portador: "
        @ linea,50 SAY tot1 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 9,999,999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 9,999,999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
    CASE pca2=4
        SELE 1
        GO TOP
        DO WHILE .NOT. EOF()
            cli=cliente
            banco=codbanco
            SELE 2
            SEEK cli
            nombre=Nombre
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            linea=linea+1
            do case
              case pp=1
               if cond_cheq="1" .or. cond_cheq="3"
                  tot1=tot1+importe_ch
                  @ linea,00 SAY CHR(15)+STR(cli)+" "+nombre+SPACE(2)+nrocheque+SPACE(5)+banco+" "+nomban+SPACE(5)+DTOC(vtocheque)+SPACE(8)+cond_cheq+SPACE(8)+nrorecibo+SPACE(5)+nrofactura+SPACE(4)+STR(importe_ch)+CHR(18)
               endif
              case pp=2
                if cond_cheq="2" .or. cond_cheq="4"
                  tot2=tot2+importe_ch
                  @ linea,00 SAY CHR(15)+STR(cli)+" "+nombre+SPACE(2)+nrocheque+SPACE(5)+banco+" "+nomban+SPACE(5)+DTOC(vtocheque)+SPACE(8)+cond_cheq+SPACE(8)+nrorecibo+SPACE(5)+nrofactura+SPACE(4)+STR(importe_ch)+CHR(18)
                endif
              case pp=3
                if cond_cheq="5"
                   tot3=tot3+importe_ch
                   @ linea,00 SAY CHR(15)+STR(cli)+" "+nombre+SPACE(2)+nrocheque+SPACE(5)+banco+" "+nomban+SPACE(5)+DTOC(vtocheque)+SPACE(8)+cond_cheq+SPACE(8)+nrorecibo+SPACE(5)+nrofactura+SPACE(4)+STR(importe_ch)+CHR(18)
                 endif
            endcase
            IF linea > 65
              encabeza()
            ENDIF
            SKIP
        ENDDO
        IF linea > 57
            encabeza()
        ENDIF
        @ linea+1,00 SAY REPLICATE("_",80)
        linea=linea+5
        do case
          case pp=1
            @ linea,10 SAY "Cheques al portador: "
            @ linea,50 SAY tot1 PICT "@E 9,999,999.99"
          case pp=2
            @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
            @ linea,50 SAY tot2 PICT "@E 9,999,999.99"
          case pp=3
            @ linea,10 SAY "Documentos a Cobrar :"
            @ linea,50 SAY tot3 PICT "@E 9,999,999.99"
        endcase
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
    CASE pca2=5
        SELE 1
        SEEK dtos(fecha1)
        DO WHILE .NOT. EOF()
            banco=codbanco
            nropro=cod_provee
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 3
            SEEK nropro
            nompro=mpr_denom
            SELE 1
            @ linea,00 SAY CHR(15) + nrocheque + SPACE(6) + banco +" " + nomban + SPACE(6) + DTOC(vtocheque) + SPACE(6) + cond_cheq + SPACE(8) + STR(importe_ch) + SPACE(12) + depos_cta + SPACE(6) + nompro + SPACE(5) + DTOC(egreso_che) + CHR(18)
            linea=linea+1
            IF linea > 65
                encabeza()
            ENDIF
            do case
              case cond_cheq="1" .or. cond_cheq="3"
                tot1=tot1+importe_ch
              case cond_cheq="2" .or. cond_cheq="4"
                tot2=tot2+importe_ch
              case cond_cheq="5"
                tot3=tot3+importe_ch
            endcase
            SKIP
            IF egreso_che>fecha2
                EXIT
            ENDIF
        ENDDO
        IF linea > 57
            encabeza()
        ENDIF
        @ linea+1,00 SAY REPLICATE("_",80)
        linea=linea+5
        @ linea,10 SAY "Cheques al portador: "
        @ linea,50 SAY tot1 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 9,999,999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 9,999,999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 9,999,999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
ENDCASE
RETURN
********************************************************
PROCEDURE bmcheques

SAVE SCREEN TO panta6
SELE 1
SET ORDER TO 2
DECLARE campos[12],titulo[12]
campos[1] = ' STR(cliente,8) '
campos[2] = ' nrocheque '
campos[3] = ' codbanco '
campos[4] = ' DTOC(vtocheque) '
campos[5] = ' cond_cheq '
campos[6] = ' nrorecibo '
campos[7] = ' nrofactura '
campos[8] = ' STR(importe_ch) '
campos[9] = ' depos_cta '
campos[10] = ' STR(cod_provee) '
campos[11] = ' DTOC(egreso_che) '
campos[12] = ' DTOC(fechacarga) '
SET COLOR TO /W
titulo[1] = ' Nro. CLIENTE '
titulo[2] = ' Nro. CHEQUE '
titulo[3] = ' C¢d. BANCO '
titulo[4] = ' Vto. CHEQUE '
titulo[5] = ' Cond. CHEQUE '
titulo[6] = ' Nro. RECIBO '
titulo[7] = ' Nro. FACTURA '
titulo[8] = ' IMPORTE '
titulo[9] = 'Dpsto. Cta. '
titulo[10] = ' PROVEEDOR '
titulo[11] = ' Fec. EGRESO '
titulo[12] = ' Fec. CARGA '
SET COLOR TO
panta7= SAVESCREEN(06,00,24,79)
@ 06,00 TO 24,79 DOUBLE
DBEDIT(07,01,23,78,campos,' ','',titulo)
RESTSCREEN(06,00,24,79,panta7)
IF LASTKEY()=27
    RESTORE SCREEN FROM panta6
    RETURN
ELSE
    @ 06,00 CLEAR TO 08,79
    @ 06,00 TO 08,79
    opi2 = 1
    @ 07,10 PROMPT ' MODIFICA CHEQUE '
    @ 07,33 PROMPT ' ELIMINA CHEQUE '
    @ 07,55 PROMPT ' VUELVE A CONSULTA '
    MENU TO opi2
    IF LASTKEY()=27
        @ 07,04 CLEAR TO 07,77
        RETURN
    ENDIF
    DO CASE
      CASE opi2 = 1
          @ 09,02 TO 23,79 DOUBLE
          STORE cliente TO cli
          STORE cod_provee TO copro
          STORE codbanco TO coban
          STORE nrocheque TO numche
          STORE vtocheque TO venche
          STORE nrorecibo TO numrec
          STORE nrofactura TO numfac
          STORE cond_cheq TO condi
          STORE importe_ch TO impo
          STORE depos_cta TO decu
          STORE egreso_che TO egreche
          STORE fechacarga TO fechcar
          nRLock()
          @ 11,03 SAY "N£mero de Cliente ->" GET cli PICT "99999999"
          @ 13,03 SAY "N£mero de Cheque :" GET numche
          @ 15,03 SAY "Fecha de Vencimiento: " GET venche
          @ 17,03 SAY "C¢digo de Banco: " GET coban VALID exist('4','1',coban)
          @ 19,03 SAY "Condici¢n Cheque: " GET condi VALID condi$'1/2'
          @ 21,03 SAY "N£mero de Recibo: " GET numrec
          @ 11,43 SAY "N£mero de Factura: " GET numfac
          @ 13,43 SAY "Importe del Cheque: " GET impo
          @ 15,43 SAY "Dep¢sito Cuenta: " GET decu
          @ 17,43 SAY "C¢digo de Proveedor: " GET copro
          @ 19,43 SAY "Fecha de Egreso: " GET egreche
          @ 21,43 SAY "Fecha de Carga: " GET fechcar
          READ
          SELE 1
          nRLock()
          REPLACE cliente WITH cli, codbanco WITH coban, cod_provee WITH copro, vtocheque WITH venche, cond_cheq WITH condi, ;
                  egreso_che WITH egreche, fechacarga WITH fechcar, depos_cta WITH decu, importe_ch WITH impo,nrorecibo WITH numrec, ;
                  nrofactura WITH numfac, nrocheque WITH numche
          unlock
          @ 09,00 CLEAR
      CASE opi2 = 2
          @ 09,02 TO 23,79 DOUBLE
          @ 11,03 SAY "N£mero de Cliente ->" + STR(cliente)
          @ 13,03 SAY "N£mero de Cheque :" + nrocheque
          @ 15,03 SAY "Fecha de Vencimiento: " + DTOC(vtocheque)
          @ 17,03 SAY "C¢digo de Banco: " + codbanco
          @ 19,03 SAY "Condici¢n Cheque: " + cond_cheq
          @ 21,03 SAY "N£mero de Recibo: " + nrorecibo
          @ 11,43 SAY "N£mero de Factura: " + nrofactura
          @ 13,43 SAY "Importe del Cheque: " + STR(importe_ch)
          @ 15,43 SAY "Dep¢sito Cuenta: " + depos_cta
          @ 17,43 SAY "C¢digo de Proveedor: " + STR(cod_provee)
          @ 19,43 SAY "Fecha de Egreso: " + DTOC(egreso_che)
          @ 21,43 SAY "Fecha de Carga: " + DTOC(fechacarga)
          confbaj=" "
          SET CONFIRM ON
          @ 22,50 SAY "Confirma Baja :" GET confbaj PICT "@!" VALID confbaj$'S/N'
          READ
          IF LASTKEY()=27
              @ 09,00 CLEAR
              RESTORE SCREEN FROM panta6
          ENDIF
          SET CONFIRM OFF
          IF confbaj ="S"
              nRLOCK()
              DELE
              unlock
          ENDIF
          @ 09,02 CLEAR TO 23,79
          RETURN
      CASE opi2 = 3
          RETURN
    ENDCASE
    @ 06,00 CLEAR
ENDIF
RETURN

*********************************************
PROCEDURE muepro

@ 13,40 CLEAR TO 22,78
DECLARE camp[2],tit[2]
camp[1] = ' mpr_codpro '
camp[2] = ' mpr_denom '
tit[1] = ' C¢d. Prov. '
tit[2] = ' Denominaci¢n '
@ 13,09 TO 22,71 DOUBLE
DBEDIT(14,10,21,70, camp,'','',tit)
codpro=mpr_codpro
RETURN

*******************************
PROCEDURE consbanc

STORE 0 TO chare
SAVE SCREEN TO car1
DO WHILE .T.
    @ 17,66 TO 24,79
    menu1=1
    @ 18,67 PROMPT ' POR BANCO  '
    @ 19,67 PROMPT '  POR VTO.  '
    @ 20,67 PROMPT ' POR CHEQUE '
    @ 21,67 PROMPT 'POR EMISION '
    @ 22,67 PROMPT 'CH/DEBITADOS'
    @ 23,67 PROMPT '   TOTAL    '
    MENU TO menu1
    IF LASTKEY()=27
        RESTORE SCREEN FROM car1
        RETURN
    ENDIF
    DO CASE
        CASE menu1 = 1
            lisporban(.T.)
        CASE menu1 = 2
            chare=0
            lisporpan()
        CASE menu1 = 3
            lisporche()
        CASE menu1 = 4
            chare=1
            lisporpan()
        CASE menu1 = 5
            lisporban(.T.)
        CASE menu1 = 6
            lisporpan()
    ENDCASE
    RESTORE SCREEN FROM car1
ENDDO
RETURN

*************************************
PROCEDURE listbanc

STORE 0 TO caps
SAVE SCREEN TO car2
DO WHILE .T.
    @ 16,66 TO 22,79
    menu1=1
    @ 17,67 PROMPT ' POR BANCO  '
    @ 18,67 PROMPT '  POR VTO.  '
    @ 19,67 PROMPT 'POR EMISION '
    @ 20,67 PROMPT '   TOTAL    '
    @ 21,67 PROMPT ' PROYECCION '
    MENU TO menu1
    IF LASTKEY()=27
        RESTORE SCREEN FROM car2
        RETURN
    ENDIF
    DO CASE
        CASE menu1 = 1
            menu2 = 1
            lisporban(.F.)
        CASE menu1 = 2
            caps=0
            chare=1
            lisporvto()
        CASE menu1 = 3
            caps=1
            chare=0
            lisporemi()
        CASE menu1 = 4
            listotal()
        CASE menu1 = 5
            LSTCHEQPROP()
    ENDCASE
    RESTORE SCREEN FROM car2
ENDDO
RETURN

***************************************************
PROCEDURE enc2

IF menu1=2
    color(0,21,'VTO. DE CHEQUES PROPIOS - POR FECHA DE VTO. ','w+')
    @ 2,01 SAY "DESDE: " + DTOC(fecha1) + "   HASTA: " + DTOC(fecha2)
ELSE
    color(0,20,'VTO. DE CHEQUES PROPIOS - POR FECHA DE VTO.- TOTAL ','w+')
ENDIF
@ 1,01 SAY EMPRESA
@ 3,00 SAY REPLICATE(CHR(196),80)
color(4,00,'Banco    Nro. de Cheque      Proveedor                Fecha de Vto.      Importe','/w')
@ 5,00 SAY REPLICATE(CHR(196),80)
lino=6
SELE 2
SET ORDER TO 3
RETURN
***********************************************
PROCEDURE deta

SELE 2
SET ORDER TO 1
totpar=0
DO WHILE vtocheque == fechaaux .AND. !EOF()
    @ lino,20 SAY nrocheque
    @ lino,40 SAY nompro
    @ lino,68 SAY importeche PICT "@E 999,999.99"
    totpar=totpar+importeche
    lino=lino+1
    IF lino>contlin
        DO CASE
            CASE pc1=2
                @ lino,00 SAY REPLICATE(CHR(196),80)
                lino=lino+1
                @ lino,01 SAY "*** TRANSPORTE *** "
                @ lino,68 SAY totpar PICT "@E 999,999.99"
                lino=lino+1
                @ lino,00 SAY REPLICATE(CHR(196),80)
                lino=lino+1
                INKEY(0)
                CLEAR
                encab()
                @ lino,01 SAY "*** TRANSPORTE *** "
                @ lino,68 SAY totpar PICT "@E 999,999.99"
                lino=lino+1
                @ lino,01 SAY DTOC(fechaaux)
            CASE pc1=3
                @ lino,00 SAY REPLICATE(CHR(196),80)
                lino=lino+1
                @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
                @ lino,69 SAY totpar PICT "@E 999,999.99"
                lino=lino+1
                @ lino,00 SAY REPLICATE(CHR(196),80)
                encab()
                @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
                @ lino,69 SAY totpar PICT "@E 999,999.99"
                lino=lino+1
                @ lino,01 SAY DTOC(fechaaux)
        ENDCASE
    ENDIF
    SELE 2
    SET ORDER TO 1
    SKIP
    numpro=proveedor
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    nompro=mpr_denom
    SELE 2
    SET ORDER TO 1
ENDDO
@ lino,00 SAY REPLICATE(CHR(205),80)
lino=lino+1
IF pc1=2
    @ lino,10 SAY "TOTAL: "
    @ lino,68 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    INKEY(0)
    CLEAR
    encab()
ELSE
    @ lino,10 SAY CHR(14) + CHR(15 ) + "TOTAL: " + CHR(18) + CHR(20)
    @ lino,71 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+2
ENDIF
totgen=totgen+totpar
STORE vtocheque TO fechaaux
RETURN
***************************************************
PROCEDURE encab

SELE 1
SET ORDER TO 1
SEEK numban
nomban=tb_denom
IF pc1=2
    color(0,20,' VENCIMIENTO DE CHEQUES PROPIOS - POR BANCO ','w+')
    @ 1,01 SAY EMPRESA
    SET COLOR TO W+
    @ 2,01 SAY "DESDE: " + DTOC(fecha1) + " AL " + DTOC(fecha2)
    SET COLOR TO
    @ 3,10 SAY numban + SPACE(5) + nomban
    @ 4,00 SAY REPLICATE(CHR(196),80)
    color(5,02,'Vtos. al        Nro. de Cheque                Proveedor             Importe','/w')
    @ 6,00 SAY REPLICATE(CHR(196),80)
    lino=7
ELSE
    IF lino+7 > 65
        lino=0
    ENDIF
    hoja=hoja+1
    @ lino,00 SAY CHR(14) + " VENCIMIENTO DE CHEQUES PROPIOS - POR BANCO " + CHR(20)
    @ lino+1,01 SAY EMPRESA
    @ lino+2,01 SAY "DESDE: " + DTOC(fecha1) + "   HASTA: " + DTOC(fecha2)
    @ lino+2,65 SAY "P g. Nro.:"
    @ lino+2,75 SAY hoja PICT "999"
    @ lino+3,10 SAY CHR(14) + CHR(15) + numban + SPACE(5) + nomban + CHR(18) + CHR(20)
    @ lino+4,00 SAY REPLICATE(CHR(196),80)
    @ lino+5,02 SAY "Vtos. al        Nro. de Cheque                Proveedor             Importe"
    @ lino+6,00 SAY REPLICATE(CHR(196),80)
    lino=lino+7
ENDIF
SELE 2
SET ORDER TO 1
RETURN

***************************************************
PROCEDURE lisporvto

SAVE SCREEN TO car3
SELE 2
SET ORDER TO 3
SET FILTER TO acreditado#"S"
GO TOP
DO WHILE .T.
    IF menu1=2.OR.menu1=3
        STORE date() TO fecha1,fecha2
        @ 10,45 TO 16,61
        @ 11,51 SAY "FECHA"
        @ 13,46 SAY "DESDE:" GET fecha1
        @ 15,46 SAY "HASTA:" GET fecha2
        READ
        IF LASTKEY()=27
            RESTORE SCREEN FROM car3
            RETURN
        ENDIF
        feso=fecha1
        SELE 2
        DBSEEK(DTOS(feso),.t.)
        WHILE !EOF()
            DBSEEK(DTOS(feso),.t.)
            feso=feso+1
            IF feso>fecha2
                ERROR('Fecha de Comienzo no VALIDA')
                RETURN
            ENDIF
        ENDDO
    ELSE
        GO TOP
    ENDIF
    contlin=65
    STORE SPACE(25) TO nomban,nompro
    STORE proveedor TO nropro
    SELE 3
    SET ORDER TO 1
    SEEK nropro
    STORE mpr_denom TO nompro
    STORE 0 TO totpar,hoja,lino
    SELE 2
    startprn()
    enc(3)
    sen=0
    detal(3)
    endprn()
    RESTORE SCREEN FROM car3
    RETURN
ENDDO
RESTORE SCREEN FROM car3
RETURN
*******************************************
PROCEDURE detal(x)

SELE 2
DO WHILE vtocheque>=fecha1.AND.vtocheque<=fecha2.AND.!EOF().AND.acreditado#"S"
    numpro=proveedor
    numban=nroctaban
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    IF !EOF()
        nompro=mpr_denom
    ELSE
        nompro=mae_bank->firma+SPACE(5)
    ENDIF
    SELE 1
    SET ORDER TO 1
    SEEK numban
    nomban=tb_denom
    sele mae_bank
    @ lino,01 SAY CHR(15) + nomban + SPACE(10) + nrocheque + SPACE(12) + nompro + SPACE(8) + DTOC(fecemision) + SPACE(3) + DTOC(vtocheque) + SPACE(15) + STR(importeche) + CHR(18)
    totpar=totpar+importeche
    lino=lino+1
    IF lino>contlin
        @ lino,00 SAY REPLICATE(CHR(196),80)
        lino=lino+1
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
        @ lino,00 SAY REPLICATE(CHR(196),80)
        enc(x)
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
    ENDIF
    SKIP
    SELE 2
ENDDO
@ lino,00 SAY REPLICATE(CHR(205),80)
lino=lino+1
IF pc1=2
    @ lino,10 SAY "TOTAL: "
    @ lino,68 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    INKEY(0)
    @ 03,00 CLEAR
    enc(x)
ELSE
    @ lino,10 SAY CHR(14) + CHR(15 ) + "TOTAL: " + CHR(18) + CHR(20)
    @ lino,71 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+2
ENDIF
RETURN
***************************************************
PROCEDURE enc(x)

IF lino+7 > 65
    lino=0
ENDIF
hoja=hoja+1
@ lino,10 SAY CHR(15)+CHR(14) + "Vencimientos de Cheques Propios" + CHR(20)+CHR(18)
@ lino+1,01 SAY EMPRESA
@ lino+2,01 SAY "DESDE: " + DTOC(fecha1) + "   HASTA: " + DTOC(fecha2)
@ lino+2,65 SAY "P g. Nro.:"
@ lino+2,75 SAY hoja PICT "999"
@ lino+3,00 SAY REPLICATE(CHR(196),80)
@ lino+4,05 SAY CHR(15) + "Banco                    Nro. de Cheque                    Proveedor               Emisi¢n   Vencimiento              Importe" + CHR(18)
@ lino+5,00 SAY REPLICATE(CHR(196),80)
lino=lino+6
SELE 2
SET ORDER TO (x)
RETURN

***************************************************
PROCEDURE lisporemi

SAVE SCREEN TO car3
SELE 2
SET ORDER TO 5
SET FILTER TO acreditado#"S"
GO TOP
DO WHILE .T.
    STORE date() TO fecha1,fecha2
    @ 10,45 TO 16,61
    @ 11,51 SAY "FECHA"
    @ 13,46 SAY "DESDE:" GET fecha1
    @ 15,46 SAY "HASTA:" GET fecha2
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM car3
        RETURN
    ENDIF
    feso=fecha1
    SELE 2
    DBSEEK(DTOS(feso),.t.)
    DO WHILE !EOF()
        DBSEEK(DTOS(feso),.t.)
        feso=feso+1
        IF Eof() .or. feso>fecha2
            SAVE SCREEN TO car4
            @ 10,45 CLEAR TO 16,63
            @ 12,25 TO 14,63
            color(13,30,'Fecha de Comienzo no VALIDA','w+')
            @ 23,20 SAY "Pulse tecla para continuar..."
            INKEY(0)
            @ 10,45 CLEAR TO 23,63
            RESTORE SCREEN FROM car4
            RETURN
        ENDIF
    ENDDO
    contlin=65
    STORE SPACE(25) TO nomban,nompro
    STORE proveedor TO nropro
    SELE 3
    SET ORDER TO 1
    SEEK nropro
    STORE mpr_denom TO nompro
    STORE 0 TO totpar,hoja,lino
    SELE 2
    startprn()
    enc(5)
    sen=0
    detalemi(5)
    endprn()
    RESTORE SCREEN FROM car3
    RETURN
ENDDO
RESTORE SCREEN FROM car3
RETURN
*******************************************
PROCEDURE detalemi(x)

SELE 2
DO WHILE fecemision>=fecha1.AND.fecemision<=fecha2.AND.!EOF()
    numpro=proveedor
    numban=nroctaban
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    IF !EOF()
        nompro=mpr_denom
    ELSE
        nompro=mae_bank->firma+SPACE(5)
    ENDIF
    SELE 1
    SET ORDER TO 1
    SEEK numban
    nomban=tb_denom
    sele mae_bank
    @ lino,01 SAY CHR(15) + nomban + SPACE(10) + nrocheque + SPACE(12) + nompro + SPACE(8) + DTOC(fecemision) + SPACE(3) + DTOC(vtocheque) + SPACE(15) + STR(importeche) + CHR(18)
    totpar=totpar+importeche
    lino=lino+1
    IF lino>contlin
        @ lino,00 SAY REPLICATE(CHR(196),80)
        lino=lino+1
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
        @ lino,00 SAY REPLICATE(CHR(196),80)
        enc(x)
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
    ENDIF
    SKIP
    SELE 2
ENDDO
@ lino,00 SAY REPLICATE(CHR(205),80)
lino=lino+1
IF pc1=2
    @ lino,10 SAY "TOTAL: "
    @ lino,68 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    INKEY(0)
    @ 03,00 CLEAR
    enc(x)
ELSE
    @ lino,10 SAY CHR(14) + CHR(15 ) + "TOTAL: " + CHR(18) + CHR(20)
    @ lino,71 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+2
ENDIF
RETURN
***************************************************
PROCEDURE enci

IF lino+7 > 65
    lino=0
ENDIF
hoja=hoja+1
@ lino,10 SAY CHR(15)+CHR(14) + "CHEQUES PROPIOS POR FECHA DE EMISION" + CHR(20)+CHR(18)
@ lino+1,01 SAY EMPRESA
@ lino+2,01 SAY "DESDE: " + DTOC(fecha1) + "   HASTA: " + DTOC(fecha2)
@ lino+2,65 SAY "P g. Nro.:"
@ lino+2,75 SAY hoja PICT "999"
@ lino+3,00 SAY REPLICATE(CHR(196),80)
@ lino+4,05 SAY CHR(15) + "Banco                    Nro. de Cheque                    Proveedor               Emisi¢n   Vencimiento              Importe" + CHR(18)
@ lino+5,00 SAY REPLICATE(CHR(196),80)
lino=lino+6
SELE 2
SET ORDER TO 5
RETURN

************************************************
PROCEDURE listotal

SAVE SCREEN TO car3
DO WHILE .T.
    numban=SPACE(10)
    contlin=62
    startprn()
    STORE SPACE(25) TO nomban,nompro
    SELE 2
    SET ORDER TO 3
    GO TOP
    STORE proveedor TO nropro
    numban=nroctaban
    SELE 3
    SET ORDER TO 1
    SEEK nropro
    IF !EOF()
        STORE mpr_denom TO nompro
    ELSE
        STORE mae_bank->firma+SPACE(5) TO nompro
    ENDIF
    SELE 1
    SET ORDER TO 1
    SEEK numban
    STORE tb_denom TO nomban
    STORE 0 TO totpar,hoja,lino
    SELE 2
    SET ORDER TO 3
    enctot()
    detaltot()
    RESTORE SCREEN FROM car3
    @ lino+1,0 SAY " "
    endprn()
    EXIT
ENDDO
RESTORE SCREEN FROM car3
RETURN
***********************************************
PROCEDURE detaltot

DO WHILE !EOF()
    @ lino,01 SAY CHR(15) + nomban + SPACE(10) + nrocheque + SPACE(15) + nompro + SPACE(15) + DTOC(vtocheque) + SPACE(15) + STR(importeche) + CHR(18)
    totpar=totpar+importeche
    lino=lino+1
    IF lino>contlin
        @ lino,00 SAY REPLICATE(CHR(196),80)
        lino=lino+1
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
        @ lino,00 SAY REPLICATE(CHR(196),80)
        enctot()
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
    ENDIF
    SKIP
    numpro=proveedor
    numban=nroctaban
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    nompro=mpr_denom
    SELE 1
    SET ORDER TO 1
    SEEK numban
    nomban=tb_denom
    SELE 2
    SET ORDER TO 3
ENDDO
@ lino,00 SAY REPLICATE(CHR(205),80)
lino=lino+1
@ lino,10 SAY CHR(14) + CHR(15 ) + "TOTAL: " + CHR(18) + CHR(20)
@ lino,71 SAY totpar PICT "@E 999,999.99"
lino=lino+1
@ lino,00 SAY REPLICATE(CHR(205),80)
lino=lino+2
RETURN
***************************************************
PROCEDURE enctot

IF lino+7 > 65
    lino=0
ENDIF
hoja=hoja+1
@ lino,00 SAY CHR(14) + "LISTADO TOTAL DE CHEQUES PROPIOS - POR VTO. " + CHR(20)
@ lino+1,01 SAY EMPRESA
@ lino+2,65 SAY "P g. Nro.:"
@ lino+2,75 SAY hoja PICT "999"
@ lino+3,00 SAY REPLICATE(CHR(196),80)
@ lino+4,05 SAY CHR(15) + "Banco                    Nro. de Cheque                    Proveedor                      Fecha de Vto.               Importe" + CHR(18)
@ lino+5,00 SAY REPLICATE(CHR(196),80)
lino=lino+6
SELE 2
SET ORDER TO 3
RETURN

***********************************************
PROCEDURE detaltot1

DO WHILE !EOF()
    @ lino,01 SAY CHR(15) + nomban + SPACE(10) + nrocheque + SPACE(15) + nompro + SPACE(15) + DTOC(vtocheque) + SPACE(15) + STR(importeche) + CHR(18)
    totpar=totpar+importeche
    lino=lino+1
    IF lino>contlin
        @ lino,00 SAY REPLICATE(CHR(196),80)
        lino=lino+1
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
        @ lino,00 SAY REPLICATE(CHR(196),80)
        enctot()
        @ lino,01 SAY CHR(14) + CHR(15) + "*** TRANSPORTE *** " + CHR(18) + CHR(20)
        @ lino,69 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
    ENDIF
    SKIP
    numpro=proveedor
    numban=nroctaban
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    nompro=mpr_denom
    SELE 1
    SET ORDER TO 1
    SEEK numban
    nomban=tb_denom
    SELE 2
    SET ORDER TO 3
ENDDO
@ lino,00 SAY REPLICATE(CHR(205),80)
lino=lino+1
@ lino,10 SAY CHR(14) + CHR(15 ) + "TOTAL: " + CHR(18) + CHR(20)
@ lino,71 SAY totpar PICT "@E 999,999.99"
lino=lino+1
@ lino,00 SAY REPLICATE(CHR(205),80)
lino=lino+2
RETURN
***************************************************
PROCEDURE enctot1

IF lino+7 > 65
    lino=0
ENDIF
hoja=hoja+1
IF menu2=1
    @ lino,21 SAY "VTO. DE CHEQUES PROPIOS - POR B A N C O "
    @ 01,01 SAY "DESDE: " + DTOC(fecha1) + "   HASTA: " + DTOC(fecha2)
ELSE
    IF menu2=2
        @ lino,21 SAY "VTO. DE CHEQUES PROPIOS - POR FECHA DE VTO. "
    ELSE
        IF menu2=3
            @ lino,00 SAY "CONSULTA DE CH/PROPIOS POR FECHA DE EMISION"
        ELSE
            @ lino,00 SAY CHR(14) + "LISTADO TOTAL DE CHEQUES PROPIOS - POR VTO. " + CHR(20)
        ENDIF
    ENDIF
ENDIF
@ lino+1,01 SAY EMPRESA
@ lino+2,65 SAY "P g. Nro.:"
@ lino+2,75 SAY hoja PICT "999"
@ lino+3,00 SAY REPLICATE(CHR(196),80)
@ lino+4,05 SAY CHR(15) + "Banco                    Nro. de Cheque                    Proveedor                      Fecha de Vto.               Importe" + CHR(18)
@ lino+5,00 SAY REPLICATE(CHR(196),80)
lino=lino+6
SELE 2
SET ORDER TO 3
RETURN

*********************************
PROCEDURE lisporpan

SAVE SCREEN TO car3
DO WHILE .T.
    IF menu1=2.OR.menu1=4
        STORE date() TO fecha1,fecha2
        @ 10,45 TO 16,61
        @ 11,51 SAY "FECHA"
        @ 13,46 SAY "DESDE:" GET fecha1
        @ 15,46 SAY "HASTA:" GET fecha2
        READ
        IF LASTKEY()=27
            RESTORE SCREEN FROM car3
            RETURN
        ENDIF
        feso=fecha1
        SELE 2
        IF chare=0
            SET ORDER TO 3
        ELSE
            SET ORDER TO 5
        ENDIF
        SET SOFTSEEK ON
        SEEK DTOS(feso)
        SET SOFTSEEK OFF
        DO WHILE !EOF()
            SELE 2
            IF chare=0
                SET ORDER TO 3
            ELSE
                SET ORDER TO 5
            ENDIF
            SET SOFTSEEK ON
            SEEK DTOS(feso)
            SET SOFTSEEK OFF
            feso=feso+1
            IF feso>fecha2
                SAVE SCREEN TO car4
                @ 10,45 CLEAR TO 16,63
                @ 12,25 TO 14,63
                color(13,30,'Fecha de Comienzo no VALIDA','w+')
                @ 23,20 SAY "Pulse tecla para continuar..."
                INKEY(0)
                @ 10,45 CLEAR TO 23,63
                RESTORE SCREEN FROM car4
                RETURN
            ENDIF
        ENDDO
    ELSE
        SELE 2
        IF chare=0
            SET ORDER TO 3
        ELSE
            SET ORDER TO 5
        ENDIF
        GO TOP
    ENDIF
    contlin=21
    STORE SPACE(25) TO nomban,nompro
    nRLock()
    STORE proveedor TO nropro
    unlock
    SELE 3
    SET ORDER TO 1
    SEEK nropro
    IF !EOF()
        STORE mpr_denom TO nompro
    ELSE
        STORE mae_bank->firma+SPACE(5) TO nompro
    ENDIF
    STORE 0 TO totpar,hoja,lino
    SELE 2
    IF chare=0
        SET ORDER TO 3
    ELSE
        SET ORDER TO 5
    ENDIF
    CLEAR
    enc1()
    sen=0
    IF menu1=2.OR. menu1=4
        detal1()
    ELSE
        sen=1
        detal2()
    ENDIF
    IF sen=1
        EXIT
    ENDIF
    RESTORE SCREEN FROM car3
ENDDO
RESTORE SCREEN FROM car3
RETURN

***************************************************
PROCEDURE enc1

IF menu1=2.OR.menu1=4.OR.menu1=1.OR.menu1=5
    IF menu1=1
        color(00,21,'VTO. DE CHEQUES PROPIOS - POR B A N C O ','w+')
        @ 01,01 SAY "DESDE: " + DTOC(fecha1) + "   HASTA: " + DTOC(fecha2)
    ELSE
        IF menu1=5
            color(00,21,'CHEQUES DEBITADOS POR EL  B A N C O ','w+')
        ELSE
            IF chare=0
                color(00,21,'VTO. DE CHEQUES PROPIOS - POR FECHA DE VTO. ','w+')
            ELSE
                color(00,21,'CONSULTA DE CH/PROPIOS POR FECHA DE EMISION','w+')
            ENDIF
        ENDIF
        @ 02,01 SAY "DESDE: " + DTOC(fecha1) + "   HASTA: " + DTOC(fecha2)
    ENDIF
ELSE
    color(00,20,'VTO. DE CHEQUES PROPIOS - POR FECHA DE VTO.- TOTAL ','w+')
ENDIF
@ 03,00 SAY REPLICATE(CHR(196),80)
color(04,00,'Banco    Nro. de Cheque      Proveedor             Emisi¢n Vencimiento   Importe','/w')
@ 05,00 SAY REPLICATE(CHR(196),80)
lino=6
RETURN

******************************************
PROCEDURE detal1

pul=" "
IF chare=0
    pregu="vtocheque>=fecha1.AND.vtocheque<=fecha2.AND.acreditado#'S'"
ELSE
    pregu="fecemision>=fecha1.AND.fecemision<=fecha2.AND.acreditado#'S'"
ENDIF
DO WHILE .T.
  IF &pregu
    @ lino,00 SAY nroctaban + SPACE(2) + nrocheque + SPACE(2) + nompro + SPACE(2) + DTOC(fecemision)+"  "+ DTOC(vtocheque)
    @ lino,70 SAY importeche PICT "@E 999,999.99"
    totpar=totpar+importeche
    lino=lino+1
    IF lino>contlin
        @ lino,00 SAY REPLICATE(CHR(196),80)
        lino=lino+1
        @ lino,45 SAY "*** TRANSPORTE *** "
        @ lino,70 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
        @ lino,00 SAY REPLICATE(CHR(196),80)
        pul=" "
        SET CONFIRM ON
        @ 24,00 SAY "PULSE UNA TECLA PARA CONTINUAR O [S] PARA SALIR" GET pul PICT "@!"
        READ
        IF LASTKEY()=27.OR.pul="S"
            EXIT
        ENDIF
        @ 03,00 CLEAR
        enc1()
        @ lino,01 SAY "*** TRANSPORTE *** "
        @ lino,70 SAY totpar PICT "@E 999,999.99"
        lino=lino+1
    ENDIF
  ENDIF
  SELE 2
  SKIP
  IF EOF()
      EXIT
  ENDIF
  numpro=proveedor
  SELE 3
  SET ORDER TO 1
  SEEK numpro
  IF !EOF()
      nompro=mpr_denom
  ELSE
      nompro=mae_bank->firma+SPACE(5)
  ENDIF
  SELE 2
ENDDO
IF pul#"S"
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    @ lino,10 SAY "TOTAL: "
    @ lino,70 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    INKEY(0)
    @ 03,00 CLEAR
    enc1()
ENDIF
RETURN

**************************************************************************
PROCEDURE detal2

pul=" "
DO WHILE !EOF()
    @ lino,00 SAY nroctaban + SPACE(2) + nrocheque + SPACE(2) + nompro + SPACE(2) + DTOC(fecemision)+"  "+ DTOC(vtocheque)
    @ lino,70 SAY importeche PICT "@E 999,999.99"
    totpar=totpar+importeche
    lino=lino+1
    IF lino>contlin
        @ lino,00 SAY REPLICATE(CHR(196),80)
        lino=lino+1
        @ lino,45 SAY "*** TRANSPORTE *** "
        @ lino,68 SAY totpar PICT "@E 9,999,999.99"
        lino=lino+1
        @ lino,00 SAY REPLICATE(CHR(196),80)
        pul=" "
        SET CONFIRM ON
        @ 24,00 SAY "PULSE UNA TECLA PARA CONTINUAR O [S] PARA SALIR" GET pul PICT "@!"
        READ
        IF LASTKEY()=27.OR.pul="S"
            EXIT
        ENDIF
        @ 03,00 CLEAR
        enc1()
        @ lino,01 SAY "*** TRANSPORTE *** "
        @ lino,68 SAY totpar PICT "@E 9,999,999.99"
        lino=lino+1
    ENDIF
    SKIP
    numpro=proveedor
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    IF !EOF()
        nompro=mpr_denom
    ELSE
        nompro=mae_bank->firma+SPACE(5)
    ENDIF
    SELE 2
    SET ORDER TO 3
ENDDO
IF pul#"S"
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    @ lino,10 SAY "TOTAL: "
    @ lino,68 SAY totpar PICT "@E 9,999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    INKEY(0)
    @ 03,00 CLEAR
    enc1()
ENDIF
RETURN

********************************************
PROCEDURE lisporban(pant)

Local Car3:=SaveScreen()

DO WHILE .T.
    STORE date() TO fecha1,fecha2
    numban=SPACE(5)
    @ 10,5 Clear To 16,61
    @ 10,5 TO 16,61
    @ 11,6 SAY "FECHA DESDE:" GET fecha1
    @ 12,6 SAY "FECHA HASTA:" GET fecha2
    @ 14,6 SAY "Nro. de Cta. Bancaria:" GET NumBan PICT "@!" Valid AyuCuenta(numban)
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM car3
        RETURN
    ENDIF
    SELE 1
    SET ORDER TO 1
    SEEK numban
    IF EOF()
        ERROR('BANCO SELECCIONADO INEXISTENTE')
        LOOP
    ENDIF
    feso=fecha1
    SELE 2
    SET ORDER TO 3
    SET SOFTSEEK ON
    SEEK DTOS(feso)
    SET SOFTSEEK OFF
    DO WHILE !EOF()
        SELE 2
        SET ORDER TO 3
        SET SOFTSEEK ON
        SEEK DTOS(feso)
        SET SOFTSEEK OFF
        feso=feso+1
        IF feso>fecha2
            ERROR('Fecha de Comienzo no VALIDA',)
            RETURN
        ENDIF
    ENDDO
    contlin=55
    STORE SPACE(25) TO nomban,nompro
    STORE proveedor TO nropro
    SELE 3
    SET ORDER TO 1
    SEEK nropro
    IF !EOF()
        STORE mpr_denom TO nompro
    ELSE
        STORE mae_bank->firma+SPACE(5) TO nompro
    ENDIF
    STORE 0 TO totpar,hoja,lino
    SELE 2
    SET ORDER TO 3
*    CLEAR
*    @ 02,01 SAY "Vencimientos correspondientes al :"+a->tb_denom
    startprn()
    IF LASTKEY()=27
      RESTORE SCREEN FROM car3
      RETURN
    ENDIF
    enc1()
    sen=1
    detal3(Pant)
    endprn()
    IF sen=1
        EXIT
    ENDIF
    RESTORE SCREEN FROM car3
ENDDO
RESTORE SCREEN FROM car3
RETURN

**********************************
PROCEDURE consctaca
**********************************
SELE 2
SET ORDER TO 2
GO TOP
DECLARE campos[1],titulo[1]
campos[1] = ' SPACE(2)+STR(codigo,3)+SPACE(08)+concepto '
SET COLOR TO /W
titulo[1] = ' CODIGO       DENOMINACION '
SET COLOR TO
pant = SAVESCREEN(06,00,24,50)
SET COLOR TO W+
@ 06,00 TO 24,50
SET COLOR TO
DBEDIT(07,01,23,49,campos,' ','',titulo)
RESTSCREEN(06,00,24,50,pant)
RETURN

**********************************

PROCEDURE detal3(pant)

pul=" "
SELE 2
SET ORDER TO 1
DBSEEK(NUMBAN+DTOS(FECHA1),.T.)
DO WHILE !EOF() .AND. nroctaban==numban .AND. vtocheque <= fecha2
    IF menu1=1
        dat="vtocheque<=fecha2.AND.nroctaban=numban.AND.!EOF().AND.acreditado#'S'"
    ELSE
        dat="vtocheque<=fecha2.AND.nroctaban=numban.AND.!EOF().AND.acreditado='S'"
    ENDIF
    IF &dat
        @ lino,00 SAY nroctaban + SPACE(2) + nrocheque + SPACE(2) + nompro + SPACE(2) + DTOC(fecemision) + SPACE(2) + DTOC(vtocheque)
        @ lino,70 SAY importeche PICT "@E 999,999.99"
        totpar=totpar+importeche
        lino=lino+1
        IF lino>contlin
            @ lino,00 SAY REPLICATE(CHR(196),80)
            lino=lino+1
            @ lino,45 SAY "*** TRANSPORTE *** "
            @ lino,70 SAY totpar PICT "@E 999,999.99"
            lino=lino+1
            @ lino,00 SAY REPLICATE(CHR(196),80)
            pul=" "
            enc1()
            @ lino,01 SAY "*** TRANSPORTE *** "
            @ lino,70 SAY totpar PICT "@E 999,999.99"
            lino=lino+1
        ENDIF
    ENDIF
    SKIP
*    IF vtocheque > fecha2 .AND. nroctaban#numban
*        EXIT
*    ENDIF
    numpro=proveedor
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    IF !EOF()
        nompro=mpr_denom
    ELSE
        nompro=mae_bank->firma+SPACE(5)
    ENDIF
    SELE 2
*    SKIP
*    SET ORDER TO 3
ENDDO
IF pul#"S"
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
    @ lino,10 SAY "TOTAL: "
    @ lino,70 SAY totpar PICT "@E 999,999.99"
    lino=lino+1
    @ lino,00 SAY REPLICATE(CHR(205),80)
    lino=lino+1
ENDIF
RETURN

*********************************************
PROCEDURE lisporche

SAVE SCREEN TO carlo
SELE 2
SET ORDER TO 2
DO WHILE .T.
    @ 09,00 CLEAR TO 21,79
    STORE SPACE(10) TO numche,numban
    @ 10,30 SAY "INGRESE NRO. DE CHEQUE: " GET numche PICT "@!"
    READ
    IF LASTKEY()=27
        CLEAR
        RESTORE SCREEN FROM carlo
        RETURN
    ENDIF
    SEEK numche
    IF EOF()
        ERROR('CHEQUE NO REGISTRADO','VERIFIQUE............!')
        LOOP
    ENDIF
    STORE SPACE(25) TO nomban,nompro
    STORE proveedor TO numpro
    STORE nroctaban TO numban
    SELE 1
    SET ORDER TO 1
    SEEK numban
    STORE tb_denom TO nomban
    SELE 3
    SET ORDER TO 1
    SEEK numpro
    IF !EOF()
        STORE mpr_denom TO nompro
    ELSE
        STORE mae_bank->firma+SPACE(5) TO nompro
    ENDIF
    SELE 2
    SET ORDER TO 2
    @ 12,20 SAY "Banco: " + numban + SPACE(5) + nomban
    @ 14,20 SAY "Nro. de Cheque: " + numche
    @ 16,20 SAY "Proveedor: " + STR(numpro) + SPACE(5) + nompro
    @ 18,20 SAY "Fecha de Vencimiento: " + DTOC(vtocheque)
    @ 20,20 SAY "Importe del Cheque: " + STR(importeche)
    color(23,20,'Pulse cualquier tecla para continuar...','w+')
    INKEY(0)
    @ 11,01 CLEAR TO 20,78
    @ 23,20 CLEAR TO 23,70
ENDDO
RESTORE SCREEN FROM carlo
RETURN

***************************************************
PROCEDURE modichpro

SAVE SCREEN TO car3
DO WHILE .T.
    STORE date() TO fecha1,fecha2
    @ 10,45 CLEAR TO 16,61
    @ 10,45 TO 16,61
    @ 11,51 SAY "FECHA"
    @ 13,46 SAY "DESDE:" GET fecha1
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM car3
        RETURN
    ENDIF
    SELE 2
    SET ORDER TO 3
    DBSEEK(DTOS(fecha1),.t.)
    IF EOF()
        ERROR('Fecha de Comienzo no VALIDA')
        LOOP
    ENDIF
    DO WHILE .T.
        @ 13,02 CLEAR TO 18,78
        DECLARE camp[6],tit[6]
        camp[1] = ' nroctaban '
        camp[2] = ' nrocheque '
        camp[3] = ' vtocheque '
        camp[4] = ' importeche '
        camp[5] = ' proveedor '
        camp[6] = ' nroop '
        tit[1] = ' C¢d. Banco '
        tit[2] = ' N§ de Cheque '
        tit[3] = ' Vto. Cheque '
        tit[4] = ' Importe Cheque '
        tit[5] = ' Proveedor '
        tit[6] = ' N§ O.de Pago '
        pant = SAVESCREEN(13,03,22,71)
        @ 13,03 TO 22,71 DOUBLE
        DBEDIT(14,05,21,70, camp,'','',tit)
        IF LASTKEY()#27
            SAVE SCREEN TO pancam
            @ 20,20 CLEAR TO 22,54
            @ 20,20 TO 22,54
            nRLock()
            @ 21,22 SAY "Fecha de Vencimiento :" GET vtocheque
            READ
            unlock
            RESTSCREEN(13,03,22,71,pant)
        ELSE
            RESTORE SCREEN FROM car3
            EXIT
        ENDIF
    ENDDO
ENDDO
RETURN


***************************
PROCEDURE bancocte

Local Buf:=SaveScreen()

DO WHILE .T.
    @ 12,51 CLEAR TO 17,79
    @ 12,51 TO 17,79
    op1 = 1
    @ 13,52 PROMPT ' CONSULTA CTA. CTE.       '
    @ 14,52 PROMPT ' ACREDITACION CH. PROPIOS '
    @ 15,52 PROMPT ' TRANSFERENCIAS BANCOS    '
    @ 16,52 PROMPT ' MODIFICACIONES POR FECHA '
    MENU TO op1
    IF LASTKEY()=27
        RESTORE SCREEN FROM Buf
        RETURN
    ENDIF
    DO CASE
      CASE op1 = 1
          DO ctacti
      CASE op1 = 2
          DO acredch
      CASE op1 = 3
          DO tranban
      CASE op1 = 4
          DO modiccban
    ENDCASE
ENDDO
RETURN

****************************

PROCEDURE ctacti
local palo

SAVE SCREEN TO palo
DO WHILE .T.
    STORE 0 TO saldo,de,ha,codi
    Fecha_1:=fecha_2:=Date()
    @ 11,2 CLEAR TO 15,65
    @ 11,2 TO 15,65
    @ 12,03 SAY "C¢digo de la Cuenta  :" GET codi PICT "999" VALID VERCAJA(@codi)
    @ 13,03 SAY "DESDE FECHA          :" GET fecha_1
    @ 14,03 SAY "HASTA FECHA          :" GET fecha_2
    READ
    IF LASTKEY()=27
       RESTORE SCREEN FROM palo
       RETURN
    ENDIF
    Nrocta:=Codi
    DO ctactpn
ENDDO
RETURN

****************************

PROCEDURE ctactpn

SAVE SCREEN TO BUF2
SELE 4
SET ORDER TO 1
SEEK STR(nrocta,3)
IF EOF()
    @ 23,23 SAY "CUENTA INEXISTENTE <OPRIMA UNA TECLA>"
    INKEY(1)
    RESTORE SCREEN FROM BUF2
    RETURN 
ENDIF
fila=01
STARTPRN()
SELE 5
SET ORDER TO 1
SEEK STR(nrocta,3)
STORE 1+fila to fila
STORE 0 to tala,salga,salult
DO WHILE .T.
    IF codigo=nrocta
        IF fecha<fecha_1
            salult=salult+(haber-debe)
        ENDIF
    ELSE
        EXIT
    ENDIF
    SKIP
ENDDO
saldo=salult
SELE 5
SET ORDER TO 2
DBSEEK(STR(nrocta,3)+DTOS(fecha_1),.T.)
STORE 0 TO tolo,pri
DO WHILE tolo=0
    @ fila,01 SAY CHR(18)+CHR(14)+" CUENTA CORRIENTE BANCARIA  "
    fila=fila+2
    @ fila,01 SAY CHR(18)+"Empresa: "+EMPRESA
    @ fila,40 SAY "Fechas :"
    @ fila,49 SAY DTOC(fecha_1)+" AL "+DTOC(fecha_2)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,10 SAY "CUENTA ->"
    @ fila,25 SAY CHR(15)+CHR(14)+STR(d->codigo,3)+" - "+d->concepto+CHR(20)+CHR(18)
    fila=fila+1
    @ fila,00 SAY REPLI("=",80)
    fila=fila+1
    @ fila,00 SAY "Dia Mes A¤o               Nota Explicativa   "
    @ fila,45 SAY"     Debe        Haber       Saldo "
    fila=fila+1
    @ fila,00 SAY REPLI("-",80)
    fila=fila+2
    IF pri=0
        @ fila,01 SAY "SALDO ULTIMA MAYORIZACION AL "+DTOC(fecha_1-1)+" INCLUSIVE"
        @ fila,68 SAY salult PICT "@E 9,999,999.99"
        fila=fila+2
        ?
        pri=1
    ENDIF
    tala=0
    DO WHILE tala=0
        IF codigo=nrocta .AND. (fecha>=fecha_1 .AND. fecha<=fecha_2)
            STORE (saldo+haber-debe) to saldo
            ? DTOC(fecha)+"  "+nota+"  "+Transform(haber,"@E 9,999,999.99")+" "+Transform(debe,"@E 9,999,999.99")+" "+Transform(saldo,"@E 9,999,999.99")
            de=de+debe
            ha=ha+haber
            fila=fila+1
            IF fila>67
                fila=1
                tala=1
            ENDIF
        ENDIF
        SELE 5
        SKIP
        IF EOF() .OR. codigo#nrocta .OR. fecha<fecha_1 .OR. fecha>fecha_2
            STORE 1 TO tolo,tala
            @ fila,00 SAY REPLI("=",80)
            fila=fila+1
            @ fila,42 SAY Transform(ha,"@E 9,999,999.99")+" "+Transform(De,"@E 9,999,999.99")+" "+transform(ha-de,"@E 9,999,999.99")
            fila=fila+1
            Eject
            ENDPRN(,,11,,10)
        ELSE
            LOOP
        ENDIF
    ENDDO
ENDDO
RESTORE SCREEN FROM BUF2
RETURN

******************************************************************
* DESDE ACA SE ARMA LA ORDEN DE PAGO INDEPENDIENTE A PROVEEDORES *
******************************************************************

PROCEDURE armoop

SET DELETED ON
SAVE SCREEN TO pal2
fila=14
@ 09,0 CLEAR TO 24,79
@ 22,00 TO 24,79
@ 09,0 TO 22,79
STORE " " TO confnota,impanti
STORE 0 TO entro,totimabcl,p,t,a,control,CAJPROV
STORE 1 TO codop
CHE1 = Left(GetNomDbfAux("CHT"),8)
CHE2 = Left(GetNomDbfAux("CHP"),8)
tcontado=0
tchequep=0
tchequet=0
Firmas=space(20)
numop=0
DO WHILE entro=0
    imabcl=0
    FECH=DATE()
    SET CONFIRM ON
    @ fila,1 CLEAR TO fila,78
    descripc=SPACE(30)
    fech=DATE()
    FECCOMP=DATE()
    FIRMAS=SPACE(15)
    NUMCOM=SPACE(13)
    IMABCL=0
    TOTIMP=0
    TOTIMABCL=0
    @ 10,2 SAY "Concepto O.Pago :" GET descripc PICT "@!"
    READ
    IF LASTKEY()=27
      RESTORE SCREEN FROM pal2
      if Select(CHE1)<>0
         nUse()
         fErase(Che1+'.dbf')
      endif
      if Select(CHE2)<>0
         nUse()
         fErase(Che2+'.dbf')
      endif
      RETURN
    ENDIF
    @ 11,1 TO 11,78
    @ 12,2 SAY "Cuentas a las que se imputar  este movimiento:" COLOR "W+"
    aStru:= {} 
    aAdd(aStru,{ 'CODIGOCAJA ','N',3 ,0 })
    aAdd(aStru,{ 'DENOM      ','C',20,0 })
    aAdd(aStru,{ 'IMPORTE    ','N',10,2 })
    PEDI=GETNOMDBFAUX("PEDI")
    MOVI=LEFT(PEDI,8)
    DBCREATE(PEDI,aStru)
    SELECT 16
    nUSE(PEDI,,.F.)
    FOR F=1 TO 40 
      ndbAPPEND()
    NEXT
    IMABCL:=0
    TOTIMABCL:=0
    IF REGPEDI() .AND. CONFI()    
      SELE 9
      nRLOCK()
      NUMOP:=NUMERO+1
      REPLACE numero WITH NUMOP
      UNLOCK
      SELECT (MOVI)
      DELETE ALL FOR CODIGOCAJA=0
      GO TOP
      DO WHILE !EOF()
        SELE 10
        nDBAPPEND()
        REPLACE nrofactura WITH numcom
        REPLACE codigocaja WITH (MOVI)->codigocaja
        REPLACE fechaop    WITH FECH
        REPLACE importe    WITH (MOVI)->importe
        REPLACE nro_op     WITH numop
        REPLACE concepto   WITH descripc
        codcaj:= (movi)->codigocaja
        Select tab_caja
        Set Order To 1
        if dbSeek(Str(codcaj,3),.f.)
           acu:= acu_dia
           if !acu
              nNota:= "OP "+LTRIM(STR(numop,5))+"-"+descripc
           else
              nNota:= "ORDENES DE PAGO DIA:"+DTOC(FECH)
           endif
           ActuCaja(codcaj,FECH,0,(MOVI)->importe,nNota,NUMOP,0,.F.,.F.)
        else
           DO ERROR WITH "NO SE PUDO REGISTRAR MOVIMIENTO","CUENTA N§:"+STR(NUMOP,10),"VERIFIQUE..............!"
        endif
        SELECT (MOVI) 
        SKIP
      ENDDO
      SELECT 21
      DELETE ALL FOR importe_ch==0 
      GO TOP
      DO WHILE !EOF()      
        SELE 15
        SET ORDER TO 2
        DBSEEK((CHE1)->NROCHEQUE,.F.)
        IF EOF() .OR. cond_cheq#"1" .OR. egreso_che#CTOD(" ")
          ERROR('HAY PROBLEMAS CON LA','REGISTRACION DEL CHEQUE N:',ALLTRIM((CHE1)->NROCHEQUE)+".")
        ELSE
          SELE 15
          NRLOCK()
          REPLACE egreso_che WITH fech
          REPLACE nro_op     WITH numop
          UNLOCK
          codcaj:= __ctachqter
          Select tab_caja
          Set Order To 1
          if dbSeek(Str(codcaj,3),.f.)
             acu:= acu_dia
             if !acu
                nNota:= 'PAGO C/CH:'+alltrim((15)->NROCHEQUE)+'-'+(15)->CODBANCO+'- O.P.'+ALLTRIM(STR(NUMOP,10))
             else
                nNota:= "PAGOS C/CH.3§ DIA:"+DTOC(FECH)
             endif
             ActuCaja(codcaj,FECH,(15)->importe_ch,0,nNota,NUMOP,0,.F.,.F.)
          else
             DO ERROR WITH "NO SE PUDO REGISTRAR EL CHEQUE N:",(15)->NROCHEQUE+".","VERIFIQUE..............!"
          endif
        ENDIF
        SELECT 21
        SKIP
      ENDDO
      SELECT 22
      DELETE ALL FOR importe_ch==0 
      GO TOP
      DO WHILE !EOF()
        SELE 12
        NDBAPPEND()
        REPLACE nroctaban  WITH (CHE2)->NROCUENTA
        REPLACE nrocheque  WITH (CHE2)->NROCHEQUE
        REPLACE fecemision WITH FECH
        REPLACE importeche WITH (CHE2)->IMPORTE_CH
        REPLACE nroop      WITH NUMOP
        REPLACE vtocheque  WITH (CHE2)->VTOCHEQUE
        REPLACE firma      WITH FIRMAS 
        SELE 14
        SET ORDER TO 1
        DBSEEK(MAE_BANK->NROCTABAN,.F.)
        codcaj:= tab_banc->tb_codcaja
        Select tab_caja
        Set Order To 1
        if dbSeek(Str(codcaj,3),.f.)
           acu:= acu_dia
           if !acu
              nNota:= "CH.N§"+LTRIM(mae_bank->nrocheque)+"-"+descripc
           else
              nNota:="O.P.CAJA CH.N§"+LTRIM(mae_bank->nrocheque)+"-"+descripc
           endif
           ActuCaja(codcaj,Fech,mae_bank->importeche,0,nNota,NUMOP,0,.F.,.F.,(CHE2)->FechaAcre)
        else
           DO ERROR WITH "NO SE PUDO REGISTRAR EL CHEQUE N:",(15)->NROCHEQUE+".","VERIFIQUE..............!"
        endif
        SELE 22
        SKIP
      ENDDO
      startprn(.F.)
      vuelta=0
      DO WHILE vuelta#2
        @ 01,10 SAY CHR(14)+">> O R D E N   D E   P A G O <<"+CHR(18)
        @ 03,01 SAY CHR(15)+CHR(14)+EMPRESA+CHR(20)+CHR(18)
        @ 04,01 SAY MDIRECCION+" - Tel‚fono: "+TELEFONO
        @ 04,65 SAY "N§ O.P.:"+STR(numop,5)
        @ 05,00 SAY REPL("-",79)
        @ 06,01 SAY "Sres.:"+" "+firmas
        @ 06,55 SAY "C¢rdoba, "+DTOC(fech)
        @ 08,01 SAY "Concepto del pago :"+" "+descripc
        @ 10,01 SAY "   Fecha    N£mero         Denominaci¢n Comprobante                 Importe  "
        @ 11,00 SAY REPL("-",79)
        fila=12
        STORE 0 TO totimp,totprop,totterce,totefect,totgira
        SELE 10
        SET ORDER TO 1
        SEEK STR(numop,5)
        desctot:=0
        @ fila,02 SAY DTOC(feccomp)
        @ fila,14 SAY numcom
        @ fila,33 SAY "F A C T U R A"
        @ fila,68 SAY imabcl PICT "@E 999,999.99"
        fila=fila+1
        @ fila,63 SAY REPLI("-",16)
        fila=fila+1
        @ fila,40 SAY "TOTAL A PAGAR .....:"
        @ fila,66 SAY imabcl PICT "@E 9,999,999.99"
        fila=fila+1
        @ fila,40 SAY "DESCUENTO APLICADO :"
        @ fila,66 SAY desctot PICT "@E 9,999,999.99"
        fila=fila+1
        @ fila,40 SAY "TOTAL A PAGAR .... :"
        @ fila,66 SAY imabcl-desctot PICT "@E 9,999,999.99"
        fila=fila+2
        @ fila,01 SAY "Abonado con :"
        DO CASE
          CASE TCONTADO<>0 .AND. TCHEQUEP=0 .AND. TCHEQUET=0
            @ fila,16 SAY CHR(15)+CHR(14)+"EFECTIVO."+CHR(20)+CHR(18)
          CASE TCONTADO=0 .AND. TCHEQUEP<>0 .AND. TCHEQUET=0
            @ fila,16 SAY CHR(15)+CHR(14)+"CHEQUES PROPIOS"+CHR(20)+CHR(18)
          CASE TCONTADO=0 .AND. TCHEQUEP=0 .AND. TCHEQUET<>0
            @ fila,16 SAY CHR(15)+CHR(14)+"CHEQUES DE TERCEROS"+CHR(20)+CHR(18)
          CASE TCONTADO=0 .AND. TCHEQUEP<>0 .AND. TCHEQUET<>0
            @ fila,16 SAY CHR(15)+CHR(14)+"CHEQUES PROPIOS Y DE TERCEROS"+CHR(20)+CHR(18)
          CASE TCONTADO<>0 .AND. TCHEQUEP<>0 
            @ fila,16 SAY CHR(15)+CHR(14)+"EFECTIVO + CHEQUES PROPIOS"+CHR(20)+CHR(18)
          CASE TCONTADO<>0 .AND. TCHEQUET<>0 
            @ fila,16 SAY CHR(15)+CHR(14)+"EFECTIVO + CHEQUES DE TERCEROS"+CHR(20)+CHR(18)
          CASE TCONTADO<>0 .AND. TCHEQUET<>0 .AND. TCHEQUEP<>0
            @ fila,16 SAY CHR(15)+CHR(14)+"EFECTIVO + CHEQUES PROPIOS Y DE TERCEROS"+CHR(20)+CHR(18)
        ENDCASE
        fila=fila+2
        IF tchequep+tchequet<>0
          @ fila,01 SAY "N§ CHEQUE       DENOMINACION BANCO          VENCIMIENTO     PROPIOS   DE 3ros."
        ELSE
          @ fila,00 SAY REPLI("-",79)
        ENDIF
        fila=fila+2
        SELE 12
        SET ORDER TO 4
        SEEK STR(numop,5)
        DO WHILE STR(nroop,5)=STR(numop,5)
          @ fila,00 SAY nrocheque
          ctabanco=nroctaban
          SELE 14
          SET ORDER TO 1
          SEEK ctabanco
          @ fila,14 SAY tb_denom
          SELE 12
          @ fila,47 SAY DTOC(vtocheque)
          @ fila,59 SAY importeche PICT "@E 99,999.99"
          fila=fila+1
          SKIP
        ENDDO
        SELE 15
        SET ORDER TO 6
        SEEK STR(numop,5)
        DO WHILE !Eof() .and. STR(nro_op,5)==STR(numop,5)
            @ fila,00 SAY nrocheque
            ctabanco=codbanco
            SELE 11
            SET ORDER TO 1
            SEEK ctabanco
            @ fila,14 SAY denombanco
            SELE 15
            @ fila,47 SAY DTOC(vtocheque)
            @ fila,70 SAY importe_ch PICT "@E 99,999.99"
            fila=fila+1
            SKIP
        ENDDO
        totgira=tcontado+tchequep+tchequet
        fila=57
        @ fila,00 SAY REPLI("-",79)
        fila=fila+1
        @ fila,01 SAY "TOTAL CH./PROPIOS ......................................."
        @ fila,66 SAY tchequep PICT "@E 9,999,999.99"
        fila=fila+1
        @ fila,01 SAY "TOTAL CH./DE TERCEROS ..................................."
        @ fila,66 SAY tchequet PICT "@E 9,999,999.99"
        fila=fila+1
        @ fila,01 SAY "TOTAL EFECTIVO .........................................."
        @ fila,66 SAY tcontado PICT "@E 9,999,999.99"
        fila=fila+2
        @ fila,01 SAY "TOTAL GIRADO ............................................"
        @ fila,66 SAY totgira PICT "@E 9,999,999.99"
        fila=fila+4
        @ fila,15 SAY " CONFECCIONO        AUTORIZO          TESORERO  "
        fila=fila+1
        vuelta=vuelta+1
      ENDDO
      eject
      endprn(1,.f.)
      @ 23,01 CLEAR TO 23,78
      SET KEY 28 TO
      RESTORE SCREEN FROM pal2
      if Select(CHE1)<>0
         nUse()
         fErase(Che1+'.dbf')
      endif
      if Select(CHE2)<>0
         nUse()
         fErase(Che2+'.dbf')
      endif
      RETURN
    ELSE
      RESTORE SCREEN FROM pal2
      if Select(CHE1)<>0
         nUse()
         fErase(Che1+'.dbf')
      endif
      if Select(CHE2)<>0
         nUse()
         fErase(Che2+'.dbf')
      endif
      RETURN      
    ENDIF
ENDDO
if Select(CHE1)<>0
   nUse()
   fErase(Che1+'.dbf')
endif
if Select(CHE2)<>0
   nUse()
   fErase(Che2+'.dbf')
endif
RETURN

****************************

FUNCTION REGPEDI

SELECT (MOVI)
GO TOP
SAVE SCREEN TO BUF
ZX=13
ZY=0
ZW=22
ZZ=43
DECLARE ZCAMPOS[3]
ZCAMPOS[1]="CODIGOCAJA"
ZCAMPOS[2]="DENOM"
ZCAMPOS[3]="IMPORTE"
DECLARE ZDESCRI[3]
ZDESCRI[1]="Cod"
ZDESCRI[2]="Descripci¢n"
ZDESCRI[3]="Importe"
DECLARE ZTIPO[3]
ZTIPO[1]="999"
ZTIPO[2]="@!"
ZTIPO[3]="999,999.99"
DO CAJADB WITH ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO
GO TOP
IF EOF()
  ERROR("LA ORDEN DE PAGO FUE CANCELADA","INTENTE NUEVAMENTE")
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     

*************************

PROCEDURE CAJADB
PARAMETERS X,Y,W,Z,CCAMPOS,DDESCRI,TIPO,TAM
@ X,Y TO W,Z 
@ X,Y SAY "Ã"
@ W,Y SAY "Ã"
@ W,Z SAY "Á"
DBEDIT(X+1,Y+1,W-1,Z-1,CCAMPOS,"RAFACAJA",TIPO,DDESCRI)
GO TOP
DELETE ALL FOR EMPTY(CODIGOCAJA) .OR. EMPTY(IMPORTE)
GO TOP
RETURN

**************************

FUNCTION RAFACAJA

PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE mode=0
   RETURN(1)
CASE mode=1
   RETURN(1)
CASE mode=2
   RETURN(1)
CASE LASTKEY()=27       &&  ESCAPE  
   SIGO=.F.
   RETURN(0)
CASE LASTKEY()=7        &&  BORRAR
   REPLACE CODIGOCAJA WITH 0,;
           DENOM      WITH SPACE(15),;
           IMPORTE    WITH 0
   KEYBOARD(CHR(19))
   RETURN(2)
CASE LASTKEY()==32 .OR. ((LASTKEY()>=65 .AND. LASTKEY()<=90) .OR. (LASTKEY()>=97 .AND. LASTKEY()<=122) .OR. LASTKEY()=13 .OR. LASTKEY()=K_INS .OR. (LASTKEY()>=48 .AND. LASTKEY()<=57))
   IF POS=2 
     KEYBOARD(CHR(4))
     RETURN(1)
   ENDIF   
   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   DO WHILE .T.
     Sp:= '³'
     @ XX,YY GET &CAMACT VALID VERDOC3() 
     READ
     IF LASTKEY()=27
       LOOP
     ENDIF
     EXIT
   ENDDO
   SET INTENSITY ON
   SET CURSOR OFF 
   IF POS=1
     KEYBOARD(CHR(4)+CHR(4))
   ENDIF     
   IF POS=3
     KEYBOARD(CHR(K_CTRL_HOME)+CHR(K_DOWN))
     RETURN(1)
   ENDIF

ENDCASE
RETURN(1)

*******************

FUNCTION VERDOC3

DO CASE
CASE POS=2
  RETURN(.T.)
CASE POS=3
  IF EMPTY(CODIGOCAJA)
     RETURN EMPTY(IMPORTE)
  ELSE
     RETURN .T.
  ENDIF
CASE POS=1 
  VARCODIGO=CODIGOCAJA
  IF VARCODIGO=0
    AA=ROW()
    BB=COL()
    SELECT TAB_CAJA
    X=0
    Y=38
    W=16
    Z=78
    DECLARE CAMPOS[2]
    CAMPOS[1]="CONCEPTO"
    CAMPOS[2]="CODIGO"
    DECLARE DESCRI[2]
    DESCRI[1]="Denominaci¢n"
    DESCRI[2]="C¢digo"
    DECLARE TIPO[2]
    TIPO[1]="xxxxxxxxxxxxxxxxxxxx"
    TIPO[2]="9999"
    TIT="¨C¢digo de Cuenta?:"
    SET ORDER TO 2
    DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
    SET ORDER TO 1
    ELEC=0
    @ AA,BB SAY ""
    IF ENCO="SI"
      SELECT (MOVI)
      REPLACE CODIGOCAJA WITH TAB_CAJA->CODIGO
      REPLACE DENOM      WITH TAB_CAJA->CONCEPTO
      RETURN(.T.)
    ELSE
      SELECT (MOVI)
      REPLACE CODIGOCAJA WITH 0
      RETURN(.T.)
    ENDIF
  ENDIF
  ACT=RECNO()
  GO TOP
  LOCATE FOR CODIGOCAJA=VARCODIGO .AND. RECNO()<>ACT  
  IF FOUND() .AND. VARCODIGO<>0
    CLEAR TYPEAHEAD 
    DO ERROR WITH "ESTE CODIGO YA ESTA REGISTRADO","",""
    GO ACT
    RETURN(.F.)
  ENDIF
  GO ACT
  SELECT TAB_CAJA
  SET ORDER TO 1
  DBSEEK(STR(VARCODIGO,3),.F.)
  DO CASE
    CASE !FOUND()
      ERROR("NO EXISTE EL CODIGO INGRESADO","VERIFIQUE.....!")
      SELECT (MOVI)
      REPLACE CODIGOCAJA WITH 0
      REPLACE DENOM      WITH SPACE(25)
      RETURN(.F.)
    CASE FOUND() 
      SELECT (MOVI)
      REPLACE CODIGOCAJA WITH TAB_CAJA->CODIGO
      REPLACE DENOM      WITH TAB_CAJA->CONCEPTO
      RETURN(.T.)
    OTHERWISE   
      SELECT (MOVI)
      REPLACE CODIGOCAJA WITH 0
      RETURN(.F.)
  ENDCASE
ENDCASE
RETURN

****************************

FUNCTION CONFI

SELECT (MOVI)
GO TOP
DO WHILE !EOF()
  imabcl+=importe
  SKIP
ENDDO
feccomp=DATE()
numcom=SPACE(10)
firmas=SPACE(20)
TOTIMP=IMABCL
@ 14,45 SAY "Fecha Comprobante :" GET feccomp
@ 16,45 SAY "N§ de Comprobante :" GET numcom PICT "@!"
@ 18,45 SAY "Firma :" GET firmas PICT "@!"
@ 20,45 SAY "Fecha de Pago :" GET fech
@ 21,45 SAY "Importe :"
@ 21,55 SAY imabcl PICT "9,999,999.99"
@ 22,45 SAY "Cod.Caja Prov:" Get CajProv PICT "999" Valid VerCaja(@CajProv)
READ
totimabcl=imabcl
IF imabcl=0 
  ERROR("NO SE PUEDE GENERAR UNA","ORDEN DE PAGO, CON ","IMPORTE NULO.")
  RETURN(.F.)
ENDIF
tcontado=0
tchequep=0
tchequet=0
IF VALIDAPAGOS()
  RETURN(.T.)
ELSE
  RETURN(.F.)
ENDIF

****************

FUNCTION VALIDAPAGOS

@ 06,00 CLEAR TO 24,79
DO WHILE .T.
  TERMINAR=.F.
  TCONTADO=0
  TCHEQUET=0
  TCHEQUEP=0
  SELECT 21
  creache1(21,CHE1)
  ZAP
  FOR F=1 TO 12 
    ndbAPPEND()
  NEXT
  creache2(22,CHE2)
  ZAP
  FOR F=1 TO 12 
    ndbAPPEND()
  NEXT
  @ 6,0 CLEAR TO 21,79  
  DO RECU WITH 6,0,13,78
  SET CONFIRM ON
  @ 6,51 SAY "Ë"
  @ 7,51 TO 12,51 DOUBLE
  @ 13,51 SAY "Ê"
  DO WHILE .T.
    @  7,2  SAY "PROVEEDOR     :"+descripc
    @  8,2  SAY "Importe Total   :"
    @  8,25 SAY TOTIMABCL PICTURE "@E 9,999,999.99"
    @ 10,2  SAY "Importe Asignado:"
    @ 10,25 SAY (TCONTADO+TCHEQUET+TCHEQUEP) PICTURE "@E 9,999,999.99" 
    @ 11,2  SAY "Saldo           :"
    @ 11,25 SAY ROUND(TOTIMABCL-(TCONTADO+TCHEQUET+TCHEQUEP),2) PICTURE "@E 9,999,999.99" 
    @ 7,52 PROMPT    "PARTE CONTADO "
    @ 8,52 PROMPT    "CHEQ. TERCEROS"
    @ 9,52 PROMPT    "CHEQ. PROPIOS "
    MENU TO PARTE
    IF LASTKEY()=27
      OP=CONFIRM (" SELECCIONE: ",{' CONFIRMAR_EL_PAGO  ','  CANCELAR  ','  CONTINUAR  '})      
      DO CASE
      CASE OP=3
        LOOP
      CASE OP=2
        TERMINAR=.T.
      CASE OP=1
        IF ROUND(TCONTADO+TCHEQUET+TCHEQUEP,2)<>ROUND(TOTIMABCL,2)      
          TERMINAR=.T.
        ELSE
          TERMINAR=.F.
        ENDIF
      ENDCASE
      EXIT
    ENDIF
    IF PARTE=1
      IF TCONTADO=0 
        TCONTADO=TOTIMABCL-TCHEQUET-TCHEQUEP
      ENDIF
      DO WHILE .T.
        @ 7,67 GET TCONTADO PICTURE "9999999.99"
        READ
        IF ROUND(TCONTADO,2)<=ROUND(TOTIMABCL,2)
          EXIT
        ENDIF
        DO ERROR WITH "EL IMPORTE EN EFECTIVO INGRESADO","ES MAYOR AL TOTAL DE LA OR. DE PAGO.","INGRESE UN IMPORTE MENOR"
      ENDDO
    ENDIF
    IF PARTE=2 
      IF TCHEQUET=0 
        TCHEQUET=TOTIMABCL-TCONTADO-TCHEQUEP
      ENDIF
      DO WHILE .T.
        DO CHEQUEST
        SET COLOR TO N/W
        @ 8,67 SAY TCHEQUET PICTURE "9999999.99"
        SET COLOR TO W/N
        READ
        IF ROUND(TCHEQUET,2)<=ROUND(TOTIMABCL,2) 
          EXIT
        ENDIF
        DO ERROR WITH "EL IMPORTE EN CHEQUES DE TERCEROS","ES MAYOR AL TOTAL DE LA OR. DE PAGO.","INGRESE UN IMPORTE MENOR"
      ENDDO
    ENDIF
    IF PARTE=3 
      IF TCHEQUEP=0 
        TCHEQUEP=TOTIMABCL-TCONTADO-TCHEQUET
      ENDIF
      DO WHILE .T.
        DO CHEQUESP
        SET COLOR TO N/W
        @ 9,67 SAY TCHEQUEP PICTURE "9999999.99"
        SET COLOR TO W/N
        READ
        IF ROUND(TCHEQUEP,2)<=ROUND(TOTIMABCL,2) 
          EXIT
        ENDIF
        DO ERROR WITH "EL IMPORTE EN CHEQUES PROPIOS","ES MAYOR AL TOTAL DE LA OR. DE PAGO.","INGRESE UN IMPORTE MENOR"
      ENDDO
    ENDIF
  ENDDO
  IF TERMINAR=.T.
    DO ERROR WITH "LA REGISTRACION DE LA ORDEN DE","PAGO FUE CANCELADA.","INTENTE NUEVAMENTE."
    RETURN(.F.)
  ELSE
    RETURN(.T.)
  ENDIF
ENDDO   

*****************

PROCEDURE chequesp

@ 22,0 TO 24,79
NOMBRE=LEFT(CHE2,8)
SELECT (NOMBRE)
GO TOP
TOTALCHEQ=0
CHEQDIAS=0
SAVE SCREEN TO BUF
ZX=11
ZY=0
ZW=18
ZZ=79
ZTAM=5
PIC="999999.99"
DECLARE ZCAMPOS[6]
ZCAMPOS[1]="NROCUENTA"
ZCAMPOS[2]="NOMBANCO"
ZCAMPOS[3]="NROCHEQUE"
ZCAMPOS[4]="VTOCHEQUE"
ZCAMPOS[5]="IMPORTE_CH"
ZCAMPOS[6]="FECHAACRE"
DECLARE ZDESCRI[6]
ZDESCRI[1]="N£m.;Cuenta"
ZDESCRI[2]="Banco"
ZDESCRI[3]="N£m. Cheque"
ZDESCRI[4]="Vencim."
ZDESCRI[5]="Importe"
ZDESCRI[6]="Fecha de;Acred."
DECLARE ZTIPO[6]
ZTIPO[1]="XXXXXXXXXXXX"
ZTIPO[2]="XXXXXXXXXXXXXXXXXXXX"
ZTIPO[3]="XXXXXXXXXX"
ZTIPO[4]="99/99/9999"
ZTIPO[5]="999999.99"
ZTIPO[6]="99/99/9999"
DO CHEQUEDBP WITH ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     
RETURN

************************
PROCEDURE CHEQUEDBP
PARAMETERS X,Y,W,Z,CCAMPOS,DDESCRI,TIPO,TAM
LOCAL xx, yy

SP:= '³'
SIGO=.T.
@ 23,3 SAY "        DELETE: Borra Item.                         ESC: Finaliza.  "
@ X,Y TO W,Z DOUBLE
@ W+1,Z-20 CLEAR TO W+4,Z
@ W+1,Z-20 TO W+4,Z DOUBLE
@ W+2,Z-19 SAY "TOTAL:"
@ W+3,Z-19 SAY "DIAS :"
SET KEY 27 TO
KEYBOARD(CHR(19))
DBEDIT(X+1,Y+1,W-1,Z-1,CCAMPOS,"RAFACHEQP",TIPO,DDESCRI)
RETURN

*************************
FUNCTION RAFACHEQP
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE LASTKEY()=19
   DO IMPRITOT
CASE LASTKEY()=27       &&  ESCAPE  
   TCHEQUEP=TOTALCHEQ
   RETURN(0)
CASE LASTKEY()=7        &&  BORRAR
   REPLACE NROCUENTA  WITH SPACE(5),;
           NOMBANCO   WITH SPACE(20),;
           NROCHEQUE  WITH SPACE(10),;
           VTOCHEQUE  WITH CTOD("  /  /  "),;
           IMPORTE_CH WITH 0,;
           FECHAACRE  WITH CTOD("  /  /  ")
   KEYBOARD(CHR(19))
   DO IMPRITOT       &&   CALCULA Y MUESTRA TOTAL
   RETURN(2)
CASE LASTKEY()==32 .OR. ((LASTKEY()>=65 .AND. LASTKEY()<=90) .OR. (LASTKEY()>=97 .AND. LASTKEY()<=122) .OR. LASTKEY()=13 .OR. LASTKEY()=K_INS .OR. (LASTKEY()>=48 .AND. LASTKEY()<=57))

*                            (APRIETO TECLA O ENTER)
*              VERIFICA QUE HACER SEGUN DONDE ESTE (  POS=1 A 7)

   IF POS=1 .AND. Empty(NROCUENTA) .AND. LASTKEY()=13
     AA=ROW()
     BB=COL()
     SELECT TAB_BANC
     X=0
     Y=38
     W=16
     Z=78
     TAM=2
     PASO=0
     DECLARE CAMPOS[3]
     CAMPOS[1]="TB_CODIGO"
     CAMPOS[2]="TB_DENOM"
     CAMPOS[3]="TB_CODCAJA"
     DECLARE DESCRI[3]
     DESCRI[1]="N£m. Cuenta"
     DESCRI[2]="Banco"
     DESCRI[3]="Caja"
     DECLARE TIPO[3]
     TIPO[1]="XXXXXXXXXX"
     TIPO[2]="xxxxxxxxxxxxxxxxxxxx"
     TIPO[3]="999"
     TIT="¨N£mero de Cuenta?:"
     DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
     ELEC=0
     @ AA,BB SAY ""
     IF ENCO="SI"
       SELECT (NOMBRE)
       REPLACE NROCUENTA WITH TAB_BANC->TB_CODIGO
       KEYBOARD(CHR(13))
       BIEN=.T.
     ELSE
       SELECT (NOMBRE)
       REPLACE NROCUENTA WITH SPACE(5)
     ENDIF
   ENDIF

   IF POS=2 
     KEYBOARD(CHR(19))
     RETURN(1)
   ENDIF    

   IF POS=4 .AND. EMPTY(VTOCHEQUE)
     REPLACE VTOCHEQUE WITH DATE()
   ENDIF    

   IF POS=5 .AND. EMPTY(IMPORTE_CH)
     REPLACE IMPORTE_CH WITH TOTIMABCL-TCONTADO-TCHEQUET-TCHEQUEP
   ENDIF    

   IF POS=6 .AND. EMPTY(FechaAcre)
     REPLACE FechaAcre WITH VTOCHEQUE
   ENDIF    

*                                EDITA CAMPO
   
   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   DO WHILE .T.
     Sp:= '³'
     @ XX,YY GET &CAMACT PICTURE ZTIPO[POS]
     READ
     IF POS=5 .AND. IMPORTE_CH<0
       LOOP
     ENDIF
     IF LASTKEY()=27
       LOOP
     ENDIF
     EXIT
   ENDDO
   SET INTENSITY ON
   SET CURSOR OFF 

*                 CONTROLES DESPUES DE LA LECTURA

   IF POS=1                     &&  BUSCA CODIGO
     VARNROCUENTA=NROCUENTA
     SELECT TAB_BANC
     DBSEEK(VARNROCUENTA,.F.)
     IF FOUND()
       SELECT (NOMBRE)
       REPLACE NROCUENTA  WITH TAB_BANC->TB_CODIGO,;
               NOMBANCO   WITH TAB_BANC->TB_DENOM
               KEYBOARD(CHR(4)+CHR(4))
     ELSE
       SELECT (NOMBRE)
       REPLACE NROCUENTA  WITH SPACE(5),;
       NOMBANCO   WITH SPACE(20),;
       NROCHEQUE  WITH SPACE(10),;
       VTOCHEQUE  WITH CTOD("  /  /  "),;
       IMPORTE_CH WITH 0
       KEYBOARD(CHR(13))
     ENDIF
     DO IMPRITOT
     RETURN(1)
   ENDIF

   IF POS>1 .AND. POS<6 
     KEYBOARD(CHR(4))
   ENDIF

   IF POS=5 
     DO IMPRITOT
     RETURN(1)
   ENDIF  

   IF POS=6 
     DO IMPRITOT
     KEYBOARD(CHR(1)+CHR(24))
     RETURN(1)
   ENDIF  
   
ENDCASE
RETURN(1)

**************************

PROCEDURE IMPRITOT

C=RECNO()
SUM ALL IMPORTE_CH TO TOTALCHEQ
TCHEQUEP=TOTALCHEQ
GO TOP
CONT=0
DIAS=0
DO WHILE !EOF()
  IF !EMPTY(VTOCHEQUE)
    CONT=CONT+1
    DIAS=DIAS+(VTOCHEQUE-DATE())
  ENDIF
  SKIP
ENDDO
CHEQDIAS=DIAS/CONT    
GO C
A=ROW()
B=COL()
@ 20,Z-13 SAY TOTALCHEQ PICTURE "9,999,999.99"
@ 21,Z-06 SAY CHEQDIAS PICTURE "999.9"
@ A,B SAY ""
RETURN

*****************************

PROCEDURE chequest

@ 22,0 TO 24,79
NOMBRE=LEFT(CHE1,8)
SELECT (NOMBRE)
GO TOP
TOTALCHEQ=0
CHEQDIAS=0
SAVE SCREEN TO BUF
ZX=12
ZY=0
ZW=18
ZZ=79
ZTAM=6
PIC="999999.99"
DECLARE ZCAMPOS[6]
ZCAMPOS[1]="NROCHEQUE"
ZCAMPOS[2]="CODBANCO"
ZCAMPOS[3]="F2NOMBANCO()"
ZCAMPOS[4]="VTOCHEQUE"
ZCAMPOS[5]="COND_CHEQ"
ZCAMPOS[6]="IMPORTE_CH"
DECLARE ZDESCRI[6]
ZDESCRI[1]="N£m. Cheque"
ZDESCRI[2]="Banco"
ZDESCRI[3]="Nombre de Banco"
ZDESCRI[4]="Fecha"
ZDESCRI[5]="Cond."
ZDESCRI[6]="Importe"
DECLARE ZTIPO[6]
ZTIPO[1]="XXXXXXXXXX"
ZTIPO[2]="999"
ZTIPO[3]="XXXXXXXXXXXXXXXXXXXX"
ZTIPO[4]="99/99/9999"
ZTIPO[5]="9"
ZTIPO[6]="999999.99"
DO CHEQUEDBT WITH ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     

************************
PROCEDURE CHEQUEDBT
PARAMETERS X,Y,W,Z,CCAMPOS,DDESCRI,TIPO,TAM
LOCAL xx, yy

SP:= '³'
SIGO=.T.
@ 23,3 SAY "        DELETE: Borra Item.                         ESC: Finaliza.  "
@ X,Y TO W,Z DOUBLE
@ W+1,Z-20 CLEAR TO W+4,Z
@ W+1,Z-20 TO W+4,Z DOUBLE
@ W+2,Z-19 SAY "TOTAL:"
@ W+3,Z-19 SAY "DIAS :"
SET KEY 27 TO
KEYBOARD(CHR(19))
DBEDIT(X+1,Y+1,W-1,Z-1,CCAMPOS,"RAFACHEQT",TIPO,DDESCRI)
RETURN

*************************
FUNCTION RAFACHEQT
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE LASTKEY()=19
   DO IIMPRITOT
CASE LASTKEY()=27       &&  ESCAPE  
   TCHEQUET=TOTALCHEQ
   RETURN(0)
CASE LASTKEY()=7        &&  BORRAR
   REPLACE CODBANCO   WITH "   ",;
           NOMBANCO   WITH SPACE(20),;
           NROCHEQUE  WITH SPACE(10),;
           VTOCHEQUE  WITH CTOD("  /  /  "),;
           COND_CHEQ  WITH " ",;
           IMPORTE_CH WITH 0
   KEYBOARD(CHR(19))
   DO IIMPRITOT       &&   CALCULA Y MUESTRA TOTAL
   RETURN(2)
CASE LASTKEY()==32 .OR. ((LASTKEY()>=65 .AND. LASTKEY()<=90) .OR. (LASTKEY()>=97 .AND. LASTKEY()<=122) .OR. LASTKEY()=13 .OR. LASTKEY()=K_INS .OR. (LASTKEY()>=48 .AND. LASTKEY()<=57))

*                            (APRIETO TECLA O ENTER)
*              VERIFICA QUE HACER SEGUN DONDE ESTE (  POS=1 A 7)

   IF POS=1 .AND. EMPTY(NROCHEQUE) .AND. LASTKEY()=13
     AA=ROW()
     BB=COL()
     SELECT CHEQ_TER
     GO TOP
     X=0
     Y=8
     W=10
     Z=78
     TAM=2
     PASO=0
     DECLARE CAMPOS[6]
     CAMPOS[1]="NROCHEQUE"
     CAMPOS[2]="CODBANCO"
     CAMPOS[3]="FNOMBANCO()"
     CAMPOS[4]="VTOCHEQUE"
     CAMPOS[5]="COND_CHEQ"
     CAMPOS[6]="IMPORTE_CH"
     DECLARE DESCRI[6]
     DESCRI[1]="N£m. Cheque"
     DESCRI[2]="Banco"
     DESCRI[3]="Nombre de Banco"
     DESCRI[4]="Fecha" 
     DESCRI[5]="Cond."
     DESCRI[6]="Importe"
     DECLARE ZTIPO[6]
     TIPO[1]="XXXXXXXXXX"
     TIPO[2]="999"
     TIPO[3]="XXXXXXXXXXXXXXXXXXXX"
     TIPO[4]="99/99/9999"
     TIPO[5]="9"
     TIPO[6]="999999.99"
     TIT="¨N£mero de Cheque?:"
     DO BLANDA WITH X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT
     ELEC=0
     @ AA,BB SAY ""
     IF ENCO!="SI" .OR. CHEQ_TER->cond_cheq!="1" .OR. !EMPTY(CHEQ_TER->egreso_che)
       SET ORDER TO 1
       SELECT (NOMBRE)
       REPLACE NROCHEQUE WITH SPACE(10)
     ELSE
       SELECT (NOMBRE)
       REPLACE NROCHEQUE WITH CHEQ_TER->NROCHEQUE
       KEYBOARD(CHR(13))
     ENDIF
   ENDIF

   IF POS>1
     KEYBOARD(CHR(1))
     RETURN(1) 
   ENDIF

*                                EDITA CAMPO

   IF LASTKEY()<>13
     KEYBOARD(CHR(LASTKEY()))
   ENDIF
   SET CURSOR ON
   SET COLOR TO W/N
   SET INTENSITY OFF
   XX=ROW()
   YY=COL()
   DO WHILE .T.
     Sp:= '³'
     @ XX,YY GET &CAMACT PICTURE ZTIPO[POS]
     READ
     IF LASTKEY()=27
       LOOP
     ENDIF
     EXIT
   ENDDO
   SET INTENSITY ON
   SET CURSOR OFF 

*                 CONTROLES DESPUES DE LA LECTURA

   IF POS=1                     &&  BUSCA CODIGO
     VARNROCHEQUE=NROCHEQUE
     SELECT CHEQ_TER
     SET ORDER TO 2
     DBSEEK(VARNROCHEQUE,.F.)
     IF !FOUND() .OR. !EMPTY(egreso_che) .OR. CHEQ_TER->cond_cheq!="1"
       SELECT (NOMBRE)
       REPLACE NROCHEQUE  WITH SPACE(10),;
               CODBANCO   WITH "   ",;
               NOMBANCO   WITH SPACE(20),;
               VTOCHEQUE  WITH CTOD("  /  /  "),;
               COND_CHEQ  WITH " ",;
               IMPORTE_CH WITH 0
               KEYBOARD(CHR(19))
     ELSE
       SELECT (NOMBRE)
       REPLACE NROCHEQUE  WITH CHEQ_TER->NROCHEQUE,;
               CODBANCO   WITH CHEQ_TER->CODBANCO,;
               NOMBANCO   WITH SPACE(20),;
               VTOCHEQUE  WITH CHEQ_TER->VTOCHEQUE,;
               COND_CHEQ  WITH CHEQ_TER->COND_CHEQ,;
               IMPORTE_CH WITH CHEQ_TER->IMPORTE_CH
               KEYBOARD(CHR(1)+CHR(24))
     ENDIF
     DO IIMPRITOT
     RETURN(1)
   ENDIF

   IF POS>=3 
     KEYBOARD(CHR(1))
     RETURN(1)
   ENDIF  
   
ENDCASE
RETURN(1)

**************************

PROCEDURE IIMPRITOT

C=RECNO()
SUM ALL IMPORTE_CH TO TOTALCHEQ
TCHEQUET=TOTALCHEQ
GO TOP
CONT=0
DIAS=0
DO WHILE !EOF()
  IF !EMPTY(VTOCHEQUE)
    CONT=CONT+1
    DIAS=DIAS+(VTOCHEQUE-DATE())
  ENDIF
  SKIP
ENDDO
CHEQDIAS=DIAS/CONT    
GO C
A=ROW()
B=COL()
@ 20,Z-13 SAY TOTALCHEQ PICTURE "9,999,999.99"
@ 21,Z-06 SAY CHEQDIAS PICTURE "999.9"
@ A,B SAY ""
RETURN

****************************

FUNCTION FNOMBANCO

VARCODBAN=CODBANCO
SELECT BANCOS
DBSEEK(VARCODBAN,.F.)
IF FOUND()
  SELECT CHEQ_TER
  RETURN(BANCOS->DENOMBANCO)
ELSE
  SELECT CHEQ_TER
  RETURN(SPACE(15))
ENDIF

***************************
FUNCTION F2NOMBANCO

VARCODBAN=CODBANCO
SELECT BANCOS
DBSEEK(VARCODBAN,.F.)
IF FOUND()
  SELECT (NOMBRE)
  RETURN(BANCOS->DENOMBANCO)
ELSE
  SELECT (NOMBRE)
  RETURN(SPACE(15))
ENDIF


**********

Function Acredch()

Local Buf:=SaveScreen(),xx

Select Mae_Bank
Set Order To 2
Che:=Left(GetNomDbfAux("MOV"),8)
Copy Stru to (Che)
Use (Left(che,8)) Exclusive New
xx:= Select()
Zap
For F=1 To 200 
  ndbAppend()
Next
Fec=Date()
Recu(9,22,11,56)
@ 10,23 Say "FECHA DE ACREDITACION:" Get Fec
Read 
CargaAcre()
Delete All For Empty(NroCheque)
Go Top
If Eof()
  Restore Screen From Buf
  Select (xx)
  nUse()
  FErase(che+'.dbf')
  Return
Endif
Po=1
Recu(12,19,15,58)
@ 13,23 Say "  CONFIRMA LAS ACREDITACIONES ? "
@ 14,33 Prompt "  SI  "
@ 14,42 Prompt "  NO  "
Menu To Po
Restore Screen From Buf
If Po==2 .Or. LastKey()==27
  Select (xx)
  nUse()
  FErase(che+'.dbf')
  Return
Endif
Go Top
While !Eof()
  Select Mae_Bank
  If Dbseek(&(Left(che,8))->NroCheque,.F.)
    nRlock() 
    Replace Acreditado With "S" 
    Unlock
    Select 1
    Set Order To 1
    Seek &(Left(che,8))->NroCtaBan
    Select 5
    nDbAppend()
    Replace Codigo With a->tb_codcaja,fecha WITH Fec,debe WITH b->importeche,;
            nota WITH "CH/N§ "+b->nrocheque+"-"+Str(b->Proveedor,4)
    Commit
  Else
    Error("No se Pudo Acreditar el Cheque",&(Left(che,8))->NroCheque)
  Endif
  Select (Left(che,8))
  Skip
Enddo
Select (xx)
nUse()
FErase(che+'.dbf')
Return 

**********

Function CargaAcre()

Local Campos:={'{"NroCheque      ","M",".T.       ","SiExisChe(NroCheque)"}',;
               '{"NroCtaBan      ","M",".F.       ",".T.                 "}',;
               '{"VtoCheque      ","M",".F.       ",".T.                 "}',;
               '{"ImporteChe     ","M",".F.       ",".T.                 "}',;
               '{"Proveedor      ","M",".F.       ",".T.                 "}',;
               '{"Nroop          ","M",".F.       ",".T.                 "}'}

Local Descris:={'{"CHEQUE                   ","","@!"        }',;
                '{"CUENTA                   ","","@!"        }',;
                '{"VENCIMIENTO              ","","99/99/9999"}',;
                '{"IMPORTE                  ","","99,999.99" }',;
                '{"PROVEEDOR                ","","9999"      }',;
                '{"ORD.PAGO                 ","","9999"      }'}

AbmInSitu(Campos,Descris,{},{},9,0,22,78)
Return     

**********

Function SiExisChe(Cheque)

Mae_Bank->(DbSeek(Cheque,.F.))
If Mae_Bank->(Found())
  If Acreditado="S"
    Error('Este cheque ya esta Acreditado')
    Return(.F.)
  Else
    Replace  NroCheque  With Mae_Bank->NroCheque,;  
             NroCtaBan  With Mae_Bank->NroCtaBan,;
             VtoCheque  With Mae_Bank->VtoCheque,;
             ImporteChe With Mae_Bank->ImporteChe,; 
             Proveedor  With Mae_Bank->Proveedor,; 
             Nroop      With Mae_Bank->Nroop 
    Return(.T.)
  Endif
Else   
  Error('No Existe el Cheque Ingresado')
  Return(.F.)
Endif

*********************

PROCEDURE sumacaja

STORE date() TO fec1
DO WHILE .T.
    SET CONFIRM ON
    @ 20,01 SAY "Fecha a Reconstruir Saldo :" GET fec1 valid !empty(fec1)
    READ
    SET CONFIRM OFF
    IF LASTKEY()=27
        @ 20,01 CLEAR TO 20,78
        RETURN
    ENDIF
    SELE car_caja
    SET ORDER TO 2
    dbSEEK(DTOS(fec1),.f.)
    IF EOF()
        Err_Msg(23,01,'!! SIN MOVIMIENTOS PARA ESTA FECHA !! [OPRIMA UNA TECLA]',0)
        SELE tot_caja
        SET ORDER TO 1
        dbSEEK(DTOS(fec1),.t.)
        IF EOF()
           SKIP-1
           salaldi=saldoaldia
           ndbAppend()
           REPLA fecha WITH fec1,impdebe WITH 0,imphaber WITH 0,;
                 saldoaldia WITH salaldi
           unlock
        ELSE
           If fecha==Fec1
              nRLOCK()
           Else
              ndbAppend()
           EndIf
           REPLA Fecha With Fec1,;
                 impdebe WITH 0,imphaber WITH 0
           unlock
           SKIP-1
           salll=saldoaldia
           SKIP
           DO WHILE !EOF()
              nRLock()
              REPLA saldoaldia WITH (salll+impdebe-imphaber)
              unlock
              salll=saldoaldia
              SKIP
           ENDDO
        ENDIF
    ELSE
        EXIT
    ENDIF
ENDDO
DO WHILE !eof()
    RRR:= RecNo()
    ActuCaja(codigo,fecha,debe,haber,nota,nro_op,val(nro_rec),.T.,.F.)
    sele car_caja
    SET ORDER TO 1
    go rrr
    SKIP
ENDDO
Commit
@ 20,01 CLEAR TO 20,78
RETURN

**********************
PROCEDURE sumacaja2

STORE date() TO fec1
DO WHILE .T.
    SET CONFIRM ON
    @ 20,01 SAY "Fecha a Reconstruir Saldo :" GET fec1 valid !empty(fec1)
    READ
    SET CONFIRM OFF
    IF LASTKEY()=27
        @ 20,01 CLEAR TO 20,78
        RETURN
    ENDIF
    SELE car_caja
    SET ORDER TO 2
    dbSEEK(DTOS(fec1),.f.)
    IF EOF()
        Err_Msg(23,01,'!! SIN MOVIMIENTOS PARA ESTA FECHA !! [OPRIMA UNA TECLA]',0)
        SELE tot_caja
        SET ORDER TO 1
        dbSEEK(DTOS(fec1),.t.)
        IF EOF()
           SKIP-1
           salaldi=saldoaldia
           ndbAppend()
           REPLA fecha WITH fec1,impdebe WITH 0,imphaber WITH 0,;
                 saldoaldia WITH salaldi
           unlock
        ELSE
           If fecha==Fec1
              nRLOCK()
           Else
              ndbAppend()
           EndIf
           REPLA Fecha With Fec1,;
                 impdebe WITH 0,imphaber WITH 0
           unlock
           SKIP-1
           salll=saldoaldia
           SKIP
           DO WHILE !EOF()
              nRLock()
              REPLA saldoaldia WITH (salll+impdebe-imphaber)
              unlock
              salll=saldoaldia
              SKIP
           ENDDO
        ENDIF
    ELSE
        EXIT
    ENDIF
ENDDO
STORE 0 TO sumad,sumah
DO WHILE !eof() .and. fecha==fec1
    sumad=sumad+debe
    sumah=sumah+haber
    SKIP
ENDDO
SELE tot_caja
SET ORDER TO 1
dbSEEK(DTOS(fec1),.t.)
IF EOF()
    SKIP-1
    salaldi=saldoaldia
    ndbAppend()
    REPLA fecha WITH fec1,impdebe WITH sumad,imphaber WITH sumah,;
          saldoaldia WITH (salaldi+sumad-sumah)
    unlock
ELSE
    If fecha==Fec1
       nRLOCK()
    Else
       ndbAppend()
    EndIf
    REPLA Fecha With Fec1,;
          impdebe WITH sumad,imphaber WITH sumah
    unlock
    SKIP-1
    salll=saldoaldia
    SKIP
    DO WHILE !EOF()
        nRLock()
        REPLA saldoaldia WITH (salll+impdebe-imphaber)
        unlock
        salll=saldoaldia
        SKIP
    ENDDO
ENDIF
Commit
@ 20,01 CLEAR TO 20,78
RETURN

*****************************
PROCEDURE tranban

SAVE SCREEN TO carlo
DO WHILE .T.
    @ 09,00 CLEAR TO 21,79
    STORE SPACE(5) TO primban,seguban
    STORE SPACE(10) TO nrocheq
    STORE 0 TO importe
    STORE SPACE(1) TO confi
    fec=Date()
    color(10,30,'TRANSFERENCIAS BANCARIAS','W+')
    @ 11,17 TO 21,68
    @ 12,19 SAY "De Banco : " GET primban PICT "@!" VALID AyuCuenta(Primban)
    @ 14,19 SAY "A Banco  : " GET seguban PICT "@!" VALID AyuCuenta(Seguban)
    @ 16,19 SAY "N§Cheque : " GET nrocheq PICT "@!"
    @ 16,42 SAY "Importe : " GET importe PICT "@E 999,999.99"
    @ 18,19 SAY "Fecha Transferencia :" GET fec
    READ
    SET CONFIRM ON
    @ 20,35 SAY "Confirma (S/N):" GET confi PICT "@!" VALID confi$'SN'
    READ
    IF LASTKEY()=27
        CLEAR
        RESTORE SCREEN FROM carlo
        RETURN
    ENDIF
    IF confi="S"
        SELE 1
        SET ORDER TO 1
        SEEK primban
        SELE 7
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,debe WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        COMMIT
        SELE 5
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,debe WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        COMMIT
        SELE 1
        SET ORDER TO 1
        SEEK seguban
        SELE 7
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,haber WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        COMMIT
        SELE 5
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,haber WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        COMMIT
        SELE 2
        ndbAppend()
        REPLA nroctaban WITH primban,nrocheque WITH nrocheq,;
              fecemision WITH fec,importeche WITH importe,;
              vtocheque WITH fec,acreditado WITH "S"
        COMMIT
    ENDIF
ENDDO
RESTORE SCREEN FROM carlo
RETURN

*************************

PROCEDURE modiccban

SET DELETED ON
SAVE SCREEN TO pant6
@ 03,46 SAY 'M O D I F I C A  POR  F E C H A '
DO WHILE .T.
    fech=Date()
    @ 17,27 CLEAR TO 19,61
    @ 17,27 TO 19,61
    @ 18,28 SAY "FECHA DE MOVIMIENTOS :" GET fech
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM pant6
        EXIT
    ENDIF
    SELE 5
    SET ORDER TO 3
    SEEK fech
    IF EOF()
        err_msg(23,01,'!!! SIN CARGAS PARA ESTA FECHA [OPRIMA UNA TECLA] !!!',0)
        LOOP
    ELSE
        fila=10
        @ 06,00 CLEAR
        sen=0
        DO WHILE sen=0
            DO porfecha
            IF LASTKEY()=27
                RETURN
            ENDIF
            SELE 5
            SET ORDER TO 2
            SKIP
        ENDDO
    ENDIF
    RESTORE SCREEN FROM pant6
    EXIT
ENDDO
RETURN

******************************

PROCEDURE porfecha

SELE 5
SET ORDER TO 2
DECLARE campos[1],titulo[1]
campos[1] = ' STR(codigo,3)+" ³ "+STR(debe,10,2)+" ³ "+STR(haber,10,2)+" ³ "+DTOC(fecha)+"  ³  "+nota '
SET COLOR TO /W
titulo[1] = ' C¢d.  INGRESOS     EGRESOS    FECHA MOVTO.     NOTA EXPLICATIVA '
SET COLOR TO
pant7= SAVESCREEN(06,00,24,79)
@ 06,00 TO 24,79 DOUBLE
DBEDIT(07,01,23,78,campos,,,titulo)
RESTSCREEN(06,00,24,79,pant7)
IF LASTKEY()=27
    RESTORE SCREEN FROM pant6
    RETURN
ELSE
    @ 06,00 TO 08,79
    opi2 = 1
    @ 07,10 PROMPT ' MODIFICA MOVIMIENTO '
    @ 07,33 PROMPT ' ELIMINA MOVIMIENTO '
    @ 07,55 PROMPT ' VUELVE A CONSULTA '
    MENU TO opi2
    IF LASTKEY()=27
        RESTORE SCREEN FROM panta
        RETURN
    ENDIF
    DO CASE
      CASE opi2 = 1
          @ 09,02 TO 23,79 DOUBLE
          codi=codigo
          nRLock()
          @ 10,03 SAY "Fecha del Movimiento Bancario ->" GET fecha
          @ 12,03 SAY "C¢digo de Cuenta :" GET codi PICT "999"
          READ
          unlock
          SELE 4
          SET ORDER TO 1
          SEEK STR(codi,3)
          IF EOF()
              err_msg(22,04,'NUMERO DE CUENTA INEXISTENTE > REINGRESE < [OPRIMA UNA TECLA]',0)
              @ 11,02 CLEAR TO 15,77
              RETURN
          ELSE
              @ 12,45 SAY concepto
          ENDIF
          SELE 5
          SET ORDER TO 2
          de=debe
          ha=haber
          @ 14,03 SAY "Ingresos :" GET de PICT "9,999,999.99"
          @ 16,03 SAY "Egresos :" GET ha PICT "9,999,999.99"
          nRLock()
          @ 18,03 SAY "Nota Explicativa :" GET nota PICT "@!"
          READ
          IF LASTKEY()=27
              RESTORE SCREEN FROM panta
          ENDIF
          unlock
          SELE 5
          SET ORDER TO 2
          nRLock()
          REPLA debe WITH de,haber WITH ha,codigo WITH codi
          COMMIT
          unlock
          @ 09,02 CLEAR TO 21,79
      CASE opi2 = 2
          @ 09,02 TO 23,79 DOUBLE
          @ 10,03 SAY "Fecha del Movimiento de Banco ->"+DTOC(fecha)
          @ 12,03 SAY "C¢digo de Cuenta :"+STR(codigo,3)
          @ 14,03 SAY "Ingresos :"+STR(debe,10,2)
          @ 16,03 SAY "Egresos :"+STR(haber,10,2)
          @ 18,03 SAY "Nota Explicativa :"+nota
          confbaj=" "
          SET CONFIRM ON
          @ 20,50 SAY "Confirma Baja :" GET confbaj PICT "@!" VALID confbaj$'S/N'
          READ
          IF LASTKEY()=27
              @ 09,00 CLEAR
              RESTORE SCREEN FROM pant6
          ENDIF
          SET CONFIRM OFF
          IF confbaj="S"
              SELE 5
              nRLOCK()
              DELE
              unlock
              @ 09,02 CLEAR TO 21,79
              RETURN
          ENDIF
      CASE opi2 = 3
          RETURN
    ENDCASE
ENDIF
RETURN

**********

Function Vercaja(Codi)

If Codi=0
  Ayuda2(" CODIGO        CONCEPTO       ","STR(CODIGO,3)+sp+CONCEPTO",,"TAB_CAJA",2)
  Codi:=Tab_Caja->Codigo 
Endif
Return(nExist(Str(codi,3),'Tab_Caja',1,12,35,'Concepto','Codigo no Registrado',.T.))

*****************************
PROCEDURE conceptos

SAVE SCREEN TO caja01
@ 23,3 CLEAR TO 23,77
DO WHILE .T.
    @ 10,15 TO 15,39
    op1 = 1
    @ 11,17 PROMPT ' INGRESO SUB-CUENTAS '
    @ 12,17 PROMPT '  INGRESO A CUENTAS  '
    @ 13,17 PROMPT ' LISTADO DE  CUENTAS '
    @ 14,17 PROMPT '  INDICES DE CAJA    '
    MENU TO op1
    IF LASTKEY()=27
        close database
        EXIT
    ENDIF
    DO CASE
        CASE op1 = 1
            DO altconc
        CASE op1 = 2
            DO altctas
        CASE op1 = 3
            DO lstctas
        CASE op1 = 4 .and. Confirm('¨Esta seguro de reorganizar ¡ndices?',{'No','Si'})=2
            DO Indices
    ENDCASE
ENDDO
REST SCREEN FROM caja01
RETURN

*************************
PROCEDURE altconc

SAVE SCREEN TO caja11
@ 09,00 CLEAR TO 21,79
SET COLOR TO W+
@ 09,29 SAY "ALTAS - BAJAS Y MODIFICACIONES DE CONCEPTOS"
SET COLOR TO
@ 10,20 TO 18,79
SET KEY 28 TO ayprin()
SET KEY -1 TO aysecu1()
@ 22,00 CLEAR TO 24,79
SET COLOR TO W+
@ 22,01 SAY "[F1] Cuentas Principales"
@ 23,01 SAY "[F2] Cuentas Secundarias"
DO WHILE .T.
    @ 11,21 CLEAR TO 17,78
    conc=SPACE(30)
    pert=SPACE(2)
    ac_dia:= 'N'
    confi=" "
    SELE tab_caja
    SET ORDER TO 1
    dbSeek(Str(900,3),.t.)
    Skip -1
    codi=codigo+1
    @ 11,23 SAY "C¢digo Sub-Cuenta :" GET codi PICT "999"
    READ
    IF LASTKEY()=27
        EXIT
    ENDIF
    SELE tab_caja
    SET ORDER TO 1
    dbSEEK(STR(codi,3),.F.)
    IF EOF()
        SET CONFIRM ON
        @ 13,23 SAY "Denominaci¢n Sub-Cuenta :" GET conc PICT "@!"
        @ 15,23 SAY "Pertenece a Cuenta N§ :" GET pert PICT "@!"
        @ 17,23 SAY "Acumula por dia:" GET ac_dia PICT "@!" valid ac_dia$'SN'
        READ
        SELE tab_cta
        SET ORDER TO 1
        dbSEEK(pert,.F.)
        @ 15,51 SAY concepto
        SELE tab_caja
        IF LASTKEY()=27
           EXIT
        ENDIF
        @ 17,35 SAY "Confirma (S/N) :" GET confi PICT "@!"
        READ
        SET CONFIRM OFF
        IF LASTKEY()=27
           EXIT
        ENDIF
        IF confi="S"
            ndbappend()
            REPLA codigo WITH codi,concepto WITH conc,cod_cuenta WITH pert,;
                  acu_dia With ac_Dia=='S', automatica with .f.
            COMMIT
            unlock
        ENDIF
        LOOP
    ELSE
        if tab_Caja->automatica
           error("CUENTA CON IMPUTACIONES","AUTOMATICAS","VERIFIQUE!!!")
           EXIT
        endif
        opi2 = 1
        @ 23,30 CLEAR TO 23,77
        @ 23,30 PROMPT ' MODIFICACION '
        @ 23,45 PROMPT ' BAJAS '
        MENU TO opi2
        IF LASTKEY()=27
            EXIT
        ENDIF
        DO CASE
            CASE opi2 = 1
                SELE tab_cta
                SET ORDER TO 1
                dbSEEK(tab_caja->cod_cuenta,.F.)
                @ 15,52 SAY concepto
                SELE tab_caja
                nRLock()
                ac_dia:= if(tab_caja->acu_dia,'S','N')
                @ 13,23 SAY "Denominaci¢n Sub-Cuenta :" GET tab_caja->concepto PICT "@!"
                @ 15,23 SAY "Pertenece a Cuenta N§ :" GET tab_caja->cod_cuenta PICT "@!"
                @ 17,23 SAY "Acumula por dia:" GET ac_dia PICT "@!" valid ac_dia$'SN'
                READ
                SELE tab_caja
                Replace acu_dia with ac_dia=='S'
                unlock
                SELE tab_cta
                SET ORDER TO 1
                dbSEEK(tab_caja->cod_cuenta,.F.)
                @ 15,52 SAY concepto
                INKEY(1)
                IF LASTKEY()=27
                   EXIT
                ENDIF
            CASE opi2 = 2
                @ 13,22 SAY "Denominaci¢n Sub-Cuenta :"+concepto
                @ 15,22 SAY "Pertenece a Cuenta N§ :"+cod_cuenta
                SELE tab_cta
                SET ORDER TO 1
                dbSEEK(tab_caja->cod_cuenta,.F.)
                @ 15,52 SAY concepto
                confi=" "
                SET CONF ON
                @ 23,45 SAY "Confirma Baja (S/N) "   GET confi  PICT "@!" VALID confi$'SN'
                READ
                IF LASTKEY()=27 .OR. confi<>"S"
                   EXIT
                ELSE
                    SELE tab_caja
                    nRLock()
                    DELETE
                    unlock
                    EXIT
                ENDIF
        ENDCASE
    ENDIF
ENDDO
REST SCREEN FROM caja11
RETURN

*************************
PROCEDURE altctas

SAVE SCREEN TO caja12
SET COLOR TO W+
@ 09,29 SAY "ALTAS - BAJAS Y MODIFICACIONES DE CUENTAS"
SET COLOR TO
@ 09,00 CLEAR TO 16,79
@ 10,23 TO 16,79
pert="  "
SET KEY 28 TO ayprin()
@ 22,00 CLEAR TO 24,79
SET COLOR TO W+
@ 22,01 SAY "[F1] Cuentas Principales"
DO WHILE .T.
    conc=SPACE(30)
    confi=" "
    SET CONFIRM ON
    @ 11,25 SAY "C¢d.Cuenta Contable :" GET pert PICT "@!"
    READ
    SET CONFIRM OFF
    IF LASTKEY()=27
       EXIT
    ENDIF
    SELE tab_cta
    SET ORDER TO 1
    dbSEEK(pert,.F.)
    IF EOF()
        SET CONFIRM ON
        @ 13,25 SAY "Cuenta Contable :" GET conc PICT "@!"
        @ 15,35 SAY "Confirma (S/N) :" GET confi PICT "@!"
        READ
        SET CONFIRM OFF
        IF LASTKEY()=27
           EXIT
        ENDIF
        IF confi="S"
            ndbappend()
            REPLA cuenta WITH pert,concepto WITH conc
            COMMIT
            unlock
        ENDIF
        LOOP
    ELSE
        opi2 = 1
        @ 23,02 CLEAR TO 23,77
        @ 23,02 PROMPT ' MODIFICACION '
        @ 23,17 PROMPT ' BAJAS '
        MENU TO opi2
        IF LASTKEY()=27
           EXIT
        ENDIF
        DO CASE
            CASE opi2 = 1
                nRLock()
                @ 13,25 SAY "Cuenta Contable :" GET concepto PICT "@!"
                READ
                @ 23,01 CLEAR TO 23,78
                IF LASTKEY()=27
                   EXIT
                ENDIF
                unlock
            CASE opi2 = 2
                @ 13,25 SAY "Cuenta Contable :"+concepto
                confi=" "
                @ 23,45 SAY "Confirma Baja (S/N) "   GET confi  PICT "@!"
                READ
                IF LASTKEY()=27 .OR. confi<>"S"
                   EXIT
                ELSE
                    nRLock()
                    DELE
                    unlock
                    EXIT
                ENDIF
        ENDCASE
    ENDIF
ENDDO
commit
REST SCREEN FROM caja12
RETURN

**********************
PROCEDURE ayprin

SAVE SCREEN TO panta24
SELE 6
GO TOP
DECLARE campos[2], titulos[2]
campos[1]='cuenta'
campos[2]='concepto'
titulos[1]='CUENTA N§'
titulos[2]='CONCEPTO'
@ 10,10 TO 20,70
@ 11,11 CLEAR TO 19,69
DBEDIT(11,11,19,69,campos,' ','',titulos)
IF LASTKEY()#27
    pert=cuenta
ENDIF
RESTORE SCREEN FROM panta24
RETURN

**********************
PROCEDURE aysecu1

SELE 2
SET ORDER TO 1
GO TOP
SAVE SCREEN TO panta20
DECLARE campos[3], titulos[3]
campos[1]='cod_cuenta'
campos[2]='codigo'
campos[3]='concepto'
titulos[1]='PERTENECE A'
titulos[2]='CUENTA N§'
titulos[3]='CONCEPTO'
@ 10,10 TO 20,70
@ 11,11 CLEAR TO 19,69
DBEDIT(11,11,19,69,campos,' ','',titulos)
IF LASTKEY()#27
    pert=cod_cuenta
    codi=codigo
ENDIF
RESTORE SCREEN FROM panta20
RETURN

******************************
PROCEDURE lstctas

SELE tab_cta
GO TOP
StartPrn()
hoja=1
DO titu
fila=6
DO WHILE !EOF()
    @ fila,01 SAY CHR(15)+CHR(14)+cuenta+"-"+concepto+CHR(20)+CHR(18)
    fila=fila+2
    SELE tab_caja
    SET ORDER TO 3
    dbSEEK(tab_cta->cuenta,.F.)
    DO WHILE !Eof() .and. cod_cuenta==tab_cta->cuenta
        @ fila,10 SAY STR(codigo,3)+"  "+concepto
        SKIP
        fila=fila+1
        IF fila>60
            hoja=hoja+1
            DO titu
            fila=6
        ENDIF
    ENDDO
    fila=fila+1
    SELE tab_Cta
    SKIP
ENDDO
eject
ENDPRN()
RETURN

********************
PROCEDURE titu

@ 01,07 SAY CHR(14)+">> PLAN DE CUENTAS DE TESORERIA <<"+CHR(18)
@ 03,01 SAY CHR(15)+CHR(14)+empresa+CHR(20)+CHR(18)
@ 03,60 SAY "P g. Nro. :"+STR(hoja,2)
@ 04,00 SAY REPL("Ä",79)
RETURN

********************

/*PROCEDURE totadeha

SAVE SCREEN TO palo
STORE 0 TO sumadebe,sumahaber,difiere,totdeudor,totacred,totdebe,tothabe,tomacuen
STORE date() TO fecha_1,fecha_2
@ 11,47 SAY "DESDE FECHA:" GET fecha_1
@ 13,47 SAY "HASTA FECHA:" GET fecha_2
READ
IF LASTKEY()=27
    RESTORE SCREEN FROM PALO
    RETURN
ENDIF
STORE 1 TO hoja
startprn()
SELE car_caja
SET ORDER TO 2
dbSEEK(DTOS(fecha_1),.T.)
SUM ALL debe,haber TO d,h WHILE fecha>=fecha_1.AND.fecha<=fecha_2
salcaja=d-h
SELE ctacteba
GO TOP
DO titul
DO WHILE !EOF()
    prim=0
    SELE tab_caja
    SET ORDER TO 3
    dbSEEK(str(ctacteba->codigo,3),.F.)
    DO WHILE !Eof() .and. codigo==ctacteba->codigo
        SELE car_caja
        SET ORDER TO 1
        dbSEEK(STR(tab_caja->codigo,3),.F.)
        DO WHILE !Eof() .and. STR(codigo,3)==STR(tab_caja->codigo,3)
            IF fecha>=fecha_1.AND.fecha<=fecha_2
                sumadebe=sumadebe+debe
                sumahaber=sumahaber+haber
            ENDIF
            SKIP
        ENDDO
        SELE tab_caja
        IF sumadebe#0.OR.sumahaber#0
            IF prim=0
                ? CHR(15)+CHR(14)+str(ctacteba->codigo,3)+"-"+ctacteba->nota+CHR(20)+CHR(18)
                IF tomacuen=0
                    ? "  1"+"  "+"CAJA-CORDOBA                  "
                    IF salcaja<0
                        ?? transform(salcaja*(-1),"@E 999,999.99"),transform(0,"@E 999,999.99"),transform(salcaja*(-1),"@E 999,999.99")
                        totdebe=totdebe+salcaja*(-1)
                        totacred=totacred+salcaja*(-1)
                    ELSE
                        ?? transform(0,"@E 999,999.99"),transform(salcaja,"@E 999,999.99"),space(10),transform(salcaja,"@E 999,999.99")
                        tothabe=tothabe+salcaja
                        totdeudor=totdeudor+salcaja
                    ENDIF
                    tomacuen=1
                ENDIF
                prim=1
            ENDIF
            ? STR(codigo,3)+"  "+concepto
            ?? transform(sumadebe,"@E 999,999.99"),TransForm(sumahaber,"@E 999,999.99"),""
            difiere=sumadebe-sumahaber
            IF difiere>0
               ?? Transform(difiere,"@E 999,999.99")
               totacred=totacred+difiere
            ELSE
               IF difiere<0
                   ?? Space(10),Transform(difiere*(-1),"@E 999,999.99")
                   totdeudor=totdeudor+difiere*(-1)
               ENDIF
            ENDIF
        ENDIF
        SKIP
        totdebe=totdebe+sumadebe
        tothabe=tothabe+sumahaber
        STORE 0 TO sumadebe,sumahaber
        IF prow()>60
            hoja=hoja+1
            DO titul
        ENDIF
    ENDDO
    SELE ctacteba
    SKIP
ENDDO
? REPLI("Ä",79)
? Space(34),Transform(totdebe,"@E 999,999.99"),Transform(tothabe,"@E 999,999.99"),Transform(totacred,"@E 999,999.99"),transform(totdeudor,"@E 999,999.99")
? REPLI("Ä",79)
eject
endprn()
RESTORE SCREEN FROM PALO
RETURN */

**********

PROCEDURE totadeha

SAVE SCREEN TO palo
STORE 0 TO sumadebe,sumahaber,difiere,totdeudor,totacred,totdebe,tothabe,tomacuen,Cant
STORE date() TO fecha_1,fecha_2
STORE 0 TO Cant 
hoja:=1
Cajas(10,37,15,78)
@ 11,38 SAY "Desde Fecha:" GET fecha_1
@ 12,38 SAY "Hasta Fecha:" GET fecha_2 Valid fecha_2>=fecha_1
@ 13,38 SAY "Cuentas a Listar:" GET Cant Picture "99" 
Read
If LastKey()=27
  Restore Screen From Palo
  Return
EndIf
vCuenta:=Array(Cant)
If Cant>0
  For F=1 To Cant
    vCuenta[F]:="  "
    @ 14,41 SAY "Cuenta N§"+Str(F,2) GET vCuenta[F] Picture "99" Valid VerCuePri(vCuenta[F])
    Read
    If LastKey()=27
      Restore Screen From Palo
      Return
    Endif
  EndFor
EndIf
Select Tab_Caja
DbSetOrder(3)
Select Car_Caja
DbSetOrder(2)

d:=h:=0
Select Tab_Cta
Go Top
While !Eof()
  Select Tab_Caja
  DbSetOrder(3)
  DbSeek(Tab_Cta->Cuenta,.F.)
  While !Eof() .And. Cod_Cuenta==Tab_cta->cuenta
    Select Car_Caja
    DbSetOrder(1)
    If DbSeek(Str(Tab_Caja->Codigo,3),.F.)
      While !Eof() .And. Codigo==Tab_Caja->Codigo
        If Fecha>=Fecha_1 .AND. Fecha<=fecha_2 .And. Condicion5()
          D+=Debe
          H+=Haber
        Endif
        Skip
      Enddo
    Endif
    Select Tab_Caja
    Skip
  Enddo
  Select Tab_Cta
  Skip
Enddo
*DbSeek(Dtos(Fecha_1),.T.)
*Sum All debe,haber To d,h For !Empty(Codigo) While Fecha>=Fecha_1 .AND. Fecha<=Fecha_2
salcaja=d-h
Select Tab_Cta
Go Top
StartPrn()
Titul()
If SalCaja<0
  ? "Saldo Caja                      ",Str(-SalCaja,11,2),Str(0,11,2),Str(-SalCaja,11,2),Str(0,11,2)
Else
  ? "Saldo Caja                      ",Str(0,11,2),Str(SalCaja,11,2),Str(0,11,2),Str(SalCaja,11,2)
Endif
TTTDebe:=0
TTTHaber:=0
TTEsDebe:=0
TTEsHaber:=0
While !Eof()
  TTDebe:=0
  TTHaber:=0
  TEsDebe:=0
  TEsHaber:=0
  Datos:=.F.
  Primer:=.T.
  Select Tab_Caja
  DbSetOrder(3)
  DbSeek(Tab_Cta->Cuenta,.F.)
  While !Eof() .And. Cod_Cuenta==Tab_cta->cuenta
    TDebe:=0
    THaber:=0
    Esdebe:=0
    EsHaber:=0
    vCodigo:=Codigo
    vConcepto:=Concepto
    Select Car_Caja
    DbSetOrder(1)
    If DbSeek(Str(Tab_Caja->Codigo,3),.F.)
      While !Eof() .And. Codigo==Tab_Caja->Codigo
        If Fecha>=Fecha_1 .AND. Fecha<=fecha_2 .And. Condicion5()
          TDebe+=Debe
          THaber+=Haber
          TTDebe+=Debe
          TTHaber+=Haber
          TTTDebe+=Debe
          TTTHaber+=Haber
        Endif
        Skip
      Enddo
      If Tdebe<>0 .Or. Thaber<>0
        Dif:=Tdebe-Thaber
        IF dif>0
          EsHaber:=0
          EsDebe:=Abs(Dif)
          TEsHaber+=0
          TEsDebe+=Abs(Dif)
          TTEsDebe+=Abs(Dif)
        Else
          EsHaber:=Abs(Dif)
          EsDebe:=0
          TEsHaber+=Abs(Dif)
          TTEsHaber+=Abs(Dif)
          TEsDebe+=0
        Endif
        If Prow()>63
          Eject
          Titul()
        Endif
        If Primer
          ?
          ? nNegrita(Tab_Cta->cuenta+"-"+Tab_Cta->concepto)
          ?
          Primer:=.F.
        Endif
        ? Str(vCodigo,3),Left(vConcepto,28),Str(TDebe,11,2),Str(THaber,11,2),Str(EsDebe,11,2),Str(EsHaber,11,2)     
        Datos:=.T.
      Endif
    Endif
    Select Tab_Caja
    Skip
  Enddo 
  If Datos
    ? "SubTotal:                       ",Str(TTDebe,11,2),Str(TTHaber,11,2)
    If TEsHaber-TEsDebe<0
      ?? " "+Str(TEsDebe-TEsHaber,11,2),Str(0,11,2)
    Else
      ?? " "+Str(0,11,2),Str(TEsHaber-TEsDebe,11,2)
    Endif
 *   ,Str(TEsDebe,11,2),Str(TEsHaber,11,2)
    Datos:=.F.
  Endif
  Select Tab_Cta
  Skip
Enddo
If SalCaja<0
  TTTDebe-=SalCaja
  TTEsDebe-=SalCaja
Else
  TTTHaber+=SalCaja
  TTEsHaber+=SalCaja
Endif
?
? Replicate("-",80)
?
? "Total:                          ",Str(TTTDebe,11,2),Str(TTTHaber,11,2),Str(TTEsDebe,11,2),Str(TTEsHaber,11,2)
*If TTEsHaber-TTEsDebe<0
*  ?? " "+Str(TTEsDebe-TTEsHaber,11,2),Str(0,11,2)
*Else
*  ?? " "+Str(0,11,2),Str(TTEsHaber-TTEsDebe,11,2)
*Endif
?
? Replicate("-",80)
?
eject
EndPrn()
Restore Screen From Palo
Return

**********

Function VerCuePri(Cuen)

Local Campos:={'{"Cuenta            ","C¢digo                  ","L",".T.         ","99"}',;
               '{"Concepto          ","Nombre de Cuenta        ","L",".T.         ","@!"}'}

Local Indices:={'{"C¢digo de Cuenta   ","CodCta"}'}

Return(!Empty(Ver(Campos,'Tab_Cta',Indices,'Cuenta','Concepto',Cuen,0,40,10,78)))



***********

Function Condicion5()

If Empty(Cant)
  Return(.T.)
Endif
If aScan(vCuenta,Tab_Cta->Cuenta)>0
  Return(.T.)
Else
  Return(.F.)
Endif

********************
PROCEDURE titul

? CHR(14)+">> SALDOS TOTALES DE TESORERIA <<"+CHR(18)
?
? CHR(15)+CHR(14)+empresa+CHR(20)+CHR(18)
? "Per¡odo Del :"+DTOC(fecha_1)+" Al "+DTOC(fecha_2)
?? "                   P g. Nro. :"+STR(hoja,2)
? "Fecha de emisi¢n:",Date()
? REPL("Ä",79)
? " CUENTAS / SUB-CUENTAS              D‚bitos  Cr‚ditos  Sal.Deudor  Sal.Acreedor"
? REPL("Ä",79)
RETURN

********************

PROCEDURE BLANDA

PARAMETERS X,Y,W,Z,ZCAMPOS,DESCRI77,DOS,TIT
 SAVE SCREEN TO PADO2
 SET SOFTSEEK ON
 SIGO=.T.
 busca=""
 ENCO="NO"
 RELE=0
 DO WHILE SIGO
   DO RECU WITH X,Y,W,Z
   @ W-2,Y+1 TO W-2,Z-1 DOUBLE
   @ W-2,Y SAY "Ì"
   @ W-2,Z SAY "¹"
   SET COLOR TO N/W
   @ W-1,Y+(LEN(TIT))+1 SAY "_                    "
   @ W-1,Y+(LEN(TIT))+1 SAY busca
   SET COLOR TO W/N
   @ W-1,Y+1 SAY TIT
   KEYBOARD(CHR(19))
   DBEDIT(X+1,Y+1,W-3,Z-1,ZCAMPOS,"TUN",DOS,DESCRI77)
   RESTORE SCREEN FROM PADO2
 ENDDO
 PASO=0
 SET SOFTSEEK OFF
 RETURN

FUNCTION TUN
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=ZCAMPOS[POS]

DO CASE
 CASE LASTKEY()=27
  SIGO=.F.
  RETURN(0)
 CASE LASTKEY()=13
  ENCO="SI"
  SIGO=.F.
  RETURN(0)
 CASE LASTKEY()=8 .AND. (LEN(BUSCA))>=1
  SET COLOR TO N/W
  D=(LEN(BUSCA))-1
  BUSCA=UPPER(LEFT(BUSCA,D))
  @ W-1,Y+(len(tit))+1 SAY BUSCA+"_ "
  IF TYPE(ZCAMPOS[1])="N"
   SEEK VAL(BUSCA)
  ELSE
   SEEK BUSCA
  ENDIF
  KEYBOARD(CHR(19))
  SET COLOR TO
  RETURN(1)
 CASE (((LASTKEY()>=65 .AND. LASTKEY()<=90).OR.(LASTKEY()>=97.AND.LASTKEY()<=122).OR.(LASTKEY()>=48 .AND. LASTKEY()<=57));
  .OR. (LASTKEY()=32)) .AND. (LEN(BUSCA))<18
  A=LASTKEY()
  BUSCA2=BUSCA
  BUSCA=BUSCA+CHR(A)
  BUSCA=UPPER(BUSCA)
  SET COLOR TO N/W
  @ W-1,Y+(len(tit))+1 SAY BUSCA+"_ "
  IF TYPE(ZCAMPOS[1])="N"
   SEEK VAL(BUSCA)
  ELSE
   SEEK BUSCA
  ENDIF
  IF !FOUND()
    BUSCA=BUSCA2
    BUSCA=UPPER(BUSCA)
    SET COLOR TO N/W
    @ W-1,Y+(len(tit))+1 SAY BUSCA+"_ "
    IF TYPE(ZCAMPOS[1])="N"
     SEEK VAL(BUSCA)
    ELSE
      SEEK BUSCA
    ENDIF
  ENDIF
  SET COLOR TO
  KEYBOARD(CHR(19))
  RETURN(2)
 CASE LASTKEY()=-6
  IF X>0 .AND. Y>0
   X=X-1
  ENDIF
  IF W<23 .AND. Z<78
   W=W+1
  ENDIF
  RETURN(0)
 CASE LASTKEY()=-7
  IF X+5<W .AND. Z-14>Y
   X=X+1
   W=W-1
  ENDIF
  RETURN(0)
 CASE LASTKEY()=-20
  IF Y>0
   Y=Y-1
   Z=Z-1
  ENDIF
  RETURN(0)
 CASE LASTKEY()=-23
  IF Z<78
   Y=Y+1
   Z=Z+1
  ENDIF
  RETURN(0)
 CASE LASTKEY()=-21
  IF W<23
   X=X+1
   W=W+1
  ENDIF
  RETURN(0)
 CASE LASTKEY()=-22
  IF X>0
   X=X-1
   W=W-1
  ENDIF
  RETURN(0)
ENDCASE
RETURN(1)

************************

PROCEDURE RECU
PARAMETERS X,Y,W,Z

SET COLOR TO
@ X+1,Y+1,W+1,Z+1 BOX "  °°°°°  "
*COLACT="COLOR"+ALLTRIM(STR(CO3))
*COLOR=&COLACT
*SET COLOR TO &COLOR
@ X,Y TO W,Z DOUBLE
SET COLOR TO
RETURN

************************

FUNCTION CENERR
PARAMETERS TEXTO

POSI=(21-LEN(ALLTRIM(TEXTO))/2)
RETURN SPACE(POSI)+ALLTRIM(TEXTO)

**********

PROCEDURE BEEP

SET CONSOLE OFF
? TONE(50,.4)
? TONE(150,.2)
? TONE(200,.2)
SET CONSOLE ON
RETURN

**********

Function VerCliente(NumCli)

Local Campos:={'{"Codigo   ","Documento   ","L",".T.   ","99999999"}',;
               '{"Nombre   ","Nombre      ","L",".T.   ","@!"      }'}

Local Indices:={'{"Documento    ","Mae_Cli1"}',;
                '{"Nombre       ","Mae_Cli2"}'}

Keyboard(Chr(K_F2))
Return(!Empty(Ver(Campos,'Mae_Cli',Indices,'Codigo','Nombre',NumCli,4,20,13,78)))

*********

Function CreaTemp(Condicion)

Local Ren:=Total:=0,Hoja:=1
StartPrn()
While !Eof()
  If Ren==0 .Or. Ren>60
    If Ren>60
      Eject
    Endif
    ? Chr(15),"Consulta de Cheques de Terceros"
    ?
    ? "Empresa: ",Empresa
    ? "Fecha de la consulta:",Date(),"  Hoja:",Str(Hoja,2)
    ?
    ? Replicate("-",132)
    ? " CHEQUE    ESTADO   VENCIM.   COND.  IMPORTE   CUENTA   PROV   EGRESO   FEC.CARGA    RECIBO  FACTURA  COD.BANCO       CLIENTE "
    ? Replicate("-",132)
    Ren:=1
    Hoja++
  Endif
  If &Condicion
    ? nrocheque,est(),vtocheque,"  ",cond_cheq,"  ",importe_ch,depos_cta," ",cod_provee,"   ",egreso_che,fechacarga," ",nrorecibo," ",nrofactura,"   ",codbanco,cliente()
    Total+=importe_ch
  Endif
  Skip
EndDo
Do Case
Case Paso=1 
    ? Replicate("-",132)
    ? 
    ? "SALDO DE CHEQUES DESDE EL :"+ DTOC(fec) +"  HASTA EL : "+DTOC(fec1)
    ?
    ? "Importe Total en este Vencimiento : "+TRANSFORM(total,"@E 9,999,999.99")
    ?
Case Paso=2  
    ? Replicate("-",132)
    DO CASE
        CASE cond="1"
            dencon="END.-PORTADOR   "
        CASE cond="2"
            dencon="END.-A LA ORDEN "
        CASE cond="3"
            dencon="PROP.-PORTADOR  "
        CASE cond="4"
            dencon="PROP.-A LA ORDEN"
        CASE cond="5"
            dencon="DOCUTOS A COBRAR"
    ENDCASE
    ?
    ?
    ? "FECHAS CONSULTADAS DESDE EL :"+ DTOC(fec) +"  HASTA EL : "+DTOC(fec1)+" CHEQUES "+dencon
    ? "Importe Total en este Vencimiento :"+TRANSFORM(Total,"@E 9,999,999.99")
    ?
    ?
OtherWise
    ?
    ?
    ? "Importe Total :"+TRANSFORM(Total,"@E 9,999,999.99")
    ?
    ?
EndCase
? Chr(18)+Replicate("-",132)
Eject
ENDPRN()
RETURN

**********

Function Cliente()

If Mae_Cli->(DbSeek(Cheq_Ter->cliente,.F.))
  Return(Str(Cheq_Ter->cliente,8)+"-"+Mae_Cli->Nombre)
Else
  Return(Str(Cheq_Ter->cliente,8)+"-No Registrado ")
Endif

**********

Function Est()

If Dev_Che
  Return(" (Dev) ") 
Else
  Return("  OK   ") 
Endif

**********

Function AyuCuenta(NumCuenta,nExis)

Local Campos:={'{"Tb_Codigo             ","C¢digo                  ","L",".T.         ","99999"}',;
               '{"Tb_Denom              ","Nombre                  ","L",".T.         ","@!"}',;
               '{"Tb_CodCaja            ","Caja                    ","L",".T.         ","999"}',;             
               '{"VerDenCaja()          ","Nombre de Caja          ","L",".T.         ","@!"}'}             

Local Indices:={'{"C¢digo             ","TabCod"}',;
                '{"Caja               ","TabCaja"}'}

If !Empty(NumCuenta) .And. nExis<>Nil .And. nExis
  Return(.T.)
Endif
Return(!Empty(Ver(Campos,'Tab_Banc',Indices,'Tb_Codigo','Tb_denom',NumCuenta,0,0,10,78)))

**********

Function VerDenCaja()

Tab_Caja->(DbSeek(Str(Tab_Banc->Tb_CodCaja,3),.F.))
Return(Tab_Caja->Concepto)

**********

Function Ver2Caja(NumCaja)

Local Campos:={'{"Codigo                 ","C¢digo                  ","L",".T.         ","999"}',;
               '{"Concepto               ","Nombre                  ","L",".T.         ","@!"}'}

Local Indices:={'{"C¢digo de Caja     ","Tabcaj"}',;
                '{"Sub C¢digo         ","Cajcod"}',;
                '{"Nombre             ","descaj"}'}

Return(!Empty(Ver(Campos,'Tab_Caja',Indices,'Codigo','Concepto',Str(NumCaja,3),4,30,13,74)))

**********

Function VerBanco(NumBanco)

Local Campos:={'{"CodBanco              ","C¢digo                  ","L",".T.         ","999"}',;
               '{"DenomBanco            ","Nombre Banco            ","L",".T.         ","@!"}'}

Local Indices:={'{"C¢digo             ","ToCodBan"}',;
                '{"Nombre de Banco    ","Denoban"}'}

Return(!Empty(Ver(Campos,'Bancos',Indices,'CodBanco','DenomBanco',NumBanco,0,0,10,78)))

**********

Function AbmBanco()

Local Campos:={'{"CodBanco            ","M",".T.         ",".T.         "}',;
               '{"DenomBanco          ","M",".T.         ",".T.         "}'}

Local Descris:={'{"C¢digo                    ",""         ,"999"      }',;
                '{"Denominaci¢n de Banco     ",""         ,"@!"       }'}

Local Indices:={'{"Codigo                 ","ToCodBan",.T.,.T.}',;
                '{"Denominaci¢n de Banco  ","DenomBanco",.T.,.T.}'}

Select Bancos
AbmInSitu(Campos,Descris,Indices,{},9,40,22,MaxCol()-1)
Return     

**********

Function CreaChe1(area,chedbf)

Local astru:={}

aAdd(aStru,{ 'CLIENTE      ','N',8,0})
aAdd(aStru,{ 'FECHACARGA   ','D',8,0})
aAdd(aStru,{ 'NROCHEQUE    ','C',10,0})
aAdd(aStru,{ 'CODBANCO     ','C',3,0})
aAdd(aStru,{ 'VTOCHEQUE    ','D',8,0})
aAdd(aStru,{ 'COND_CHEQ    ','C',1,0})
aAdd(aStru,{ 'NRORECIBO    ','C',6,0})
aAdd(aStru,{ 'NROFACTURA   ','C',8,0})
aAdd(aStru,{ 'IMPORTE_CH   ','N',9,2})
aAdd(aStru,{ 'DEPOS_CTA    ','C',5,0})
aAdd(aStru,{ 'COD_PROVEE   ','N',4,0})
aAdd(aStru,{ 'EGRESO_CHE   ','D',8,0})
aAdd(aStru,{ 'NRO_OP       ','N',5,0})
aAdd(aStru,{ 'FILACHEQ     ','N',2,0})
aAdd(aStru,{ 'NRODEOP      ','N',2,0})
aAdd(aStru,{ 'NOMBANCO     ','C',20,0})
DBCREATE(chedbf,aStru)
  SELECT (area)
  nUse(chedbf,{},.F.)
Return

**********

Function CreaChe2(area,chedbf)

Local astru:={}

aAdd(aStru,{ 'CLIENTE      ','N',8,0})
aAdd(aStru,{ 'FECHACARGA   ','D',8,0})
aAdd(aStru,{ 'NROCHEQUE    ','C',10,0})
aAdd(aStru,{ 'NROCUENTA    ','C',5,0})
aAdd(aStru,{ 'VTOCHEQUE    ','D',8,0})
aAdd(aStru,{ 'NROFACTURA   ','C',8,0})
aAdd(aStru,{ 'IMPORTE_CH   ','N',9,2})
aAdd(aStru,{ 'COD_PROVEE   ','N',4,0})
aAdd(aStru,{ 'EGRESO_CHE   ','D',8,0})
aAdd(aStru,{ 'NRO_OP       ','N',5,0})
aAdd(aStru,{ 'NOMBANCO     ','C',20,0})
aAdd(aStru,{ 'ACREDITADO   ','C',1,0})
aAdd(aStru,{ 'FECHAACRE    ','D',8,0})
DBCREATE(chedbf,aStru)
Select (area)
nUse(chedbf,{},.F.)
Return

**************

Function actujaca(Codi,Fec1,C_Debe,C_Haber,NotaExp,Orden)

Local Actual:=Select()

Select Car_Caja
nDbappend()
Replace Codigo With Codi, Fecha With Fec1, Debe With C_Debe,;
        haber With c_haber, Nota With NotaExp
If !Empty(Orden)
  Replace Nro_Op With Orden
Endif
Commit
Select Ing_Egr
Set Order To 1
If DbSeek(Str(Codi,3)+DTOS(Fec1),.T.)
  nRlock()
  Replace Ingresos With Ingresos+C_Debe, Egresos With Egresos+C_Haber
  Unlock
Else
  nDbappend()
  Replace Codigo With Codi, fecha With Fec1, Ingresos With C_Debe,;
          Egresos With C_Haber
  Unlock
Endif
Commit
Select &Actual
Return

*****************

Function ActuTot(Fec1)

Local Actual:=Select(),sumad:=sumah:=0,Regis:=Recno(),Indi:=IndexOrd();

Select Car_Caja
Set Order To 2
DbSeek(DtoS(Fec1),.F.)
While Fecha==Fec1 .And. !Eof()
  Sumad+=Debe
  Sumah+=Haber
  Skip
Enddo
Select Tot_Caja
Set Order To 1
If DbSeek(DtoS(Fec1),.F.)
  nRlock()
  Replace Impdebe With Sumad, Imphaber With Sumah
  Commit
  Unlock
Else
  Skip-1
  Salaldi=Saldoaldia
  nDbappend()
  Replace Fecha With Fec1,Impdebe With Sumad, Imphaber WITH Sumah,;
          Saldoaldia With (Salaldi+Sumad-Sumah)
  Unlock
  Commit
Endif
Select Tot_Caja
Set Order To 1
DbSeek(DtoS(Fec1),.F.)
Skip-1
Salll:=Saldoaldia
Skip
While !Eof()
  nRlock()
  Replace Saldoaldia With (Salll+Impdebe-Imphaber)
  Unlock
  Salll=Saldoaldia
  Skip
Enddo
Commit
Select &Actual
DbsetOrder(Indi)
Go Regis
Return

**************************

Function Cambio()

local buf,Conf:=" "
Private NumCheq:=Space(10)

Save Screen To Buf
@ 9,5 Clear To 15,59
@ 9,5 To 15,59
@ 10,6 Say "N£mero de Cheque....:" Get NumCheq Picture"@!" Valid VerCheq()
Read
If Lastkey()=27
  Restore Screen From Buf
  Return
Endif
@ 11,6 Say "Cliente:............: "+Mae_Cli->Nombre
@ 12,6 Say "Importe de Cheque...: "+Transform(Importe_Ch,"999999.99")
@ 14,6 Say "¨Confirma El Cambio?(S/N):" Get Conf Picture "!" Valid Conf="S" .Or. Conf="N" 
Read
If Lastkey()=27 .Or. Conf<>"S" 
  Restore Screen From Buf
  Return
Endif
nRlock()
Replace Estado With "C"
Unlock
C_Debe:=Importe_Ch
C_Haber:=0
NotaExp:=Left("CAMBIO CH:"+Nrocheque+Mae_Cli->Nombre,30)
actucaja(__CtaChqTer,Date(),C_Debe,C_Haber,NotaExp,.T.,.F.)
*Codi:=1
*C_Debe:=Importe_Ch
*C_Haber:=0
*NotaExp:=Left("CAMBIO CH:"+Nrocheque+Mae_Cli->Nombre,30)
*actujaca(Codi,Date(),C_Debe,C_Haber,NotaExp)
*ActuTot(date())
Restore Screen From Buf
Return

*********************

Function VerCheq()

Select Cheq_Ter
Set Order To 2
DbSeek(NumCheq,.F.)
Do Case
Case !Found()
  Error("No Existe El Cheque Ingresado","Verifique.........!")
  Return(.F.)
Case Estado=="C"
  Error("El Cheque seleccionado figura como","Cambiado.","Verifique.........!")
  Return(.F.)
Case !Empty(Depos_Cta)  
  Error("El Cheque seleccionado figura como","Depositado en Cuenta:"+Alltrim(Depos_Cta),"Verifique.........!")
  Return(.F.)
Case !Empty(Cod_Provee)  
  Error("El Cheque seleccionado figura","como Entregado a un Proveedor","Verifique.........!")
  Return(.F.)
OtherWise
  Mae_Cli->(DbSeek(Cheq_Ter->Cliente,.F.))
  Return(.T.)
EndCase

*************************

PROCEDURE LISTACLI

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 17,79
@ 14,35 TO 17,79 
DO WHILE .T.
  CUENTA=SPACE(10)
  FEC1=DATE()
  FEC2=DATE()
  TOTAL1=0
  TOTAL2=0
  TOTAL=0
  clie=0
  @ 15,36 SAY "CODIGO DE CLIENTE  :" GET clie PICT "99999999" VALID EXIST('2','1',clie)
  READ
  IF LASTKEY()=27
    RESTORE SCREEN FROM BUF6
    RETURN
  ENDIF
  SELECT CHEQ_TER
  SET ORDER TO 1
  DBSEEK(STR(clie,8),.T.)
  IF !EOF()
    STARTPRN()
    HOJA=1
    REN=80
    DO WHILE !EOF() .AND. CLIENTE==CLIE
      IF CLICONDICION()
        IF REN>75
          @ 00,00 SAY CHR(14)+CHR(18)+"LISTADO DE CHEQUES DE CLIENTES"+CHR(18)
          @ 02,00 SAY "EMPRESA:"+empresa
          @ 02,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
          @ 04,00 SAY "Listado de Cheques del Clente: "+str(clie,8)+"-"+Mae_Cli->Nombre
*         @ 05,00 SAY EncaLis(zTipo)
          @ 06,00 SAY REPLICATE("-",80)
          @ 07,00 SAY "VENCIMIENTO   CHEQUE      BANCO     IMPORTE   TIPO      EGRESO  CUENTA/PROVEEDOR" 
          @ 08,00 SAY REPLICATE("-",80)
          fila=8
          REN=0
          HOJA=HOJA+1
        ENDIF
        TAB_BANC->(DBSEEK(CHEQ_TER->DEPOS_CTA,.F.))
        MAE_PROV->(DBSEEK(CHEQ_TER->COD_PROVEED,.F.))
        BANCOS->(DBSEEK(CHEQ_TER->CODBANCO,.F.))
        COND="    "
        DO CASE
        CASE COND_CHEQ="1" .OR. COND_CHEQ="2" 
          COND="TERC."
        CASE COND_CHEQ="3" .OR. COND_CHEQ="4" 
          COND="PROP."
        CASE COND_CHEQ="5" .OR. COND_CHEQ="0" 
          COND="DOC. "
        ENDCASE
        ? VTOCHEQUE," ",NROCHEQUE,CHR(15),BANCOS->DENOMBANCO,CHR(18),TRANSFORM(IMPORTE_CH,"999,999.99")," ",COND," ",EGRESO_CHE,CHR(15),ALLTRIM(TAB_BANC->TB_DENOM),ALLTRIM(MAE_PROV->MPR_DENOM),CHR(18)
        REN=REN+1
        IF REN>55
          EJECT
          REN=80
        ENDIF
        TOTAL+=IMPORTE_CH
      ENDIF
      SKIP
    ENDDO
    ? REPLICATE("-",80)
    ?
    ?  " TOTALES:                                          ",TRANSFORM(TOTAL,"@E 999,999.99")
    ?
    ? REPLICATE("-",80)
    EJECT
    ENDPRN()
  ENDIF      
ENDDO

**********************************

PROCEDURE LISTACLI2

SAVE SCREEN TO BUF6
DO WHILE .T.
  CUENTA=SPACE(10)
  FEC1=DATE()
  FEC2=DATE()
  TTOTP=0
  TOTP=0
  TTOTT=0
  TOTT=0
  TDOC=0
  DOC=0
  CLIANT=0
  SELECT CHEQ_TER
  SET ORDER TO 1
  GO TOP
  IF !EOF() 
    STARTPRN()
    HOJA=1
    REN=80
    DO WHILE !EOF() 
      IF REN>79
        @ 00,00 SAY CHR(14)+CHR(18)+"LISTADO DE CHEQUES DE CLIENTES"+CHR(18)
        @ 02,00 SAY "EMPRESA:"+empresa
        @ 02,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
        @ 04,00 SAY "Listado de Cheques de Todos los Clentes: "
*       @ 05,00 SAY EncaLis(zTipo)
        @ 06,00 SAY REPLICATE("-",80)
        @ 07,00 SAY "CODIGO         CLIENTE                 PROPIOS   TERCEROS   EN PROVEEDOR   TOTAL"  
        @ 08,00 SAY REPLICATE("-",80)
        fila=9
        REN=0
        HOJA=HOJA+1
      ENDIF
      CLIANT=CLIENTE
      TOTP=0
      TOTT=0
      DOC=0 
      WHILE CLIANT==CLIENTE
        IF CLICONDICION()
          DO CASE
          CASE COND_CHEQ="1" .OR. COND_CHEQ="2" 
            TOTT+=IMPORTE_CH
          CASE COND_CHEQ="3" .OR. COND_CHEQ="4" 
            TOTP+=IMPORTE_CH
          CASE COND_CHEQ="5" .OR. COND_CHEQ="0" 
          ENDCASE
          IF COD_PROVEE<>0
            DOC+=IMPORTE_CH 
          ENDIF
        ENDIF
        SKIP
      ENDDO
      IF (TOTP+TOTT+DOC)>0
        MAE_CLI->(DBSEEK(CLIANT,.F.))
        ? STR(CLIANT,8),MAE_CLI->Nombre,TRANSFORM(TOTP,"999,999.99")+" "+TRANSFORM(TOTT,"999,999.99")+" "+TRANSFORM(DOC,"999,999.99")+" "+TRANSFORM(TOTP+TOTT,"999,999.99")
      ENDIF
      TTOTP+=TOTP
      TTOTT+=TOTT
      TDOC+=DOC
      REN=REN+1
      IF REN>58
        EJECT
        REN=80
      ENDIF
      SKIP
    ENDDO
  ENDIF
  ? REPLICATE("-",80)
  ?
  ? SPACE(28),TRANSFORM(TTOTP,"9,999,999.99")+" "+TRANSFORM(TTOTT,"9,999,999.99")+" "+TRANSFORM(TDOC,"9,999,999.99")+" "+TRANSFORM(TTOTP+TTOTT,"9,999,999.99")
  ?
  ? REPLICATE("-",80)
  EJECT
  ENDPRN()
  Return
ENDDO

************************

FUNCTION CLICONDICION()

IF VTOCHEQUE+60>DATE() 
  RETURN(.T.)
ELSE
  RETURN(.F.)
ENDIF


***************************************
*LISTADO DE CHEQUES
PROCEDURE LSTCHEQPROP()
LOCAL SCR:= SAVESCREEN(), qDia:= {"DOM","LUN","MAR","MIE","JUE","VIE","SAB"},xDia
ancho:= 9
maxDias:= 16
WHILE .T.
   hoja:= 1
   fec1:= date()
   mDias:= 0
   mDias2:= 0
   NRECU(10,10,20,70)
   @ 12,12 SAY "FECHA Desde:" Get fec1
   @ 13,12 SAY "DIAS ......:" Get mDias Pict "9999" valid mDias>=0
   Read
   if LastKey()==27
      exit
   endif
   fec3:= fec1+mDias
   StartPrn()
   While .t.
      hoja:= 1
      if mDias>maxdias
         fec2:= fec1+maxDias
         mDias2:= maxDias
      else
         fec2:= fec1+mDias
         mDias2:= mDias
      endif
      tDias:= aFill(Array(mDias2+1),0)
      Select tab_banc
      Go top
      While !Eof()
           titubanc()
           aDias:= aFill(Array(mDias2+1),0)
           codcta:= left(tb_codigo,5)
           denomBanc:= tb_denom
           ? nNegrita(codcta+'-'+DenomBanc)
           SetComp(.t.)
           ? Space(41)+"Ú"
           for i:= 1 to mDias2+1
               ?? Replicate("Ä",ancho)
               if i==mDias2+1
                  ?? "¿"
               else
                  ?? "Â"
               endif
           endfor
           ? "Cheque N§  Proveedor                     "
           for i:= 1 to mDias2+1
               xDia:= PadC(qDia[dow(fec1+i-1)]+"-"+Str(day(fec1+i-1),2),ancho)
               ?? "³"+xdia
           endFor
           ?? "³"
           ? Space(41)+"Æ"
           for i:= 1 to mDias2+1
               ?? Replicate("Í",ancho)
               if i==mDias2+1
                  ?? "µ"
               else
                  ?? "Ø"
               endif
           endfor
           SetComp(.t.)
           Select mae_bank
           dbSeek(codcta+dtos(fec1),.t.)
           while !eof() .and. nroctaban==codcta .and. vtocheque<=fec2
              titubanc()
              sub:= vtocheque-fec1+1
              aDias[sub]+= IMPORTECHE
              if !empty(mae_bank->proveedor)
                 denom:= PadR(mae_prov->(cmpreturn(mae_bank->proveedor,{|| mpr_denom },1,.f.)),30)
              else
                 denom:= PadR(mae_bank->firma,30)
              endif
              SetComp(.t.)
              ? nrocheque,denom
              for i:= 1 to mDias2+1
                  if i==sub
                     ?? "³"+Str(ImporteChe,ancho,2)
                  else
                     ?? "³"+Space(ancho)
                  endif
              endfor
              ?? "³"
              SetComp(.f.)
              Skip
           EndDo
           timporte:= 0
           Select tab_banc
           SetComp(.t.)
           ? padR("SubTotal Banco "+tb_Denom+" ->",41)
           for i:= 1 to mDias2+1
               ?? "³"+Str(aDias[i],ancho,2)
               tImporte+= aDias[i]
               tDias[i]+= aDias[i]
           endfor
           ?? "³"+Str(tImporte,ancho,2)
           ? Space(41)+"À"
           for i:= 1 to mDias2+1
               ?? Replicate("Ä",ancho)
               if i==mDias2+1
                  ?? "Ù"
               else
                  ?? "Á"
               endif
           endfor
           SetComp(.f.)
           Skip
      EndDo
      timporte:= 0
      SetComp(.t.)
      ? Space(41)+"Ú"
      for i:= 1 to mDias2+1
          ?? Replicate("Ä",ancho)
          if i==mDias2+1
             ?? "¿"
          else
             ?? "Â"
          endif
      endfor
      ? padR("Total General ->",41)
      for i:= 1 to mDias2+1
          ?? "³"+Str(tDias[i],ancho,2)
          tImporte+= tDias[i]
      endfor
      ?? "³"+Str(tImporte,ancho,2)
      ? Space(41)+"À"
      for i:= 1 to mDias2+1
          ?? Replicate("Ä",ancho)
          if i==mDias2+1
             ?? "Ù"
          else
             ?? "Á"
          endif
      endfor
      SetComp(.f.)
      eject
      fec1+= mDias2+1
      mDias-=mDias2
      if fec1>=fec3
         exit
      endif
   endDo
   endPrn()
EndDo
RESTORE SCREEN FROM SCR
RETURN

Procedure TituBanc()
local i
if hoja==1 .or. (!prdev .and. prow()>60)
   if hoja>1
      eject
   endif
   ? nExpande(empresa)
   ? nNegrita("Listado de Vencimiento de Cheques Propios:"+dtoc(fec1)+"-"+dtoc(fec2))
   ? "Fecha de Emisi¢n:",date(),"                            Hoja N§",Str(Hoja++,4)
   ? Replicate("Ä",132)
endif
Return

**********

Procedure Indices
DbCloseAll()
DO RUSE WITH "car_caja", EXCLUSIVE
PACK
INDEX ON STR(codigo,3) TO codcaj
INDEX ON DTOS(fecha) TO feccaj
INDEX ON STR(codigo,3)+DTOS(fecha) TO cofecaj
INDEX ON STR(nro_op,5) TO caja_op
INDEX ON NRO_REC TO caja_rc
INDEX ON STR(codigo,3)+Dtos(FechaAcre) TO Car_Caj1

DO RUSE WITH "tab_caja", EXCLUSIVE
PACK
INDEX ON cod_cuenta TO cajcod
INDEX ON STR(codigo,3) TO tabcaj
INDEX ON concepto TO descaj

DO RUSE WITH "tot_caja", EXCLUSIVE
PACK
INDEX ON DTOS(fecha) TO fectot

DO RUSE WITH "ing_egr", EXCLUSIVE
PACK
INDEX ON STR(codigo,3)+DTOS(fecha) TO cofeie

DO RUSE WITH "help", EXCLUSIVE
PACK
INDEX ON codigo TO help1

DO RUSE WITH "tab_cta", EXCLUSIVE
PACK
INDEX ON cuenta TO codcta

DO RUSE WITH "tab_banc", EXCLUSIVE
PACK
INDEX ON tb_codigo TO tabcod
INDEX ON STR(tb_codcaja,3) TO tabcaja

DO RUSE WITH "bancos", EXCLUSIVE
PACK
INDEX ON codbanco TO tocodban
INDEX ON denombanco TO denoban

DO RUSE WITH "ord_pag", EXCLUSIVE
PACK
INDEX ON STR(nro_op,5) TO nop
INDEX ON DTOS(fechaop) TO fecop

DO RUSE WITH "mov_ord", EXCLUSIVE
PACK
INDEX ON STR(nro_op,5) TO mov_nro

DO RUSE WITH "mov_reci", EXCLUSIVE
PACK
INDEX ON nro_rec TO nrec
INDEX ON DTOS(fecharec) TO fecrec
INDEX ON STR(codigo_op,2)+nro_rec TO op_codr
INDEX ON nrofactura TO recnrofac
INDEX ON STR(cliente,8) TO reclien

DO RUSE WITH "ctacteban", EXCLUSIVE
pack
INDEX ON STR(codigo,3) TO codbancte
INDEX ON STR(codigo,3)+DTOS(fecha) TO fecbancte
INDEX ON fecha TO CTABANFEC
INDEX ON DTOS(fecha)+STR(codigo,3) TO codifec

DO RUSE WITH "cheq_ter", EXCLUSIVE
PACK
INDEX ON STR(cliente,8)+DTOS(fechacarga) TO ctefec
INDEX ON nrocheque TO cheq
INDEX ON DTOS(vtocheque) TO vencimto
INDEX ON DTOS(egreso_che) TO egresoch
INDEX ON DTOS(fechacarga) TO fechacar
INDEX ON STR(nro_op,5)+STR(nrodeop,2) TO opop
INDEX ON NROFACTURA TO CHEQFAC

DO RUSE WITH "mae_bank", EXCLUSIVE
PACK
INDEX ON nroctaban + DTOS(vtocheque) TO ctaban
INDEX ON nrocheque TO nroche
INDEX ON DTOS(vtocheque) TO vtoch
INDEX ON STR(nroop,5)+STR(nrooper,2) TO opfil
INDEX ON DTOS(fecemision) TO emich

DO RUSE WITH "SAL_ANTI", EXCLUSIVE
PACK
INDEX ON SC_PROV TO SAL_ANT1
INDEX ON SC_NROVALE TO SAL_ANT2
INDEX ON STR(SC_PROV,4)+DTOS(SC_FECHA) TO SAL_ANT3

DO RUSE WITH "RETENCIO", EXCLUSIVE
PACK
INDEX ON CODIGO TO RETENCI1

DO RUSE WITH "MAE_REM", EXCLUSIVE
PACK
INDEX ON MR_PROV TO MAE_REM1
INDEX ON MR_NROREM TO MAE_REM2

DO RUSE WITH "tabla", EXCLUSIVE
PACK
INDEX ON cr_codigo TO codtab

DO RUSE WITH "tot_ineg", EXCLUSIVE
PACK
INDEX ON str(codigo,3) TO TOTCOIN

DO RUSE WITH "mae_prov", EXCLUSIVE
PACK
INDEX ON mpr_codpro TO proveed
INDEX ON mpr_denom  TO denompro
DbCloseAll()
SELE 1
nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
SELE 2
nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
SELE 3
nUSE("tot_caja",{"fectot"},.T.)
SELE 4
nUSE("ing_egr",{"cofeie"},.T.)
SELE 5
nUSE("tot_ineg",{"totcoin"},.T.)
SELE 6
nUSE("tab_cta",{"codcta"},.T.)
Return
