*PROGRAMA   : CAJA.PRG

#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure main()

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

FACIL:= "/datos/sistema/facil/"

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

dirc:= '' //'/mnt/datos/sistema/'


suc:= val(GetEnv("SUC"))
_caja:= 1
__B3:= "B3-"
if suc==4
   _caja:= 2
   __B3:= "B5-"
endif

SET SCORE OFF
SET WRAP ON
SET DATE FRENCH
SET DELETE ON
CarRed(.F.)

if !n_Login()
   Return
endif
_auditor:= .f.
if !Autorizado("EXTRASUP")
   if Autorizado("AUDITOR")
 
      _auditor:= .t.
   else
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
endif


__laser:= GetPrn("LASER")

pLaser:= __laser
if upper(alltrim(lnetname()))$"^:10.0^"
   pLaser:= GetPrn("CONTADOR")
endif
if upper(alltrim(lnetname()))$"^:1.0^"
   pLaser:= "brother"
endif


prnDef(pLaser)


CtaAntiPrv:= C_Fijas->AntiPrv
CtaChqTer := C_Fijas->ChqTer
CtaChqDev := C_Fijas->ChqDev
RetIBRPrv := C_Fijas->IBrPrv
codbonos  := C_Fijas->bonos
__CTACHQTER:= 0
Close Data
Colores()
borraAux()
//cuenta60()
ExeCaja()
Restore Screen From Buf
Return

Procedure Cuenta60()
xfecini:= ctod("01/07/2010")
/*
select cajaper
dbsetorder(0)
dbgoto(10)
d:= 0
e:= 0
p:= 0
while fecha<xfecini
   d+= cfdolares
   e+= cfeuros
   p+= cfpesos
   dbskip()
enddo
error("Pesos"+str(p,10,2),"Euros"+str(e,10,2),"Dolar"+str(d,10,2))
dd:= 0
ed:= 0
pd:= 0
while recno()<=399
   d+= cfdolares
   e+= cfeuros
   p+= cfpesos
   dd+= cfdolares
   ed+= cfeuros
   pd+= cfpesos
   dbskip()
enddo
error("Pesos"+str(p,10,2),"Euros"+str(e,10,2),"Dolar"+str(d,10,2))
error("Pesos"+str(pd,10,2),"Euros"+str(ed,10,2),"Dolar"+str(dd,10,2))
return
*/

Select Car_caja
dbsetorder(3)
dbseek(str(60,3)+dtos(xfecini),.t.)
while !eof() .and. codigo==60
   xfec:= fecha
   xsaldo:= 0
   while !eof() .and. fecha==xfec .and. codigo==60
      xsaldo+= debe-haber
      nrlock()
      dbdelete()
      dbskip()
   enddo
enddo


xxsaldo:= 0
Select Car_caja
dbsetorder(3)
dbseek(str(333,3)+dtos(xfecini),.t.)
while !eof() .and. codigo==333
   xfec:= fecha
   xsaldo:= 0
   while !eof() .and. fecha==xfec .and. codigo==333
      xsaldo+= debe-haber
         nrlock()
	 dbdelete()
      dbskip()
   enddo
enddo

xxsaldo:= 0
Select Car_caja
dbsetorder(3)
dbseek(str(512,3)+dtos(xfecini),.t.)
while !eof() .and. codigo==512
   xfec:= fecha
   xsaldo:= 0
   while !eof() .and. fecha==xfec .and. codigo==512
      xsaldo+= debe-haber
         nrlock()
	 dbdelete()
      dbskip()
   enddo
enddo

xxsaldo:= 0
Select Car_caja
dbsetorder(3)
dbseek(str(77,3)+dtos(xfecini),.t.)
while !eof() .and. codigo==77
   xfec:= fecha
   xsaldo:= 0
   while !eof() .and. fecha==xfec .and. codigo==77
      xsaldo+= debe-haber
         nrlock()
	 dbdelete()
      dbskip()
   enddo
enddo

xxsaldo:= 0
Select Car_caja
dbsetorder(3)
dbseek(str(42,3)+dtos(xfecini),.t.)
while !eof() .and. codigo==42
   xfec:= fecha
   xsaldo:= 0
   while !eof() .and. fecha==xfec .and. codigo==42
      xsaldo+= debe-haber
         nrlock()
	 dbdelete()
      dbskip()
   enddo
enddo

error("fin")
Return



Procedure BorrarViejos()
Error("borrar")
xtope:= ctod("20/07/2011")
icodigo:= 666
select Car_caja
dbsetOrder(3) //str(codigo)+dtos(fecha)
dbseek(str(icodigo,3),.f.)
   xcod:= codigo
   xdebe:= 0
   xhaber:= 0
   while !eof() .and. codigo==xcod .and. fecha<=xtope
      nrlock()
      xdebe+= debe
      xhaber+= haber
      dbdelete()
      dbskip()
   enddo
   car_caja->(ndbappend())
   car_caja->codigo:= xcod
   car_caja->fecha:= xtope
   car_caja->debe:= xdebe
   car_caja->haber:= xhaber
   car_caja->nota:= "ACUMULADO"
   car_caja->fechaacre:= xtope
   car_caja->concilia:= "S"
   car_caja->fecconc:= xtope
dbunlockall()
dbcommitall()
return

Procedure xBorrarViejos()
Error("borrar")
xtope:= ctod("30/06/2006")
select Car_caja
dbsetOrder(3) //str(codigo)+dtos(fecha)
dbgotop()
while !eof() 
   xcod:= codigo
   xdebe:= 0
   xhaber:= 0
   while !eof() .and. codigo==xcod .and. fecha<=xtope
      nrlock()
      xdebe+= debe
      xhaber+= haber
      dbdelete()
      dbskip()
   enddo
   car_caja->(ndbappend())
   car_caja->codigo:= xcod
   car_caja->fecha:= xtope
   car_caja->debe:= xdebe
   car_caja->haber:= xhaber
   car_caja->nota:= "ACUMULADO"
   car_caja->fechaacre:= xtope
   car_caja->concilia:= "S"
   car_caja->fecconc:= xtope
   car_caja->(dbseek(str(xcod+1,3),.t.))
enddo
dbunlockall()
dbcommitall()
return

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
EMPRESA:= "FACIL S.A."
EMPRESA2:="PRESTAMOS PERSONALES"
DIRECCION="Olmos 20 2§SS"
MDIRECCION="Olmos 20 2§SS"
TELEFONO="240358"
DIGITO=""
MCUIT=""
MINGBRU=""
MUNICI=""
cajas(1,0,4,42)
cajas(1,45,4,78)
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
While .T.
   close data
   Restore Screen From Scr
   /*
   @ 07,01 PROMPT ' CARGA '
   @ 07,08 PROMPT ' SUB-DIARIOS '
   @ 07,22 PROMPT ' CUENTAS '
   @ 07,32 PROMPT ' CONSULTAS '
   @ 07,44 PROMPT ' CAJA '
   @ 07,51 PROMPT ' ORD/PAGO '
   */
   @ 07,61 PROMPT ' CH/DE 3§ '
   @ 07,71 PROMPT ' BANCOS '
   MENU TO opMenu
   if oPMenu>0
      oPMenu+= 6
   endif
   DO CASE
      CASE OpMenu = 1
        if _auditor
	    Error("MODULOS NO DISPONIBLES")
	else
	SELE 1
        nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
        SELE 2
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 3
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 4
        nUSE("ing_egr",{"cofeie"},.T.)
        SELE 5
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        SELE 6
        nUSE("ctacteba",{"codbanct","fecbanct","CTABANFE"},.T.)
        ingmov()
        close database
	endif
      CASE OpMenu = 2
        if _auditor
	    Error("MODULOS NO DISPONIBLES")
	else
        SELE 1
        nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
        SELE 2
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 3
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 4
        nUSE("ing_egr",{"cofeie"},.T.)
        SELE 5
        nUSE("tot_ineg",{"totcoin"},.T.)
        While .T.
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
                     lstsubin()
                     ingr=1
                     LOOP
                 CASE pc1= 2
                     STORE 0 TO egr
                     STORE 1 TO ingr
                     lstsubin()
                     egr=1
                     LOOP
            ENDCASE
        ENDDO
	ENDIF
      CASE OpMenu = 3
         if _auditor
	    Error("MODULOS NO DISPONIBLES")
 	 else
         SELE 1
         nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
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
         conceptos()
         close database
	 endif
      CASE OpMenu = 4
         SELE 1
         nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
         SELE 2
         nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
         SELE 3
         nUSE("tot_caja",{"fectot"},.T.)
         SELE 4
         nUSE("ing_egr",{"cofeie"},.T.)
         SELE 6
         nUSE("ctacteba",{"codbanct","fecbanct","CTABANFE"},.T.)
         SELE 7
         nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
         SELE 8
         nUSE("tab_cta",{"codcta"},.T.)
         SELE 20
         nUse("mae_diar",{"mdasient","mdfecha","mdcuenta","mdfecasi"},.T.)
         SELE 21
         nUse("mae_cuen",{"mccodigo","mcdenom","mccaja"},.T.)
         SELE 22
         nUse("mae_emp",{"em_codig","em_denom"},.T.)
         conscaja()
         close database
      CASE OpMenu = 5
         SELE 1
         nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
         SELE 2
         nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
         SELE 3
         nUSE("tot_caja",{"fectot"},.T.)
         SELE 4
         nUSE("ing_egr",{"cofeie"},.T.)
         SELE 5
         nUSE("tot_ineg",{"totcoin"},.T.)
         lstcaja2()
         close database
      CASE OpMenu = 6
        if _auditor
	    Error("MODULOS NO DISPONIBLES")
	else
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
        nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
        SELE 14
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        SELE 15
        nUSE("cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop","cheq_te1","cheq_te2","cheq_te3"},.T.)
        armoop()
        close database
	endif
      CASE OpMenu = 7
        if _auditor
	    Error("MODULOS NO DISPONIBLES")
	else
        SELE 1
        nUSE("cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop","cheq_te1","cheq_te2","cheq_te3"},.T.)
        SELE 2
        nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.)
        SELE 3
        nUSE("mae_prov",{"proveed","denompro"},.T.)
        SELE 4
        nUSE("bancos",{"tocodban","denoban"},.T.)
        SELE 5
        nUSE("mov_reci",{"nrec","fecrec","op_codr"},.T.)
        //SELE 6
        //nUSE("tot_fact",{"totfac"},.T.)
        SELE 7
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        //SELE 8
        //nUSE("COT_DOLA",{},.T.)
        SELE 9
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 10
        nUSE("ing_egr",{"cofeie"},.T.)
        SELE 11
        // no usar
        SELE 12
        nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
        SELE 13
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 14
        nUSE("tot_ineg",{"totcoin"},.T.)
        Sele 15
        // no usar
        chequester()
        close database
	endif
    CASE OpMenu = 8
        if _auditor
	    Error("MODULOS NO DISPONIBLES")
	else
        SELE 1
        nUSE("tab_banc",{"tabcod","tabcaja"},.T.)
        SELE 2
        nUSE("mae_bank",{"ctaban","nroche","vtoch","opfil","emich"},.T.)
        SELE 3
        nUSE("mae_prov",{"proveed","denompro"},.T.)
        SELE 4
        nUSE("tab_caja",{"tabcaj","descaj","cajcod"},.T.)
        SELE 5
        nUSE("ctacteba",{"codbanct","fecbanct","CTABANFE"},.T.)
        SELE 6
        nUSE("bancos",{"tocodban","denoban"},.T.)
        SELE 7
        nUSE(dirc+"car_caja",{dirc+"codcaj",dirc+"feccaj",dirc+"cofecaj",dirc+"caja_op",dirc+"caja_rc",dirc+"Car_Caj1"},.T.)
        SAVE SCREEN TO panco
        pc1= 1
        While .T.
             Restore Screen From panco
             @ 09,59 TO 17,79
             @ 10,60 PROMPT ' CUENTAS BANCARIAS ' MESSAGE ' Altas, Bajas y Modificaciones de Ctas Bancarias '
             @ 11,60 PROMPT ' ABM DE BANCOS     ' MESSAGE ' Altas, Bajas y Modificaciones de Bancos '
             @ 12,60 PROMPT ' ALTA DE CHEQUES   ' MESSAGE ' Altas de Cheques '
             @ 13,60 PROMPT ' MODIFICAR CHEQUES ' MESSAGE ' Bajas y Modificaciones de Cheques '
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
                     While .T.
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
                     APropios()
                 CASE pc1 = 4
                     BMPropios()
                 CASE pc1 = 5
                     modichpro()
                 CASE pc1 = 6
                     listbanc()
                 CASE pc1 = 7
                     bancocte()
            ENDCASE
        ENDDO
	endif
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
                '{"IMPORTE                  ","","999999.99 "}',;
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

Function BMPropios()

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
                '{"IMPORTE                  ","","999999.99" }',;
                '{"PROVEEDOR                ","","9999"      }',;
                '{"ORD.PAGO                 ","","9999"      }',;
                '{"FIRMA                    ","","@!"        }',;
                '{"DEBITADO                 ","","!"         }'}

Local Indices:={'{"Numero de cheque       ","NroChe ",.T.,.T.}',;
                '{"Cuenta + Vencimiento   ","CtaBan ",.F.,.F.}',;
                '{"Vencimiento de cheque  ","VtoCh  ",.F.,.F.}'}

Local Controles:={.F.,.F.,.F.,.F.}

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


**********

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
While .T.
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
   @ 23,13 SAY ideb PICT "9999999.99"
   @ 22,26 SAY "Â"
   @ 23,26 SAY "³"
   @ 24,26 SAY "Á"
   @ 23,28 SAY "EGRESOS ->"
   @ 23,39 SAY ihab PICT "9999999.99"
   @ 22,52 SAY "Â"
   @ 23,52 SAY "³"
   @ 24,52 SAY "Á"
   @ 23,53 SAY "SALDO AL DIA"
   skip -1
   salant:= saldoaldia
   @ 23,67 SAY salant+ideb-ihab PICT "@E 999999999.99"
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
      @ 14,03 SAY "Ingresos de CAJA ->" GET c_debe PICT "@E 9999999.99"
      @ 16,03 SAY "Egresos de CAJA  ->" GET c_haber PICT "@E 9999999.99"
      @ 18,03 SAY "NOTA EXPLICATIVA ->" GET notaexp PICT "@!@S30"
      imput="S"
      IF cdcom=0
         fecacred=fec
         @ 15,54 TO 19,76 DOUBLE
         @ 16,55 SAY "Fecha de debitaci¢n"
         @ 17,55 TO 17,75
         @ 18,62 GET fecacred
         @ 20,03 SAY "Cuenta Bancaria N§"+RTRIM(e->tb_codigo)+" - Imputa a Caja (S/N) :"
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

**********

PROCEDURE conscaja
LOCAL SCR

@ 23,01 CLEAR TO 23,78

SCR:= SAVESCREEN()

ph1= 1
While .T.
    RESTORE SCREEN FROM SCR
    @ 09,29 TO 21,49
    @ 10,30 PROMPT ' MOVIMIENTOS       ' MESSAGE ' Movimientos de Caja '
    @ 11,30 PROMPT ' LIBRO MAYOR       ' MESSAGE ' Libros Mayor '
    @ 12,30 PROMPT ' ARREGLO DE SALDOS ' MESSAGE ' Recomposici¢n de saldos de Tesoreria   '
    @ 13,30 PROMPT ' TOTAL DEBE-HABER  ' MESSAGE ' Saldo total de TESORERIA en un per¡odo '
    @ 14,30 PROMPT ' CUENTA/C BANCARIA ' MESSAGE ' C/C de Cuentas Bancarias               '
    @ 15,30 PROMPT ' AJUSTE CUENTA/C.B.'
    @ 16,30 PROMPT ' CONCILIACION C/C  ' MESSAGE ' Conciliacion de la Cuenta Corriente Bancaria '
    @ 17,30 PROMPT ' RESUMEN CONCILIAC.' MESSAGE ' Conciliacion de la Cuenta Corriente Bancaria '
    @ 18,30 PROMPT ' ASIENTO CONTABLE  ' MESSAGE ' Carga de planillas de tesoreria en Contabilidad '
    @ 19,30 PROMPT ' CHEQUES EN TRANS. ' MESSAGE ' Cheques en transito '
    @ 20,30 PROMPT ' INF.CONCILIACION  ' MESSAGE ' Informe de conciliacion bancaria '
    @ 21,30 PROMPT ' PLANILLA ACUMULADA' MESSAGE ' PLANILLA DE CAJA ACUMULADA       '
    MENU TO ph1
    IF LASTKEY()=27
        @ 09,29 CLEAR TO 18,49
        EXIT
    ENDIF
    DO CASE
        CASE ph1= 1
            if _auditor
	       Error("MODULOS NO DISPONIBLES")
  	    else
               movcons()
	    endif
        CASE ph1= 2
            lstmayor()
        CASE ph1= 3
            if _auditor
	       Error("MODULOS NO DISPONIBLES")
   	    else
               sumacaja()
	    endif
        CASE ph1= 4
            if _auditor
	       Error("MODULOS NO DISPONIBLES")
  	    else
               totadeha()
	    endif
        CASE ph1= 5
            LstMayor2()
        CASE ph1= 6
            if _auditor
	       Error("MODULOS NO DISPONIBLES")
  	    else
               AbmFecAcre()
	    endif
        CASE ph1= 7
            Save Screen To Buff
            _HojaConc:= Space(10)
            _FecConc:= date()
            FechaCuenta:=Date()
            FechaFinCuenta:=Date()
            CodCuenta:=0
            Cod:="     "
            Cajas(14,15,20,65)
            @ 15,16 Say "Fecha de Inicio:" Get FechaCuenta
            @ 16,16 Say "Fecha de Hasta :" Get FechaFinCuenta
            @ 17,16 Say "Cuenta Bancaria:" Get Cod Picture "!!!!!" Valid  AyuCuenta(Cod)
            @ 18,16 Say "Hoja Conc.:" Get _HojaConc Picture "@!" valid !empty(_HojaConc)
            @ 19,16 Say "Fecha Conc:" Get _FecConc  Valid !empty(_FecConc) .and. _FecConc<=date()
            Read
            If LastKey()=27
              Restore Screen From Buff
              Loop
            EndIf
            Tab_Banc->(DbSeek(Cod,.F.))
            CodCuenta:=Tab_Banc->Tb_CodCaja
            AbmConcilia()
            Restore Screen From Buff
        CASE ph1= 8
            LstMayor3()
        CASE ph1= 9
    	    if _auditor
	       Error("MODULOS NO DISPONIBLES")
  	    else
               CargaAsiento()
	    endif
        CASE ph1= 10
    	    if _auditor
	       Error("MODULOS NO DISPONIBLES")
  	    else
               chqtrans()
	    endif
        CASE ph1= 11
            lstConc()
        CASE ph1= 12
            if _auditor
	       Error("MODULOS NO DISPONIBLES")
  	    else
	    nRecu(5,5,10,70)
	    @ 6,6 Say "Sucursal:" get suc Picture "99" valid suc==2 .or. suc==4
	    read
            _caja:= 1
            __B3:= "B3-"
            if suc==4
               _caja:= 2
               __B3:= "B5-"
	    endif   
            pcaja(.T.,.T.)
	    suc:= val(GetEnv("SUC"))
            _caja:= 1
            __B3:= "B3-"
            if suc==4
               _caja:= 2
               __B3:= "B5-"
            endif
	    endif
    ENDCASE
ENDDO
RETURN

Procedure lstConc()
local xcta:= 0,scr:= saveScreen(),xFecha:= date()
local cod:= "     "
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Cuenta Bancaria:" Get Cod Picture "!!!!!" Valid  AyuCuenta(Cod)
   @ 7,6 Say "Fecha:" Get xFecha valid !empty(xFecha)
   read
   if lastkey()==27
      exit
   endif
   Tab_Banc->(DbSeek(Cod,.F.))
   xcta:=Tab_Banc->Tb_CodCaja
   StartPrn(,1)
   h:= 1
   xSaldo:= 0
   xPendD:= 0
   xPendH:= 0
   xFecConc:= ctod('')
   Select Car_Caja
   dbSetOrder(6)
   dbSeek(str(xCta,3),.f.)
   While !Eof() .and. codigo==xcta .and. FechaAcre<=xFecha
      if Empty(FecConc) .or. FecConc>xFecha
         //falta ingresar
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? nExpande(empresa),"        ",date(),"   Hoja N§",str(h++,3)
            ? "Saldo Bancario al",xFecha," Cuenta:",cod,tab_Banc->tb_Denom
            SetComp(.t.)
            ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            ? "Fec.Acr. Detalle                                                         Debitos   Creditos"
            ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            SetComp(.f.)
             //12345678 123456789012345678901234567890123456789012345678901234567890 1234567890 1234567890
         endif
         setComp(.t.)
         ? fechaAcre,nota,debe,haber,str(nroint(),6)
         setComp(.f.)
         xPendH+= haber   //depositos
         xPendD+= debe    //cheques
      else
         if FecConc>xFecConc
            xFecConc:= FecConc
         endif
      endif
      xSaldo+= haber-debe
      dbSkip()
   EndDo
   ?
   ? "Saldo al",xFecha,Str(xSaldo,15,2)
   ? " Falta Acreditar:",Str(xPendH,15,2)
   ? "   Falta Debitar:",Str(xPendD,15,2)
   ? "     Saldo Banco:",Str(xSaldo-(xPendH-xPendD),15,2),"  Ultima conciliacion:",xFecConc
   Eject
   EndPrn()
enddo
restore screen from scr
Return

**********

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
                '{"Ingresos      ",""  ,"999999999.99"}',;
                '{"Egresos       ",""  ,"999999999.99"}',;  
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

**********

Function AbmConcilia()

//               '{"Codigo                 ","M","CambiaEst() ",".T.             "}',;
//               '{"Cod           ",""  ,"999"      }',;

Local Campos:={'{"FechaAcre              ","M","CambiaEst() ",".T.             "}',;
               '{"Nota                   ","M","CambiaEst() ",".T.             "}',;
               '{"Debe                   ","M","CambiaEst() ",".T.             "}',;
               '{"Haber                  ","M","CambiaEst() ",".T.             "}',;
               '{"Ok()                   ","M","CambiaEst() ",".T.             "}'}

Local Descris:={'{"Fecha;Acredit.",""   ,""        }',;
                '{"Nota          ",""  ,"@S45"     }',;
                '{"Ingresos      ",""  ,"999999.99"}',;
                '{"Egresos       ",""  ,"999999.99"}',;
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
  SaldoAnt=SaldoAnt-debe+haber
  If Concilia="S"
    SaldoCon=SaldoCon-debe+haber
  Endif
  Skip
Enddo
ssc:= saldoant-saldocon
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
@ 7,43 Say "Saldo al Conciliado : "                +Str(SaldoCon,12,2)
Cajas(1,1,3,78)
xFiltraCon:= .f.
aKey:= {}
aAdd(aKey,{"F5:","NOTA:",K_F5,"BUSCANOTA()"})
aAdd(aKey,{"F6:","IMPORTE:",K_F6,"BUSCAIMP()"})
aAdd(aKey,{"F7:","FECHA:",K_F7,"BUSCAFEC()"})
aAdd(aKey,{"F8:","CONTINUA:",K_F8,"BUSCACON()"})
aAdd(aKey,{"F9:","FILTRA:",K_F9,"FILTRACON()"})
fBl:= {|| Say(Nota+" "+str(nroint(),6),2,2)}
busNota:= Space(80)
busImp:= 0
busFec:= ctod('')
AbmInTemp3(Campos ,Descris ,Indices,Controles,9,0,22,MaxCol()-1,Str(CodCuenta,3)+DtoS(FechaCuenta),"DtoS(FechaAcre)","Str(Codigo,3)+DtoS(FechaAcre)<=Str(CodCuenta,3)+DtoS(FechaFinCuenta)",,,,aKey,,,fBl)
Select Car_Caja
dbSetOrder(1)
set filter to
Restore Screen From buf
Return

Function nroint()
local rta:= 0
ctaban->(dbsetorder(5))
if ctaban->(dbseek(val(car_caja->nro_rec),.f.))
   rta:= ctaban->nromov
endif
return rta

Procedure FiltraCon()
if xFiltraCon
   set filter to codigo==CodCuenta
else
   set filter to codigo==CodCuenta .and. ok()<>"A"
endif
xFiltraCon:= !xFiltraCon
return

Function BuscaNota()
Local scr:= SaveScreen()
Local GetList:= {}
Local rn:= Recno()
nRecu(1,1,3,50)
@ 2,2  Say "Nota:" Get busNota Picture "@!@S30" valid !empty(busNota)
read
if lastkey()<>27
   Locate For alltrim(busnota)$upper(nota)
   if !Found()
      dbGoto(rn)
   endif
endif
Restore Screen From Scr
return

Function BuscaImp()
Local scr:= SaveScreen()
Local GetList:= {}
Local rn:= Recno()
nRecu(1,1,3,50)
@ 2,2  Say "Importe:" Get busImp Picture "9999999.99" valid !empty(busimp)
read
if lastkey()<>27
   Locate For debe==busimp .or. haber==busimp
   if !Found()
      dbGoto(rn)
   endif
endif
Restore Screen From Scr
return

Function BuscaFec()
Local scr:= SaveScreen()
Local GetList:= {}
Local rn:= Recno()
nRecu(1,1,3,50)
@ 2,2  Say "Fecha:" Get busFec valid !empty(busFec)
read
if lastkey()<>27
   Locate For FechaAcre>=busFec
   if !Found()
      dbGoto(rn)
   endif
endif
Restore Screen From Scr
return

Function BuscaCon()
Local rn:= Recno()
Continue
if !Found()
   dbGoto(rn)
endif
return


**********

Function CambiaEst()

Local Row:=Row(),Col:=Col()

nRlock()
If Concilia="S"
  if Confirm("Movimiento ya conciliado",{"cancela anulacion","Anula conciliacion"})==2
     Replace Concilia With "N"
     Replace FecConc With ctod('')
     Replace HojaConc With ""
     SaldoCon:= SaldoCon+debe-haber
     DelConc()
  endif
Else
  Replace Concilia With "S"
  Replace FecConc With _FecConc
  Replace HojaConc With _HojaConc
  SaldoCon:= SaldoCon-debe+haber
  //aca calcular el 6 por mil
  //segun la nota explicativa veo si tengo que calcular el 6 por mil
  if left(nota,3)=="CH:" .or. ;
     left(nota,4)=="DEP." .or. ;
     left(nota,8)=="EXTR.EF." .or. ;
     left(nota,7)=="DEP.EF." .or. ;
     left(nota,5)=="DEB.>" .or. ;
     left(nota,5)=="CRE.>" .or. ;
     left(nota,7)=="CH.DEV."
     if confirm(alltrim(nota)+". "+alltrim(str(abs(debe-haber),15,2))+" 0.6% "+alltrim(str(abs(debe-haber)*0.006,15,2)),{"Si","No"})==1
        if left(nota,7)=="CH.DEV."
           add6xmil(debe-haber,,-1)
        else
           add6xmil(debe-haber,,1)
        endif
     endif
  endif
  if left(nota,4)=="DEP." .or. ;
     left(nota,7)=="CH.DEV."
     if confirm(alltrim(nota)+". "+alltrim(str(abs(debe-haber),15,2))+" 0.50% "+alltrim(str(abs(debe-haber)*0.0050,15,2)),{"Si","No"})==1
        if left(nota,7)=="CH.DEV."
           add49xmil(debe-haber,-1)
        else
           add49xmil(debe-haber,1)
	endif
     endif
  endif
Endif
dbunlock()
@ 7,43 Say "Saldo Conciliado    : " +Str(SaldoCon,12,2)
SetPos(Row,Col)
Izquierda(1)
Return(.F.)

Function DelConc()
Local xIntOrig:= car_caja->interno
Local auxrn
Local auxrn2:= car_caja->(recno())
Local auxor:= car_caja->(indexord())
Local ca:= select()
local li
local cont
local xmovcaja
decrbco->(dbsetorder(2))
if decrbco->(dbseek(xIntOrig,.f.))
   while decrbco->(!eof() .and. interori==xIntOrig)
      xmovcaja:= decrbco->interno
      if xmovcaja<>0
	 select car_caja
	 set filter to
	 select (ca)
         car_caja->(dbsetorder(6)) //por nro_rec el orden en bases es 5 pero se pone 6 por el abmintemp3 que crea un indice
	 car_caja->(dbseek(str(xmovcaja,8),.f.))
	 while car_caja->(!eof() .and. nro_rec==str(xmovcaja,8))
	    //borrar movimiento
	    auxrn:= car_caja->(recno())
            if car_caja->Concilia=="S"
               SaldoCon:= SaldoCon+car_caja->(debe-haber)
	    endif 
            ActuCaja(car_caja->codigo,car_caja->fecha,0,0,car_caja->nota,car_caja->nro_op,car_caja->(val(Nro_Rec)),.T.,.F.)
	    select (ca)
            car_caja->(dbsetorder(6)) //por nro_rec
	    car_caja->(dbgoto(auxrn))
	    car_caja->(dbskip())
	 enddo
	 select car_caja
	 FiltraCon()
	 select (ca)
      endif
      ctaban->(dbsetorder(2)) //ctabanc+dtos(fecemis)
      ctaban->(dbseek(decrbco->(bco+dtos(fecha)),.f.))
      while ctaban->(!eof() .and. ctabanc==decrbco->bco .and. fecemis==decrbco->fecha)
         if ctaban->nromov==decrbco->id
	    //borrar
	    ctaban->(nrlock())
	    ctaban->(dbdelete())
	 endif
         ctaban->(dbskip())
      enddo
      //borrar
      decrbco->(nrlock())
      decrbco->(dbdelete())
      decrbco->(dbskip())
   enddo
   car_caja->(dbsetorder(auxor))
   car_caja->(dbgoto(auxrn2))
   dbunlockall()
   dbcommitall()
endif
select (ca)
Return

Function add6xmil(xmonto,xnotaadi,signo)
local xLeyChe:= abs(xmonto)*0.006
local xrn
local xor
xLeyChe:= round(xLeyChe*signo,2)
if xLeyChe<>0

   SaldoFin=SaldoFin+xleyche

   xrn:= car_caja->(recno())
   xor:= car_caja->(indexord())
   xbanco:= cod
   if xnotaadi<>nil
      xdeta:= xnotaadi
   else
      xdeta:= car_caja->nota
   endif
   xid:= ActRecurso(43)
   decrbco->(ndbAppend())
   decrbco->ID         := xid
   decrbco->FECHA      := date()
   decrbco->HORA       := time()
   decrbco->FECCOMP    := date()
   decrbco->MONTO      := xleyche
   decrbco->BCO        := xbanco
   if signo==1
      decrbco->DETALLE    := "LCH.> "+xdeta
      decrbco->DEBCRE     := "D"
   else
      decrbco->DETALLE    := "LCH.DEV.> "+xdeta
      decrbco->DEBCRE     := "C"
   endif
   decrbco->interori   := car_caja->interno
   ctaban->(ndbAppend())
   ctaban->nromov  := xID
   ctaban->ctabanc := xBanco
   ctaban->fecemis := date()
   ctaban->fecacre := date()
   ctaban->fecconf := date()
   if signo==1
      ctaban->detalle := "LCH.> "+xDeta
      ctaban->codmov  := "LCH"
      ctaban->haber   := xLeyChe
      xnota:= "LCH.>"+xDeta
   else
      ctaban->detalle := "LCH.DEV.> "+xDeta
      ctaban->codmov  := "LCH"
      ctaban->debe    := -xLeyChe
      xnota:= "LCH.DEV.>"+xDeta
   endif
   xsigno:= 1
   xtc:= 1
   nInterno:= asiMovBco(xnota,ctaban->ctabanc,date(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,924,0,0,0)
   CtaBan->NroInt := nInterno
   decrbco->interno  := nInterno
   dbunlockall()
   dbcommitall()
   select car_caja
   if !xFiltraCon
      set filter to codigo==CodCuenta
   else
      set filter to codigo==CodCuenta .and. ok()<>"A"
   endif
   dbsetOrder(xor)
   dbgoto(xrn)
endif
return

Function add49xmil(xmonto,signo)
local xrn
local xor
local xIngBru:= 0 //paso del 0.0049 al 0.0050 al 0.01 al 0.02 si es el macro y al 0.025 si es el roela
//810 macro 2%
//840 roela 2.5%

if car_caja->codigo==840
   xIngBru:= abs(xmonto)*0.025
else
   xIngBru:= abs(xmonto)*0.030 //antes 0.025
endif
xIngBru:= round(xIngBru*signo,2)

if xIngBru<>0

   SaldoFin=SaldoFin+xIngBru

   xrn:= car_caja->(recno())
   xor:= car_caja->(indexord())
   xbanco:= cod
   xdeta:= car_caja->nota

   xid:= ActRecurso(43)
   decrbco->(ndbAppend())
   decrbco->ID         := xid
   decrbco->FECHA      := date()
   decrbco->HORA       := time()
   decrbco->FECCOMP    := date()
   decrbco->MONTO      := xingbru
   decrbco->BCO        := xbanco
   if signo==1
      decrbco->DETALLE    := "IBR.> "+xdeta
      decrbco->DEBCRE     := "D"
   else
      decrbco->DETALLE    := "IBR.DEV.> "+xdeta
      decrbco->DEBCRE     := "C"
   endif
   decrbco->interori   := car_caja->interno
   ctaban->(ndbAppend())
   ctaban->nromov  := xID
   ctaban->ctabanc := xBanco
   ctaban->fecemis := date()
   ctaban->fecacre := date()
   ctaban->fecconf := date()
   if signo==1
      ctaban->detalle := "IBR.> "+xDeta
      ctaban->codmov  := "IBR"
      ctaban->haber   := xIngBru
      xnota:= "IBR.>"+xDeta
   else
      ctaban->detalle := "IBR.DEV.> "+xDeta
      ctaban->codmov  := "IBR"
      ctaban->debe    := -xIngBru
      xnota:= "IBR.DEV.>"+xDeta
   endif
   xsigno:= 1
   xtc:= 1
   nInterno:= asiMovBco(xnota,ctaban->ctabanc,date(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.,925,0,0,0)
   CtaBan->NroInt := nInterno
   decrbco->interno  := nInterno
   dbunlockall()
   dbcommitall()
   select car_caja
   dbsetOrder(xor)
   dbgoto(xrn)

   if alltrim(xbanco)<>"840"
      //por que el roela no los cobra
      add6xmil(xIngBru,xnota,signo)
   endif

endif
return

**********

Function Ok()
local rta:= " "
if concilia=="S"
   if FecConc<>_FecConc .or. HojaConc<>_HojaConc
      rta:= "A"
   else
      rta:= "û"
   endif
endif
Return rta

**********

PROCEDURE movcons

SET DELETED ON
color(0,0,'Oprima <ESC> para Menu Anterior','W+')
@ 02,46 SAY '  MENU DE CONSULTAS TESORERIA '
SAVE SCREEN TO pant6
@ 03,46 SAY 'C O N S U L T A  POR  F E C H A '
While .T.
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
        While .T.
            fila=10
            @ 06,00 CLEAR
            porfe()
            IF LASTKEY()=27
                RESTORE SCREEN FROM pant6
                EXIT
            ENDIF
            SKIP
        ENDDO
    ENDIF
ENDDO
RETURN

**********

PROCEDURE porfe

SELE 1
DECLARE campos[1],titulo[1]
campos[1] = ' STR(codigo,3)+" ³ "+STR(debe,15,2)+" ³ "+STR(haber,15,2)+" ³ "+DTOC(fecha)+"  ³  "+nota '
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
          @ 14,03 SAY "Ingresos :" GET de PICT "999999999.99"
          @ 16,03 SAY "Egresos :" GET ha PICT "999999999.99"
          @ 18,03 SAY "Nota Explicativa :" GET notas PICT "@!@S30"
          READ
          IF LASTKEY()=27
              RESTORE SCREEN FROM pant7
              Return
          ENDIF
          fecacred=FechaAcre
          IF cdcom=0
            @ 15,54 TO 19,76 DOUBLE
            @ 16,55 SAY "Fecha de debitaci¢n"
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
          @ 14,03 SAY "Ingresos :"+STR(debe,15,2)
          @ 16,03 SAY "Egresos :"+STR(haber,15,2)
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

**********

PROCEDURE lstcaja2

SAVE SCREEN TO caja90
While .T.
    fech=DATE()
    @ 09,27 TO 11,58 DOUBLE
    @ 10,29 SAY "FECHA MOVIMIENTO :" GET fech
    READ
    IF LASTKEY()=27
        RESTORE SCREEN FROM caja90
        @ 09,27 CLEAR TO 11,77
        RETURN
    ENDIF
    SELE CAR_CAJA
    SET ORDER TO 2
    SEEK DTOS(fech)
    IF EOF()
        err_msg(23,01,'!!! SIN CARGAS PARA ESTA FECHA [OPRIMA UNA TECLA] !!!',0)
        LOOP
    ELSE
        EXIT
    ENDIF
ENDDO
aAcu:= {}
/*
tmp:= GetNomDbfAux("CAJ")
Copy To (tmp) While fecha==fech
Use (tmp) New
Index On codigo to (left(tmp,8))
Go top
nArea:= Select()
*/
STORE 1 TO hoja
STARTPRN(,1)
tdebe:= thaber:= 0
While !Eof() .and. fecha<=fech
    if hoja==1 .or. prow()>55
       if hoja>1
          eject
       endif
       TitGen(,"PLANILLA DE TESORERIA ")
       ? "Fecha de Caja :"+DTOC(fech)+SPACE(35)+" Hoja:"+STR(hoja++,2)
       ? Replicate("Ä",80)
       SetComp(.t.)
       ? "Cod.  D e s c r i p c i o n               INGRESOS       EGRESOS       NOTA EXPLICATIVA   "
       SetComp(.f.)
       ? REplicate("Ä",80)
    endif
    Select tab_caja
    Set Order To 1
    IF dbSeek(STR(car_Caja->codigo,3),.f.)
       Acu:= Acu_Dia
    else
       Acu:= .f.
    endif
    xconce:=Concepto
    Select car_Caja
    
    if Acu
       xDebe:= Debe
       xHaber:= Haber
       codAnt:= Codigo
       xacupos:= aScan(aAcu,{|x| x[1]==codant})
       if xacupos==0
          aAdd(aAcu,{codant,xconce,xdebe,xhaber})
       else
          aAcu[xacupos,3]+= xdebe
          aAcu[xacupos,4]+= xhaber
       endif
       Skip       
    Else
    
       xDebe:= Debe
       xHaber:= Haber
       codAnt:= Codigo
       mNota:= Nota
       Skip
    EndIf
    
    if !acu
       If !(xdebe==0.00.AND.xhaber==0.00)
           SetComp(.t.)
           ? STR(codAnt,3)+'-'+xConce+"   "+Str_(xdebe,12,2)+"   "+Str_(xHaber,12,2)+"       ",mNota
           SetComp(.f.)
       endif
    endif
    tDebe+=xDebe
    tHaber+=xHaber
EndDo
For xacupos:= 1 to len(aAcu)
    codant:= aAcu[xacupos,1]
    xconce:= aAcu[xacupos,2]
    xdebe:= aAcu[xacupos,3]
    xhaber:= aAcu[xacupos,4]
    mNota:= "MOVIMENTOS DEL DIA"    
    SetComp(.t.)
    ? STR(codAnt,3)+'-'+xConce+"   "+Str_(xdebe,12,2)+"   "+Str_(xHaber,12,2)+"       ",mNota
    SetComp(.f.)
EndFor
SELE 3
SET ORDER TO 1
dbSEEK(DTOS(fech),.t.)
SKIP-1
salant=ROUND((saldoaldia),2)
saldia=ROUND((salant+tdebe-thaber),2)
suming=ROUND((salant+tdebe),2)
sumegr=ROUND((saldia+thaber),2)
? REplicate("Ä",80)
? "Total ingresos del Dia :"+Str_(tdebe,12,2)+"³ Total Egresos del Dia :"+Str_(tHaber,12,2)
? "Saldo Anterior ........:"+Str_(salant,12,2)+"³ Saldo del Dia ........:"+Str_(saldia,12,2)
? "Sumas Iguales .........:"+Str_(suming,12,2)+"³ Sumas Iguales ........:"+Str_(sumegr,12,2)
EJECT
ENDPRN()
/*
Select (nArea)
nUse()
FErase(tmp)
FErase(left(tmp,8)+'.ntx')
*/
Select 1
RESTORE SCREEN FROM caja90
SET DELETED ON
RETURN

**********

PROCEDURE lstmayor

fecha_1=Date()
fecha_2=Date()
mayori()
RETURN

**********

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
startprn(,1)
SELE car_caja
SET ORDER TO 3 // Orden por codigo+Fecha
SEEK STR(nrocta,3)
STORE 1+fila to fila
STORE 0 to tala,salga,salult
if !_auditor
    WHILE !Eof()  .AND. codigo=nrocta .and. fecha<fecha_1
	salult=salult-debe+haber
        SKIP
    ENDDO
else
   dbseek(str(nrocta,3)+dtos(fecha_1),.t.)
endif
h:= 1
saldo=salult
STORE 0 TO tolo,pri
While tolo=0
    TitGen(,"LIBRO MAYOR")
    ? STR(tab_caja->codigo,3)+" - "+tab_caja->concepto+" Fechas :"+DTOC(fecha_1)+" AL "+DTOC(fecha_2),"  Hoja:",str(h++,3)
    ? REPLI("=",80)
    SetComp(.t.)
    ? "Fecha      Nota Explicativa                                                     Debe        Haber        Saldo"
    // 12345678xxx123456789012345678901234567890123456789012345678901234567890 123456789012 123456789012 123456789012
    SetComp(.f.)
    ? REPLI("-",80)
    IF pri=0
	if !_auditor
           setComp(.t.)
           ? Space(11)+"SALDO ULTIMA MAYORIZACION AL "+DTOC(fecha_1-1)+" INCLUSIVE"+"                                        "+Transform(salult,"@E 999999999.99")
           setComp(.f.)
	endif
        pri=1
    ENDIF
    tala=0
    While tala=0
        IF codigo==nrocta .AND. (fecha>=fecha_1 .AND. fecha<=fecha_2)
            STORE (saldo+haber-debe) to saldo
            setComp(.t.)
            ? DTOC(fecha)+"   "+nota+" "
            ??If(!Empty(Haber),Transform(haber,"@E 999999999.99"),Space(12))+" "
            ??If(!Empty(Debe) ,Transform(debe, "@E 999999999.99"),Space(12))+" "
            ??If(!Empty(Saldo),Transform(saldo,"@E 999999999.99"),Space(12))
            setComp(.f.)
            de=de+debe
            ha=ha+haber
            fila=fila+1
            IF fila>52
                fila=1
                tala=1
            ENDIF
        ENDIF
        SELE car_caja
        SKIP
        IF EOF() .OR. codigo<>nrocta .or. fecha>fecha_2
            STORE 1 TO tolo,tala
            ? REPLI("=",80)
            setComp(.t.)
            ? Space(72)+transform(ha,"@E 999999999.99")+" "+Transform(De,"@E 999999999.99")+" "+Transform(ha-de,"@E 999999999.99")
            setComp(.f.)
            Eject
            EndPrn(,,11,,35)
        ELSE
            LOOP
        ENDIF
    ENDDO
ENDDO
RESTORE SCREEN FROM palo
RETURN


**********

PROCEDURE chqtrans()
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
aCheq:= {}
SELE 2
SET ORDER TO 1
SEEK STR(nrocta,3)
IF EOF()
    err_msg(23,23,'CUENTA INEXISTENTE <OPRIMA UNA TECLA>',0)
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
fila=01
startprn(,1)
SELE car_caja
SET ORDER TO 3 // Orden por codigo+Fecha
dbSEEK(STR(nrocta,3)+dtos(fecha_1),.t.)
WHILE !Eof() .and. codigo==nrocta .and. fecha<=fecha_2
   if !"ANU."$UPPER(NOTA)
      if left(nota,3)=="NRO"
         nch:= val(substr(nota,5,8))
      else
         xpos:= at("CH:",nota)
         if xpos>0
            nch:= val(substr(nota,xpos+3,8))
         else
            nch:= -1
         endif
      endif
      if nch>0
         aAdd(aCheq,{nch,nota,debe,haber,fechaacre})
      endif
   endif
   dbSkip()
ENDDO
h:= 1
aCheq:= aSort(aCheq,,,{|x,y| x[1]<y[1]})
i:= 1
xtotal:= 0
xcant:= 0
while i<=len(aCheq)
   nch:= aCheq[i,1]
   ires:= i
   xnota:= aCheq[i,2]
   canting:= 0
   cantegr:= 0
   impo1:= round(aCheq[i,3]+aCheq[i,4],2)
   xerr:= .f.
   while i<=len(aCheq) .and. nch==aCheq[i,1]
      if aCheq[i,3]>0
         if round(aCheq[i,3],2)<>impo1
            xerr:= .t.
         endif
         cantegr++
      endif
      if aCheq[i,4]>0
         if round(aCheq[i,4],2)<>impo1
            xerr:= .t.
         endif
         canting++
      endif
      i++
   enddo
   if canting<>1 .or. cantegr>1 .or. xerr
      titchtr(@h)
      ? "Error:",nch,canting,cantegr
      if xerr
         ?? "***"
      endif
   else
      if canting==1 .and. cantegr==0
         titchtr(@h)
         SetComp(.t.)
         ? str(nch,10),xnota,str(impo1,15,2)
         SetComp(.f.)
         xtotal+= impo1
         xcant++
      endif
   endif
enddo
titchtr(@h)
? "Cantidad de cheques:",str(xcant,5),"  Importe:",str(xtotal,12,2)
eject
endprn()
RESTORE SCREEN FROM palo
RETURN

procedure titchtr(h)
if h==1 .or. prow()==60
   if h>1
      eject
   endif
   ? nExpande(empresa)
   ? "Listado de cheques en transito"
   ? "Periodo:",fecha_1,fecha_2,"          Hoja",str(h++,3)
   SetComp(.t.)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "CHEQUE     NOTA EXP.                                                       IMPORTE"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
    //1234567890 123456789012345678901234567890123456789012345678901234567890 1234567890
   SetComp(.f.)
endif
return


**********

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
startprn(,1)
SELE 1
SET ORDER TO 6
SEEK STR(nrocta,3)
fila++
STORE 0 to tala,salga,salult
WHILE !Eof() .and. fechaAcre<fecha_1 .AND. codigo==nrocta
    salult=salult-debe+haber
    SKIP
ENDDO
saldo=salult
h:= 1
SELE car_caja
SET ORDER TO 6
STORE 0 TO tolo,pri
While tolo=0
    TitGen(,"CUENTA CORRIENTE BANCARIA")
    ? STR(tab_caja->codigo,3)+" - "+tab_caja->concepto+"  Fechas :"+DTOC(fecha_1)+" AL "+DTOC(fecha_2),"  Hoja:",str(h++,3)
    ? REPLI("=",80)
    SetComp(.t.)
    ? "Fecha      Nota Explicativa                                                     Debe        Haber        Saldo"
    // 12345678xxx123456789012345678901234567890123456789012345678901234567890 123456789012 123456789012 123456789012
    SetComp(.f.)
    ? REPLI("-",80)
    IF pri=0
        setComp(.t.)
        ? Space(11)+"SALDO ULTIMA MAYORIZACION AL "+DTOC(fecha_1-1)+" INCLUSIVE"+Space(27)+Str_(salult,15,2)
        setComp(.f.)
        pri=1
    ENDIF
    tala=0
    While tala=0
        IF codigo==nrocta .AND. (fechaAcre>=fecha_1 .AND. fechaAcre<=fecha_2)
            STORE (saldo+haber-debe) to saldo
            setComp(.t.)
            ? DTOC(fechaAcre)+"   "+nota+" "
            ??If(!Empty(Haber),Transform(haber,"@E 999999999.99"),Space(12))+" "
            ??If(!Empty(Debe) ,Transform(debe, "@E 999999999.99"),Space(12))+" "
            ??If(!Empty(Saldo),Transform(saldo,"@E 999999999.99"),Space(12))
            setComp(.f.)
            de=de+debe
            ha=ha+haber
            fila++
            IF fila>52
                fila=1
                tala=1
            ENDIF
        ENDIF
        SELE car_caja
        SKIP
        IF EOF() .OR. codigo<>nrocta .or. fechaAcre>fecha_2
            STORE 1 TO tolo,tala
            ? REPLI("=",80)
            setComp(.t.)
            ? Space(72)+transform(ha,"@E 999999999.99")+" "+Transform(De,"@E 999999999.99")+" "+Transform(ha-de,"@E 999999999.99")
            setComp(.f.)
            Eject
            EndPrn(,,11,,35)
        ELSE
            LOOP
        ENDIF
    ENDDO
ENDDO
RESTORE SCREEN FROM palo
RETURN

**********

PROCEDURE lstmayor3

local palo
fecha_1=Date()
fecha_2=Date()
xmodo:= " "
De:=Ha:=0
SAVE SCREEN TO palo
Codi:=0
xRD:= " "
nRecu(10,2,17,65)
@ 11,03 SAY "Resumen de Conc.Cta.Bancaria"
@ 12,03 SAY "     Cuenta:" GET codi Pict "999" VALID VerCaja(@codi)
@ 13,03 SAY "Fecha Desde:" GET fecha_1 Valid !empty(fecha_1)
@ 14,03 SAY "      Hasta:" GET fecha_2 Valid fecha_2>=fecha_1
@ 15,03 Say "[C]onc./[S]in conc.:" Get xModo Picture "!" valid xModo$"CS"
@ 16,03 Say "[R]esumido/[D]etallado:" Get xRD Picture "!" valid xRD$"RD"
READ
IF LASTKEY()=27
   RESTORE SCREEN FROM palo
   RETURN
ENDIF
Nrocta:=Codi
SELE 2
SET ORDER TO 1
DbSEEK(STR(nrocta,3),.F.)
IF EOF()
    err_msg(23,23,'CUENTA INEXISTENTE <OPRIMA UNA TECLA>',0)
    RESTORE SCREEN FROM palo
    RETURN
ENDIF
fila=01
startprn(,1)
SELE 1
SET ORDER TO 6
SEEK STR(nrocta,3)
STORE 1+fila to fila
STORE 0 to tala,salga,salult
if xmodo=="S"
   bFin:= {|| codigo==nrocta .and. fechaAcre<=fecha_2 }
   bIf:= {|| Concilia<>"S"}
   //sin conciliar
   WHILE !Eof() .AND. codigo==nrocta .and. fechaAcre<fecha_1
      If Concilia<>"S"
         salult=salult-debe+haber
      Endif
      SKIP
   ENDDO
else
   bFin:= {|| codigo==nrocta}
   bIf:= {|| Concilia=="S" .and. fecconc>=fecha_1 .and. fecconc<=fecha_2}
   //conciliado
   WHILE !Eof()  .AND. codigo==nrocta
      If Concilia=="S" .and. fecconc<fecha_1
         salult=salult-debe+haber
      Endif
      SKIP
   ENDDO
   SEEK STR(nrocta,3)
endif
h:= 1
aResu:= {}
saldo=salult
SELE 1
SET ORDER TO 6
STORE 0 TO tolo,pri
WHILE !Eof() .and. eval(bFin)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      TitGen(.f.,"CONCILIACION CUENTA CORRIENTE BANCARIA")
      ? "CUENTA",STR(tab_caja->codigo,3)+" - "+tab_caja->concepto
      ?? "   Periodo:",fecha_1,fecha_2,"  Hoja N§",str(h++,3)
      ? REPLI("=",80)
      SetComp(.t.)
      ? "Fecha     Nota Explicativa                                                Debe       Haber       Saldo"
      SetComp(.f.)
      ? REPLI("=",80)
      IF pri=0
          setComp(.t.)
          ? "                            SALDO AL "+DTOC(fecha_1-1)+" INCLUSIVE                                   "+Str_(salult,12,2)
          setComp(.f.)
          pri=1
      ENDIF
   endif
   if Eval(bIf)
      STORE (saldo+haber-debe) to saldo
      if xRD=="D"
         setComp(.t.)
         ? DTOC(fechaAcre)+" "+nota+" "+Str_(haber,15,2)+" "+Str_(debe,15,2)+" "+Str_(saldo,15,2)
         setComp(.f.)
      else
         xnota:= nota
         do case           
	 case left(xnota,10)=="LCH.>IBR.>"
	    auxcod:= "LEY DE CHEQUES SOBRE INGRESOS BRUTOS"
	 case left(xnota,5)=="LCH.>"
	    auxcod:= "LEY DE CHEQUES"
	 case left(xnota,9)=="LCH.DEV.>"
	    auxcod:= "LEY DE CHEQUES X CHEQUES DEVUELTOS"
	 case left(xnota,3)=="CH:"
	    auxcod:= "CHEQUES EMITIDOS"
	 case left(xnota,6)=="DEP.EF"
	    auxcod:= "DEPOSITOS EN EFECTIVO"
	 case left(xnota,4)=="DEP."
	    auxcod:= "DEPOSITOS"
	 case left(xnota,8)=="EXTR.EF."
	    auxcod:= "EXTRACCIONES EN EFECTIVO"
	 case left(xnota,5)=="DEB.>"
	    auxcod:= "DEBITOS"
	 case left(xnota,5)=="CRE.>"
	    auxcod:= "CREDITOS"
	 case left(xnota,7)=="CH.DEV."
	    auxcod:= "CHEQUES DEVUELTOS"
	 case left(xnota,5)=="IBR.>"
	    auxcod:= "INGRESOS BRUTOS"
	 case left(xnota,9)=="IBR.DEV.>"
	    auxcod:= "INGRESOS BRUTOS X CHEQUES DEVUELTOS"
	 otherwise
	    auxcod:= "OTROS"
	 endcase
	 xpos:= aScan(aResu,{|x| x[1]==auxcod})
	 if xpos==0
	    aAdd(aResu,{auxcod,0,0})
	    xpos:= len(aResu)
	 endif
	 aResu[xpos,2]+= debe
	 aResu[xpos,3]+= haber
      endif
      de=de+debe
      ha=ha+haber
   endif
   SKIP
enddo
if xRD=="R"
   xxsaldo:= salult
   for xpos:= 1 to len(aResu)
      xxsaldo+= aResu[xpos,2]-aResu[xpos,3]
      setComp(.t.)
      ? PadR(aResu[xpos,1],67),Str_(aResu[xpos,2],15,2)+"  "+Str_(aResu[xpos,3],15,2)+"  "+Str_(xxsaldo,15,2)
      setComp(.f.)
  endfor
endif
? REPLI("=",80)
setComp(.t.)
? Space(67),Str_(ha,15,2)+"  "+Str_(De,15,2)+"  "+Str_(ha-de,15,2)
setComp(.f.)
Eject
EndPrn(,,11,,10)
RESTORE SCREEN FROM palo
RETURN

**********

PROCEDURE lstsubin
SAVE SCREEN TO estcaja
While .T.
   STORE 0 TO a1,a2,a3,a4,a5,a6,a7,a8,a9,a10,a11,a12,a13,a14,a15,a16,a17,a18
   STORE 0 TO a19,a20,a21,a22,a23,a24,a25,a26,a27,a28,a29,a30,a31,ttotal,hoja,Linea
   IF egr=0
       @ 10,12 SAY " EGRESOS " Color "/W"
   ENDIF
   Cajas(12,05,16,28)
   Fec:=Fec1:=Date()
   @ 13,07 SAY "Desde Fecha:" GET fec
   @ 15,07 SAY "Hasta Fecha:" GET fec1
   READ
   IF LASTKEY()=27
      RESTORE SCREEN FROM estcaja
      RETURN
   ENDIF
   Select Tot_InEg
   DbGoTop()
   While !Eof()
      nRLock()
      Delete
      UnLock
      DbSkip()
   EndDo
   procsub()
   SET COLOR TO
   tecla=" "
   SET CONF ON
   @ 23,1 Clear To 23,78
   @ 23,21 SAY "Confirma Impresi¢n (S/N): " GET tecla PICT "@!" valid tecla$'SN'
   READ
   SET COLOR TO
   SET CONF OFF
   IF LASTKEY()=27 .OR. tecla="N"
      RESTORE SCREEN FROM estcaja
      Loop
   ENDIF
   startprn(,1)
   subdiaing()
   linea=10
   SELE Tot_InEg
   SET ORDER TO 1
   GO TOP
   While !EOF()
        IF linea>64
            subdiaing()
            linea=10
        ENDIF
        SELE Tab_Caja
        SET ORDER TO 1
        SEEK STR(Tot_InEg->codigo,3)
        SetComp(.t.)
        linea=linea+1
        @ linea,00 SAY Replicate("Ä",226)
        linea=linea+1
        @ linea,000 SAY STR(codigo,3)+"-"+concepto
        SELE 5
        @ linea,038 SAY uno                 PICT "@E 999999999.99"
        @ linea,054 SAY dos                 PICT "@E 999999999.99"
        @ linea,070 SAY tres                PICT "@E 999999999.99"
        @ linea,086 SAY cuatro              PICT "@E 999999999.99"
        @ linea,102 SAY cinco               PICT "@E 999999999.99"
        @ linea,118 SAY seis                PICT "@E 999999999.99"
        @ linea,134 SAY siete               PICT "@E 999999999.99"
        @ linea,150 SAY ocho                PICT "@E 999999999.99"
        @ linea,166 SAY nueve               PICT "@E 999999999.99"
        @ linea,182 SAY diez                PICT "@E 999999999.99"
        linea=linea+1
        @ linea,038 SAY once                PICT "@E 999999999.99"
        @ linea,054 SAY doce                PICT "@E 999999999.99"
        @ linea,070 SAY trece               PICT "@E 999999999.99"
        @ linea,086 SAY catorce             PICT "@E 999999999.99"
        @ linea,102 SAY quince              PICT "@E 999999999.99"
        @ linea,118 SAY diesiseis           PICT "@E 999999999.99"
        @ linea,134 SAY diesisiete          PICT "@E 999999999.99"
        @ linea,150 SAY diesiocho           PICT "@E 999999999.99"
        @ linea,166 SAY diesinueve          PICT "@E 999999999.99"
        @ linea,182 SAY veinte              PICT "@E 999999999.99"
        linea=linea+1
        @ linea,038 SAY veintiuno           PICT "@E 999999999.99"
        @ linea,054 SAY veintidos           PICT "@E 999999999.99"
        @ linea,070 SAY veintitres          PICT "@E 999999999.99"
        @ linea,086 SAY veinticuat          PICT "@E 999999999.99"
        @ linea,102 SAY veinticinc          PICT "@E 999999999.99"
        @ linea,118 SAY veintiseis          PICT "@E 999999999.99"
        @ linea,134 SAY veintisiet          PICT "@E 999999999.99"
        @ linea,150 SAY veintiocho          PICT "@E 999999999.99"
        @ linea,166 SAY veintinuev          PICT "@E 999999999.99"
        @ linea,182 SAY treinta             PICT "@E 999999999.99"
        @ linea,198 SAY treintaiun          PICT "@E 999999999.99"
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
        @ linea,215 SAY ttotal              PICT "@E 999999999.99"
        SetComp(.f.)
        SKIP
   ENDDO
   linea=linea+1
   @ linea,00 SAY nComprime(Replicate("Ä",226))
   linea=linea+1
   IF linea>60
      subdiaing()
      linea=10
   ENDIF
   SetComp(.t.)
   @ linea,000 SAY "TOTALES GENERALES "
   @ linea,038 SAY a1                  PICT "@E 999999999.99"
   @ linea,054 SAY a2                  PICT "@E 999999999.99"
   @ linea,070 SAY a3                  PICT "@E 999999999.99"
   @ linea,086 SAY a4                  PICT "@E 999999999.99"
   @ linea,102 SAY a5                  PICT "@E 999999999.99"
   @ linea,118 SAY a6                  PICT "@E 999999999.99"
   @ linea,134 SAY a7                  PICT "@E 999999999.99"
   @ linea,150 SAY a8                  PICT "@E 999999999.99"
   @ linea,166 SAY a9                  PICT "@E 999999999.99"
   @ linea,182 SAY a10                 PICT "@E 999999999.99"
   linea=linea+1
   @ linea,038 SAY a11                 PICT "@E 999999999.99"
   @ linea,054 SAY a12                 PICT "@E 999999999.99"
   @ linea,070 SAY a13                 PICT "@E 999999999.99"
   @ linea,086 SAY a14                 PICT "@E 999999999.99"
   @ linea,102 SAY a15                 PICT "@E 999999999.99"
   @ linea,118 SAY a16                 PICT "@E 999999999.99"
   @ linea,134 SAY a17                 PICT "@E 999999999.99"
   @ linea,150 SAY a18                 PICT "@E 999999999.99"
   @ linea,166 SAY a19                 PICT "@E 999999999.99"
   @ linea,182 SAY a20                 PICT "@E 999999999.99"
   linea=linea+1
   @ linea,038 SAY a21                 PICT "@E 999999999.99"
   @ linea,054 SAY a22                 PICT "@E 999999999.99"
   @ linea,070 SAY a23                 PICT "@E 999999999.99"
   @ linea,086 SAY a24                 PICT "@E 999999999.99"
   @ linea,102 SAY a25                 PICT "@E 999999999.99"
   @ linea,118 SAY a26                 PICT "@E 999999999.99"
   @ linea,134 SAY a27                 PICT "@E 999999999.99"
   @ linea,150 SAY a28                 PICT "@E 999999999.99"
   @ linea,166 SAY a29                 PICT "@E 999999999.99"
   @ linea,182 SAY a30                 PICT "@E 999999999.99"
   @ linea,198 SAY a31                 PICT "@E 999999999.99"
   tt=a1+a2+a3+a4+a5+a6+a7+a8+a9+a10+a11+a12+a13+a14+a15+a16+a17+a18+a19+a20
   aa=a21+a22+a23+a24+a25+a26+a27+a28+a29+a30+a31
   ttotal=tt+aa
   @ linea,215 SAY ttotal              PICT "@E 999999999.99"
   SetComp(.f.)
   linea=linea+1
   @ linea,00 SAY nComprime(Replicate("Ä",226))
   linea=linea+1
   eject
   EndPrn()
   RESTORE SCREEN FROM estcaja
ENDDO

**********

PROCEDURE subdiaing
hoja=hoja+1
TitGen()
IF ingr=0
    @ 04,018 SAY nNegrita(">> S U B - D I A R I O     I N G R E S O S  <<")
ELSEIF egr=0
    @ 04,018 SAY nNegrita(">> S U B - D I A R I O     E G R E S O S    <<")
ENDIF
@ 05,000 SAY "Contabilizado desde "+DTOC(fec)+" hasta "+DTOC(fec1)
@ 05,050 SAY "Fecha :"+DTOC(DATE())+"  HOJA: "+STR(hoja,2)
SetComp(.t.)
@ 06,000 SAY Replicate("Ä",226)
@ 07,000 SAY "CUENTAS/DIAS                                     1               2               3               4               5               6               7               8               9              10"
@ 08,000 SAY "                                                11              12              13              14              15              16              17              18              19              20"
@ 09,000 SAY "                                                21              22              23              24              25              26              27              28              29              30              31           TOTAL"
SetComp(.t.)
RETURN

**********

Procedure ProcSub
Select Tab_Caja
DbSetOrder(2)
DbGoTop()
While !Eof()
   Select Car_Caja
   DbSetOrder(3)
   Feca:=Fec
   DbSeek(Str(tab_caja->codigo,3)+DtoS(Feca),.t.)
   cod=tab_caja->codigo
   While Codigo=Cod.and.Feca<=Fec1
      imp=0
      While Codigo=Cod.And.Fecha=Feca
         IF ingr=0
             imp=imp+a->debe
         ELSE
             IF egr=0
                 imp=imp+a->haber
             ENDIF
         ENDIF
         SELE 1
         DbSkip()
      ENDDO
      IF imp#0    && .AND. !EOF()
         SELE Tot_InEg
         SET ORDER TO 1
         SEEK STR(tab_caja->codigo,3)
         IF EOF()
            ndbappend()
            REPLA codigo WITH tab_caja->codigo
            COMMIT
            dbunlock()
         ENDIF
         SELE 5
         nRLOCK()
         DO CASE
            CASE DAY(Feca)=1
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
            dbUNLOCK()
         ENDCASE
      ENDIF
      Select Car_Caja
      Feca+=1
   EndDo
   Select Tab_Caja
   DbSkip()
EndDo
Return

**********

PROCEDURE chequester()

Local Buf:=SaveScreen()

While .T.
    Restore Screen From Buf
    pc1= 1
    RECU(09,60,14,77)
    @ 10,62 PROMPT ' ALTA CHEQUES '
    @ 11,62 PROMPT ' CONSULTA     '
    @ 12,62 PROMPT ' LISTADOS     '
    @ 13,62 PROMPT ' MODIFICACION '
    /*
    @ 14,62 PROMPT ' DEPOSITOS    '
    @ 15,62 PROMPT ' DEVUELTOS    '
    @ 16,62 PROMPT ' CAMBIO CHEQ. '
    */
    MENU TO pc1
    IF LASTKEY()=27
        close database
        Restore Screen From Buf
        EXIT
    ENDIF
    DO CASE
        CASE pc1= 1
            cargacheq()
        CASE pc1= 2
            cons=1
            armado()
            cons=0
        CASE pc1= 3
            list=1
            armado1()
            list=0
        CASE pc1= 4
            abmcheqter()
        CASE pc1= 5
            cargadep()
        CASE pc1= 6
            cargadev()
        CASE pc1= 7
            CAMBIO()
    ENDCASE
ENDDO
Restore Screen From Buf
RETURN

Function SalvoValor()
local f
f:= readvar()
do case
case f=="VTOCHEQUE"
   valtempo:= field->vtocheque
case f=="CLIENTE"
   valtempo:= field->cliente
case f=="CLI2"
   valtempo:= field->cli2
endcase
Return .t.

Function GuardoCambios()
local cambios:= ""
local f
xvto:= xvtonue:= ctod("")
f:= readvar()
do case
case f=="VTOCHEQUE"
   if valtempo <> field->vtocheque
      cambios := "VTO "+dtoc(valtempo)+" x "+dtoc(field->vtocheque)
      xvto:= valtempo
      xvtonue:= field->vtocheque
   endif
case f=="CLIENTE"
   if valtempo <> field->cliente
      cambios := "CLIENTE "+alltrim(str(valtempo))+" x "+alltrim(str(field->cliente))
   endif
case f=="CLI2"
   if valtempo <> field->cli2
      cambios := "LIBRADOR "+alltrim(str(valtempo))+" x "+alltrim(str(field->cli2))
   endif
endcase
if !empty(cambios)
   audich->(ndbappend())
   audich->estacion:= lnetname()
   audich->usuario:= n_userid()
   audich->fecha:= date()
   audich->hora:= time()
   audich->nrocheque:= field->nrocheque
   audich->importe:= field->importe_ch
   audich->cambios:= cambios
   audich->vto:= xvto
   audich->vtonue:= xvtonue
   audich->(dbunlock())
   audich->(dbcommit())
endif
Return .t.

Function abmcheqter()
local scr:=savescreen()
Local aDatos:= {}, aIndices:= {}
Local campos:={},descris:={},indices:={}
local control:={".f.",".f.",".f.",".T."}
local aKey:= {}

valtempo:= ""

cl1:= "Cliente"
cl2:= "Librador"

aAdd(aKey,{"LIMITE:","F5",K_F5,"LIMIT()"})
aAdd(aKey,{"BORRA:","F6",K_F6,"BorrarCH()"})

aAdd(campos,'{"CLIENTE"        ,"M"  ,"salvovalor()","AyuCliCarga(Cliente,cl1,24,1) .AND. GuardoCambios()"}')
aAdd(campos,'{"CLI2"           ,"M"  ,"salvovalor()","AyuCliCarga(Cli2,cl2,24,1) .and. GuardoCambios()"}')
aAdd(campos,'{"CODBANCO"       ,"M"  ,".F.",".F."}')
aAdd(campos,'{"NROCHEQUE"      ,"M"  ,".F.",".F."}')
aAdd(campos,'{"VTOCHEQUE"      ,"M"  ,"salvovalor()","GuardoCambios()"}')
aAdd(campos,'{"IMPORTE_CH"     ,"M"  ,".F.",".F."}')

aAdd(descris,'{"CLI."           ,""    , "99999999"         }')
aAdd(descris,'{"LIB."           ,""    , "99999999"         }')
aAdd(descris,'{"BCO"            ,""    , "999"              }')
aAdd(descris,'{"CHEQUE"         ,""    , "@!"               }')
aAdd(descris,'{"VTO"            ,""    , ""                 }')
aAdd(descris,'{"IMPORTE"        ,""    , "9999999.99"       }')

aAdd(Indices,'{"NROCHEQUE   ",  "CHEQ"  ,.F.,.F.}')

xbloq:= {|mode,pos| chblo(mode,pos)}

select cheq_ter
set index to cheq,ctefec,vencimto,egresoch,fechacar,opop,cheq_te1,cheq_te2,cheq_te3
set filter to empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta)
set order to 1
dbgotop()
cheq_Ter->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1,,,,aKey,,"COTIZACION DE CHEQUES",xbloq))
set index to ctefec,cheq,vencimto,egresoch,fechacar,opop,cheq_te1,cheq_te2,cheq_te3
set filter to
cheq_ter->(dbcommit())
Restore Screen From scr

Return

Function BorrarCH()
local rn
if confirm("Confirma baja del cheque",{"No","Si"})==2
   cheq_ter->(nrlock())
   audich->(ndbappend())
   audich->estacion:= lnetname()
   audich->usuario:= n_userid()
   audich->fecha:= date()
   audich->hora:= time()
   audich->nrocheque:= cheq_ter->nrocheque
   audich->importe:= cheq_ter->importe_ch
   audich->cambios:= cheq_ter->("BAJA - VTO:"+dtoc(vtocheque)+" $"+str(importe_ch,15,2))
   audich->(dbunlock())
   audich->(dbcommit())
   cheq_ter->(dbdelete())
   cheq_ter->(dbunlock())
   cheq_ter->(dbcommit())
   cheq_ter->(dbskip())
endif
return

Function limit()
local scr:= saveScreen()
local sen:= .f.
local getlist:= {}
nRecu(5,5,8,70)
if cliente <> 0 .and. mae_cli->(cmpreturn(cheq_Ter->cliente,,1,.f.))
   lim1:= mae_cli->limiteche
   @ 6,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim1 picture "999999.99"
   sen:= .t.
endif
if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cheq_ter->cli2,,1,.f.))
   lim2:= mae_cli->limiteche
   @ 7,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim2 picture "999999.99"
   sen:= .t.
endif
if sen
   read
   if lastkey()<>27
      if cliente <> 0 .and. mae_cli->(cmpreturn(cheq_ter->cliente,,1,.f.))
         mae_cli->(nrlock())
         mae_cli->limiteche:= lim1
         mae_cli->(dbunlock())
         mae_cli->(dbcommit())
      endif
      if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cheq_ter->cli2,,1,.f.))
         mae_cli->(nrlock())
         mae_cli->limiteche:= lim2
         mae_cli->(dbunlock())
         mae_cli->(dbcommit())
      endif
   endif
endif
restore Screen from scr
Return

function chblo(mode,pos)
if mode==0
   if cliente <> 0 .and. mae_cli->(cmpreturn(cheq_ter->cliente,,1,.f.))
      @ 1,1 Say mae_cli->nombre
   else
      @ 1,1 Say space(50)
   endif
   if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cheq_ter->cli2,,1,.f.))
      @ 2,1 Say mae_cli->nombre
   else
      @ 2,1 Say space(50)
   endif
endif
return


**********

PROCEDURE cargacheq

SAVE SCREEN TO BUF2
CHE = Left(GETNOMDBFAUX("CHT"),8)
creache1(11,CHE)
ZAP
FOR F=1 TO 50
  ndbAPPEND()
NEXT
FEC1=DATE()
RECU(9,26,11,53)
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
RECU(12,19,15,58)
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
While !Eof()
  SELECT CHEQ_TER
  NDBAPPEND()
  REPLA cliente WITH &CHE->cliente,;
        nrocheque WITH &CHE->nrocheque,;
        codbanco WITH &CHE->codbanco,;
        vtocheque WITH &CHE->vtocheque,;
        cond_cheq WITH &CHE->cond_cheq,;
        importe_ch WITH &CHE->importe_ch,;
        fechacarga WITH FEC1,;
	estado WITH "*"
        UNLOCK
   audich->(ndbappend())
   audich->estacion:= lnetname()
   audich->usuario:= n_userid()
   audich->fecha:= date()
   audich->hora:= time()
   audich->nrocheque:= cheq_ter->nrocheque
   audich->importe:= cheq_ter->importe_ch
   audich->cambios:= cheq_ter->("ALTA - VTO:"+dtoc(vtocheque)+" $"+str(importe_ch,15,2))
   audich->(dbunlock())
   audich->(dbcommit())
	
  /*	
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
  */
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
ZTIPO[8]="X999999999"
CHEQUEDB(ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM)
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF

**********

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

**********

FUNCTION RAFACHEQ
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE LASTKEY()=19
   I2IMPRITOT()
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
           NROFACTURA WITH SPACE(10)
   KEYBOARD(CHR(19))
   I2IMPRITOT()       &&   CALCULA Y MUESTRA TOTAL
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
     BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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
   While .T.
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
               NROFACTURA WITH SPACE(10)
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
               NROFACTURA WITH SPACE(10)
       I2IMPRITOT()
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
       RECU(10,50,16,67)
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
     I2IMPRITOT()       &&   CALCULA Y MUESTRA TOTAL
     RETURN(1)
   ENDIF

ENDCASE
RETURN(1)

**********

PROCEDURE I2IMPRITOT

C=RECNO()
SUM ALL IMPORTE_CH TO TCHEQUE
TOTALCHEQ=TCHEQUE
GO TOP
CONT=0
DIAS=0
While !EOF()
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

**********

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
  BUSCA=&CAMACT
  DO CASE
  CASE LEFT(BUSCA,1)="R"
    SELECT MOV_RECI
    SET ORDER TO 1
    BUSCA="A"+ALLTRIM(SUBSTR(BUSCA,2))
    DBSEEK(BUSCA,.F.)
    IF FOUND()
      SELECT (NOMBRE)
      RETURN(.T.)
    ELSE
      SELECT (NOMBRE)
      RETURN(.F.)
    ENDIF
  CASE LEFT(BUSCA,1)="A" .OR. LEFT(BUSCA,1)="B"
    /*SELECT TOT_FACT
    SET ORDER TO 1
    DBSEEK(BUSCA,.F.)
    IF FOUND()
      SELECT (NOMBRE)
      RETURN(.T.)
    ELSE
      SELECT (NOMBRE)
      RETURN(.F.)
    ENDIF*/
    RETURN .T.
  CASE ALLTRIM(BUSCA)==""
    SELECT (NOMBRE)
    RETURN(.T.)
  OTHERWISE
    SELECT (NOMBRE)
    RETURN(.F.)
  ENDCASE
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
    BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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
    BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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
**********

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
ZTIPO[3]="99999999"
ZTIPO[4]="XXXXXXXXXX"
ZTIPO[5]="99/99/9999"
ZTIPO[6]="9"
ZTIPO[7]="999999.99"
ZTIPO[8]="X999999999"
ZTIPO[9]="99/99/9999"
ZTIPO[10]="@!"
ZTIPO[11]="@!"
ZTIPO[12]="9999"
ZTIPO[13]="99/99/9999"
ZTIPO[14]="9999"
ZTIPO[15]="@!"

CHEQUEABM(ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM)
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
      /*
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
      */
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

**********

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

**********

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
   While .T.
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
     BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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
   While .T.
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

*   IF POS=3
*     VARCODCLI=CODCLI
*     SELECT MAE_CLI
*     DBSEEK(VARCODCLI,.F.)
*     IF FOUND()
*       SELECT CHEQ_TER
*       KEYBOARD(CHR(4))
*     ENDIF
*     SELECT CHEQ_TER
*     KEYBOARD(CHR(13))
*     RETURN(1)
*   ENDIF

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
       RECU(10,50,16,67)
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

**********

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

**********

PROCEDURE cargadep

SAVE SCREEN TO BUF2
CHE = Left(GETNOMDBFAUX("CHT"),8)
creache1(11,CHE)
ZAP
FOR F=1 TO 200
  ndbAPPEND()
NEXT
FEC1=DATE()
RECU(9,26,11,53)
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
RECU(12,18,15,59)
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
While !Eof()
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
          ERROR("NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!")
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
          ERROR("NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!")
       endif
    else
       ERROR("NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!")
    endif
  ELSE
    ERROR("NO SE PUDO REGISTRAR EL CHEQUE N:",&CHE->NROCHEQUE+".","VERIFIQUE..............!")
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
CHEQUEDBD(ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM)
RESTORE SCREEN FROM BUF
SELECT 11
DELETE ALL FOR importe_ch=0
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     

**********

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

**********

FUNCTION RAFADCHEQ
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

if mode==0
   xxcli2:= cli2
   if !Empty(xxcli2)
      if mae_cli->(cmpreturn(xxcli2,,1,.f.))
         @ 20,1 Say mae_cli->nombre+' '+mae_cli->obsche
      else
         @ 20,1 Say space(80)
      endif
   else
      @ 20,1 Say space(80)
   endif
endif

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
           DEPOS_CTA  WITH SPACE(10),;
           CLI2       WITH 0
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
   While .T.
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

**********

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
    ERROR("ESTE CHEQUE YA ESTA REGISTRADO","","")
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
      REPLACE CLI2 WITH CHEQ_TER->CLI2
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
    BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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
    VARNROCUENTA=upper(DEPOS_CTA)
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

**********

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
RECU(9,24,11,55)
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
RECU(12,18,15,59)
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
While !Eof()
  SELECT CHEQ_TER
  SET ORDER TO 2
  DBSEEK(ALLTRIM((11)->NROCHEQUE),.F.)
  IF FOUND()
    NRLOCK()
    REPLA dev_fecin WITH Fec1,;
          dev_che WITH .T.
    UNLOCK
    /*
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
    */
  ELSE
    ERROR("NO SE PUDO REGISTRAR EL CHEQUE N:",(11)->NROCHEQUE+".","VERIFIQUE..............!")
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
CHEQUEDEV(ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM)
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     

**********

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

**********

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
   While .T.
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

**********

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
    ERROR("ESTE CHEQUE YA ESTA REGISTRADO","","")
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

**********

PROCEDURE armado

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

paso=0
cond=" "
@ 14,59 CLEAR TO 20,75
RECU(14,59,20,75)
While .T.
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
            clifec()
        CASE pc2=2
            porcheq()
        CASE pc2=3
            porvto()
        CASE pc2=4
            porcondic()
        CASE pc2=5
            poregreso()
    ENDCASE
ENDDO
RESTORE SCREEN FROM BUF
RETURN

**********

PROCEDURE clifec

SAVE SCREEN TO panta600
While .T.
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

**********
PROCEDURE porcheq

SAVE SCREEN TO panta600
While .T.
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

**********
PROCEDURE porvto

SAVE SCREEN TO panta600
While .T.
    @ 18,50 CLEAR TO 20,78
    @ 18,50 TO 22,78 DOUBLE
    xxmodo:= "T"
    fec=DATE()
    fec1=DATE()
    SET CONFIRM ON
    @ 19,52 SAY "Fecha Vto. desde:" GET fec
    @ 20,52 SAY "           hasta:" GET fec1
    @ 21,52 SAY "Con [O]bs./[T]odos:" Get xxmodo Picture "!" valid xxmodo$"OT"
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
    CreaTemp("VTOCHEQUE>=FEC .AND. VTOCHEQUE<=FEC1 .AND. EMPTY(EGRESO_CHE)",xxmodo)
    EXIT
ENDDO
SET COLOR TO
RESTORE SCREEN FROM panta600
RETURN

**********

PROCEDURE poregreso

SAVE SCREEN TO panta600
While .T.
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

**********

PROCEDURE porcondic

SAVE SCREEN TO panta600
While .T.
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
    CreaTemp("VTOCHEQUE>=FEC .AND. VTOCHEQUE<=FEC1 .AND. COND_CHEQ=cond .AND. EMPTY(EGRESO_CHE)")
    EXIT
ENDDO
SET COLOR TO
RESTORE SCREEN FROM panta600
RETURN

**********
PROCEDURE armado1

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

paso=0
While .T.
    pca2=1
    @ 09,42 CLEAR TO 19,58
    RECU(09,42,21,58)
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
            LISTADEP()
            LOOP
       CASE pca2=7
            LISTAPROV()
            LOOP
       CASE pca2=8
            LISTAVENCI()
            LOOP
       CASE pca2=9
            LISTADEVO()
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
            RECU(10,50,16,67)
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
**********

PROCEDURE LISTADEP

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 19,79 DOUBLE
While .T.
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
    startprn(,1)
    HOJA=1
    REN=80
    While !EOF() .AND. EGRESO_CHE<=FEC2
      IF CONDICION()
        IF REN>75
          TitGen(,"LISTADO DE CHEQUES DEPOSITADOS")
          @ 05,00 SAY "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC2)
          @ 05,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
          IF CUENTA<>"9999999999"
            @ 06,00 SAY "Listado de Cheques Depositados en la Cuenta: "+Cuenta
          ELSE
            @ 06,00 SAY "Listado del Total de Cheques Depositados."
          ENDIF
          @ 07,00 SAY REplicate("Ä",80)
          @ 08,00 SAY "FECHA    N§ CHEQUE   ESTADO    BANCO    IMPORTE   N§ CUENTA  NOMBRE CUENTA "
          @ 09,00 SAY REplicate("Ä",80)
          fila=10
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
    ? REplicate("Ä",80)
    ?  " TOTALES:                                          ",str(TOTAL,15,2)
    ? REplicate("Ä",80)
    EJECT
    ENDPRN()
  ENDIF      
ENDDO

**********

FUNCTION CONDICION()

IF CUENTA="9999999999" .AND. !EMPTY(DEPOS_CTA)
  RETURN(.T.)
ELSE
  IF ALLTRIM(DEPOS_CTA)=ALLTRIM(CUENTA) .AND. !EMPTY(DEPOS_CTA)
    RETURN(.T.)
  ENDIF
ENDIF
RETURN(.F.)

**********

FUNCTION CONDICION2()

IF PROV=9999 .AND. !EMPTY(COD_PROVEE)
  RETURN(.T.)
ELSE
  IF COD_PROVEE=PROV .AND. !EMPTY(COD_PROVEE)
    RETURN(.T.)
  ENDIF
ENDIF
RETURN(.F.)

**********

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
  BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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

**********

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
  BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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

**********

PROCEDURE LISTAPROV

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 19,79 DOUBLE
While .T.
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
    startprn(,1)
    HOJA=1
    REN=80
    While !EOF() .AND. EGRESO_CHE<=FEC2
      IF CONDICION2()
        IF REN>75
          @ 03,00 SAY nNegrita("CHEQUES EN PROVEEDORES")
          @ 04,00 SAY "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC2)
          @ 04,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
          IF PROV=9999
            @ 05,00 SAY "Listado del Total de Cheques en Proveedores."
          ELSE
            @ 05,00 SAY "Listado de Cheques en el Proveedor: "+STR(prov)
          ENDIF
          @ 06,00 SAY REplicate("Ä",80)
          @ 07,00 SAY "FECHA    N§ CHEQUE   ESTADO    BANCO  IMPORTE    N§ PROV   PROVEEDOR "
          @ 08,00 SAY REplicate("Ä",80)
          fila=9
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
    ? REplicate("Ä",80)
    ?
    ?  " TOTALES:                                          ",TRANSFORM(TOTAL,"@E 9999999.99")
    ?
    ? REplicate("Ä",80)
    EJECT
    ENDPRN()
  ENDIF
ENDDO

**********

PROCEDURE LISTAVENCI

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 18,79 DOUBLE
While .T.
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
  startprn(,1)
  IF !EOF()
    HOJA=1
    REN=80
    FEC2=VTOCHEQUE
    While !EOF() .AND. VTOCHEQUE<=FEC3
      IF REN>75
        TitGen(,"DISPONIBILIDAD DE CHEQUES")
        @ 05,00 SAY "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC3)
        @ 05,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
        @ 06,00 SAY REplicate("Ä",80)
        @ 07,00 SAY "FECHA    N§ CHEQUE          BANCO      IMPORTE        CLIENTE"
        @ 08,00 SAY REplicate("Ä",80)
        fila=9
        REN=0
        HOJA=HOJA+1
      ENDIF
      IF EMPTY(EGRESO_CHE) .AND. DEPOS_CTA='   ' .AND. COD_PROVEE=0
        IF FEC2<>VTOCHEQUE
          ?
          ?  " TOTAL DEL DIA :"+DTOC(FEC2)+"                             ",TRANSFORM(TOTALPAR,"@E 9999999.99")
          ?  " ACUMULADO     :                                     ",TRANSFORM(TOTAL,"@E 9999999.99")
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
  ?  " TOTAL DEL DIA :"+DTOC(FEC2)+"                             ",TRANSFORM(TOTALPAR,"@E 9999999.99")
  ?
  ? Replicate("Ä",80)
  ?
  ?  " TOTALES GENERAL :                                 ",TRANSFORM(TOTAL,"@E 9999999.99")
  ?
  ? REplicate("Ä",80)
  EJECT
  ENDPRN()
ENDDO

Procedure lstpf(Fec1,Fec2)
  local h,xtot1,xtot2
  h:= 1
  titPF(@h,fec1,fec2)
  ctot1:= ctot2:= ctot3:= 0
  xtot1:= xtot2:= xtot3:= 0
  aTotBco:= {}
  plazofij->(dbSetOrder(4))
  plazofij->(dbSeek(dtos(Fec1),.t.))
  while plazofij->(!eof() .and. vto<=fec2)
     if plazofij->moneda<>"D" .and. if(empty(plazofij->interno),empty(plazofij->feccob),plazofij->feccob>=date()) //si es online ... dejo que el dia que vencen y se acreditan me los muestre luego ya no se muestran
        titPF(@h,fec1,fec2)
        setcomp(.t.)
        ? plazofij->fecha,;
          BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
	  	    if(esconta(),"C","F"),;
          plazofij->bco,;
          plazofij->id,;
          plazofij->vto,;
          str(plazofij->importe,13,2),;
          str(plazofij->intgan,11,2),;
          str(plazofij->retgan,8,2),;
          str(plazofij->(importe+intgan-retgan),13,2)
        setcomp(.f.)
		   if esconta()
	         ctot1+= plazofij->importe
    	      ctot2+= plazofij->intgan
			   ctot3+= plazofij->retgan
		   else
	         xtot1+= plazofij->importe
    	      xtot2+= plazofij->intgan
			   xtot3+= plazofij->retgan
		   endif
         xclave:= "P-"+if(esconta(),"C-","F-")+alltrim(plazofij->bco)
         xpos:= ascan(aTotBco,{|x| x[1]==xclave })
         if xpos==0
            aAdd(aTotBco,{xclave,plazofij->importe,plazofij->intgan,plazofij->retgan,bancos->denombanco})
         else
            aTotBco[xpos,2]+= plazofij->importe
            aTotBco[xpos,3]+= plazofij->intgan
            aTotBco[xpos,4]+= plazofij->retgan
         endif
     endif
     plazofij->(dbSkip())
  enddo
  setComp(.t.)
  ? "                  Total de Vencimientos en Pesos F",str(xtot1,13,2),str(xtot2,11,2),str(xtot3,8,2),str(xtot1+xtot2-xtot3,13,2)
  ? "                  Total de Vencimientos en Pesos C",str(ctot1,13,2),str(ctot2,11,2),str(ctot3,8,2),str(ctot1+ctot2-ctot3,13,2)
  ? 
  setComp(.f.)
  ctot1:= ctot2:= ctot3:= 0
  xtot1:= xtot2:= xtot3:= 0
  plazofij->(dbSetOrder(4))
  plazofij->(dbSeek(dtos(Fec1),.t.))
  while plazofij->(!eof() .and. vto<=fec2)
      if plazofij->moneda=="D" .and. if(empty(plazofij->interno),empty(plazofij->feccob),plazofij->feccob>=date())
         titPF(@h,fec1,fec2)
         setcomp(.t.)
         ? plazofij->fecha,;
          BANCOS->(cmpreturn(plazofij->bco,{|| DENOMBANCO},1,.f.)),;
	  	   if(esconta(),"C","F"),;
          plazofij->bco,;
          plazofij->id,;
          plazofij->vto,;
          str(plazofij->importe,13,2),;
          str(plazofij->intgan,11,2),;
          str(plazofij->retgan,8,2),;
          str(plazofij->(importe+intgan-retgan),13,2)
         setcomp(.f.)
		   if esconta()
	         ctot1+= plazofij->importe
    	      ctot2+= plazofij->intgan
			   ctot3+= plazofij->retgan
		   else
	         xtot1+= plazofij->importe
    	      xtot2+= plazofij->intgan
			   xtot3+= plazofij->retgan
		   endif
         xclave:= "D-"+if(esconta(),"C-","F-")+alltrim(plazofij->bco)
         xpos:= ascan(aTotBco,{|x| x[1]==xclave })
         if xpos==0
            aAdd(aTotBco,{xclave,plazofij->importe,plazofij->intgan,plazofij->retgan,bancos->denombanco})
         else
            aTotBco[xpos,2]+= plazofij->importe
            aTotBco[xpos,3]+= plazofij->intgan
            aTotBco[xpos,4]+= plazofij->retgan
         endif
     endif
     plazofij->(dbSkip())
  enddo
  setComp(.t.)
  ? "                Total de Vencimientos en Dolares F",str(xtot1,13,2),str(xtot2,11,2),str(xtot3,8,2),str(xtot1+xtot2-xtot3,13,2)
  ? "                Total de Vencimientos en Dolares C",str(ctot1,13,2),str(ctot2,11,2),str(ctot3,8,2),str(ctot1+ctot2-ctot3,13,2)
  setComp(.f.)
  eject
  ? "Resumen por tipo de Plazo Fijo"
  ? "Detalle                         Capital         Interes       Retencion           Total"
  aTotBco:= aSort(aTotBco,,,{|x,y| x[1]<y[1]})
   for x:= 1 to len(aTotBco)
      ? aTotBco[x,1],aTotBco[x,5],str(aTotBco[x,2],15,2),str(aTotBco[x,3],15,2),str(aTotBco[x,4],15,2),str(aTotBco[x,2]+aTotBco[x,3]-aTotBco[x,4],15,2)
   end for
   ?
   ? 'Fondos de Inversion     Fecha        Deposito      Extraccion     Rendimiento           Saldo'
   ? '---------------------------------------------------------------------------------------------'
   // 12345678901234567890 12/12/12 123456789012345 123456789012345 123456789012345 123456789012345
	for m:= 1 to 2
		xsaldo:= 0
		if m==1
			xcta:= "810"
			xmoneda:= "pesos"
		else
			xcta:= "310"
			xmoneda:= "dolar"
		endif
		? nExpande("FONDOS DE INVERSION EN "+upper(xmoneda))
   		fondos->(dbgotop())
   		while fondos->(!eof())
			if fondos->bco==xcta
      			xsaldo+= vermov_fi(fondos->id,fec1,fec2) 
      			? '---------------------------------------------------------------------------------------------'
      		endif
      		fondos->(dbskip())
   		enddo
   		? "Saldo Fondos de Inversion",xmoneda,"al",fec2,xsaldo
	end for
   	eject
return

function vermov_fi(xfondo,fec1,fec2)
   local rta:= 0
   local rn:= fondomov->(recno())
   local or:= fondomov->(indexord())
   local pv:= .t.
   local totdep:= 0
   local totext:= 0
   local totren:= 0
   local haymov:= .f.
   local saldoant:= 0
   lastmov:= ctod("")
   fondomov->(dbsetorder(2))
   fondomov->(dbseek(str(xfondo,10),.f.))
   while fondomov->(!eof() .and. fondo_id==xfondo)
         if fondomov->fecha<=fec2
            haymov:= .t.
            if fondomov->fecha>=Fec1
               if pv
                  ? fondos->fondoinv,space(8),space(15),space(15),space(15),str(rta,15,2),fondos->bco
                  saldoant:= rta
               endif
               pv:= .f.
               rta+= fondomov->(ingreso-egreso+rendi)
               ? space(20),fondomov->fecha,fondomov->ingreso,fondomov->egreso,fondomov->rendi,str(rta,15,2)
				if (!empty(fondomov->vto))
					?? fondomov->vto
				endif
               totdep+= fondomov->ingreso
               totext+= fondomov->egreso
               totren+= fondomov->rendi
            else
               rta+= fondomov->(ingreso-egreso+rendi)
            endif
         endif
         fondomov->(dbskip())
   enddo
   if haymov
      if pv
         ? fondos->fondoinv,space(8),space(15),space(15),space(15),str(rta,15,2),fondos->bco
         saldoant:= rta
      endif
      ? "    Subtotal:",str(saldoant,15,2),str(totdep,15,2),str(totext,15,2),str(totren,15,2),str(saldoant+totdep-totext+totren,15,2)
   endif
   fondomov->(dbsetorder(or))
   fondomov->(dbgoto(rn))
return round(rta,2)
      

function esconta()
if plazofij->interno>0
	return .f.
else
	return plazofij->retgan==0
endif

Procedure titPF(h,fec1,fec2)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(EMPRESA)
   ?
   setComp(.t.)
   ? "VENCIMIENTOS DE PLAZOS FIJOS  PERIODO:",fec1,fec2,"FECHA DE EMISION:",date(),"Hoja:",str(h++,3)
   ?
   ? "  FECHA  BANCO           * COD  N§ P.FIJO   VTO         IMPORTE  INT.GAN.  RET.GAN.        TOTAL"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
    //12345678 123456789012345 1 123 1234567890 12345678 123456789012 123456789 123456789 123456789012
   setComp(.f.)
endif

**********

PROCEDURE LISTADEVO

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 18,79 DOUBLE
While .T.
  PROV=0
  FEC1:=FEC2:=FEC3:=DATE()
  TOTALPAR=0
  TOTAL=0
  xrecu:= " "
  @ 15,36 SAY "FECHA DESDE:"GET FEC1
  @ 16,36 SAY "      HASTA:"GET FEC3
  @ 17,36 SAY "INCLUYE CHQ.REC.:" Get xrecu Picture "!" valid xrecu$"SN"
  READ
  IF LASTKEY()=27
    RESTORE SCREEN FROM BUF6
    RETURN
  ENDIF
  SELECT CHEQ_TER
  SET ORDER TO 3
  IF xrecu=="S"
     set filter to dev_fecin>=fec1 .and. dev_fecin<=fec3
  else
     set filter to dev_fecin>=fec1 .and. dev_fecin<=fec3 .and. empty(dev_fecout)
  endif
  dbgotop()
  startprn(,1)
  IF !EOF()
    HOJA=1
    REN=80
    WHILE !EOF()
       IF HOJA==1 .OR. PROW()>60
         IF HOJA>1
           EJECT
         ENDIF
         TitGen(,"CHEQUES DEVUELTOS")
         ?
         ? "Desde el "+DTOC(FEC1)+" hasta el "+DTOC(FEC3)
         ?? "               HOJA:"+" "+STR(hoja,3)
         ? REplicate("Ä",80)
         ? "FECHA    N§ CHEQUE          BANCO       IMPORTE           CLIENTE"
         ? REplicate("Ä",80)
         fila=9
         REN=0
         HOJA=HOJA+1
       ENDIF
       ? VTOCHEQUE,"   ",NROCHEQUE,"    ",CODBANCO,"    ",IMPORTE_CH,"  ",CLIENTE()
       TOTAL+=IMPORTE_CH
       SKIP
    ENDDO
  ENDIF
  ? REplicate("Ä",80)
  ?
  ?  " TOTALES GENERAL :                                 ",TRANSFORM(TOTAL,"@E 9999999.99")
  ?
  ? REplicate("Ä",80)
  EJECT
  ENDPRN()
ENDDO

**********

PROCEDURE encabeza
TitGen()
@04,12 SAY nNegrita(">> CHEQUES EN CARTERA <<")
DO CASE
    CASE pca2=1
        @ 05,26 SAY "LISTADO DE CHEQUES POR FECHA DE CARGA"
    CASE pca2=2
        @ 05,26 SAY "LISTADO TOTAL DE CHEQUES EN CARTERA"
    CASE pca2=3
        @ 05,26 SAY "LISTADO DE CHEQUES POR FECHA DE VENCIMIENTO"
    CASE pca2=4
        @ 05,26 SAY "LISTADO DE CHEQUES POR CONDICION"
    CASE pca2=5
        @ 05,26 SAY "LISTADO DE CHEQUES POR FECHA DE EGRESO"
ENDCASE
IF pca2=1 .OR. pca2=3 .OR. pca2=5
    @ 06,02 SAY "DESDE:" + DTOC(fecha1) + SPACE(5) + "HASTA:" + DTOC(fecha2)
ENDIF
@ 06,65 SAY "P g. Nro.:"
@ 06,76 SAY hoja PICT "###"
hoja=hoja+1
@ 07,00 SAY REPLICATE("_",80)
DO CASE
    CASE pca2=1
        @ 08,05 SAY CHR(15) + "Cliente                    Cheque               Banco                Vto. cheque     Cond.      Recibo      Factura      Importe" + CHR(18)
    CASE pca2=2
        @ 08,05 SAY CHR(15) + "Cliente                    Cheque               Banco                Vto. cheque     Cond.      Recibo      Factura      Importe" + CHR(18)
    CASE pca2=3
        @ 08,00 SAY "Nro. de Cheque         Banco            Vencimiento      Cond.       Importe"
    CASE pca2=4
        @ 08,05 SAY CHR(15) + "Cliente                        Cheque           Banco              Vto. cheque      Cond.      Recibo       Factura       Importe" + CHR(18)
    CASE pca2=5
        @ 08,00 SAY + CHR(15) + "Nro. de Cheque          Banco          Vencimiento    Cond.      Importe            Dpsto. Cta.         Provee.             Fec Egreso" + chr(18)
ENDCASE
@ 09,00 SAY REPLICATE("_",80)
linea=10
RETURN

**********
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
            IF EOF() //.OR. vtocheque <> fecha1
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
startprn(,1)
encabeza()
detalle()
if pca2==3
   lstpf(fecha1,fecha2)
endif
endprn()
@ 17,40 CLEAR TO 21,70
RETURN

**********
PROCEDURE detalle

DO CASE
    CASE pca2=1
        SELE 1
        SEEK dtos(fecha1)
        While .NOT. EOF()
            SELE 1
            cli=cliente
            banco=codbanco
            SELE 2
            SEEK cli
            __nombre=NOMBRE
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            @ linea,00 SAY CHR(15) + STR(cli) +" "+ __nombre + SPACE(2) + nrocheque + SPACE(5) + banco + " " + nomban + SPACE(5) + DTOC(vtocheque) + SPACE(8) + cond_cheq + SPACE(8) + nrorecibo + SPACE(3) + nrofactura + SPACE(4) + STR(importe_ch) + CHR(18)
            linea=linea+1
            IF linea > 60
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
        @ linea,50 SAY tot1 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 99999999999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 99999999999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
        eject
    CASE pca2=2
        SELE 1
        SET ORDER TO 2
        GO TOP
        While !EOF()
            cli=cliente
            banco=codbanco
            SELE 2
            SEEK cli
            __nombre=NOMBRE
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            @ linea,00 SAY CHR(15) + STR(cli) +" "+ __nombre + SPACE(2) + nrocheque + SPACE(5) + banco + " " + nomban + SPACE(5) + DTOC(vtocheque) + SPACE(8) + cond_cheq + SPACE(8) + nrorecibo + SPACE(3) + nrofactura + SPACE(4) + STR(importe_ch) + CHR(18)
            linea=linea+1
            IF linea > 60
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
        @ linea,50 SAY tot1 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 99999999999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 99999999999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
        eject
    CASE pca2=3
        SELE 1
        SET ORDER TO 3
        dbSEEK(dtos(fecha1),.t.)
        While .NOT. EOF()
            banco=codbanco
            SELE 4
            SET ORDER TO 1
            SEEK banco
            nomban=denombanco
            SELE 1
            If Empty(Egreso_Che)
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
            IF linea > 60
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
        @ linea,50 SAY tot1 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 99999999999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 99999999999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
        eject
    CASE pca2=4
        SELE 1
        GO TOP
        While .NOT. EOF()
            cli=cliente
            banco=codbanco
            SELE 2
            SEEK cli
            __nombre=NOMBRE
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            linea=linea+1
            do case
              case pp=1
               if cond_cheq="1" .or. cond_cheq="3"
                  tot1=tot1+importe_ch
                  @ linea,00 SAY CHR(15)+STR(cli)+" "+__nombre+SPACE(2)+nrocheque+SPACE(5)+banco+" "+nomban+SPACE(5)+DTOC(vtocheque)+SPACE(8)+cond_cheq+SPACE(8)+nrorecibo+SPACE(3)+nrofactura+SPACE(4)+STR(importe_ch)+CHR(18)
               endif
              case pp=2
                if cond_cheq="2" .or. cond_cheq="4"
                  tot2=tot2+importe_ch
                  @ linea,00 SAY CHR(15)+STR(cli)+" "+__nombre+SPACE(2)+nrocheque+SPACE(5)+banco+" "+nomban+SPACE(5)+DTOC(vtocheque)+SPACE(8)+cond_cheq+SPACE(8)+nrorecibo+SPACE(3)+nrofactura+SPACE(4)+STR(importe_ch)+CHR(18)
                endif
              case pp=3
                if cond_cheq="5"
                   tot3=tot3+importe_ch
                   @ linea,00 SAY CHR(15)+STR(cli)+" "+__nombre+SPACE(2)+nrocheque+SPACE(5)+banco+" "+nomban+SPACE(5)+DTOC(vtocheque)+SPACE(8)+cond_cheq+SPACE(8)+nrorecibo+SPACE(3)+nrofactura+SPACE(4)+STR(importe_ch)+CHR(18)
                 endif
            endcase
            IF linea > 60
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
            @ linea,50 SAY tot1 PICT "@E 99999999999.99"
          case pp=2
            @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
            @ linea,50 SAY tot2 PICT "@E 99999999999.99"
          case pp=3
            @ linea,10 SAY "Documentos a Cobrar :"
            @ linea,50 SAY tot3 PICT "@E 99999999999.99"
        endcase
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
        eject
    CASE pca2=5
        SELE 1
        SEEK dtos(fecha1)
        While .NOT. EOF()
            banco=codbanco
            nropro=cod_provee
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 3
            SEEK nropro
            nompro=mpr_denom
            SELE 1
            @ linea,00 SAY CHR(15)+nrocheque+SPACE(6)+banco+" "+nomban+SPACE(6)+DTOC(vtocheque)+SPACE(6)+cond_cheq+SPACE(8)+STR(importe_ch)+SPACE(12)+depos_cta+SPACE(6)+nompro+SPACE(5)+DTOC(egreso_che)+CHR(18)
            linea=linea+1
            IF linea > 60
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
        @ linea,50 SAY tot1 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Cheques a nombre de "+alltrim(empresa)+" :"
        @ linea,50 SAY tot2 PICT "@E 99999999999.99"
        linea=linea+1
        @ linea,10 SAY "Documentos a Cobrar :"
        @ linea,50 SAY tot3 PICT "@E 99999999999.99"
        @ linea+1,10 SAY "Total General: "
        totgen=tot1+tot2+tot3
        @ linea+1,50 SAY totgen PICT "@E 99999999999.99"
        @ linea+2,00 SAY REPLICATE("_",80)
        @ linea+3,00 SAY " "
        eject
ENDCASE
RETURN
**********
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

**********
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

**********

PROCEDURE listbanc

STORE 0 TO caps
SAVE SCREEN TO car2
While .T.
    @ 17,66 TO 21,79
    @ 18,67 PROMPT '  POR VTO.  '
    @ 19,67 PROMPT 'POR EMISION '
    @ 20,67 PROMPT ' PROYECCION '
    MENU TO menu1
    IF LASTKEY()=27
        RESTORE SCREEN FROM car2
        RETURN
    ENDIF
    DO CASE
        CASE menu1 = 1
            Listotal()
        CASE menu1 = 2
            LisPorEmi()
        CASE menu1 = 3
            LSTCHEQPROP()
    ENDCASE
    RESTORE SCREEN FROM car2
ENDDO
RETURN

**********

Procedure LisTotal
Local Car3:=SaveScreen()
Private FecDesde:=FecHasta:=Date(),Debitado:=' ',Cuenta:=Space(5)
While .T.
   Cajas(17,40,22,70)
   @18,42 Say 'Fecha venc. desde:' Get FecDesde
   @19,42 Say 'Fecha venc. hasta:' Get FecHasta Valid FecHasta>=FecDesde .or. LastKey()=K_UP
   @20,42 Say 'Nro. de cuenta...:' Get Cuenta Valid LastKey()=K_UP .or. Empty(Cuenta) .or. AyuCuenta(Cuenta)
   @21,42 Say 'Debitado (S/N)...:' Get Debitado Picture '!' Valid LastKey()=K_UP .or. Debitado$'SN'
   Read
   If LastKey()=K_ESC
     Restore Screen From Car3
     Return
   EndIf
   numban=SPACE(10)
   contlin=62
   startprn(,1)
   STORE SPACE(25) TO nomban,nompro
   SELE Mae_Bank
   SET ORDER TO 3 // Orden por vencimiento
   DbSeek(DtoS(FecDesde),.t.)
   STORE proveedor TO nropro
   numban=nroctaban
   SELE Mae_Prov
   SET ORDER TO 1
   SEEK nropro
   IF !EOF()
       STORE mpr_denom TO nompro
   ELSE
       STORE mae_bank->firma+SPACE(5) TO nompro
   ENDIF
   SELE Tab_Banc
   SET ORDER TO 1
   SEEK numban
   STORE tb_denom TO nomban
   STORE 0 TO totpar,hoja,lino
   SELE 2
   SET ORDER TO 3
   Enctot()
   While !EOF()
      If Rangos(VtoCheque,FecDesde,FecHasta).and.If(Debitado='S',Acreditado='S',Acreditado<>'S').and.(NroCtaBan=Cuenta.or.Empty(Cuenta))
         @ lino,00 SAY Left(nomban,20)+' '+nrocheque+' '+nComprime(PadR(nompro,30))+' '+DTOC(FecEmision)+' '+DTOC(vtocheque)+' '+STR(importeche)
         totpar=totpar+importeche
         lino=lino+1
         IF lino>contlin
             enctot()
         ENDIF
      EndIf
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
   @lino,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
   lino=lino+1
   @ lino,00 SAY nComprime(Space(30))+Space(34)+"TOTAL: "+Transform(totpar,"@E 999999999999999.99")
   lino=lino+1
   @lino,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
   Eject
   endprn()
   Restore Screen From Car3
EndDo

**********

PROCEDURE enctot
If Lino+7 > 60
    lino=0
EndIf
hoja=hoja+1
TitGen()
@ 4,00 SAY nNegrita("TOTAL DE CHEQUES PROPIOS - POR VTO.")
@ 5,00 SAY "Per¡odo analizado:"+DtoC(FecDesde)+'-'+DtoC(FecHasta)
@ 5,65 SAY "P g. Nro.:"
@ 5,75 SAY Hoja PICT "999"
@ 6,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
@ 7,00 SAY "Banco                Cheque     "+nComprime("Proveedor                     ")+" Emision  Vto.     Importe"
//          XXXXXXXXXXXXXXXXXXXX_XXXXXXXXXX_XXXXXXXXXXXXXXXXXXXXXXXXXXXXXX_99/99/99_99/99/99_99999.99
@ 8,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
lino=lino+9
RETURN

**********

PROCEDURE LisPorEmi
Local Car3:=SaveScreen()
Private FecDesde:=FecHasta:=Date(),Debitado:=' ',Cuenta:=Space(5)
While .T.
   Cajas(17,40,22,70)
   @18,41 Say 'Fecha emisi¢n desde:' Get FecDesde
   @19,41 Say 'Fecha emisi¢n hasta:' Get FecHasta Valid FecHasta>=FecDesde .or. LastKey()=K_UP
   @20,41 Say 'Nro. de cuenta...:' Get Cuenta Valid LastKey()=K_UP .or. Empty(Cuenta) .or. AyuCuenta(Cuenta)
   @21,41 Say 'Debitado (S/N).....:' Get Debitado Picture '!' Valid Debitado$'SN'
   Read
   If LastKey()=K_ESC
     Restore Screen From Car3
     Return
   EndIf
   numban=SPACE(10)
   contlin=62
   startprn(,1)
   STORE SPACE(25) TO nomban,nompro
   SELE Mae_Bank
   SET ORDER TO 5 // Orden por emision
   DbSeek(DtoS(FecDesde),.t.)
   STORE proveedor TO nropro
   numban=nroctaban
   SELE Mae_Prov
   SET ORDER TO 1
   SEEK nropro
   IF !EOF()
       STORE mpr_denom TO nompro
   ELSE
       STORE mae_bank->firma+SPACE(5) TO nompro
   ENDIF
   SELE Tab_Banc
   SET ORDER TO 1
   SEEK numban
   STORE tb_denom TO nomban
   STORE 0 TO totpar,hoja,lino
   SELE Mae_Bank
   SET ORDER TO 5
   encEmision()
   While !EOF()
      If Rangos(FecEmision,FecDesde,FecHasta).and.If(Debitado='S',Acreditado='S',Acreditado<>'S').and.(NroCtaBan=Cuenta.or.Empty(Cuenta))
         @ lino,00 SAY Left(nomban,20)+' '+nrocheque+' '+nComprime(PadR(nompro,30))+' '+DTOC(FecEmision)+' '+DTOC(vtocheque)+' '+STR(importeche)
         totpar=totpar+importeche
         lino=lino+1
         IF lino>contlin
             encEmision()
         ENDIF
      EndIf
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
      SELE Mae_Bank
      SET ORDER TO 5
   ENDDO
   @lino,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
   lino=lino+1
   @ lino,00 SAY nComprime(Space(30))+Space(34)+"TOTAL: "+Transform(totpar,"@E 999999999999999.99")
   lino=lino+1
   @lino,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
   Eject
   endprn()
   Restore Screen From Car3
EndDo

**********

PROCEDURE encEmision
IF lino+7 > 60
    lino=0
ENDIF
hoja=hoja+1
TitGen()
@ 4,00 SAY nExpande("TOTAL DE CHEQUES PROPIOS - POR EMISION")
@ 5,00 SAY "Per¡odo analizado:"+DtoC(FecDesde)+'-'+DtoC(FecHasta)
@ 5,65 SAY "P g. Nro.:"
@ 5,75 SAY Hoja PICT "999"
@ 6,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
@ 7,00 SAY "Banco                Cheque     "+nComprime("Proveedor                     ")+" Emision  Vto.     Importe"
//          XXXXXXXXXXXXXXXXXXXX_XXXXXXXXXX_XXXXXXXXXXXXXXXXXXXXXXXXXXXXXX_99/99/99_99/99/99_99999.99
@ 8,00 SAY REPLICATE('-',59)+nComprime(REPLICATE('-',30))
lino=lino+9
Return

**********

PROCEDURE modichpro

SAVE SCREEN TO car3
While .T.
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
    While .T.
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


**********
PROCEDURE bancocte

Local Buf:=SaveScreen()

While .T.
    @ 12,51 CLEAR TO 17,79
    @ 12,51 TO 15,79
    op1 = 1
*   @ 13,52 PROMPT ' CONSULTA CTA. CTE.       '
*   @ 14,52 PROMPT ' DEBITACION CH. PROPIOS   '
    @ 13,52 PROMPT ' TRANSFERENCIAS BANCOS    '
    @ 14,52 PROMPT ' MODIFICACIONES POR FECHA '
    MENU TO op1
    IF LASTKEY()=27
        RESTORE SCREEN FROM Buf
        RETURN
    ENDIF
    DO CASE
*     CASE op1 = 1
*         DO ctacti
*     CASE op1 = 2
*         DO acredch
      CASE op1 = 1
          tranban()
      CASE op1 = 2
          modiccban()
    ENDCASE
ENDDO
RETURN

**********
* DESDE ACA SE ARMA LA ORDEN DE PAGO INDEPENDIENTE POR CAJA *

PROCEDURE armoop

SET DELETED ON
SAVE SCREEN TO pal2
fila=14
@ 09,0 CLEAR TO 24,79
@ 22,00 TO 24,79
@ 09,0 TO 22,79
STORE " " TO confnota,impanti
STORE 0 TO entro,totimabcl,p,t,a,control,CAJPROV
tbonos:=0
STORE 1 TO codop
CHE1 = Left(GetNomDbfAux("CHT"),8)
CHE2 = Left(GetNomDbfAux("CHP"),8)
tcontado:=0
tchequep:=0
tchequet:=0
totbonos:=0
Firmas=space(20)
numop=0
While entro=0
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
    IMABCL:=0
    TOTIMABCL:=0
    tipocom:=SPACE(15)
    IF CONFI()
      SELE nro_op
      nRLOCK()
      NUMOP:=NUMERO+1
      REPLACE numero WITH NUMOP
      UNLOCK
      SELE ord_pag
      nDBAPPEND()
      REPLACE nrofactura WITH numcom
      REPLACE codigocaja WITH cajprov
      REPLACE fechaop    WITH fech
      REPLACE importe    WITH imabcl
      REPLACE nro_op     WITH numop
      REPLACE concepto   WITH descripc
      REPLACE bonos      WITH tbonos
      codcaj:= cajprov
      Select tab_caja
      Set Order To 1
      if dbSeek(Str(codcaj,3),.f.)
         acu:= acu_dia
         if !acu
            nNota:= "OP:"+LTRIM(STR(numop,5))+"-"+descripc
         else
            nNota:= "ORDENES DE PAGO DIA:"+DTOC(FECH)
         endif
         ActuCaja(codcaj,fech,0,imabcl,nNota,NUMOP,0,.F.,.F.)
      else
         ERROR("NO SE PUDO REGISTRAR MOVIMIENTO","CUENTA N§:"+STR(NUMOP,10),"VERIFIQUE..............!")
      endif
      SELECT 21
      DELETE ALL FOR importe_ch==0
      GO TOP
      While !EOF()
        SELE cheq_ter
        SET ORDER TO 2
        DBSEEK((CHE1)->NROCHEQUE,.F.)
        IF EOF() .OR. cond_cheq#"1" .OR. egreso_che#CTOD(" ")
          ERROR('HAY PROBLEMAS CON LA','REGISTRACION DEL CHEQUE N:',ALLTRIM((CHE1)->NROCHEQUE)+".")
        ELSE
          SELE cheq_ter
          NRLOCK()
          REPLACE egreso_che WITH fech
          REPLACE nro_op     WITH numop
          UNLOCK
          codcaj:= ctachqter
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
             ERROR("NO SE PUDO REGISTRAR EL CHEQUE N:",(15)->NROCHEQUE+".","VERIFIQUE..............!")
          endif
        ENDIF
        SELECT 21
        SKIP
      ENDDO
      IF TBONOS>0
         ActuCaja(CodBonos,Fech,tbonos,0,"OP:"+ATrimNum(NumOP)+"-"+descripc,numop,0,.F.)
      ENDIF
      SELECT 22
      DELETE ALL FOR importe_ch==0
      GO TOP
      While !EOF()
        SELE mae_bank
        NDBAPPEND()
        REPLACE nroctaban  WITH (CHE2)->NROCUENTA
        REPLACE nrocheque  WITH (CHE2)->NROCHEQUE
        REPLACE fecemision WITH FECH
        REPLACE importeche WITH (CHE2)->IMPORTE_CH
        REPLACE nroop      WITH NUMOP
        REPLACE vtocheque  WITH (CHE2)->VTOCHEQUE
        REPLACE firma      WITH FIRMAS
        SELE tab_banc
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
           ERROR("NO SE PUDO REGISTRAR EL CHEQUE N:",(15)->NROCHEQUE+".","VERIFIQUE..............!")
        endif
        SELE 22
        SKIP
      ENDDO
      imprimeop('SI')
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

**********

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

**********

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
   While .T.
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

**********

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
    BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
    SET ORDER TO 1
    ELEC=0
    @ AA,BB SAY ""
*   IF ENCO="SI"
*     SELECT (MOVI)
*     REPLACE CODIGOCAJA WITH TAB_CAJA->CODIGO
*     REPLACE DENOM      WITH TAB_CAJA->CONCEPTO
*     RETURN(.T.)
*   ELSE
*     SELECT (MOVI)
*     REPLACE CODIGOCAJA WITH 0
*     RETURN(.T.)
*   ENDIF
  ENDIF
  ACT=RECNO()
  GO TOP
  LOCATE FOR CODIGOCAJA=VARCODIGO .AND. RECNO()<>ACT
  IF FOUND() .AND. VARCODIGO<>0
    CLEAR TYPEAHEAD
    ERROR("ESTE CODIGO YA ESTA REGISTRADO","","")
    GO ACT
    RETURN(.F.)
  ENDIF
  GO ACT
  SELECT TAB_CAJA
  SET ORDER TO 1
  DBSEEK(STR(VARCODIGO,3),.F.)
  DO CASE
    CASE !FOUND()
*     ERROR("NO EXISTE EL CODIGO INGRESADO","VERIFIQUE.....!")
*     SELECT (MOVI)
*     REPLACE CODIGOCAJA WITH 0
*     REPLACE DENOM      WITH SPACE(25)
*     RETURN(.F.)
    CASE FOUND()
*     SELECT (MOVI)
*     REPLACE CODIGOCAJA WITH TAB_CAJA->CODIGO
*     REPLACE DENOM      WITH TAB_CAJA->CONCEPTO
*     RETURN(.T.)
    OTHERWISE
*     SELECT (MOVI)
*     REPLACE CODIGOCAJA WITH 0
*     RETURN(.F.)
  ENDCASE
ENDCASE
RETURN

**************
FUNCTION CONFI

feccomp=DATE()
numcom=SPACE(10)
firmas=SPACE(20)
tipocom:=SPACE(15)
@ 14,30 SAY "Tipo de Comprobante :" GET tipocom PICT "@!"
@ 15,30 SAY "Fecha Comprobante :" GET feccomp
@ 16,30 SAY "N§ de Comprobante :" GET numcom PICT "@!"
@ 17,30 SAY "Firma :" GET firmas PICT "@!" valid !empty(firmas)
@ 18,30 SAY "Fecha de Pago :" GET fech
@ 19,30 SAY "Importe :" GET imabcl PICT "9999999.99" valid imabcl<>0
@ 20,30 SAY "Cod.Caja Prov:" Get CajProv PICT "999" Valid VerCaja(@CajProv)
READ
TOTIMP=IMABCL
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

**********

FUNCTION VALIDAPAGOS

@ 06,00 CLEAR TO 24,79
While .T.
  TERMINAR:=.F.
  TCONTADO:=0
  TBONOS:=0
  TCHEQUET:=0
  TCHEQUEP:=0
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
  RECU(6,0,13,78)
  SET CONFIRM ON
  @ 6,51 SAY "Ë"
  @ 7,51 TO 12,51 DOUBLE
  @ 13,51 SAY "Ê"
  While .T.
    @  7,2  SAY "PROVEEDOR     :"+descripc
    @  8,2  SAY "Importe Total   :"
    @  8,25 SAY TOTIMABCL PICTURE "@E 999999999.99"
    @  9,2  SAY "Cuenta :"
    @  9,11 SAY  Str(cajprov,3)+"-"+TAB_CAJA->Concepto
    @ 10,2  SAY "Importe Asignado:"
    @ 10,25 SAY (TCONTADO+TBONOS+TCHEQUET+TCHEQUEP) PICTURE "@E 999999999.99"
    @ 11,2  SAY "Saldo           :"
    @ 11,25 SAY ROUND(TOTIMABCL-(TCONTADO+TBONOS+TCHEQUET+TCHEQUEP),2) PICTURE "@E 999999999.99"
    @ 07,52 PROMPT    "PARTE CONTADO :"
    @ 08,52 PROMPT    "PARTE BONOS   :"
    @ 09,52 PROMPT    "CHEQ.TERCEROS :"
    @ 10,52 PROMPT    "CHEQ. PROPIOS :"
    MENU TO PARTE
    IF LASTKEY()=27
      OP=CONFIRM (" SELECCIONE: ",{' CONFIRMAR PAGO ',' CANCELAR ',' CONTINUAR ',' VISTA PREVIA '})
      DO CASE
      CASE OP=4
        IMPRIMEOP('NO')
        LOOP
      CASE OP=3
        LOOP
      CASE OP=2
        TERMINAR=.T.
      CASE OP=1
        IF ROUND(TCONTADO+TBONOS+TCHEQUET+TCHEQUEP,2)<>ROUND(TOTIMABCL,2)
          TERMINAR=.T.
        ELSE
          TERMINAR=.F.
        ENDIF
      ENDCASE
      EXIT
    ENDIF
    IF PARTE=1
      IF TCONTADO=0
        TCONTADO=TOTIMABCL-TBONOS-TCHEQUET-TCHEQUEP
      ENDIF
      While .T.
        @ 7,68 GET TCONTADO PICTURE "9999999.99"
        READ
        IF ROUND(TCONTADO,2)<=ROUND(TOTIMABCL,2)
          EXIT
        ENDIF
        ERROR("EL IMPORTE EN EFECTIVO INGRESADO","ES MAYOR AL TOTAL DE LA OR. DE PAGO.","INGRESE UN IMPORTE MENOR")
      ENDDO
    ENDIF
    IF PARTE=2
      IF TBONOS=0
        TBONOS=TOTIMABCL-TCHEQUET-TCHEQUEP-TCONTADO
      ENDIF
      While .T.
        @ 8,68 GET TBONOS PICTURE "9999999.99"
        READ
        IF ROUND(TBONOS,2)<=ROUND(TOTIMABCL,2)
          EXIT
        ENDIF
        Error("EL IMPORTE EN BONOS INGRESADO","ES MAYOR AL TOTAL DE LA OR. DE PAGO.","INGRESE UN IMPORTE MENOR")
      ENDDO
    ENDIF
    IF PARTE=3
      IF TCHEQUET=0
        TCHEQUET=TOTIMABCL-TBONOS-TCONTADO-TCHEQUEP
      ENDIF
      While .T.
        CHEQUEST()
        SET COLOR TO N/W
        @ 9,68 SAY TCHEQUET PICTURE "9999999.99"
        SET COLOR TO W/N
        READ
        IF ROUND(TCHEQUET,2)<=ROUND(TOTIMABCL,2)
          EXIT
        ENDIF
        ERROR("EL IMPORTE EN CHEQUES DE TERCEROS","ES MAYOR AL TOTAL DE LA OR. DE PAGO.","INGRESE UN IMPORTE MENOR")
      ENDDO
    ENDIF
    IF PARTE=4
      IF TCHEQUEP=0
        TCHEQUEP=TOTIMABCL-TBONOS-TCONTADO-TCHEQUET
      ENDIF
      While .T.
        CHEQUESP()
        SET COLOR TO N/W
        @ 10,68 SAY TCHEQUEP PICTURE "9999999.99"
        SET COLOR TO W/N
        READ
        IF ROUND(TCHEQUEP,2)<=ROUND(TOTIMABCL,2)
          EXIT
        ENDIF
        ERROR("EL IMPORTE EN CHEQUES PROPIOS","ES MAYOR AL TOTAL DE LA OR. DE PAGO.","INGRESE UN IMPORTE MENOR")
      ENDDO
    ENDIF
  ENDDO
  IF TERMINAR=.T.
    ERROR("LA REGISTRACION DE LA ORDEN DE","PAGO FUE CANCELADA.","INTENTE NUEVAMENTE.")
    RETURN(.F.)
  ELSE
    RETURN(.T.)
    imprimeop('SI')
  ENDIF
ENDDO

**********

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
CHEQUEDBP(ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM)
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     
RETURN

**********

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

**********

FUNCTION RAFACHEQP
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE LASTKEY()=19
   IMPRITOT()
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
   IMPRITOT()       &&   CALCULA Y MUESTRA TOTAL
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
     BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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
   While .T.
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
     IMPRITOT()
     RETURN(1)
   ENDIF

   IF POS>1 .AND. POS<6 
     KEYBOARD(CHR(4))
   ENDIF

   IF POS=5
     IMPRITOT()
     RETURN(1)
   ENDIF  

   IF POS=6 
     IMPRITOT()
     KEYBOARD(CHR(1)+CHR(24))
     RETURN(1)
   ENDIF  
   
ENDCASE
RETURN(1)

**********

PROCEDURE IMPRITOT

C=RECNO()
SUM ALL IMPORTE_CH TO TOTALCHEQ
TCHEQUEP=TOTALCHEQ
GO TOP
CONT=0
DIAS=0
While !EOF()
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
@ 20,Z-13 SAY TOTALCHEQ PICTURE "999999999.99"
@ 21,Z-06 SAY CHEQDIAS PICTURE "999.9"
@ A,B SAY ""
RETURN

**********

PROCEDURE chequest()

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
CHEQUEDBT(ZX,ZY,ZW,ZZ,ZCAMPOS,ZDESCRI,ZTIPO,ZTAM)
RESTORE SCREEN FROM BUF
GO TOP
IF EOF()
  RETURN .F.
ELSE
  RETURN .T.
ENDIF     

**********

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

**********

FUNCTION RAFACHEQT
PARAMETERS MODE,POS
PRIVATE CAMACT,SALVA,DIF,PO,A
CAMACT=CCAMPOS[POS]

DO CASE
CASE LASTKEY()=19
   IIMPRITOT()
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
   IIMPRITOT()       &&   CALCULA Y MUESTRA TOTAL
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
     BLANDA(X,Y,W,Z,CAMPOS,DESCRI,TIPO,TIT)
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
   While .T.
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
     IIMPRITOT()
     RETURN(1)
   ENDIF

   IF POS>=3 
     KEYBOARD(CHR(1))
     RETURN(1)
   ENDIF  
   
ENDCASE
RETURN(1)

**********

PROCEDURE IIMPRITOT

C=RECNO()
SUM ALL IMPORTE_CH TO TOTALCHEQ
TCHEQUET=TOTALCHEQ
GO TOP
CONT=0
DIAS=0
While !EOF()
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
@ 20,Z-13 SAY TOTALCHEQ PICTURE "999999999.99"
@ 21,Z-06 SAY CHEQDIAS PICTURE "999.9"
@ A,B SAY ""
RETURN

**********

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

**********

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

PROCEDURE sumacaja

STORE date() TO fec1
While .T.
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
    dbSEEK(DTOS(fec1),.t.)
    fe:= fec1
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
    exit
ENDDO
Commit
@ 20,01 CLEAR TO 20,78
RETURN

**********
PROCEDURE sumacaja2

STORE date() TO fec1
While .T.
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
           While !EOF()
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
While !eof() .and. fecha==fec1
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
    While !EOF()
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

**********
PROCEDURE tranban

SAVE SCREEN TO carlo
While .T.
    @ 09,00 CLEAR TO 21,79
    STORE SPACE(5) TO primban,seguban
    STORE SPACE(10) TO nrocheq
    STORE 0 TO importe
    STORE SPACE(1) TO confi
    fec=Date()
    color(10,30,'TRANSFERENCIAS BANCARIAS','W+')
    @ 11,17 TO 21,68
    @ 12,19 SAY "De Banco : " GET primban PICT "@!" VALID AyuCuenta(Primban)
    @ 14,19 SAY "A Banco  : " GET seguban PICT "@!" VALID LastKey()=K_UP.or.(AyuCuenta(Seguban).and.PrimBan<>SeguBan)
    @ 16,19 SAY "N§Cheque : " GET nrocheq PICT "@!"
    @ 16,42 SAY "Importe : " GET importe PICT "@E 9999999.99"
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
        SELE Tab_Banc
        SET ORDER TO 1
        DbSeek(primban,.f.)
        SELE Car_Caja
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,debe WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        SELE CtaCteBa
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,debe WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        SELE Tab_Banc
        SET ORDER TO 1
        DbSeek(SeguBan,.f.)
        SELE Car_Caja
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,haber WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        SELE CtaCteBa
        ndbAppend()
        REPLA codigo WITH a->tb_codcaja,fecha WITH fec,haber WITH importe,;
              nota WITH "CH "+nrocheq+" /"+TRIM(primban)+"-"+TRIM(seguban)
        SELE Mae_Bank
        ndbAppend()
        REPLA nroctaban WITH primban,nrocheque WITH nrocheq,;
              fecemision WITH fec,importeche WITH importe,;
              vtocheque WITH fec,acreditado WITH "S"
        COMMIT
    ENDIF
ENDDO
RESTORE SCREEN FROM carlo
RETURN

**********

PROCEDURE modiccban

SET DELETED ON
SAVE SCREEN TO pant6
@ 03,46 SAY 'M O D I F I C A  POR  F E C H A '
While .T.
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
        While sen=0
            porfecha()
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

**********

PROCEDURE porfecha
Private Panta:=SaveScreen()
SELE 5
SET ORDER TO 2
DECLARE campos[1],titulo[1]
campos[1] = ' STR(codigo,3)+" ³ "+STR(debe,15,2)+" ³ "+STR(haber,15,2)+" ³ "+DTOC(fecha)+"  ³  "+nota '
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
          @ 14,03 SAY "Ingresos :" GET de PICT "999999999.99"
          @ 16,03 SAY "Egresos :" GET ha PICT "999999999.99"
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
          @ 14,03 SAY "Ingresos :"+STR(debe,15,2)
          @ 16,03 SAY "Egresos :"+STR(haber,15,2)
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

**********
PROCEDURE conceptos

SAVE SCREEN TO caja01
@ 23,3 CLEAR TO 23,77
While .T.
    @ 10,15 TO 14,39
    op1 = 1
    @ 11,17 PROMPT ' INGRESO SUB-CUENTAS '
    @ 12,17 PROMPT '  INGRESO A CUENTAS  '
    @ 13,17 PROMPT ' LISTADO DE  CUENTAS '
    @ 14,17 PROMPT ' ABM-EN PLANILA      '
    MENU TO op1
    IF LASTKEY()=27
        close database
        EXIT
    ENDIF
    DO CASE
        CASE op1 = 1
            altconc()
        CASE op1 = 2
            altctas()
        CASE op1 = 3
            lstctas()
        CASE op1 = 4
            abmenplan()
    ENDCASE
ENDDO
REST SCREEN FROM caja01
RETURN


Function abmenplan()
Local Campos:={'{"codigo              ","L",".F.         ",".T.         ",".T."}',;
               '{"concepto            ","L",".F.         ",".T.         ",".T."}',;
               '{"Contab              ","M",".T.         ",".T.         ",".T."}'}

Local Descris:={'{"codigo                    ",""         ,"999"      }',;
                '{"Denominaci¢n              ",""         ,"@!"       }',;
                '{"Cuenta;Contable           ",""         ,"@!"       }'}

Local Indices:={'{"Codigo                 ","TabCaj",.F.,.F.}',;
                '{"Concepto               ","desCaj",.F.,.F.}'}

Select tab_caja
AbmInSitu(Campos,Descris,Indices,{.f.,.f.,.f.,.f.},9,05,22,MaxCol()-1)
return

**********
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
While .T.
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

**********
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
While .T.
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

**********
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

**********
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

**********
PROCEDURE lstctas

SELE tab_cta
GO TOP

startprn(,1)
hoja=1
titu()
fila=6
While !EOF()
    @ fila,01 SAY CHR(15)+CHR(14)+cuenta+"-"+concepto+CHR(20)+CHR(18)
    fila=fila+2
    SELE tab_caja
    SET ORDER TO 3
    dbSEEK(tab_cta->cuenta,.F.)
    
    While !Eof() .and. cod_cuenta==tab_cta->cuenta
        @ fila,10 SAY STR(codigo,3)+"  "+concepto
        SKIP
        fila=fila+1
        IF fila>52
            hoja=hoja+1
            titu()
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

**********
PROCEDURE titu
TitGen()
@ 04,07 SAY nNegrita(">> PLAN DE CUENTAS DE TESORERIA <<")
@ 04,66 Say "P g. Nro. :"+STR(hoja,2)
@ 05,00 SAY REPL("Ä",80)
RETURN

**********


PROCEDURE BLANDA

PARAMETERS X,Y,W,Z,ZCAMPOS,DESCRI77,DOS,TIT
 SAVE SCREEN TO PADO2
 SET SOFTSEEK ON
 SIGO=.T.
 busca=""
 ENCO="NO"
 RELE=0
 While SIGO
   RECU(X,Y,W,Z)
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

**********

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

**********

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

Function CreaTemp(Condicion,xxmodo)

Local Ren:=Total:=0,Hoja:=1
local Total1:= 0
local Total2:= 0
if xxmodo==nil
   xxmodo:= "T"
endif
startprn(,1)
While !Eof()
  If Hoja==1 .Or. prow()>60
    If Hoja>1
      Eject
    Endif
    TitGen(.f.,"Consulta de Cheques de Terceros")
    ? "Fecha de la consulta:",Date(),"  Hoja:",Str(Hoja,2)
    setComp(.t.)
    ? Replicate("Ä",132)
    ? " CHEQUE    ESTADO   VENCIM. C.  IMPORTE CUENTA EGRESO  CARGA  BANCO       CLIENTE "
    ? Replicate("Ä",132)
    setComp(.f.)
    Ren:=1
    Hoja++
  Endif
  If &Condicion
    xxxok:= .t.
    if xxmodo=="O"
       xxxok:= .f.
       scli:= cliente()
       if !empty(mae_cli->obsche)
          xxxok:= .t.
       endif
       if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
          scli2:= librador()
          if !empty(mae_cli->obsche)
             xxxok:= .t.
          endif
       endif
    else
       scli:= cliente()
       if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
          scli2:= librador()
       endif
    endif
    if xxxok
       setComp(.t.)
       ? nrocheque,est(),vtocheque,cond_cheq,importe_ch,depos_cta,egreso_che,fechacarga,codbanco,""
       xxcol:= pcol()
       ?? scli
       if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
          ? space(xxcol)+scli2
       endif
       setComp(.f.)
       Total+=importe_ch
       if empty(egreso_che)
          Total1+=importe_ch
       else
          Total2+=importe_ch
       endif
    endif
  Endif
  Skip
EndDo
Do Case
Case Paso=1
    ? Replicate("Ä",132)
    ?
    ? "SALDO DE CHEQUES DESDE EL :"+ DTOC(fec) +"  HASTA EL : "+DTOC(fec1)
    ?
    ? "Total sin egresar                        : "+str(total1,15,2)
    ?
Case Paso=2
    ? Replicate("Ä",132)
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
    ? "Total sin egresar                        : "+str(total1,15,2)
    ?
    ?
OtherWise
    ?
    ?
    ? "Total sin egresar    : "+str(total1,15,2)
    ?
    ?
EndCase
? Chr(18)+Replicate("Ä",132)
Eject
if pc2=3
   lstPF(fec,fec1)
endif
ENDPRN()
RETURN

**********

Function Cliente()

If Mae_Cli->(DbSeek(Cheq_Ter->cliente,.F.)) .and. cheq_ter->cliente<>0
  Return PadR((Str(Cheq_Ter->cliente,8)+"-"+AllTrim(Mae_Cli->NOMBRE))+if(empty(mae_cli->obsche),""," /"+alltrim(mae_cli->obsche)),50)
Else
  Return PadR(Str(Cheq_Ter->cliente,8)+"-No Registrado ",50)
Endif

Function Librador()

if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
   If Mae_Cli->(DbSeek(Cheq_Ter->cli2,.F.))
     Return PadR((Str(Cheq_Ter->cli2,8)+"-"+AllTrim(Mae_Cli->NOMBRE))+if(empty(mae_cli->obsche),""," /"+alltrim(mae_cli->obsche)),50)
   Else
     Return PadR((Str(Cheq_Ter->cli2,8)+"-No Registrado "),50)
   Endif
else
   return Space(50)
endif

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
aAdd(aStru,{ 'NROFACTURA   ','C',10,0})
aAdd(aStru,{ 'IMPORTE_CH   ','N',9,2})
aAdd(aStru,{ 'DEPOS_CTA    ','C',5,0})
aAdd(aStru,{ 'COD_PROVEE   ','N',4,0})
aAdd(aStru,{ 'EGRESO_CHE   ','D',8,0})
aAdd(aStru,{ 'NRO_OP       ','N',5,0})
aAdd(aStru,{ 'FILACHEQ     ','N',2,0})
aAdd(aStru,{ 'NRODEOP      ','N',2,0})
aAdd(aStru,{ 'NOMBANCO     ','C',20,0})
aAdd(aStru,{ 'CLI2         ','N', 8,0})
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
aAdd(aStru,{ 'NROFACTURA   ','C',10,0})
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

**********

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

**********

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

**********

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
@ 11,6 Say "Cliente:............: "+Mae_Cli->NOMBRE 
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
NotaExp:=Left("CAMBIO CH:"+Nrocheque+Mae_Cli->NOMBRE,30)
actucaja(__CtaChqTer,Date(),C_Debe,C_Haber,NotaExp,.T.,.F.)
Restore Screen From Buf
Return

**********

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

**********

PROCEDURE LISTACLI

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 17,79
@ 14,35 TO 17,79
While .T.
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
    startprn(,1)
    HOJA=1
    REN=80
    While !EOF() .AND. CLIENTE==CLIE
      IF CLICONDICION()
        IF REN>75
          TitGen(,"LISTADO DE CHEQUES DE CLIENTES")
          @ 05,00 SAY "Cheques del Cliente: "+str(clie,8)+"-"+Mae_Cli->NOMBRE+" HOJA:"+STR(hoja,3)
          @ 06,00 SAY REplicate("Ä",80)
          @ 07,00 SAY "VENCIMIENTO   CHEQUE      BANCO     IMPORTE   TIPO      EGRESO  CUENTA/PROVEEDOR"
          @ 08,00 SAY REplicate("Ä",80)
          fila=9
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
        ? VTOCHEQUE," ",NROCHEQUE,CHR(15),BANCOS->DENOMBANCO,CHR(18),TRANSFORM(IMPORTE_CH,"9999999.99")," ",COND," ",EGRESO_CHE,CHR(15),ALLTRIM(TAB_BANC->TB_DENOM),ALLTRIM(MAE_PROV->MPR_DENOM),CHR(18)
        REN=REN+1
        IF REN>55
          EJECT
          REN=80
        ENDIF
        TOTAL+=IMPORTE_CH
      ENDIF
      SKIP
    ENDDO
    ? REplicate("Ä",80)
    ?
    ?  " TOTALES:                                          ",TRANSFORM(TOTAL,"@E 9999999.99")
    ?
    ? REplicate("Ä",80)
    EJECT
    ENDPRN()
  ENDIF
ENDDO

**********

PROCEDURE LISTACLI2

SAVE SCREEN TO BUF6
While .T.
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
    startprn(,1)
    HOJA=1
    REN=80
    While !EOF()
      IF REN>79
        TitGen(,"LISTADO DE CHEQUES DE CLIENTES")
        @ 05,00 SAY "Listado de Cheques de Todos los Clentes"
        @ 05,66 SAY "HOJA Nro.:"+" "+STR(hoja,3)
        @ 06,00 SAY REplicate("Ä",80)
        @ 07,00 SAY "CODIGO         CLIENTE                 PROPIOS   TERCEROS   EN PROVEEDOR   TOTAL"
        @ 08,00 SAY REplicate("Ä",80)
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
        ? STR(CLIANT,8),MAE_CLI->NOMBRE,TRANSFORM(TOTP,"9999999.99")+" "+TRANSFORM(TOTT,"9999999.99")+" "+TRANSFORM(DOC,"9999999.99")+" "+TRANSFORM(TOTP+TOTT,"9999999.99")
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
  ? REplicate("Ä",80)
  ?
  ? SPACE(28),TRANSFORM(TTOTP,"999999999.99")+" "+TRANSFORM(TTOTT,"999999999.99")+" "+TRANSFORM(TDOC,"999999999.99")+" "+TRANSFORM(TTOTP+TTOTT,"999999999.99")
  ?
  ? REplicate("Ä",80)
  EJECT
  ENDPRN()
  Return
ENDDO

**********

FUNCTION CLICONDICION()

IF VTOCHEQUE+60>DATE()
  RETURN(.T.)
ELSE
  RETURN(.F.)
ENDIF


**********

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
   startprn(,1)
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
if hoja==1 .or. (!prdev .and. prow()>55)
   if hoja>1
      eject
   endif
   TitGen()
   ? nNegrita("Listado de Vencimiento de Cheques Propios:"+dtoc(fec1)+"-"+dtoc(fec2))
   ? "Fecha de Emisi¢n:",date(),"                            Hoja N§",Str(Hoja++,4)
   ? Replicate("Ä",132)
endif
Return

**********
PROCEDURE totadeha

SAVE SCREEN TO palo
STORE 0 TO sumadebe,sumahaber,difiere,totdeudor,totacred,totdebe,tothabe,tomacuen,Cant
STORE date() TO fecha_1,fecha_2
STORE 0 TO Cant
hoja:=0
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
  if Condicion5()
     Select Tab_Caja
     DbSetOrder(3)
     DbSeek(Tab_Cta->Cuenta,.F.)
     While !Eof() .And. Cod_Cuenta==Tab_cta->cuenta
        Select Car_Caja
        DbSetOrder(3)
        DbSeek(Str(Tab_Caja->Codigo,3)+dtos(Fecha_1),.t.)
        While !Eof() .And. Codigo==Tab_Caja->Codigo .AND. Fecha<=fecha_2
           D+=Debe
           H+=Haber
           Skip
        Enddo
        Select Tab_Caja
        Skip
     Enddo
  endif
  Select Tab_Cta
  Skip
Enddo
xerror:= .f.
Select Car_caja
set order to 2
dbseek(dtos(fecha_1),.t.)
While !Eof() .and. fecha<=fecha_2
   if car_Caja->debe!=0 .or. car_Caja->haber!=0
      if !tab_caja->(cmpReturn(str(car_Caja->Codigo),,1,.f.))
         Error("Error en cuenta: "+str(car_Caja->Codigo),"Fecha:"+dtoc(car_Caja->fecha))
         xerror:= .t.
      else
         if !tab_cta->(cmpReturn(tab_caja->cod_cuenta,,1,.f.))
            Error("Error en cuenta: "+str(car_Caja->Codigo),"Fecha:"+dtoc(car_Caja->fecha))
            xerror:= .t.
         endif
      endif
   endif
   car_Caja->(dbSkip())
EndDo
if xerror
   Restore Screen From Palo
   return
endif
set order to 1
salcaja=d-h
Select Tab_Cta
Go Top
startprn(,1)
Titul()
If SalCaja<0
  ? "Saldo Caja                        ",Str_(-SalCaja,11,2),Str_(0,11,2)
Else
  ? "Saldo Caja                        ",Str_(0,11,2),Str_(SalCaja,11,2)
Endif
TTTDebe:=0
TTTHaber:=0
TTEsDebe:=0
TTEsHaber:=0
While !Eof()
  If Condicion5()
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
       DbSetOrder(3)
       DbSeek(Str(Tab_Caja->Codigo,3)+dtos(Fecha_1),.t.)
       While !Eof() .And. Codigo==Tab_Caja->Codigo .AND. Fecha<=fecha_2
          TDebe+=Debe
          THaber+=Haber
          TTDebe+=Debe
          TTHaber+=Haber
          TTTDebe+=Debe
          TTTHaber+=Haber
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
          If Prow()>55
             Eject
             Titul()
          Endif
          If Primer
             ?
             ? nNegrita(Tab_Cta->cuenta+"-"+Tab_Cta->concepto)
             ?
             Primer:=.F.
          Endif
          ? Str_(vCodigo,3),vConcepto,Str_(EsDebe,11,2),Str_(EsHaber,11,2)
          Datos:=.T.
       Endif
       Select Tab_Caja
       Skip
     Enddo
     If Datos
       ? "SubTotal:                         "
       If TEsHaber-TEsDebe<0
         ?? " "+Str_(TEsDebe-TEsHaber,11,2),Str_(0,11,2)
       Else
         ?? " "+Str_(0,11,2),Str_(TEsHaber-TEsDebe,11,2)
       Endif
       Datos:=.F.
     Endif
  EndIf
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
? "Total:                            ",Str(TTEsDebe,11,2),Str(TTEsHaber,11,2)
?
? Replicate("-",80)
?
eject
EndPrn()
Restore Screen From Palo
Return

***********

Function VerCuePri(Cuen)

Local Campos:={'{"Cuenta            ","C¢digo                  ","L",".T.         ","99"}',;
               '{"Concepto          ","Nombre de Cuenta        ","L",".T.         ","@!"}'}

Local Indices:={'{"C¢digo de Cuenta   ","CodCta"}'}

Return(!Empty(Ver(Campos,'Tab_Cta',Indices,'Cuenta','Concepto',Cuen,0,40,10,78)))

**********

Function Condicion5()

If Empty(Cant)
  Return(.T.)
Endif
If aScan(vCuenta,Tab_Cta->Cuenta)>0
  Return(.T.)
Else
  Return(.F.)
Endif

***********

PROCEDURE titul
TitGen(,"SALDOS TOTALES DE TESORERIA")
hoja++
? "Per¡odo Del :"+DTOC(fecha_1)+" Al "+DTOC(fecha_2)+Space(30)+"P g.N§:"+STR(hoja,2)
? "Fecha de emisi¢n:",Date()
? REPL("Ä",80)
? " CUENTAS / SUB-CUENTAS              Sdo.Deudor  Sdo.Acreed"
? REPL("Ä",80)
RETURN

**********

Function APropios()

Local Campos:={'{"NroCtaBan      ","M",".T.       ","AyuCuenta(NroCtaBan)"}',;
               '{"NroCheque      ","M",".T.       ","VerCheque()         "}',;
               '{"VtoCheque      ","M","PonFecha()",".T.                 "}',;
               '{"ImporteChe     ","M",".T.       ",".T.                 "}',;
               '{"Proveedor      ","M",".T.       ","AyuProve(Proveedor) "}',;
               '{"Nroop          ","M",".T.       ",".T.                 "}'}

Local Descris:={'{"CUENTA                   ","","@!"        }',;
                '{"CHEQUE                   ","","@!"        }',;
                '{"VENCIMIENTO              ","","99/99/9999"}',;
                '{"IMPORTE                  ","","999999.99" }',;
                '{"PROVEEDOR                ","","9999"      }',;
                '{"ORD.PAGO                 ","","9999"      }'}

Local Tabla:=Left(GetNomDbfAux("ASSDE"),8)

Local Controles:={.T.,.T.,.T.,.T.},Panta:=SaveScreen()

Cajas(7,20,9,60)
@ 8,21 Say PadC("Carga de Cheques Propios Emitidos",39)
Select Mae_Bank
Copy Stru To (Tabla)
Use (Tabla) Exclusive New
For F=1 To 30
  Append Blank
EndFor
Go Top
AbmInSitu(Campos,Descris,{},Controles,9,0,22,78)
Delete All For Empty(NroCheque) .Or. Empty(ImporteChe) .Or. Empty(VtoCheque)
Go Top
If Eof()
  Restore Screen From Panta
  Return
Endif
If Confirm("Confirma La Carga de Cheques",{"Si","No"})==1
  Go Top
  While !Eof()
    Select Tab_Banc
    DbSetOrder(1)
    DbSeek((Tabla)->NroCtaBan,.F.)
    ActuCaja(Tab_Banc->Tb_CodCaja,(Tabla)->VtoCheque,(Tabla)->ImporteChe,0,"CH.N§"+LTRIM((Tabla)->nrocheque)+"-"+Denomprov((Tabla)->Proveedor),(Tabla)->NroOp,0,.f.,.f.,(Tabla)->VtoCheque)
    Work()
    Select (Tabla)
    Skip
  Enddo
  Select (Tabla)
  use
  Select Mae_Bank
  Append From (Tabla)
Endif
Restore Screen From Panta
Return

**********
Function Denomprov(p)

Return(mae_prov->(cmpreturn(p,{|| mpr_denom },1,.f.)))

****************

Function VerCheque()
Local Actual
If !Empty(NroCheque)
  vNroCheque:=NroCheque
  Actual:=Recno()
  Locate For vNroCheque==NroCheque .and. Actual<>Recno()
  If Found()
    DbGoto(actual)
    Error("El n£mero de cheque ingresado","ya existe.","Verifique...!")
    Replace Nrocheque With ""
    Return(.f.)
  Endif
  DbGoto(actual)
  Mae_Bank->(DbSetOrder(2))
  Mae_Bank->(DbSeek(vNroCheque,.f.))
  If Mae_Bank->(Found())
    While !Mae_Bank->(EoF()).and.vNroCheque==Mae_Bank->NroCheque
      iF NroCtaBan==Mae_Bank->NroCtaBan
        Error("El n£mero de cheque ingresado","ya existe.","Verifique...!")
        Replace Nrocheque with ""
        Return(.f.)
      EndIf
      Mae_Bank->(DbSkip())
    EndDo
  EndIf
EndIf
Return(.t.)

********************

Function Str_(V,N,D)
IfNil(@D,0)
Return If(Empty(V),Space(N),Str(V,N,D))

*********************
Function titgen(Eject,Subtit)
ifnil(@Eject,.t.)
if Eject
   @0,0 Say ''
EndIf
??Space(10)+nExpande(nNegrita(empresa))
?Space(26)+nExpande(nNegrita(empresa2))
?Replicate('Ä',80)
If Subtit<>Nil
  ?Nnegrita(Padc(Subtit,80))
  ?Replicate('Ä',80)
Endif
Return

*********
PROCEDURE letnum3

   PARAMETERS numero,decimales,long1,long2,long3,fi1,fi2,relleno
   PRIVATE i,fila
*  reng1 = TRIM(reng1) + ' '
*  IF reng1 = ' '
      reng1 ='RECIBI CONFORME LA SUMA DE PESOS:'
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
   While i > -1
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
   While AT('-',fila) < long1 .AND. AT('-',fila) > 0
      antgui = AT('-',fila)
      fila = SUBSTR(fila,1,antgui-1)+SUBSTR(fila,antgui+1,LEN(fila)-antgui)
   ENDDO
   i = long1
   letra    = SUBSTR(fila,long1,1)
   posletra = SUBSTR(fila,long1+1,1)
   While i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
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
      While AT('-',fila) < long2 .AND. AT('-',fila) > 0
         antgui = AT('-',fila)
         fila = SUBSTR(fila,1,antgui-1)+SUBSTR(fila,antgui+1,LEN(fila)-antgui)
      ENDDO
      i = long2
      letra    = SUBSTR(fila,long2,1)
      posletra = SUBSTR(fila,long2+1,1)
      While i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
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
      While AT('-',fila) < long3 .AND. AT('-',fila) > 0
         antgui = AT('-',fila)
         fila = SUBSTR(fila,1,antgui-1)+SUBSTR(fila,antgui+1,LEN(fila)-antgui)
      ENDDO
      i = long3
      letra    = SUBSTR(fila,long3,1)
      posletra = SUBSTR(fila,long3+1,1)
      While i>antgui .AND. letra<>' ' .AND. letra<>relleno .AND. letra<>'-' .AND. posletra<>' ' .AND. posletra<>relleno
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

*********************
FUNCTION imprimeop(comoimp)

NOMBRE=LEFT(CHE2,8)
NOMBRE1=LEFT(CHE1,8)
if comoimp=='NO'
    startprn(.t.,1)
else
    startprn(.f.,1)
endif
vuelta=0
While vuelta#2
  Titgen(.f.,"ORDEN DE PAGO POR CAJA")
  ? "Sres.:"+" "+firmas+Space(34)
  ??"N§ O.P.:"+STR(nro_op->numero,5)
  ?"Concepto del pago :"+" "+descripc+Space(11)
  ??"C¢rdoba, "+DTOC(fech)
  ? REPL("Ä",80)
  ?" Fecha      N£mero              Comprobante                     Importe Pagado "
  ? REPL("Ä",80)
  STORE 0 TO totimp,totprop,totterce,totefect,totgira
  SELE ord_pag
  SET ORDER TO 1
  SEEK STR(nro_op->numero+1,5)
  desctot:=0
  ? DTOC(feccomp)
  ??Space(5)+numcom
  ??Space(07)+tipocom
  ??Space(15)+Str(imabcl,15,2)
  ?
  ?"Abonado con :"
  DO CASE
    CASE (tbonos<>0.OR.TCONTADO<>0) .AND. TCHEQUEP=0 .AND. TCHEQUET=0
      ?CHR(15)+CHR(14)+"EFECTIVO."+CHR(20)+CHR(18)
    CASE TCONTADO=0 .AND. TCHEQUEP<>0 .AND. TCHEQUET=0
      ?CHR(15)+CHR(14)+"CHEQUES PROPIOS"+CHR(20)+CHR(18)
    CASE TCONTADO=0 .AND. TCHEQUEP=0 .AND. TCHEQUET<>0
      ?CHR(15)+CHR(14)+"CHEQUES DE TERCEROS"+CHR(20)+CHR(18)
    CASE TCONTADO=0 .AND. TCHEQUEP<>0 .AND. TCHEQUET<>0
      ?CHR(15)+CHR(14)+"CHEQUES PROPIOS Y DE TERCEROS"+CHR(20)+CHR(18)
    CASE (TBONOS<>0.OR.TCONTADO<>0) .AND. TCHEQUEP<>0
      ?CHR(15)+CHR(14)+"EFECTIVO + CHEQUES PROPIOS"+CHR(20)+CHR(18)
    CASE TCONTADO<>0 .AND. TCHEQUET<>0
      ?CHR(15)+CHR(14)+"EFECTIVO + CHEQUES DE TERCEROS"+CHR(20)+CHR(18)
    CASE TCONTADO<>0 .AND. TCHEQUET<>0 .AND. TCHEQUEP<>0
      ?CHR(15)+CHR(14)+"EFECTIVO + CHEQUES PROPIOS Y DE TERCEROS"+CHR(20)+CHR(18)
  ENDCASE
  ?
  ?Space(38)+REPL("Ä",42)
  ?Space(44)+"Firma, Documento y Aclaraci¢n"
  ?
  letnum3(TOTIMABCL,2,76,76,76,PROW()+1,PROW()+2,"*")
  IF tchequep+tchequet<>0
    ?"N§ CHEQUE       DENOMINACION BANCO          VENCIMIENTO     PROPIOS   DE 3ros."
    ? REPL("Ä",80)
  ELSE
    ?REPLI("-",79)
  ENDIF
  SELE (nombre)
  GO TOP
  While !EOF()
    If !EMPTY(NROCHEQUE)
      ? nrocheque
      ctabanco=nrocuenta
      SELE tab_banc
      SET ORDER TO 1
      SEEK ctabanco
      ??Space(6)+tb_denom
      SELE (NOMBRE)
      ??Space(5)+DTOC(vtocheque)
      ??Space(3)+Str(importe_ch,15,2)
    Endif
    SKIP
  ENDDO
  SELE (NOMBRE1)
  GO TOP
  While !Eof()
    IF !EMPTY(nrocheque)
      ? nrocheque
      ctabanco=codbanco
      SELE bancos
      SET ORDER TO 1
      SEEK ctabanco
      ?? denombanco
      SELE (Nombre1)
      ?? DTOC(vtocheque)
      ?? Str(importe_ch,15,2)
    Endif
    SKIP
  ENDDO
  totgira=tcontado+tchequep+tchequet+tbonos
  ? REPLI("Ä",80)
  ? "TOTAL CH./PROPIOS ............................................:"
  ??Space(7)+Str(tchequep,15,2)
  ? "TOTAL CH./DE TERCEROS ........................................:"
  ??Space(7)+Str(tchequet,15,2)
  ? "TOTAL EFECTIVO ...............................................:"
  ??Space(7)+Str(tcontado,15,2)
  ? "TOTAL BONOS CECOR ............................................:"
  ??Space(7)+Str(tbonos,15,2)
  ? "TOTAL PAGADO .................................................:"
  ??Space(7)+Str(totgira,15,2)
  ?
  ?
  ?Space(12)+"              CONFECCIONO          AUTORIZO  "
  ?
  ?
  ?
  ?
  ?
  vuelta=vuelta+1
ENDDO
eject
if comoimp=='NO'
    endprn(,,,,,,.t.)
ELSE
    endprn()
endif
RETURN


***********
Function CargaAsiento()
local scr:= saveScreen(),aAsi:= {}
fec1:= fec2:= date()
ejer:= space(3)
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get fec1 valid !empty(fec1)
   @ 7,6 Say "      hasta:" get fec2 valid fec2>=fec1
   @ 8,6 Say "Ejerc. N§..:" get ejer valid MAE_EMP->(CmpReturn(ejer,,1,.f.))
   read
   if lastkey()==27
      exit
   endif
   //ALERTAR SOBRE ASIENTOS REGISTRADOS
   For xFec:= fec1 to fec2
      ok:= .f.
      if MAE_DIAR->(CMPRETURN(ejer+dtos(Xfec),,2,.f.))
         Error("Atencion","Existen asientos registrados","en el dia:"+dtoc(xfec))
         if confirm("Grabo el dia "+dtoc(xfec)+"?",{"No","Si"})==2
            ok:= .t.
         endif
      else
         ok:= .t.
      endif
      if ok
         select mae_cuen
         set order to 1 //ejer+cuenta
         select car_caja
         set order to 2
         dbSeek(dtos(xfec),.f.)
         aAsi:= {}
         xsaldo:= 0
         While !Eof() .and. fecha==xfec
            if debe+haber<>0 .and. codigo<>0
               if tab_caja->(cmpReturn(str(car_Caja->Codigo),,1,.f.)) .and. !Empty(Tab_Caja->contab)
                  if mae_cuen->(dbSeek(ejer+tab_caja->contab,.f.))
                     xpos:= aScan(aAsi,{|x| x[1] == mae_cuen->mc_codigo })
                     if xpos==0
                        aAdd(aAsi,{mae_cuen->mc_codigo,0,0})
                        xpos:= len(aAsi)
                     endif
                     aAsi[xpos,2]+= debe
                     aAsi[xpos,3]+= haber
                     xsaldo+= debe-haber
                  else
                     error("error en cuenta",allTrim(str(car_caja->codigo)),dtoc(xfec))
                     restore Screen From Scr
                     return
                  endif
               else
                  error("error en cuenta",allTrim(str(car_caja->codigo)),dtoc(xfec))
                  restore Screen From Scr
                  return
               endif
            endif
            skip
         enddo
         if xsaldo>0
            aAdd(aAsi,{"01.01.01.01.00.00",0,xsaldo})
         endif
         if xsaldo<0
            aAdd(aAsi,{"01.01.01.01.00.00",abs(xsaldo),0})
         endif
         aAsi:= aSort(aAsi,,,{|x,y| x[1] > y[1]})
         asien:= 0 //ver
         if len(aAsi)>0
            mae_emp->(nrlock())
            MAE_EMP->EM_ASIENTO := mae_emp->EM_ASIENTO+1
            ASIEN=mae_emp->EM_ASIENTO
            expli:= "PLANILLA DE CAJA "+DTOC(XFEC)
            For I:= 1 to len(aAsi)
               if aAsi[i,3]<>0
                  //grabo asiento
                  mae_diar->(NDBAPPEND())
                  mae_diar->MD_EMPRE   := ejer
                  mae_diar->MD_ASIENTO := ASIEN
                  mae_diar->MD_FECHA   := xfec
                  mae_diar->MD_CUENTA  := aAsi[i,1]
                  mae_diar->MD_DEBE    := aAsi[i,3]
                  mae_diar->MD_HABER   := 0
                  mae_diar->MD_EXPLICA := EXPLI
               endif
            EndFor
            For I:= 1 to len(aAsi)
               if aAsi[i,2]<>0
                  //grabo asiento
                  mae_diar->(NDBAPPEND())
                  mae_diar->MD_EMPRE   := ejer
                  mae_diar->MD_ASIENTO := ASIEN
                  mae_diar->MD_FECHA   := xfec
                  mae_diar->MD_CUENTA  := aAsi[i,1]
                  mae_diar->MD_DEBE    := 0
                  mae_diar->MD_HABER   := aAsi[i,2]
                  mae_diar->MD_EXPLICA := EXPLI
               endif
            EndFor
            dbUnLockAll()
            dbCommitAll()
         EndIf
      EndIf
   EndFor
enddo
restore Screen From Scr
return

//clientes
******************
Function AyuCliCarga(x,TITU,Fila,Columna)
local rta:= AyuCli(@x)
if titu=="Cliente"
   field->cliente:= x
else
   field->cli2:= x
endif
if !rta
   rta:= Carga_cli(@X,TITU)
   if titu=="Cliente"
      field->cliente:= x
   else
      field->cli2:= x
   endif
endif
Return rta

Function AyuCli(x)
local rta
if Empty(x)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      x:= MAE_CLI->CODIGO
      _UltDni:= x
      return .t.
   else
      return .f.
   endif
endif
rta:= mae_cli->(cmpReturn(x,,1,.f.))
_ultdni:= x
return rta


************************
Function Modi_Cli(x,TITU)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dBarrio:= 0
Local dDomicilio:= SPACE(20)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dLocalidad:= Space(20)
Local dTipoDoc:= 0
Local dSexo:= " "
if empty(x)
   Return .f.
endif
if !mae_cli->(cmpReturn(X,,1,.f.))
   Return .f.
endif
dNombre:= mae_cli->nombre
dBarrio:= mae_cli->barrio
dDomicilio:= mae_cli->domicilio
dCodPost:= mae_cli->codpost
dTelefono:= mae_cli->Telefono
dLocalidad:= mae_cli->Localidad
dEmpleo:= mae_cli->EmpreCod
dSexo:= mae_cli->SEXO
dTipoDoc:= mae_cli->TIPODOC
nRecu(10,10,20,70)
@ 10,12 Say Titu color nGetColor(6)
@ 11,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@ 12,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
Read
if LastKey()!=27 .and. Confirm("CONFIRMA DATOS?",{"SI","NO"})==1
   mae_cli->(nRlock())
   replace mae_cli->codigo     with X
   replace mae_cli->nombre     with dNombre
   mae_Cli->(ndbunlock())
   mae_cli->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

************************
Function Carga_Cli(x,titu)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dBarrio:= 0
Local dDomicilio:= SPACE(20)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dLocalidad:= Space(20)
Local dEmpleo:= 0
Local dTipoDoc:= 3
Local dSexo:= " "
if !empty(x)
   if mae_cli->(cmpReturn(X,,1,.f.)) .and. x<>999
      Return Modi_cli(@x,TITU)
   endif
else
   Return .f.
endif
nRecu(10,10,20,70)
@ 10,12 Say Titu color nGetColor(6)
@ 11,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@ 12,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
Read
if (LastKey()!=27 .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1)
   if x==999
      numauto->(nrlock())
      x:= numauto->numero+1
      numauto->numero++
      numauto->(ndbunlock())
   endif
   mae_cli->(ndbAppend())
   replace mae_cli->codigo     with X
   replace mae_cli->nombre     with dNombre
   mae_Cli->(ndbunlock())
   mae_cli->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

Function asiMovBco(xnota,xctaban,fec,xde,xha,xid,xvto,xconf,xcta2,xiva,xretgan,xivaadi)
Local nInterno:= 0
Local xcta:= val(tab_Banc->(cmpreturn(xctaban,{|| TB_CODCAJA},1,.f.)))
ifnil(@xiva,0)
nInterno:= ActRecurso(46)
xInterno:= ActRecurso(47)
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
Return nInterno

FUNCTION xActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
local ca:= select()
if !(codi==0 .or. de+ha==0)
   ifnil(@mNro_Op,0)
   ifnil(@mNro_Rec,0)
   ActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
   select (ca)
endif
return nil

Function ActRecurso(x,lpt,tprn)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= pLaser,tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
