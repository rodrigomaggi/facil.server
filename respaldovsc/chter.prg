#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

FACIL:= "F:\SISTEMA\FACIL\"

SET SCORE OFF
SET WRAP ON
SET DATE FRENCH
SET DELETE ON
CarRed(.F.)

   if alltrim(upper(netname()))=="WS8"
      pRecibos:= "LPT1"
   else
      pRecibos:= "LPT4"
   endif
   if alltrim(upper(netname()))=="WS7"
      pRecLeg:= "LPT2"
      pFacturas:= "LPT1"
   else
      pRecLeg:= "LPT5"
      pFacturas:= "LPT6"
   endif
   if alltrim(upper(netname()))=="WS4"
      pLaser:= "LPT7"
      pContinuos:= "LPT1"
   else
      pLaser:= "LPT7"
      pContinuos:= "LPT7"
   endif
   if alltrim(upper(netname()))=="WS10"
      prnDef("LPT1")
   else
      prnDef(pLaser)
   endif

CtaAntiPrv:= C_Fijas->AntiPrv
CtaChqTer := C_Fijas->ChqTer
CtaChqDev := C_Fijas->ChqDev
RetIBRPrv := C_Fijas->IBrPrv
codbonos  := C_Fijas->bonos
__CTACHQTER:= 0
Close Data
Colores()
borraAux()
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

        SELE 1
        nUSE("cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop","cheq_te1"},.T.)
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
        nUSE("car_caja",{"codcaj","feccaj","cofecaj","caja_op","caja_rc","Car_Caj1"},.T.)
        SELE 13
        nUSE("tot_caja",{"fectot"},.T.)
        SELE 14
        nUSE("tot_ineg",{"totcoin"},.T.)
        Sele 15
        // no usar
        DO chequester
        close database
Restore Screen From Buf
Return

**********

PROCEDURE chequester

Local Buf:=SaveScreen()

DO WHILE .T.
    Restore Screen From Buf
    pc1= 1
    DO nrecu WITH 09,60,17,77
    @ 11,62 PROMPT ' CONSULTA     '
    @ 12,62 PROMPT ' LISTADOS     '
    @ 13,62 PROMPT ' MODIFICACION '
    @ 14,62 PROMPT ' NUEVO        '
    MENU TO pc1
    IF LASTKEY()=27
        close database
        Restore Screen From Buf
        EXIT
    ENDIF
    DO CASE
        CASE pc1= 1
            cons=1
            armado()
            cons=0
        CASE pc1= 2
            list=1
            armado1()
            list=0
        CASE pc1= 3
            abmcheqter()
        CASE pc1= 4
            lstCheq()
    ENDCASE
ENDDO
Restore Screen From Buf
RETURN

Function abmcheqter()
local scr:=savescreen()
Local aDatos:= {}, aIndices:= {}
Local campos:={},descris:={},indices:={}
local control:={".f.",".f.",".T.",".T."}
local aKey:= {}

cl1:= "Cliente"
cl2:= "Librador"

aAdd(aKey,{"LIMITE:","F5",K_F5,"LIMIT()"})

aAdd(campos,'{"CLIENTE"        ,"M"  ,".T.","AyuCliCarga(Cliente,cl1,24,1)"}')
aAdd(campos,'{"CLI2"           ,"M"  ,".T.","AyuCliCarga(Cli2,cl2,24,1)   "}')
aAdd(campos,'{"CODBANCO"       ,"M"  ,".F.",".F."}')
aAdd(campos,'{"NROCHEQUE"      ,"M"  ,".F.",".F."}')
aAdd(campos,'{"VTOCHEQUE"      ,"M"  ,".T.",".T."}')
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
set index to cheq,ctefec,vencimto,egresoch,fechacar,opop,cheq_te1
set filter to empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta)
set order to 1
dbgotop()
cheq_Ter->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1,,,,aKey,,"COTIZACION DE CHEQUES",xbloq))
set index to ctefec,cheq,vencimto,egresoch,fechacar,opop,cheq_te1
set filter to
cheq_ter->(dbcommit())
Restore Screen From scr

Return

**********

PROCEDURE armado

Local Buf:=SaveScreen(0,0,MaxRow(),MaxCol())

paso=0
cond=" "
@ 14,59 CLEAR TO 20,75
DO nrecu WITH 14,59,20,75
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
            clifec()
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

**********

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

**********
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

**********
PROCEDURE porvto

SAVE SCREEN TO panta600
DO WHILE .T.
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

**********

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
DO WHILE .T.
    pca2=1
    @ 09,42 CLEAR TO 19,58
    DO nrecu WITH 09,42,21,58
    @ 10,44 PROMPT ' FEC. CARGA  '
    @ 11,44 PROMPT ' POR CHEQUES '
    @ 12,44 PROMPT ' VENCIMIENTO '
    @ 13,44 PROMPT ' PORT./PPIOS '
    @ 14,44 PROMPT ' POR EGRESOS '
    @ 15,44 PROMPT ' DEPOSITOS   '
    @ 16,44 PROMPT ' VENC.TOTALES'
    @ 17,44 PROMPT ' DEVOLUCIONES'
    @ 18,44 PROMPT ' CLIENTES C/U'
    @ 19,44 PROMPT ' CLIENTES TOT'
    MENU TO pca2
    IF LASTKEY()=27
        EXIT
    ENDIF
    DO CASE
        CASE pca2=6
            DO LISTADEP
            LOOP
       CASE pca2=7
            DO LISTAVENCI
            LOOP
       CASE pca2=8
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
            DO nrecu WITH 10,50,16,67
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
        CASE pca2=9
            LISTACLI()
        CASE pca2=10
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
    startprn(,1)
    HOJA=1
    REN=80
    DO WHILE !EOF() .AND. EGRESO_CHE<=FEC2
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
    ?
    ?  " TOTALES:                                          ",TRANSFORM(TOTAL,"@E 999,999.99")
    ?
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


**********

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
  startprn(,1)
  IF !EOF()
    HOJA=1
    REN=80
    FEC2=VTOCHEQUE
    DO WHILE !EOF() .AND. VTOCHEQUE<=FEC3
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
  ? REplicate("Ä",80)
  ?
  ?  " TOTALES GENERAL :                                 ",TRANSFORM(TOTAL,"@E 999,999.99")
  ?
  ? REplicate("Ä",80)
  EJECT
  ENDPRN()
ENDDO

**********

PROCEDURE LISTADEVO

SAVE SCREEN TO BUF6
@ 14,35 CLEAR TO 19,79
@ 14,35 TO 18,79 DOUBLE
DO WHILE .T.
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
  ?  " TOTALES GENERAL :                                 ",TRANSFORM(TOTAL,"@E 999,999.99")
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
startprn(,1)
encabeza()
detalle()
endprn()
@ 17,40 CLEAR TO 21,70
RETURN

**********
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
            __nombre=NOMBRE
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            @ linea,00 SAY CHR(15) + STR(cli) +" "+ __nombre + SPACE(2) + nrocheque + SPACE(5) + banco + " " + nomban + SPACE(5) + DTOC(vtocheque) + SPACE(8) + cond_cheq + SPACE(8) + nrorecibo + SPACE(3) + nrofactura + SPACE(4) + STR(importe_ch) + CHR(18)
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
            __nombre=NOMBRE
            SELE 4
            SEEK banco
            nomban=denombanco
            SELE 1
            @ linea,00 SAY CHR(15) + STR(cli) +" "+ __nombre + SPACE(2) + nrocheque + SPACE(5) + banco + " " + nomban + SPACE(5) + DTOC(vtocheque) + SPACE(8) + cond_cheq + SPACE(8) + nrorecibo + SPACE(3) + nrofactura + SPACE(4) + STR(importe_ch) + CHR(18)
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
            @ linea,00 SAY CHR(15)+nrocheque+SPACE(6)+banco+" "+nomban+SPACE(6)+DTOC(vtocheque)+SPACE(6)+cond_cheq+SPACE(8)+STR(importe_ch)+SPACE(12)+depos_cta+SPACE(6)+nompro+SPACE(5)+DTOC(egreso_che)+CHR(18)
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

**********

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
    startprn(,1)
    HOJA=1
    REN=80
    DO WHILE !EOF() .AND. CLIENTE==CLIE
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
    ? REplicate("Ä",80)
    ?
    ?  " TOTALES:                                          ",TRANSFORM(TOTAL,"@E 999,999.99")
    ?
    ? REplicate("Ä",80)
    EJECT
    ENDPRN()
  ENDIF
ENDDO
**********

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
    startprn(,1)
    HOJA=1
    REN=80
    DO WHILE !EOF()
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
        ? STR(CLIANT,8),MAE_CLI->NOMBRE,TRANSFORM(TOTP,"999,999.99")+" "+TRANSFORM(TOTT,"999,999.99")+" "+TRANSFORM(DOC,"999,999.99")+" "+TRANSFORM(TOTP+TOTT,"999,999.99")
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
  ? SPACE(28),TRANSFORM(TTOTP,"9,999,999.99")+" "+TRANSFORM(TTOTT,"9,999,999.99")+" "+TRANSFORM(TDOC,"9,999,999.99")+" "+TRANSFORM(TTOTP+TTOTT,"9,999,999.99")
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
***************************************************************************

PROCEDURE BLANDA

PARAMETERS X,Y,W,Z,ZCAMPOS,DESCRI77,DOS,TIT
 SAVE SCREEN TO PADO2
 SET SOFTSEEK ON
 SIGO=.T.
 busca=""
 ENCO="NO"
 RELE=0
 DO WHILE SIGO
   DO nRECU WITH X,Y,W,Z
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

Function Est()

If Dev_Che
  Return(" (Dev) ")
Else
  Return("  OK   ")
Endif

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

**********

Function VerCliente(NumCli)

Local Campos:={'{"Codigo   ","Documento   ","L",".T.   ","99999999"}',;
               '{"Nombre   ","Nombre      ","L",".T.   ","@!"      }'}

Local Indices:={'{"Documento    ","Mae_Cli1"}',;
                '{"Nombre       ","Mae_Cli2"}'}

Keyboard(Chr(K_F2))
Return(!Empty(Ver(Campos,'Mae_Cli',Indices,'Codigo','Nombre',NumCli,4,20,13,78)))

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
    //? "Total de Operaciones en este Vencimiento : "+TRANSFORM(total,"@E 9,999,999.99")
    ? "Total sin egresar                        : "+TRANSFORM(total1,"@E 9,999,999.99")
    //? "Total egresado                           : "+TRANSFORM(total2,"@E 9,999,999.99")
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
    //? "Total de Operaciones en este Vencimiento : "+TRANSFORM(total,"@E 9,999,999.99")
    ? "Total sin egresar                        : "+TRANSFORM(total1,"@E 9,999,999.99")
    //? "Total egresado                           : "+TRANSFORM(total2,"@E 9,999,999.99")
    ?
    ?
OtherWise
    ?
    ?
    //? "Total de Operaciones : "+TRANSFORM(total,"@E 9,999,999.99")
    ? "Total sin egresar    : "+TRANSFORM(total1,"@E 9,999,999.99")
    //? "Total egresado       : "+TRANSFORM(total2,"@E 9,999,999.99")
    ?
    ?
EndCase
? Chr(18)+Replicate("Ä",132)
Eject
ENDPRN()
RETURN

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

*****************
Procedure LstCheq()
xfec1:= date()
xfec2:= date()
lOrden:= {"VENCIMIENTO","EGRESO","CARGA","DEVUELTOS"}
xOrden:= 1
lCartera:= {"EN CARTERA","EGRESADOS","AMBOS"}
xCartera:= 1
lRecu:= .f.
lObs:= .f.
While .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Fecha desde:" get xFec1
   @ 7,6 Say "      hasta:" get xFec2 Valid xFec2>=xFec1
   @ 8,18,11,42 Get xOrden   LISTBOX lOrden   CAPTION "Orden por:" ;
                Valid {|| x:= xOrden==1 .or. xOrden==3,xCartera:= if(x,xCartera,2),.t.}
   @12,18,15,42 Get xCartera LISTBOX lCartera CAPTION "Condicion:" ;
                When {|| x:= xOrden==1 .or. xOrden==3,xCartera:= if(x,xCartera,2),x}
   @16,6 Say "Inc.Ch.Recup." Get lRecu CHECKBOX STYLE "[X ]" When xOrden==4
   @17,6 Say "Con Obs.:" Get lObs CHECKBOX STYLE "[X ]"
   Read
   if lastkey()==27
      exit
   endif
   h:= 1
   tit1:= ""
   tit2:= ""
   startprn(,1)
   select cheq_ter
   //case de orden y bucle
   do case
   case xOrden==1
      dbSetOrder("VENCIMTO")
      dbSeek(dtos(xFec1),.t.)
      bBlo:= {|| VTOCHEQUE <= xFec2}
      tit2:= "POR VENCIMIENTO"
   case xOrden==2
      dbSetOrder("EGRESOCH")
      dbSeek(dtos(xFec1),.t.)
      bBlo:= {|| EGRESO_CHE <= xFec2}
      tit2:= "POR EGRESO"
   case xOrden==3
      dbSetOrder("FECHACAR")
      dbSeek(dtos(xFec1),.t.)
      bBlo:= {|| FECHACARGA <= xFec2}
      tit2:= "POR FECHA DE CARGA"
   case xOrden==4
      dbSetOrder("VENCIMTO")
      bBlo:= {|| .t.}
      IF lRecu
         tit2:= "CH.DEVUELTOS (todos)"
         set filter to dev_fecin>=xfec1 .and. dev_fecin<=xfec2
      else
         tit2:= "CH.DEVUELTOS (sin recuperar)"
         set filter to dev_fecin>=xfec1 .and. dev_fecin<=xfec2 .and. empty(dev_fecout)
      endif
      dbGoTop()
   endcase
   do case
   Case xCartera==1
      ifBlo:= {|| Empty(EGRESO_CHE)}
      tit1:= "CHEQUES EN CARTERA"
   Case xCartera==2
      ifBlo:= {|| !Empty(EGRESO_CHE)}
      tit1:= "CHEQUES EGRESADOS"
   Case xCartera==3
      ifBlo:= {|| .t.}
      tit1:= ""
   EndCase
   if lObs
      ifBlo2:= {|| lTieneObs }
      tit2+= " (Solo cheques con problemas)"
   else
      ifBlo2:= {|| .t. }
   endif
   While !Eof() .and. eval(bBlo)
      if Eval(ifBlo)
         Cli:= ""
         Lib:= ""
         lTieneObs:= TieneObs(@Cli,@Lib)
         if Eval(ifBlo2)
            TituLst(@h,tit1,tit2,xfec1,xfec2)
            setComp(.t.)
            ? nrocheque,codbanco,est(),vtocheque,importe_ch,fechacarga,depos_cta,egreso_che,""
            xxcol:= pcol()
            ?? cli
            if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
               ? space(xxcol)+Lib
            endif
            if cheq_ter->nro_op<>0
               opago->(dbSeek(cheq_ter->nro_op,.t.))
               ? space(xxcol)+"OP: "+str(cheq_ter->nro_op)+" "
               ?? AllTrim(opago->firma),AllTrim(opago->detalle)
            endif
            setComp(.f.)
         endif
      endif
      dbSkip()
      work()
   Enddo
   Set Filter To
   Eject
   EndPrn()
EndDo
Return

Function TituLst(h,tit1,tit2,f1,f2)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Listado de Cheques de Terceros:          Hoja N§",Str(h++,3)
   ? nNegrita(tit1)
   ? nNegrita(tit2)
   ? "Periodo:",F1,F2
   ? Replicate("Ä",80)
   setComp(.t.)
   ? "CHEQUE     BCO ESTADO   VENCIM.   IMPORTE  F.CARGA     EGRESO      CLIENTE/LIBRADOR/PROVEEDOR"
   setComp(.f.)
   ? Replicate("Ä",80)
endif
Return

Function TieneObs(Cli,Lib)
Local lRta
lRta:= .f.
Cli:= cliente()
if !empty(mae_cli->obsche)
   lRta:= .t.
endif
if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
   Lib:= librador()
   if !empty(mae_cli->obsche)
      lRta:= .t.
   endif
endif
Return lRta
