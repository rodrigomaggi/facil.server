#INCLUDE "print.ch"
Procedure lstlibro()
PUBLIC CLIPPER,menp,menc,lib17,fila,busca,busca1,auxi,auxintx,asi1,asi2,fec1,fec2,opcion2,j
SAVE SCREEN TO lib17
DO WHILE .T.
   menc=1
    @ 10,46 TO 13,63
    @ 11,47 prompt '   POR FECHA    ' mess ''
    @ 12,47 prompt '  POR ASIENTO   ' mess  ''
   MENU TO menc
   IF LASTKEY()=27
      EXIT
   ENDIF
   IF menc=1
      DIARFEC()
   ELSE
      DIARAS()
   ENDIF
ENDDO
RESTORE SCREEN FROM lib17
RETURN
************************************************
PROCEDURE DIARAS

SAVE SCREEN TO dia1
STORE 0 TO asi1,asi2
@ 15,15 CLEAR TO 18,36
@ 15,15 TO 18,36 double
@ 16,16 SAY "DESDE ...: " GET asi1 PICT "9999999"
@ 17,16 SAY "HASTA ...: " GET asi2 PICT "9999999"
READ
IF LASTKEY()=27
  RESTORE SCREEN FROM lib17
  RETURN
ENDIF
SELE mae_diar
SET ORDER TO 1
DBSEEK(COD_EMPRE+STR(ASI1,7),.T.)
IF EOF() .OR. md_asiento>asi2 .OR. md_asiento<asi1
  error(str(md_asiento),'ASIENTOS NO VALIDOS','VERIFIQUE')
  RESTORE SCREEN FROM lib17
  RETURN
ENDIF
STORE 0 TO sumade,sumaha
hoja:=1
startprn(,1)
enclis()
DO WHILE md_empre=cod_empre .and. md_asiento<= asi2 .AND. !EOF()
    @ fila,0 SAY replic("-",35)+" "+alltrim(str(md_asiento,7))+"  "+repl("-",35)
    fila=fila+1
    numero=md_asiento
    sen=.t.
    DO WHILE md_asiento=numero
        SELE mae_cuen
        SET ORDER TO 1
        SEEK cod_empre+mae_diar->md_cuenta
        IF mae_diar->md_debe#0
            if sen
              @ fila,02 SAY dtoc(mae_diar->md_fecha)
              sen=.f.
            endif
            @ fila,12 SAY mc_denom
            @ fila,49 SAY mae_diar->md_debe PICT "999999999.99"
            sumade=sumade+mae_diar->md_debe
        ELSE
            SELE mae_cuen
            SET ORDER TO 1
            SEEK cod_empre+mae_diar->md_cuenta
            @ fila,22 SAY "a " + mc_denom
            @ fila,61 SAY mae_diar->md_haber PICT "999999999.99"
            sumaha=sumaha+mae_diar->md_haber
        ENDIF
        fila=fila+1
        explica=mae_diar->md_explica
        IF FILA>60
          EJECT
          ENCLIS()
        ENDIF
        SELE mae_diar
        SET ORDER TO 1
        SKIP
    ENDDO
    @ fila,00 SAY explica
    fila=fila+1
ENDDO
@ fila,00 SAY REPLICATE(CHR(196),75)
fila=fila+1
@ fila,01 SAY "TOTALES:"
@ fila,49 SAY sumade PICT "999999999.99"
@ fila,61 SAY sumaha PICT "999999999.99"
EJECT
endprn()
RESTORE SCREEN FROM lib17
RETURN

**********************************************************
PROCEDURE DIARFEC
SAVE SCREEN TO dia1
STORE date() TO fec1,fec2,fechant
@ 15,15 CLEAR TO 18,36
@ 15,15 TO 18,36 double
@ 16,16 SAY "DESDE ...: " GET fec1
@ 17,16 SAY "HASTA ...: " GET fec2
READ
IF LASTKEY()=27
  RESTORE SCREEN FROM lib17
  RETURN
ENDIF
SELE mae_diar
SET ORDER TO 2
DBSEEK (COD_EMPRE+DTOS(fec1),.T.)
IF EOF() .OR. md_fecha>fec2 .OR. md_fecha<fec1
   error('FECHA DE COMIENZO','NO VALIDA','VERIFIQUE')
   RESTORE SCREEN FROM lib17
   RETURN
ENDIF
STORE 0 TO sumade,sumaha
startprn(,1)
hoja=1
enclis()
DO WHILE md_empre=cod_empre .and. md_fecha<= fec2 .AND. !EOF()
  @ fila,0 SAY replic("-",35)+" "+alltrim(str(md_asiento,7))+"  "+repl("-",35)
  fila=fila+1
  numero=md_asiento
  sen=.t.
  DO WHILE md_asiento=numero
    SELE mae_cuen
    SET ORDER TO 1
    SEEK cod_empre+mae_diar->md_cuenta
    IF mae_diar->md_debe#0
      if sen
        @ fila,02 SAY dtoc(mae_diar->md_fecha)
        sen=.f.
      endif
      @ fila,12 SAY mc_denom
      @ fila,49 SAY mae_diar->md_debe PICT "999999999.99"
      sumade=sumade+mae_diar->md_debe
    ELSE
      SELE mae_cuen
      SET ORDER TO 1
      SEEK cod_empre+mae_diar->md_cuenta
      @ fila,22 SAY "a " + mc_denom
      @ fila,61 SAY mae_diar->md_haber PICT "999999999.99"
      sumaha=sumaha+mae_diar->md_haber
    ENDIF
    fila=fila+1
    IF FILA>60
      EJECT
      ENCLIS()
    ENDIF
    explica=mae_diar->md_explica
    SELE mae_diar
    SET ORDER TO 2
    SKIP
  ENDDO
  @ fila,00 SAY explica
  fila=fila+1
ENDDO
@ fila,00 SAY REPLICATE(CHR(196),75)
fila=fila+1
@ fila,01 SAY "TOTALES:"
@ fila,49 SAY sumade PICT "999999999.99"
@ fila,61 SAY sumaha PICT "999999999.99"
EJECT
endprn()
RESTORE SCREEN FROM lib17
RETURN

*************************************************************
PROCEDURE enclis

? nExpande("          L I B R O   D I A R I O ")
If hoja=1
  IF MENC=1
    ? "               ASIENTOS DESDE : "+dtoc(fec1)+" al "+dtoc(fec2)
  ELSE
    ? "               ASIENTOS DESDE : "+Alltrim(str(asi1,7)) +" al "+Alltrim(str(asi2,7))
  ENDIF
EndIf
?If(hoja=1,nNegrita(EMPRESA),'    ')
If hoja=1
  Hoja++
EndIf
? repli("-",75)
? "    FECHA             CONCEPTO                     DEBE             HABER        "
? repli("-",75)
fila=7
RETURN

******************************
PROCEDURE libmay

SAVE SCREEN TO conta02
STORE SPACE(1) TO tecla
STORE 0 TO fila,hoja,saldo,totdebe,tothaber,saldo1
STORE SPACE(17) TO cuenta
STORE SPACE(3) TO caja
SEN=.F.
select 2
SET FILTER TO MC_IMPU=="S" .AND. MC_EMPRE==COD_EMPRE
STORE date() TO fecha1,fecha2
@ 15,15 TO 19,77 double
IF CODIGOS="N"
  @ 16,16 SAY "CUENTA N§:" GET cuenta PICT "@!" valid validcuenta()
ELSE
  @ 16,16 SAY "CUENTA N§:" GET caja PICT "@!" valid validcaja()
ENDIF
@ 17,16 SAY "DESDE ...:" GET fecha1
@ 18,16 SAY "HASTA ...:" GET fecha2
read
set filter to
if lastkey()=27
  restore screen from conta02
  return
endif
SELE 1
SET ORDER TO 3
DBSEEK(COD_EMPRE+CUENTA,.T.)
IF FOUND()
  STARTPRN(,1)
  DO WHILE md_empre=cod_empre .and. !EOF() .AND. MD_FECHA<FECHA1
    IF MD_CUENTA=CUENTA
      TOTDEBE=TOTDEBE+MD_DEBE
      TOTHABER=TOTHABER+MD_HABER
      SALDO=SALDO+MD_DEBE-MD_HABER
      SEN=.T.
    ENDIF
    SKIP
  ENDDO
  PAG=0
  DO WHILE !EOF() .AND. MD_FECHA<=FECHA2 .AND. MD_CUENTA=CUENTA
    PAG=PAG+1
    ENCAB()
    IF SEN
      ? SPACE(8)+"  "+"SALDO ANTERIOR              "+STR(TOTDEBE,12,2)+"  "+STR(TOTHABER,12,2)+"  "+STR(SALDO,12,2)
      SEN=.F.
    ENDIF
    DO WHILE FILA<60 .AND. !EOF() .AND. MD_FECHA<=FECHA2 .AND. MD_CUENTA=CUENTA
      IF MD_CUENTA=CUENTA
        TOTDEBE=TOTDEBE+MD_DEBE
        TOTHABER=TOTHABER+MD_HABER
        SALDO=SALDO+MD_DEBE-MD_HABER
        ? DTOC(MD_FECHA)+"  "+"ASIENTO NUMERO "+STR(MD_ASIENTO,7)+"      "+STR(MD_DEBE,12,2)+"  "+STR(MD_HABER,12,2)+"  "+STR(SALDO,12,2)
      ENDIF
      SKIP
    ENDDO
  ENDDO
  ? repli("=",80)
  ? SPACE(8)+"  "+"TOTALES                     "+STR(TOTDEBE,12,2)+"  "+STR(TOTHABER,12,2)+"  "+STR(SALDO,12,2)
  EJECT
  ENDPRN()
ELSE
  ERROR('CUENTA SIN MOVIMIENTO','VERIFIQUE')
ENDIF
restore screen from conta02
RETURN

******************************
procedure encab
   fila=8
   ? nExpande("           L I B R O   M A Y O R ")
   ? nNegrita("                  EMPRESA : "+EMPRESA)
   ? "                  REGISTRACIONES ENTRE EL "+DTOC(FECHA1)+" Y EL "+DTOC(FECHA2)
   ? "      "+space(50)+"HOJA Nro "+str(pag,2)
   ? "Cuenta: "+mae_cuen->mc_codigo+if(codigos="S"," ("+mae_cuen->mc_caja+") -"," "),nNegrita(mae_cuen->mc_denom)
   ? repli("=",80)
   ? "    FECHA             CONCEPTO              DEBE           HABER        SALDO "
   ? repli("=",80)
return

******************************
FUNCTION VALIDCUENTA
IF EMPTY(CUENTA) .AND. LASTKEY()=13
  SP:= "³"
  T:= "C¢digo            Cuenta              Imp"
  V:= "MC_CODIGO+SP+MC_DENOM+SP+MC_IMPU"
  Ayuda2(T,V,,'mae_cuen',2)
  CUENTA=mae_cuen->MC_CODIGO
ENDIF
RETURN(nexist(cod_empre+cuenta,'mae_cuen',1,16,45,'MC_Denom','Cuenta Inexistente',.f.))

******************************
FUNCTION VALIDCAJA
IF EMPTY(CAJA) .AND. LASTKEY()=13
  SP:= "³"
  T:= "C¢digo            Cuenta              Imp"
  V:= "MC_CAJA+SP+MC_DENOM+SP+MC_IMPU"
  Ayuda2(T,V,,'mae_cuen',2)
  CAJA=mae_cuen->MC_CAJA
  CUENTA=mae_cuen->MC_CODIGO
ENDIF
RETURN(nexist(cod_empre+caja,'mae_cuen',3,16,45,'MC_Denom','Cuenta Inexistente',.f.))

*********************************************************
PROCEDURE SUMAS
local pan1
save screen to pan1
declare tot[4]
auxiliar()
final()
if lastkey()<>27
  startprn(,1)
  pag=0
  for i=1 to 4
    tot[i]=0
  next
  select 6
  go top
  do while !eof()
    fila=6
    pag=pag+1
    ? nExpande("       BALANCE DE SUMAS Y SALDOS ")
    If pag=1
      ? nNegrita("                  EMPRESA : "+EMPRESA)
      ? "                REGISTRACIONES ENTRE EL "+DTOC(FECHA1)+" Y EL "+DTOC(FECHA2)
      fila=8
    EndIf
    ? "      "+space(50)+"HOJA Nro "+str(pag,2)
    setcomp(.t.)
    ? repli("=",120)
    if codigos="S"
      ? "      CODIGO         CAJA               CUENTA                     DEBE          HABER        SALDO DEBE   SALDO HABER"
    else
     ? "      CODIGO                              CUENTA                     DEBE          HABER        SALDO DEBE   SALDO HABER"
    endif
    ? repli("=",120)
    do while !eof() .and. fila<60
       if au_impu="S"
         fila=fila+1
         @ fila,01 say au_cuenta
         if codigos="S"
            @ fila,20 say "("+au_caja+")"
          endif
          @ fila,27 SAY au_nombre
          @ fila,65 say transform(au_debe,'@Z999999999.99')
          @ fila,78 say transform(au_haber,'@Z999999999.99')
          @ fila,91 say transform(au_salde,'@Z999999999.99')
          @ fila,104 say transform(au_salha,'@Z999999999.99')
          tot[1]=tot[1]+au_debe
          tot[2]=tot[2]+au_haber
          tot[3]=tot[3]+au_salde
          tot[4]=tot[4]+au_salha
       endif
       skip
    enddo
    fila=fila+2
    @ fila,30 say "TOTALES"
    @ fila,64 say transform(tot[1],'@Z999999999.99')
    @ fila,77 say transform(tot[2],'@Z999999999.99')
    @ fila,90 say transform(tot[3],'@Z999999999.99')
    @ fila,103 say transform(tot[4],'@Z999999999.99')
    eject
    setcomp(.f.)
  enddo
  endprn()
endif
select 6
dbclosearea()
ferase(auxi)
ferase(auxintx)
rest screen from pan1
return

************************************************************
PROCEDURE SALDOS
save screen to pantalla
declare nombre1[6],nombre2[6],total[6,3],Cont:= aFill(Array(6),0)
NIVEL=0
ni=0
CUENTA=""
jota=0
@ 13,45 to 17,57
@ 14,46 prompt '   TOTAL   ' mess ''
@ 15,46 prompt '  NIVELES  ' mess ''
@ 16,46 prompt '  ANEXOS   ' mess ''
menu to opcion2
do case
  case opcion2 = 0
    rest screen from pantalla
    return
  case opcion2 = 2
  @ 16,15 clear to 18,36
  @ 16,15 TO 18,36 double
  @ 17,16 SAY "NIVEL N§ : " GET ni PICT "9" valid ni>0 .and. ni<7
       read
       if lastkey()=27
         rest screen from pantalla
         return
       endif
  case opcion2 = 3
       Select 2
       SET FILTER TO MC_IMPU="S" .AND. MC_EMPRE==COD_EMPRE
       @ 15,15 clear to 17,77
       @ 15,15 TO 17,77
       @ 16,16 SAY "GRUPO N§: " GET cuenta PICT "@!" valid validcuenta()
       read
       if lastkey()=27
         rest screen from pantalla
         return
       endif
       niveles()
       Set filter to
endcase
auxiliar()
final()
if lastkey()<>27
  startprn(,1)
  select 6
  go top
  pag=0
  j=0
  jant=0
  do while !eof()
   fila=8
   pag=pag+1
   if opcion2=3
     ? nExpande("             ANEXOS")
   else
     ? nExpande("       BALANCE DE SUMAS Y SALDOS ")
   endif
   ? nNegrita("                  EMPRESA : "+EMPRESA)
   ? "                REGISTRACIONES ENTRE EL "+DTOC(FECHA1)+" Y EL "+DTOC(FECHA2)
   ? "      "+space(50)+"HOJA Nro "+str(pag,2)
   ? repli("=",75)
   ? "                 CUENTA                                 DEBE          HABER     "
   ? repli("=",75)
   pp=pepes1(au_cuenta)
   Cont[1]:=0
   do while !eof() .and. fila<60 .and. j=1
     total[1,1]=au_salde
     total[1,2]=au_salha
     total[1,3]=pp
     nombre1[1]=ALLTRIM(au_nombre)
     nombre2[1]=au_cuenta
     Cont[1]++
     proceso()
     Cont[2]:=0
     do while !eof() .and. fila<60 .and. j=2
       total[2,1]=au_salde
       total[2,2]=au_salha
       total[2,3]=pp
       nombre1[2]=ALLTRIM(au_nombre)
       nombre2[2]=au_cuenta
       Cont[2]++
       proceso()
       cont[3]:=0
       do while !eof() .and. fila<60 .and. j=3
         total[3,1]=au_salde
         total[3,2]=au_salha
         total[3,3]=pp
         nombre1[3]=ALLTRIM(au_nombre)
         nombre2[3]=au_cuenta
         cont[3]++
         proceso()
         cont[4]:=0
         do while !eof() .and. fila<60 .and. j=4
           total[4,1]=au_salde
           total[4,2]=au_salha
           total[4,3]=pp
           nombre1[4]=ALLTRIM(au_nombre)
           nombre2[4]=au_cuenta
           cont[4]++
           proceso()
           cont[5]:=0
           do while !eof() .and. fila<60 .and. j=5
             total[5,1]=au_salde
             total[5,2]=au_salha
             total[5,3]=pp
             nombre1[5]=ALLTRIM(au_nombre)
             nombre2[5]=au_cuenta
             cont[5]++
             proceso()
             cont[6]:=0
             do while !eof() .and. fila<60 .and. j=6
               cont[6]++
               proceso()
             enddo
             if Cont[6]>0 .and. condic1(nombre2[5])
                fila=fila+1
                if total[5,1]>0
                  totales=alltrim(transform(total[5,1],'@Z999999999.99'))
                else
                  totales=alltrim(transform(total[5,2],'@Z999999999.99'))
                endif
                @ fila,total[5,3] say "TOTAL "+alltrim(nombre1[5])+" : "+totales
             EndIf
           enddo
           if Cont[5]>0 .and. condic1(nombre2[4])
              fila=fila+1
                if total[4,1]>0
                  totales=alltrim(transform(total[4,1],'@Z999999999.99'))
                else
                  totales=alltrim(transform(total[4,2],'@Z999999999.99'))
                endif
                @ fila,total[4,3] say "TOTAL "+alltrim(nombre1[4])+" : "+totales
           endif
         enddo
         if Cont[4]>0 .and. condic1(nombre2[3])
            fila=fila+1
                if total[3,1]>0
                  totales=alltrim(transform(total[3,1],'@Z999999999.99'))
                else
                  totales=alltrim(transform(total[3,2],'@Z999999999.99'))
                endif
                @ fila,total[3,3] say "TOTAL "+alltrim(nombre1[3])+" : "+totales
         EndIf
       enddo
       If Cont[3]>0 .and. condic1(nombre2[2])
          fila=fila+1
                if total[2,1]>0
                  totales=alltrim(transform(total[2,1],'@Z999999999.99'))
                else
                  totales=alltrim(transform(total[2,2],'@Z999999999.99'))
                endif
                @ fila,total[2,3] say "TOTAL "+alltrim(nombre1[2])+" : "+totales
       EndIf
     enddo
     If Cont[2]>0 .and. condic1(nombre2[1])
        fila=fila+1
                if total[1,1]>0
                  totales=alltrim(transform(total[1,1],'@Z999999999.99'))
                else
                  totales=alltrim(transform(total[1,2],'@Z999999999.99'))
                endif
                @ fila,total[1,3] say "TOTAL "+alltrim(nombre1[1])+" : "+totales
        fila=fila+1
     EndIf
   enddo
   eject
  enddo
  endprn()
endif
select 6
dbclosearea()
ferase(auxi)
ferase(auxintx)
rest screen from pantalla
return

******************************************************
PROCEDURE PROCESO
               if condic1(au_cuenta)
                 if au_impu="S"
                   fila=fila+1
                   @ fila,pp SAY au_nombre
                   @ fila,50 say transform(au_salde,'@Z999999999.99')
                   @ fila,63 say transform(au_salha,'@Z999999999.99')
                 else
                   fila=fila+1
                   @ fila,pp SAY au_nombre
                 endif
               endif
               skip
               jant=j
               pp=pepes1(au_cuenta)
RETURN

*********************************************************
PROCEDURE BALANCE
local pan1
save screen to pan1
declare tot[4]
auxiliar()
final()
if lastkey()<>27
  startprn(,1)
  pag=0
  for i=1 to 4
    tot[i]=0
  next
  select 6
  go top
  do while !eof()
    fila=8
    pag=pag+1
    ? nExpande("           BALANCE ")
    If pag=1
      ? nNegrita("                  EMPRESA : "+EMPRESA)
      ? "                REGISTRACIONES ENTRE EL "+DTOC(FECHA1)+" Y EL "+DTOC(FECHA2)
      fila=10
    EndIf
    ? "      "+space(50)+"HOJA Nro "+str(pag,2)
    setcomp(.t.)
    ? "ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
    ? "³                       ³                                         ³  CUENTAS PATRIMONIALES  ³ CUENTAS DE RESULTADOS ³"
    ? "³    CUENTA CONTABLE    ³        DENOMINACION DE LA CUENTA        ÃÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄ´"
    ? "³                       ³                                         ³   ACTIVO   ³   PASIVO   ³   PERDIDA  ³ GANANCIA ³"
    ? "ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÙ"
    do while !eof() .and. fila<55
       if au_impu="S"
         fila=fila+1
         @ fila,01 say au_cuenta
         if codigos="S"
            @ fila,20 say "("+au_caja+")"
          endif
          @ fila,27 SAY au_nombre
          if val(left(au_cuenta,2))<4
            x := au_debe - au_haber
            If x >= 0
               @ fila,64 say transform(x,'@Z999999999.99')
               @ fila,77 say transform(0,'9999999999.99')
               tot[1] += x
            Else
               x := Abs(x)
               @ fila,64 say transform(0,'9999999999.99')
               @ fila,77 say transform(x,'@Z999999999.99')
               tot[2] += x
            Endif
          else
            x := au_debe - au_haber
            If x >= 0
               @ fila,90  say transform(x,'@Z999999999.99')
               @ fila,103 say transform(0,'9999999999.99')
               tot[3] += x
            Else
               x := Abs(x)
               @ fila,90  say transform(0,'9999999999.99')
               @ fila,103 say transform(x,'@Z999999999.99')
               tot[4] += x
            EndIf
          endif
       endif
       skip
    enddo
    fila=fila+2
    @ fila,30 say "TOTALES"
    @ fila,64 say transform(tot[1],'@Z999999999.99')
    @ fila,77 say transform(tot[2],'@Z999999999.99')
    @ fila,90 say transform(tot[3],'@Z999999999.99')
    @ fila,103 say transform(tot[4],'@Z999999999.99')
    fila=fila+1
    @ fila,30 say "RESULTADOS"
    @ fila,64 say if(tot[1]<tot[2],transform(abs(tot[1]-tot[2]),'@Z999999999.99'),"")
    @ fila,77 say if(tot[2]<tot[1],transform(abs(tot[2]-tot[1]),'@Z999999999.99'),"")
    @ fila,90 say if(tot[3]<tot[4],transform(abs(tot[3]-tot[4]),'@Z999999999.99'),"")
    @ fila,103 say if(tot[4]<tot[3],transform(abs(tot[4]-tot[3]),'@Z999999999.99'),"")
    eject
    setcomp(.f.)
  enddo
  endprn(,,,,,,.t.)
endif
select 6
dbclosearea()
ferase(auxi)
ferase(auxintx)
rest screen from pan1
return

*****************************************
procedure auxiliar
  astru:={}
  aAdd(aStru,{ 'AU_CUENTA  ','C',17,0})
  aAdd(aStru,{ 'AU_CAJA    ','C',3,0})
  aAdd(aStru,{ 'AU_NOMBRE  ','C',30,0})
  aAdd(aStru,{ 'AU_DEBE    ','N',12,2})
  aAdd(aStru,{ 'AU_HABER   ','N',12,2})
  aAdd(aStru,{ 'AU_SALDE   ','N',12,2})
  aAdd(aStru,{ 'AU_SALHA   ','N',12,2})
  aAdd(aStru,{ 'AU_IMPU    ','C',1,0})
  auxi=GETNOMDBFAUX("auxi",".dbf")
  MOVI=LEFT(auxi,8)
  DBCREATE(auxi,aStru)
  SELECT 6
  nUSE(auxi,,.F.)
  auxintx=GETNOMDBFAUX("auxi",".ntx")
  Index On au_cuenta To (auxintx)
  STORE date() TO fecha1,fecha2
  @ 19,15 TO 22,36 double
  @ 20,16 SAY "DESDE ...: " GET fecha1
  @ 21,16 SAY "HASTA ...: " GET fecha2
  read
  if lastkey()=27
    return
  endif
  select 1
  set order to 2
  dbseek(cod_empre+dtos(fecha1),.t.)
  do while !eof() .and. md_empre==cod_empre .and. md_fecha<=fecha2
    select 2
    seek cod_empre+mae_diar->md_cuenta
    if found()
      if mae_cuen->mc_impu="S"
        busca=mae_diar->md_cuenta
        select 6
        seek busca
        reemplazo()
      endif
    endif
    select 1
    skip
  enddo
return

**********************
procedure reemplazo
        if !found()
          append blank
          replace au_cuenta with mae_diar->md_cuenta,;
                  au_caja   with mae_cuen->mc_caja,;
                  au_nombre with mae_cuen->mc_denom,;
                  au_debe   with au_debe+mae_diar->md_debe,;
                  au_haber  with au_haber+mae_diar->md_haber,;
                  au_salde  with if(au_debe>au_haber,au_debe-au_haber,0),;
                  au_salha  with if(au_debe<au_haber,au_haber-au_debe,0),;
                  au_impu   with mae_cuen->mc_impu
        else
          replace au_debe   with au_debe+mae_diar->md_debe,;
                  au_haber  with au_haber+mae_diar->md_haber,;
                  au_salde  with if(au_debe>au_haber,au_debe-au_haber,0),;
                  au_salha  with if(au_debe<au_haber,au_haber-au_debe,0)
        endif
return

********************************
procedure final
select 6
go top
do while !eof()
  busca=au_cuenta
  debe=au_debe
  haber=au_haber
  salde=au_salde
  salha=au_salha
  rec=recno()
    select 2
    seek cod_empre+busca
    if found()
      if mae_cuen->mc_impu="S"
        reemp_fin()
      endif
    endif
    select 6
    go rec
    skip
  enddo
return

procedure reemp_fin
        j=16
        for i=1 to 6
          busca1=""
          sen=.t.
          do while sen
            IF SUBSTR(busca,j,2)<>"00"
              for h=1 to j-3 step 3
                busca1=busca1+substr(busca,h,3)
              next
              busca1=busca1+"00"
              busca1=busca1+substr(busca,j+2,17-h)
              sen=.f.
            else
              i=i+1
            endif
            j=j-3
            if j<2
              sen=.f.
            endif
          enddo
          busca=busca1
          select 2
          seek cod_empre+busca
          if found()
            select 6
            seek busca
            otro_reem()
          endif
        next
return


****************************
procedure otro_reem
        if !found()
          append blank
          replace au_cuenta with mae_cuen->mc_codigo,;
                  au_caja   with mae_cuen->mc_caja,;
                  au_nombre with mae_cuen->mc_denom,;
                  au_debe   with au_debe+debe,;
                  au_haber  with au_haber+haber,;
                  au_salde  with if(au_debe>au_haber,au_debe-au_haber,0),;
                  au_salha  with if(au_debe<au_haber,au_haber-au_debe,0),;
                  au_impu   with mae_cuen->mc_impu
        else
          replace au_debe   with au_debe+debe,;
                  au_haber  with au_haber+haber,;
                  au_salde  with if(au_debe>au_haber,au_debe-au_haber,0),;
                  au_salha  with if(au_debe<au_haber,au_haber-au_debe,0)
        endif
return

******************************
PROCEDURE CONDIC1
param valor
do case
  case OPCION2=1
    RETURN .T.
  case OPCION2=2
    IF SUBSTR(valor,((ni+1)*3)-2,2)<>"00"
      RETURN .F.
    ELSE
      RETURN .T.
    ENDIF
  case OPCION2=3
    IF valor<CUENTA .or. SUBSTR(valor,1,jota)>SUBSTR(cuenta,1,jota)
      RETURN .F.
    ELSE
      RETURN .T.
    ENDIF
endcase
RETURN .F.


procedure jara
*       if j>=jant
*         @ fila,pp say au_nombre
*         recuerdo[j]=au_cuenta
*       else
*         rec=recno()
*         dbseek(cod_empre+recuerdo[j],.F.)
*         @ fila,pp say "TOTAL "+au_nombre
*         @ fila,91 say transform(au_salde,'@Z999999999.99')
*         @ fila,104 say transform(au_salha,'@Z999999999.99')
*         fila=fila+1
*         go rec
*       endif
*                  au_salde  with if(au_debe>au_haber,au_salde+salde,0),;
*                  au_salha  with if(au_debe<au_haber,au_salha+salha,0),;
return

*********************************
function pepes1
param valor
pp=1
j=0
for i=16 to 1 step -3
 IF SUBSTR(valor,i,2)<>"00"
   pp=pp+2
   j=j+1
endif
next i
return pp
