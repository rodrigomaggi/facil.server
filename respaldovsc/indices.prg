*************************************************************
*               REORGANIZACION DE INDICES                   *
*************************************************************
CLEAR
DO CARRED
SET EXCLUSIVE ON
DO ventana WITH 1,0,4,42
DO ventana WITH 1,45,4,78
EMPRESA="ESTUDIO CR. SAROKA"
color(2,10,empresa,'W+')
@ 22,00 TO 24,79
color(00,00,'Oprima <ESC> para Salir','W+')
color(02,46,'   PROCESO DE REORGANIZACION DE ','W+')
@ 03,46 SAY '      >>> I N D I C E S <<<    '
@ 06,00 CLEAR TO 20,79
@ 06,00 TO 21,79 DOUBLE
@ 08,00 SAY 'Ì'+REPLICATE('Í',78)+'¹'
@ 07,15 SAY 'REORGANIZACION DE INDICES'
@ 07,56 SAY 'MEMORIA DISP.(Kb): '+ STR(MEMORY(0),3)
SET COLOR TO
STORE 'S' TO opc1,opc2,opc3,opc4,opc5,opc6,opc7
STORE 'S' TO opc8,opc9,opc10,opc11,opc12,opc13,opc14,opc15,opc16,opc17,opc18
op = 2
@ 23,00 CLEAR TO 23,79
@ 22,00 TO 24,79 DOUBLE
DO rconfir WITH 'Seleccione: ',' TOTAL , PARCIAL ',op,2,23,02
IF LASTKEY() # 27
   conf = 1
   @ 10,02 SAY '01  Modulo Contabilidad ......:' GET opc1
   @ 11,02 SAY '02  Modulo Impuestos .........:' GET opc2
   @ 12,02 SAY '03  Modulo I V A .............:' GET opc3
   CLEAR GETS
   IF op = 2
      conf = 2
      DO WHILE conf = 2
         STORE 'N' TO opc1,opc2,opc3,opc4,opc5,opc6,opc7,opc8,opc9,opc10,opc11,opc12,opc13,opc14,opc15,opc16,opc17,opc18
         SET COLOR TO W+
         @ 23,15 SAY "Dig¡te [S] para Indexar o [ENTER] para pasar"
         SET COLOR TO
         @ 10,35 GET opc1 PICT '@!' VALID opc1$'S/N'
         @ 11,35 GET opc2 PICT '@!' VALID opc2$'S/N'
         @ 12,35 GET opc3 PICT '@!' VALID opc3$'S/N'
         READ
         @ 23,03 CLEAR TO 23,77
         DO rconfir WITH 'Confirma: ','SI,NO',conf,2,23,02
         IF LASTKEY()=27
            @ 01,00 CLEAR
            RETURN
         ENDIF
      ENDDO
   ENDIF
   IF conf = 1
      SET COLOR TO W+
      @ 23,38 SAY 'REORGANIZANDO ARCHIVOS INDICES  Espere...'
      SET COLOR TO
      porc = 0
      color(23,02,'Porcentaje Reorganizado: ' + STR(porc,3)+' %','w+')
      IF opc1 = 'S'
         DO RUSE WITH "mae_diario", EXCLUSIVE
         pack
         INDEX ON md_empre+str(md_asiento,7) TO mdasiento
         INDEX ON md_empre+DTOS(md_fecha) TO mdfecha
         INDEX ON md_empre+md_cuenta TO mdcuenta
         INDEX ON md_empre+DTOS(md_fecha)+STR(md_asiento) TO mdfecasien

         DO RUSE WITH "mae_cuenta", EXCLUSIVE
         pack
         INDEX ON mc_empre+mc_codigo TO mccodigo
         INDEX ON mc_denom TO mcdenom
         INDEX ON mc_empre+mc_caja TO mccaja

         DO RUSE WITH "mae_emp",EXCLUSIVE
         pack
         INDEX ON em_codigo TO em_codigo
         INDEX ON em_denom to em_denom

         color(10,37,'*','w+')
      ENDIF
      porc = 33
      color(23,02,'PORCENTAJE Reorganizado: ' + STR(porc,3)+' %','w+')
      IF opc2= 'S'
         DO RUSE WITH "bancos",EXCLUSIVE
         pack
         INDEX ON codbanco TO codban
         INDEX ON denombanco to denoban

         DO RUSE WITH "impues",EXCLUSIVE
         pack
         INDEX ON im_codigo TO codimp
         INDEX ON im_denom to denoimp

         DO RUSE WITH "acti",EXCLUSIVE
         pack
         INDEX ON ac_fecha TO actfec
         INDEX ON ac_codemp to actcli
         INDEX ON STR(ac_int)+ac_venci to actintv
         INDEX ON ac_codemp+ac_codimp to actconj
         color(11,37,'*','w+')
      ENDIF
      porc = 66
      color(23,02,'PORCENTAJE Reorganizado: ' + STR(porc,3)+' %','w+')
      IF opc3= 'S'
         DO RUSE WITH "mae_prov", EXCLUSIVE
         PACK
         INDEX ON mpr_codemp+str(mpr_codpro) TO proveed
         INDEX ON mpr_codemp+mpr_denom  TO denompro

         DO RUSE WITH "tot_fact", EXCLUSIVE
         PACK
         INDEX ON tf_codemp+str(tf_cliente,4)+tf_nrofact TO totfac
         INDEX ON tf_codemp+DToS(tf_fecha) TO factfec
         Index On tf_codemp+DToS(tf_fecha)+Left(tf_nrofact,1)+Str(Val(SubStr(tf_nrofact,3)),10) To IndIva

         DO RUSE WITH "iva_comp", EXCLUSIVE
         PACK
         INDEX ON ic_codemp+SUBSTR(DTOC(ic_fecha),4,2)+SUBSTR(DTOC(ic_fecha),7,2) TO mesan
         INDEX ON ic_codemp+STR(ic_proveed,4)+ic_nrocomp TO provcomp
         INDEX ON ic_codemp+DTOS(ic_fecha) TO feccom
         INDEX ON ic_codemp+DTOS(ic_fecCOM)+STR(IC_PROVEED,4) TO feccom2

         DO RUSE WITH "mae_cli", EXCLUSIVE
         PACK
         INDEX ON mc_codemp+str(mc_nrocli) TO nrocli
         INDEX ON mc_codemp+mc_nomb TO denomi

         DO RUSE WITH "conc_res", EXCLUSIVE
         PACK
         INDEX ON cr_codigo TO codres
         INDEX ON cr_DENOM TO codres2

         color(12,37,'*','w+')
      ENDIF
      @ 01,00 CLEAR
   ENDIF
ELSE
  @ 01,00 CLEAR
ENDIF
DO RCLOSE WITH ALL
RETURN

