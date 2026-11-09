/*
 * Cotizaciones USD/ARS desde DolarApi (agregador, no organismo oficial).
 * Documentacion: https://dolarapi.com/docs/argentina/operations/get-dolares
 * Compilar: hbmk2 dolarapi.prg -gtstd
 * Uso: ./dolarapi [todas|oficial|blue|bolsa|contadoconliqui|mayorista|cripto|tarjeta] [--json]
 * "mep" es un alias de "bolsa"; "ccl" de "contadoconliqui".
 */

REQUEST DBFNTX

Procedure Main( ... )
   Local aArgs := hb_AParams()
   Local cCasa := "todas"
   Local lCasa := .f.
   Local lJson := .f.
   Local lCredito := .f.
   Local lActualizar := .f.
   Local nCredito, cDbf, aCambios, aBackups, aCambio, cBackup
   Local cArg, cError, cJson, aDatos, hDato

   For Each cArg In aArgs
      cArg := Lower( AllTrim( cArg ) )
      Do Case
      Case cArg == "--help" .or. cArg == "-h"
         DolarAyuda()
         Return
      Case cArg == "--json"
         lJson := .t.
      Case cArg == "--credito"
         lCredito := .t.
      Case cArg == "--actualizar-creditos"
         lCredito := .t.
         lActualizar := .t.
      Otherwise
         If lCasa
            DolarError( "Indique una sola cotizacion; use --help.", 2 )
            Return
         EndIf
         cCasa := cArg
         lCasa := .t.
      EndCase
   Next

   Do Case
   Case cCasa == "mep"
      cCasa := "bolsa"
   Case cCasa == "ccl"
      cCasa := "contadoconliqui"
   EndCase
   If lCredito
      If lJson .or. ( lCasa .and. cCasa != "blue" )
         DolarError( "La regla de creditos usa blue venta; no admite --json ni otra cotizacion.", 2 )
         Return
      EndIf
      cCasa := "blue"
   EndIf
   If AScan( { "todas", "oficial", "blue", "bolsa", "contadoconliqui", ;
               "mayorista", "cripto", "tarjeta" }, cCasa ) == 0
      DolarError( "Cotizacion desconocida: " + cCasa + "; use --help.", 2 )
      Return
   EndIf

   If ! DolarConsultar( cCasa, @aDatos, @cJson, @cError )
      DolarError( cError, 1 )
      Return
   EndIf

   If lCredito
      hDato := aDatos[ 1 ]
      If ! HB_IsNumeric( hDato[ "compra" ] )
         DolarError( "Falta el blue comprador; no se pueden sincronizar las cotizaciones.", 1 )
         Return
      EndIf
      If hDato[ "compra" ] > hDato[ "venta" ]
         DolarError( "El blue comprador supera al vendedor; no se actualizo.", 1 )
         Return
      EndIf
      nCredito := Round( hDato[ "venta" ] + 10, 2 )
      OutStd( "Blue compra: " + AllTrim( DolarImporte( hDato[ "compra" ] ) ) + hb_eol() )
      OutStd( "Blue venta: " + AllTrim( DolarImporte( hDato[ "venta" ] ) ) + ;
         " + margen 10,00 = credito " + AllTrim( DolarImporte( nCredito ) ) + ;
         " ARS/USD" + hb_eol() )
      OutStd( "Actualizacion de la API: " + hDato[ "fechaActualizacion" ] + hb_eol() )
      If lActualizar
         cDbf := GetEnv( "SDBF" )
         If Empty( cDbf )
            cDbf := "/srv/sistema"
         EndIf
         If ! DolarGuardarCotizaciones( cDbf, Round( hDato[ "compra" ], 2 ), ;
                  nCredito, @aCambios, @aBackups, @cError )
            DolarError( cError, 1 )
            Return
         EndIf
         For Each aCambio In aCambios
            OutStd( aCambio[ 1 ] + " " + aCambio[ 2 ] + ": " + ;
               AllTrim( DolarImporte( aCambio[ 3 ] ) ) + " -> " + ;
               AllTrim( DolarImporte( aCambio[ 4 ] ) ) + hb_eol() )
         Next
         If Empty( aBackups )
            OutStd( "Sin cambios; no se reescribieron las bases." + hb_eol() )
         Else
            For Each cBackup In aBackups
               OutStd( "Copia previa: " + cBackup + hb_eol() )
            Next
         EndIf
      Else
         OutStd( "Vista previa; para guardar use --actualizar-creditos." + hb_eol() )
      EndIf
      Return
   EndIf

   If lJson
      OutStd( cJson + hb_eol() )
      Return
   EndIf

   OutStd( "DolarApi - pesos argentinos por 1 USD" + hb_eol() )
   OutStd( "Fuente: https://dolarapi.com/v1/dolares (agregador)" + hb_eol() )
   OutStd( PadR( "Cotizacion", 24 ) + PadL( "Compra", 15 ) + ;
            PadL( "Venta", 15 ) + "  Actualizacion (ISO 8601)" + hb_eol() )
   For Each hDato In aDatos
      OutStd( PadR( hDato[ "casa" ], 24 ) + DolarImporte( hDato[ "compra" ] ) + ;
               DolarImporte( hDato[ "venta" ] ) + "  " + ;
               hDato[ "fechaActualizacion" ] + hb_eol() )
   Next
   OutStd( "Se muestra la fecha informada por la API; Z indica UTC." + hb_eol() )
Return

/* Devuelve .t. y aDatos (array de hashes); no abre ni modifica DBF.
 * Requiere curl en PATH. Solo se admiten nombres de casas de la lista fija.
 * curl verifica los certificados TLS y tiene limites de conexion y descarga.
 */
Function DolarConsultar( cCasa, aDatos, cJson, cError )
   Local cComando, cSalida := "", cDetalle := ""
   Local nResultado, nHttp, nLeidos
   Local xDatos, hDato
   Local cUrl := "https://dolarapi.com/v1/dolares"

   aDatos := {}
   cJson := ""
   cError := ""
   If ! HB_IsString( cCasa )
      cError := "Indique una cotizacion de la lista admitida."
      Return .f.
   EndIf
   If AScan( { "todas", "oficial", "blue", "bolsa", "contadoconliqui", ;
               "mayorista", "cripto", "tarjeta" }, cCasa ) == 0
      cError := "Cotizacion desconocida."
      Return .f.
   EndIf
   If cCasa != "todas"
      cUrl += "/" + cCasa
   EndIf

   // URL fija + casa validada: no se incorporan argumentos arbitrarios.
   // -q evita configuraciones de ~/.curlrc; no se desactiva TLS.
   cComando := 'curl -q --silent --show-error --connect-timeout 10 --max-time 25 ' + ;
      '--proto "=https" --header "Accept: application/json" ' + ;
      '--user-agent "Harbour-DolarApi/1.0" --write-out "\n%{http_code}" "' + cUrl + '"'
   nResultado := hb_processRun( cComando, , @cSalida, @cDetalle )
   If nResultado != 0
      cError := "Error de conexion/ejecucion de curl (codigo " + hb_ntos( nResultado ) + ;
         "). Verifique curl en PATH y la conexion. " + AllTrim( cDetalle )
      Return .f.
   EndIf
   If Len( cSalida ) < 4
      cError := "Respuesta HTTP incompleta."
      Return .f.
   EndIf
   nHttp := Val( Right( cSalida, 3 ) )
   cJson := Left( cSalida, Len( cSalida ) - 4 )
   If nHttp != 200
      cError := "La API devolvio HTTP " + hb_ntos( nHttp ) + "."
      Return .f.
   EndIf

   nLeidos := hb_jsonDecode( cJson, @xDatos )
   If nLeidos <= 0
      cError := "La API no devolvio un JSON valido."
      Return .f.
   EndIf
   If HB_IsHash( xDatos )
      xDatos := { xDatos }
   EndIf
   If ! HB_IsArray( xDatos )
      cError := "Formato inesperado: se esperaba una cotizacion o una lista."
      Return .f.
   EndIf
   If Empty( xDatos )
      cError := "La API devolvio una lista sin cotizaciones."
      Return .f.
   EndIf
   For Each hDato In xDatos
      If ! DolarDatoValido( hDato )
         cError := "La API devolvio una cotizacion incompleta o invalida."
         Return .f.
      EndIf
      If cCasa != "todas" .and. hDato[ "casa" ] != cCasa
         cError := "La respuesta no corresponde a la cotizacion solicitada."
         Return .f.
      EndIf
   Next
   aDatos := xDatos
Return .t.

/* Sincroniza compra/venta de coti y cambio. Valida todas las propuestas
 * bajo bloqueos DBFNTX antes de escribir. Genera copias de ambas bases
 * modificadas y restaura los campos anteriores ante errores detectados.
 */
Static Function DolarGuardarCotizaciones( cDir, nCompra, nVenta, aCambios, aBackups, cError )
   Local bAnterior := ErrorBlock( {| oError | Break( oError ) } )
   Local oError
   Local lOk := .f., lEscrito := .f., lCambio
   Local aAbiertas := {}, aBase, aCampo, aCampos, aValor, cAlias, cDbf, cBackup
   Local nPos, nViejo
   Local cSello := StrTran( hb_TToS( hb_DateTime() ), ".", "" )
   // Por campo: nombre, propuesto, anterior (se completa bajo bloqueo).
   // Por base: archivo, alias, campos, tiene cambios.
   Local aBases := { ;
      { "coti.dbf", "COTIBLUE", { { "CD", nCompra, 0 }, { "VD", nVenta, 0 } }, .f. }, ;
      { "cambio.dbf", "CAMBLUE", { ;
         { "AC_DXP", nCompra, 0 }, { "EC_DXP", nCompra, 0 }, ;
         { "AV_DXP", nVenta, 0 }, { "EV_DXP", nVenta, 0 }, ;
         { "AV_DXP_CER", nVenta, 0 }, { "EV_DXP_CER", nVenta, 0 } }, .f. } }

   cError := ""
   aCambios := {}
   aBackups := {}
   cDir := hb_DirSepAdd( cDir )
   Begin Sequence
      // Mantener el mismo orden de bloqueos en todas las ejecuciones.
      For Each aBase In aBases
         cDbf := cDir + aBase[ 1 ]
         cAlias := aBase[ 2 ]
         If ! File( cDbf )
            Break( "No existe " + cDbf + "; no se actualizo ninguna base." )
         EndIf
         dbUseArea( .t., "DBFNTX", cDbf, cAlias, .t., .f. )
         AAdd( aAbiertas, cAlias )
         If LastRec() != 1
            Break( "Se esperaba un unico registro en " + cDbf )
         EndIf
         dbGoTo( 1 )
         If Deleted()
            Break( "Registro eliminado en " + cDbf )
         EndIf
         If ! dbRLock()
            Break( "Base bloqueada por otro proceso: " + cDbf + "; reintente." )
         EndIf
      Next
      For Each aBase In aBases
         dbSelectArea( aBase[ 2 ] )
         aCampos := dbStruct()
         For Each aValor In aBase[ 3 ]
            nPos := FieldPos( aValor[ 1 ] )
            If nPos == 0
               Break( "Falta " + aBase[ 1 ] + "." + aValor[ 1 ] )
            EndIf
            aCampo := aCampos[ nPos ]
            If aCampo[ 2 ] != "N" .or. aCampo[ 4 ] < 2
               Break( "Campo numerico incompatible: " + aBase[ 1 ] + "." + aValor[ 1 ] )
            EndIf
            If "*" $ Str( aValor[ 2 ], aCampo[ 3 ], aCampo[ 4 ] )
               Break( "La cotizacion no cabe en " + aBase[ 1 ] + "." + aValor[ 1 ] )
            EndIf
            nViejo := FieldGet( nPos )
            aValor[ 3 ] := nViejo
            If nViejo <= 0
               Break( "Cotizacion anterior invalida en " + aBase[ 1 ] + "." + aValor[ 1 ] )
            EndIf
            If Round( aValor[ 2 ], 4 ) < Round( nViejo * 0.90, 4 )
               Break( "RECHAZADO: baja mayor al 10% en " + aBase[ 1 ] + "." + aValor[ 1 ] + ;
                  ". Anterior " + hb_ntos( nViejo ) + "; propuesto " + hb_ntos( aValor[ 2 ] ) + ;
                  "; minimo " + hb_ntos( Round( nViejo * 0.90, 4 ) ) + ;
                  ". No se modifico ninguna base." )
            EndIf
            If nViejo != aValor[ 2 ]
               aBase[ 4 ] := .t.
            EndIf
            AAdd( aCambios, { cDir + aBase[ 1 ], aValor[ 1 ], nViejo, aValor[ 2 ] } )
         Next
      Next
      // Crear todas las copias antes de modificar la primera base.
      For Each aBase In aBases
         If aBase[ 4 ]
            cDbf := cDir + aBase[ 1 ]
            cBackup := cDbf + ".antes-blue-" + cSello + ".bak"
            If File( cBackup )
               Break( "Ya existe la copia previa; reintente." )
            EndIf
            If hb_FCopy( cDbf, cBackup ) != 0
               Break( "No se pudo crear " + cBackup + "; no se actualizo." )
            EndIf
            AAdd( aBackups, cBackup )
         EndIf
      Next
      For Each aBase In aBases
         If aBase[ 4 ]
            dbSelectArea( aBase[ 2 ] )
            lEscrito := .t.
            For Each aValor In aBase[ 3 ]
               FieldPut( FieldPos( aValor[ 1 ] ), aValor[ 2 ] )
            Next
            dbCommit()
            For Each aValor In aBase[ 3 ]
               If FieldGet( FieldPos( aValor[ 1 ] ) ) != aValor[ 2 ]
                  Break( "No coincide el valor guardado en " + aBase[ 1 ] + "." + aValor[ 1 ] )
               EndIf
            Next
         EndIf
      Next
      lOk := .t.
   Recover Using oError
      If HB_IsString( oError )
         cError := oError
      Else
         cError := "Error al guardar cotizaciones: " + oError:Description
      EndIf
      If lEscrito
         Begin Sequence
            For Each aBase In aBases
               lCambio := aBase[ 4 ]
               If lCambio
                  dbSelectArea( aBase[ 2 ] )
                  For Each aValor In aBase[ 3 ]
                     FieldPut( FieldPos( aValor[ 1 ] ), aValor[ 3 ] )
                  Next
                  dbCommit()
               EndIf
            Next
            cError += " Se restauraron los valores anteriores."
         Recover
            cError += " FALLO LA RESTAURACION: revisar las copias previas de ambas bases."
         End Sequence
      EndIf
   End Sequence
   For Each cAlias In aAbiertas
      dbSelectArea( cAlias )
      dbUnlock()
      dbCloseArea()
   Next
   ErrorBlock( bAnterior )
Return lOk

Static Function DolarDatoValido( hDato )
   Local cClave
   If ! HB_IsHash( hDato )
      Return .f.
   EndIf
   For Each cClave In { "moneda", "casa", "compra", "venta", "fechaActualizacion" }
      If ! hb_HHasKey( hDato, cClave )
         Return .f.
      EndIf
   Next
   If hDato[ "moneda" ] != "USD"
      Return .f.
   EndIf
   If ! HB_IsString( hDato[ "casa" ] ) .or. ! HB_IsString( hDato[ "fechaActualizacion" ] )
      Return .f.
   EndIf
   If Empty( hDato[ "casa" ] ) .or. Empty( hDato[ "fechaActualizacion" ] )
      Return .f.
   EndIf
   // Una cotizacion puede no tener precio de compra: mostrar N/D, nunca cero.
   If hDato[ "compra" ] != NIL
      If ! HB_IsNumeric( hDato[ "compra" ] )
         Return .f.
      EndIf
      If hDato[ "compra" ] <= 0
         Return .f.
      EndIf
   EndIf
   If ! HB_IsNumeric( hDato[ "venta" ] )
      Return .f.
   EndIf
Return hDato[ "venta" ] > 0

Static Function DolarImporte( nImporte )
   If nImporte == NIL
      Return PadL( "N/D", 15 )
   EndIf
Return Transform( nImporte, "@E 999,999,999.99" )

Static Procedure DolarError( cMensaje, nCodigo )
   OutErr( "dolarapi: " + cMensaje + hb_eol() )
   ErrorLevel( nCodigo )
Return

Static Procedure DolarAyuda()
   OutStd( "Uso: ./dolarapi [cotizacion] [--json]" + hb_eol() + ;
      "Cotizaciones: todas (predeterminado), oficial, blue, bolsa (mep)," + hb_eol() + ;
      "              contadoconliqui (ccl), mayorista, cripto, tarjeta." + hb_eol() + ;
      "Ejemplos: ./dolarapi blue | ./dolarapi oficial --json" + hb_eol() + ;
      "./dolarapi --credito: vista previa de blue venta + 10 pesos." + hb_eol() + ;
      "./dolarapi --actualizar-creditos: sincroniza compra/venta en coti.dbf y cambio.dbf." + hb_eol() + ;
      "Bases: SDBF o /srv/sistema. Genera copia previa .bak; requiere escritura." + hb_eol() + ;
      "Salida: compra, venta (ARS por USD) y fecha de la API." + hb_eol() + ;
      "Codigos de salida: 0=correcto, 1=error de consulta, 2=uso incorrecto." + hb_eol() )
Return
