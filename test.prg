
PROCEDURE Main()

    LOCAL cJsonFile := "/srv/sistema/afip/20175332988.json"       // JSON file containing the data
    LOCAL cJsonData                       // Variable to store raw JSON data
    LOCAL hData                           // Hash map to store parsed data

    REQUEST HB_LANG_ES
    REQUEST HB_CODEPAGE_ES850C
    HB_CDPSELECT('ES850C')
    HB_SETTERMCP('ES850C')
    HB_LANGSELECT('ES')
    
    // Read JSON file
    cJsonData := MemoRead(cJsonFile)

    // Parse JSON data into a hash map
    hData := HB_JSONDecode(cJsonData)

    // Accessing individual data
    if hb_HHasKey(hData,"apellido")
      ? "Apellido:", hData["apellido"]
    endif
    if hb_HHasKey(hData,"nombre")
      ? "Nombre:", hData["nombre"]
    endif
    ? "Tipo Persona:", hData["tipoPersona"]
    ? "Documento:", hData["tipoDocumento"], hData["numeroDocumento"]
    ? "CUIT:", hData["tipoClave"], hData["idPersona"], hData["estadoClave"]
    ? "Fecha de Nacimiento:", hData["fechaNacimiento"]
    if hb_HHasKey(hData,"descripcionActividadPrincipal")
      ? "Actividad Principal:", hData["descripcionActividadPrincipal"]
    endif

    if hb_HHasKey(hData,"domicilio")
      hAddress := hData["domicilio"]
      if hb_HHasKey(hAddress,"calle")
        hAddress:= {hAddress}
      endif       
      //if valType(hAddress[1])<>"H"
      //   hAddress:= {hAddress}
      //endif
      // Accessing addresses
      FOR d:= 1 to len(hAddress)
          if hb_HHasKey(hAddress[d],"calle")
            ? "Calle:", hAddress[d]["calle"]
          endif
          if hb_HHasKey(hAddress[d],"numero")
            ? "Numero:", hAddress[d]["numero"]
          endif
          if hb_HHasKey(hAddress[d],"piso")
            ? "Piso:", hAddress[d]["piso"]
          endif
          ? "Localidad:", hAddress[d]["localidad"]
          ? "Provincia:", hAddress[d]["descripcionProvincia"]
          ? "Codigo Postal:", hAddress[d]["codigoPostal"]
          ? "Tipo de Domicilio:", hAddress[d]["tipoDomicilio"]
          if hb_HHasKey(hAddress[d],"datoAdicional")
            ? "Dato Adicional:", hAddress[d]["datoAdicional"]
          endif
          ? "---------------------------"
      NEXT
    endif
RETURN


