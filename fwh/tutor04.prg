// We are going to build a PullDown menu and we are going to assign it
// to our main Window

// This example is the typical way of start building a FiveWin program

#include "FiveWin.ch"

static oWnd

//----------------------------------------------------------------------------//

function Main()

   local oIco, oBar, oBmp

   DEFINE ICON oIco FILE "..\icons\fax.ico"

   DEFINE WINDOW oWnd FROM 1, 1 TO 22, 75 ;
      TITLE "FiveWin sample" ;
      MENU  BuildMenu() ;
      COLOR "B/W" ;
      ICON oIco

   DEFINE BUTTONBAR oBar _3D SIZE 26, 27 OF oWnd

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\new.bmp" FLAT ;
      ACTION MsgInfo( "New" ) ;
      TOOLTIP "Creates a new document"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\open.bmp" FLAT ;
      ACTION MsgInfo( cGetFile( "*.*", "Select a document to open" ) ) ;
      TOOLTIP "Opens a document" WHEN .f.

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\floppy.bmp" FLAT ;
      ACTION MsgInfo( Time() ) TOOLTIP "Saves this document"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\printer.bmp" FLAT ;
      ACTION MsgInfo( "Prints this document" ) TOOLTIP "Print this document" GROUP

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\prop.bmp" FLAT ;
      ACTION PrinterSetup() TOOLTIP "Setup the printer"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\HelpInd.bmp" FLAT ;
      ACTION MsgInfo( Version() ) TOOLTIP "A multiple lines" + ;
      Chr( 13 ) + Chr( 10 ) + "tooltip!" GROUP

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\Help.bmp" FLAT ;
      ACTION MsgInfo( "fivewin power!" ) TOOLTIP "fivewin power!"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\Exit.bmp" FLAT ;
      ACTION oWnd:End() TOOLTIP "Exit this app" GROUP

   DEFINE MESSAGE OF oWnd ;
      PROMPT FWVERSION + " " + FWCOPYRIGHT ;
      NOINSET CENTERED KEYBOARD DATE CLOCK

   DEFINE BITMAP oBmp FILENAME "..\bitmaps\fiveback.bmp"

   oWnd:bPainted = { | hDC | BmpTiled( hDC, oWnd, oBmp ) }

   ACTIVATE WINDOW oWnd ;
      VALID MsgYesNo( "Do you want to quit ?" )

return nil

//----------------------------------------------------------------------------//

function BuildMenu()

   local oMenu

   return MENU_Create()

   MENU oMenu
      MENUITEM "Information"
      MENU
         MENUITEM "&About..." ;
            ACTION MsgInfo( FWDESCRIPTION ) ;
            FILENAME "..\bitmaps\16x16\info.bmp"
         SEPARATOR
         MENUITEM "&End..."  ;
            ACTION oWnd:End() FILENAME "..\bitmaps\16x16\exit.bmp"

      ENDMENU

      MENUITEM "&Clients"
      MENU
         MENUITEM "&New..." ;
            ACTION ( MsgStop( "New Clients" ),;
                     oWnd:Say( 5, 5, "New Clients...", "GR+/G" ) ) ;
            FILENAME "..\bitmaps\16x16\faces.bmp"

         MENUITEM "&Modify..."  ACTION MsgInfo( "Modif. Clients" ) ;
            FILENAME "..\bitmaps\edit.bmp"

         MENUITEM "&Delete..."  ACTION MsgAlert( "Del Clients" ) ;
            FILENAME "..\bitmaps\16x16\delete.bmp"

         SEPARATOR

         MENUITEM "&Browse..."  ACTION MsgInfo( "Browse Clients" ) ;
            FILENAME "..\bitmaps\16x16\browse.bmp"

      ENDMENU

      MENUITEM "&Utilities"
      MENU
         MENUITEM "&Calculator..." ACTION WinExec( "Calc" ) ;
            FILENAME "..\bitmaps\16x16\calc.bmp"

         MENUITEM "&Internet..." ;
            ACTION WinExec( "start iexplore www.fivetech.com", 0 ) ;
            FILENAME "..\bitmaps\16x16\explorer.bmp"
      ENDMENU
   ENDMENU

return oMenu

function MENU_Create()
local oMenu
MENU oMenu
   MENUITEM "Archivos"
   MENU
      MENUITEM "Abm de: Tarjetas de Credito "
      MENU
         MENUITEM "Solicitud/Renovacion   " ACTION menu1pr(1091)
         MENUITEM "Recepcion de Plasticos " ACTION menu1pr(10914)
         MENUITEM "Anular solicitud       " ACTION menu1pr(10912)
         MENUITEM "Control de  Solicitud  " ACTION menu1pr(10911)
         MENUITEM "Carga de Limites       " ACTION menu1pr(10913)
         MENUITEM "Altas                  " ACTION menu1pr(1083)
         MENUITEM "Altas Provisorias      " ACTION menu1pr(10831)
         MENUITEM "Modificaciones         " ACTION menu1pr(1082)
         MENUITEM "Recibe Resumen de Cta  " ACTION menu1pr(10821)
         MENUITEM "Gtos Emision Resumen   " ACTION menu1pr(10822)
         MENUITEM "Recibo de Tarjeta      " ACTION menu1pr(1094)
         MENUITEM "Consulta               " ACTION menu1pr(1081)
         MENUITEM "Disco Tarjetas         " ACTION menu1pr(1087)
         MENUITEM "Bloquear pedido Tarjetas" ACTION menu1pr(10872)
         MENUITEM "Listado Disco Tarjetas " ACTION menu1pr(10871)
         MENUITEM "Cambio Nº de Solicitud " ACTION menu1pr(1092)
         MENUITEM "Repedido de Plastico   " ACTION menu1pr(1097)
         MENUITEM "Anula Pedido de Plast. " ACTION menu1pr(10971)
         MENUITEM "Autoriza Ped. de Plast." ACTION menu1pr(10972)
         MENUITEM "Listado para Reparto   " ACTION menu1pr(1093)
         MENUITEM "Cartas de Recep.no env." ACTION menu1pr(1095)
         MENUITEM "Listado de Cartas ...  " ACTION menu1pr(1096)
      ENDMENU
      MENUITEM "Controles Tarjetas de Crédito   "
      MENU
         MENUITEM "Sin Limites Cargados   " ACTION menu1pr(1090)
         MENUITEM "Tarjetas sin Activar   " ACTION menu1pr(1098)
         MENUITEM "Soliciutdes sin Activar" ACTION menu1pr(1099)
         MENUITEM "Tarjetas Activadas     " ACTION menu1pr(1100)
         MENUITEM "Control Tarjeta Nuevas " ACTION menu1pr(1088)
         MENUITEM "Cambios                " ACTION menu1pr(1085)
         MENUITEM "Control Mov.Tarjetas   " ACTION menu1pr(1101)
         MENUITEM "Act. de Tarjeta S/Pagos" ACTION menu1pr(1102)
         MENUITEM "Solicitudes Pendientes " ACTION menu1pr(1103)
         MENUITEM "Tarjetas S/Gtos de Res." ACTION menu1pr(1104)
         MENUITEM "Solicitudes            " ACTION menu1pr(1105)
         MENUITEM "Tarjetas en transito   " ACTION menu1pr(10963)
         MENUITEM "Tarjetas sin grabar WAB" ACTION menu1pr(10964)
         MENUITEM "Tarjetas Reactivadas   " ACTION menu1pr(59991)
         MENUITEM "Tarjetas Sin Comp.Fut. " ACTION menu1pr(59992)
         MENUITEM "Control Tarjetas en Trans" ACTION menu1pr(59993)
         MENUITEM Entrega de Tarjetas    " ACTION menu1pr(10961)
         MENUITEM Devolucion de Tarjetas " ACTION menu1pr(10962)
      ENDMENU
      MENUITEM "Planes Tarjetas de Crédito   "
      MENU
         MENUITEM "Planes Especiales      " ACTION menu1pr(1089)
         MENUITEM "Plan  General          " ACTION menu1pr(10891)
      ENDMENU
      MENUITEM "Abm de: Varios                "
      MENU
         MENUITEM "Abm de: Cobradores            " ACTION menu1pr(115)
         MENUITEM "Abm de: Motivos Tarjetas      " ACTION menu1pr(109)
         MENUITEM "Abm de: Feriados              " ACTION menu1pr(110)
         MENUITEM "Abm de: Servicios (Deb.Autom.)" ACTION menu1pr(112)
         MENUITEM "Abm de: Cajas                 " ACTION menu1pr(105)
         MENUITEM "Abm de: Estados               " ACTION menu1pr(106)
         MENUITEM "Abm de: Rechazos de Cartas    " ACTION menu1pr(117)
         MENUITEM "Abm de: Tipos de Cartas       " ACTION menu1pr(118)
         MENUITEM "Abm de: Tipos de Gastos       " ACTION menu1pr(119)
         MENUITEM "Abm de: Carpetas              " ACTION menu1pr(1191)
         MENUITEM Abm de: Clientes"  ACTION menu1pr(101)
         MENUITEM Abm de: Barrios               " ACTION menu1pr(102)
         MENUITEM Abm de: Localidades           " ACTION menu1pr(1022)
         MENUITEM Abm de: Zonas                 " ACTION menu1pr(1021)
         MENUITEM Abm de: Comercios             " ACTION menu1pr(103)
         MENUITEM Abm de: Tipos de Comercio     " ACTION menu1pr(1031)
         MENUITEM Abm de: Códigos de Operación  " ACTION menu1pr(107)
         MENUITEM Abm de: Empresas              " ACTION menu1pr(104)
         MENUITEM Abm de: Rubros                " ACTION menu1pr(1041)
         MENUITEM Abm de: Circulares            " ACTION menu1pr(120)
         MENUITEM Abm Tipo de Unidades " ACTION menu1pr(9971)
         MENUITEM Consulta de Comercios BC      " ACTION menu1pr(1032)
      ENDMENU
   ENDMENU
   MENUITEM "Creditos"
   MENU
      MENUITEM Carga (F6)              " ACTION menu1pr(201)
      MENUITEM Recibos (F8)            " ACTION menu1pr(202)
      MENUITEM Cuenta Corriente        " ACTION menu1pr(203)
      MENUITEM Acta de Cancelacion     " ACTION menu1pr(2032)
      MENUITEM Recibo de Act.Monetaria " ACTION menu1pr(2033)
      MENUITEM Recibos Credito en Abog." ACTION menu1pr(2031)
      MENUITEM Recibos Tarjeta en Abog." ACTION menu1pr(20314)
      MENUITEM "Anulacion de Comprobantes"
      MENU
         MENUITEM "Anula. Recibo Act.Monet." ACTION menu1pr(20331)
         MENUITEM "Anulacion Recibos Hono. " ACTION menu1pr(20312)
         MENUITEM "Anulación Recibos       " ACTION menu1pr(204)
         MENUITEM "Anulación Facturas      " ACTION menu1pr(205)
      ENDMENU
      MENUITEM Modificación Clientes   " ACTION menu1pr(206)
      MENUITEM Modificación Creditos   " ACTION menu1pr(207)
      MENUITEM Modificación Contratos  " ACTION menu1pr(2071)
      MENUITEM Recibo de Mutuales (Imp)" ACTION menu1pr(208)
      MENUITEM Recibo de Abogados (Imp)" ACTION menu1pr(209)
      MENUITEM Modifica Tira           " ACTION menu1pr(210)
      MENUITEM Créditos Exentos        " ACTION menu1pr(211)
      MENUITEM Mutuales Ingreso/Egreso " ACTION menu1pr(212)
      MENUITEM Confirmacion de Datos   " ACTION menu1pr(214)
      MENUITEM Confirmacion de InfoCome" ACTION menu1pr(2141)
      MENUITEM Impresion de Informes   " ACTION menu1pr(2143)
      MENUITEM Informe de Conf.de Datos" ACTION menu1pr(215)
      MENUITEM Carga Rechazos de Creditos" ACTION menu1pr(217)
      MENUITEM Consulta BCRA           " ACTION menu1pr(2142)
   ENDMENU
   MENUITEM "Autorizaciones"
   MENU
      MENUITEM Carga        (F3) " ACTION menu1pr(301)
      MENUITEM Anulacion Tarjetas" ACTION menu1pr(302)
      MENUITEM Presupuesto  (F4) " ACTION menu1pr(303)
      MENUITEM Presup Adelantos  " ACTION menu1pr(3031)
      MENUITEM Ver Cambio Moneda " ACTION menu1pr(3032)
      MENUITEM Control de Limites" ACTION menu1pr(304)
      MENUITEM Ventas p/vendedor " ACTION menu1pr(305)
   ENDMENU
   MENUITEM "Cupones"
   MENU
      MENUITEM "Carga         (F7) " ACTION menu1pr(401)
      MENUITEM "Liquidacion        "
      MENU
         MENUITEM "Sin Limites Cargados   " ACTION menu1pr(1090)
         MENUITEM "Fechas de Cierre      " ACTION menu1pr(111)
         MENUITEM "Total de Cupones " ACTION menu1pr(60821)
         MENUITEM "Totales de Cobranzas    " ACTION menu1pr(60510)
         MENUITEM "Debitos por entrar " ACTION menu1pr(6063)
         MENUITEM "Carga de Debitos " ACTION menu1pr(701)
         MENUITEM "Gen. Liq. de Debitos" ACTION menu1pr(7021)
         MENUITEM "Debitos por Servicios" ACTION menu1pr(6061)
         MENUITEM "Control Difer. Tarjetas         " ACTION menu1pr(510)
         MENUITEM "Gastos de Resumen" ACTION menu1pr(40211)
         MENUITEM "Generación de Liquidacion" ACTION menu1pr(4021)
         MENUITEM "Total de Cupones x Cierres" ACTION menu1pr(6082)
         MENUITEM "Resúmen de Liquidacion " ACTION menu1pr(4023)
         MENUITEM "Resúmen Detallado" ACTION menu1pr(40231)
      ENDMENU
      MENUITEM "Resumenes        "
      MENU
         MENUITEM "Impresión  " ACTION menu1pr(4022)
         MENUITEM "Impres.Ind." ACTION menu1pr(4024)
         MENUITEM "Resúmen II " ACTION menu1pr(4025)
         MENUITEM "Pie Resumen" ACTION menu1pr(4026)
         MENUITEM "Sobres Res." ACTION menu1pr(4028)
         MENUITEM "Ctrl.Envios" ACTION menu1pr(4027)
         MENUITEM "Sob.Sin Res" ACTION menu1pr(4029)
         MENUITEM "Vencimientos" ACTION menu1pr(40291)
         MENUITEM Cobros        (F9) " ACTION menu1pr(403)
      ENDMENU
      MENUITEM Cuenta Corriente   " ACTION menu1pr(404)
   ENDMENU
   MENUITEM "Comercios          "
   MENU
      MENUITEM "Orden de Pago      " ACTION menu1pr(4051)
      MENUITEM "Orden de Pago Cred." ACTION menu1pr(40511)
      MENUITEM "Anulación de Orden " ACTION menu1pr(4052)
      MENUITEM "Pagos a Comercios  " ACTION menu1pr(4053)
      MENUITEM "Resma de Cheques   " ACTION menu1pr(40533)
      MENUITEM "Cheques a Comercios" ACTION menu1pr(40531)
      MENUITEM "Cheques x Comercio " ACTION menu1pr(405313)
      MENUITEM "Reimpresion Cheques" ACTION menu1pr(405312)
      MENUITEM "Anulacion Ch. Com. " ACTION menu1pr(40532)
      MENUITEM "Cuenta Corriente   " ACTION menu1pr(4054)
      MENUITEM "Cons.Cup.x Ord.Pag." ACTION menu1pr(4055)
      MENUITEM "Reimpresión Or.Pag." ACTION menu1pr(4056)
      MENUITEM "Modif.Forma Pago   " ACTION menu1pr(4057)
      MENUITEM "Listado de Comerc. " ACTION menu1pr(4058)
      MENUITEM "diskette de Comerc." ACTION menu1pr(4059)
      MENUITEM "Creditos x Comercio" ACTION menu1pr(4060)
      MENUITEM Modif. Cupones     " ACTION menu1pr(406)
      MENUITEM Consulta de Cupones" ACTION menu1pr(407)
      MENUITEM Compras sin liquidar." ACTION menu1pr(408)
      MENUITEM Ver Fechas de Pago.  " ACTION menu1pr(4081)
   ENDMENU
   MENUITEM "Varios"
   MENU
      MENUITEM "SEVEN COMPLETO    " ACTION menu1pr(50712)
      MENUITEM "SEVEN PARCIAL            "
      MENU
         MENUITEM "Cartas de Seven Proceso  " ACTION menu1pr(50711)
         MENUITEM "Altas al seven CREDITOS  " ACTION menu1pr(5071)
         MENUITEM "Altas al seven FACIL CARD " ACTION menu1pr(5072)
         MENUITEM "Altas al seven A.J.CREDI." ACTION menu1pr(5073)
         MENUITEM "Altas al seven A.J.TARJ. " ACTION menu1pr(5074)
         MENUITEM "Listado de Altas         " ACTION menu1pr(5075)
         MENUITEM "Bajas al seven CREDITOS  " ACTION menu1pr(5076)
         MENUITEM "Bajas al seven FACIL CARD " ACTION menu1pr(5077)
         MENUITEM "Bajas al seven A.J. CRED " ACTION menu1pr(5078)
         MENUITEM "Bajas al seven A.J. FACIL " ACTION menu1pr(5079)
         MENUITEM "Listado de Bajas         " ACTION menu1pr(5080)
         MENUITEM "Disco de SEVEN           " ACTION menu1pr(5081)
         MENUITEM "Mantenimiento Altas      " ACTION menu1pr(5084)
         MENUITEM "Mantenimiento Bajas      " ACTION menu1pr(5085)
         MENUITEM "Mantenimiento Nuevo      " ACTION menu1pr(5086)
         MENUITEM "Cambios de Estado         " ACTION menu1pr(5087)
         MENUITEM "Actualizacion Base de Dato" ACTION menu1pr(50871)
         MENUITEM "Control de Archivos ......" ACTION menu1pr(50872)
         MENUITEM "Mail                      " ACTION menu1pr(50873)
      ENDMENU
      MENUITEM "Cartas de mora           "
      MENU
         MENUITEM "Impresion de Cartas Tarj/Cred  " ACTION menu1pr(5050)
         MENUITEM "Listado de Cartas Tarj/Cred    " ACTION menu1pr(50501)
         MENUITEM "Carga de Mora 1, 2 y 3         " ACTION menu1pr(5051)
         MENUITEM "Carga Morosos de FACIL          " ACTION menu1pr(5053)
         MENUITEM "Cartas de FACIL Individual      " ACTION menu1pr(5055)
         MENUITEM "Anular cartas de mora 1, 2 y 3 " ACTION menu1pr(5056)
         MENUITEM "Anular cartas de FACIL Card     " ACTION menu1pr(5057)
         MENUITEM "Carga Carta Indep. Crédito     " ACTION menu1pr(5059)
         MENUITEM "Anular cartas de Creditos Indi." ACTION menu1pr(5067)
         MENUITEM "Cartas a Empresas              " ACTION menu1pr(50671)
         MENUITEM "Estadisticas de Cartas         " ACTION menu1pr(50672)
      ENDMENU
      MENUITEM "Llamados por teleprom   "
      MENU
         MENUITEM "LLamados por creditos  " ACTION menu1pr(50901)
         MENUITEM "Grabar LLamados        " ACTION menu1pr(50902)
         MENUITEM "Listado de LLamados    " ACTION menu1pr(50903)
      ENDMENU
      MENUITEM "Cartas Varios            "
      MENU
         MENUITEM "Listado de Cartas No Recibidas " ACTION menu1pr(8242)
         MENUITEM "Listado de Cartas              " ACTION menu1pr(8249)
         MENUITEM "Listado de Cartas Efrain       " ACTION menu1pr(82493)
         MENUITEM "Listado de Cartas SerCor       " ACTION menu1pr(82492)
         MENUITEM "Curso de Cartas                " ACTION menu1pr(82491)
         MENUITEM "Cartas Devueltas.              " ACTION menu1pr(824)
         MENUITEM "Reactivar envio de Cartas.     " ACTION menu1pr(825)
         MENUITEM "Promocion dia de la madre      " ACTION menu1pr(82411)
      ENDMENU
      MENUITEM Cambio de Moneda (F1)    " ACTION menu1pr(5030)
      MENUITEM Indexación               " ACTION menu1pr(501)
      MENUITEM Consultas (F2)           " ACTION menu1pr(503)
      MENUITEM "Acción Judicial          "
      MENU
         MENUITEM "Consulta de Ext.Jud.          " ACTION menu1pr(5068)
         MENUITEM "Listado de Prep. de Ext.Judic." ACTION menu1pr(5069)
      ENDMENU
      MENUITEM Tabla de cuotas          " ACTION menu1pr(504)
      MENUITEM Consulta Detallada" ACTION menu1pr(509)
      MENUITEM Listado Canc.A.J.  SEVEN " ACTION menu1pr(5082)
      MENUITEM Listado Incobr. no SEVEN " ACTION menu1pr(5083)
      MENUITEM Control Tarjetas II      " ACTION menu1pr(511)
      MENUITEM "Créditos        "
      MENU
         MENUITEM "Cartas Invitacion a Creditos   " ACTION menu1pr(50502)
         MENUITEM "Listado de Cartas de Invitacion" ACTION menu1pr(50503)
         MENUITEM "Cartas creditos en dolares     " ACTION menu1pr(8243)
         MENUITEM "Cartas creditos hipotecarios   " ACTION menu1pr(8245)
         MENUITEM "Vivienda Unica                 " ACTION menu1pr(82451)
         MENUITEM "Listado Cartas Creditos en Dol." ACTION menu1pr(8244)
         MENUITEM "Listado Cartas Creditos Hipotecarios." ACTION menu1pr(82441)
      ENDMENU
      MENUITEM Salida    (F10)   " ACTION .t.
      MENUITEM BUSCAR    (ALT_F8)   " ACTION .t.
      MENUITEM Gestion de Archivo  " ACTION menu1pr(997)
   ENDMENU
   MENUITEM "Informes"
   MENU
      MENUITEM "Pronósticos     "
      MENU
         MENUITEM "Ctas.Decl.Impagas  " ACTION menu1pr(6013)
      ENDMENU
      MENUITEM "Subdiarios     "
      MENU
         MENUITEM "Altas Créditos        " ACTION menu1pr(6031)
         MENUITEM "Recibos               " ACTION menu1pr(6033)
         MENUITEM "Cupones por Comercio    " ACTION menu1pr(6052)
         MENUITEM "Cupones Cargados        " ACTION menu1pr(6054)
         MENUITEM "Pagos a Comercios       " ACTION menu1pr(6055)
         MENUITEM "Cambios de Domicilio    " ACTION menu1pr(6060)
         MENUITEM "Plazos Fijos            " ACTION menu1pr(6065)
         MENUITEM "Saldos Créditos       " ACTION menu1pr(6032)
         MENUITEM "Saldo de Tarjetas     " ACTION menu1pr(6035)
         MENUITEM "Saldo de Tarjetas Leg." ACTION menu1pr(60355)
         MENUITEM "Saldo de MUTUOS       " ACTION menu1pr(60357)
      ENDMENU
      MENUITEM "Créditos        "
      MENU
         MENUITEM "Cancelados            " ACTION menu1pr(6034)
         MENUITEM "Actas Canceladas      " ACTION menu1pr(60341)
         MENUITEM "Actas Sin Firmar      " ACTION menu1pr(60342)
         MENUITEM "Actas Vencidas        " ACTION menu1pr(60343)
         MENUITEM "Planilla de Mutuales  " ACTION menu1pr(6037)
         MENUITEM "Recibos Anulados      " ACTION menu1pr(6038)
         MENUITEM "Creditos no Cancelados" ACTION menu1pr(6039)
         MENUITEM "Informe de Legales    " ACTION menu1pr(6040)
         MENUITEM "Dist.Capital Interes  " ACTION menu1pr(216)
         MENUITEM "Sellados de Pagares   " ACTION menu1pr(216999)
         MENUITEM "Creditos en Incobrab. " ACTION menu1pr(100002)
         MENUITEM "Creditos que no operan" ACTION menu1pr(100003)
         MENUITEM "Creditos RM           " ACTION menu1pr(100004)
         MENUITEM "Control de Ant Clientes " ACTION menu1pr(100005)
      ENDMENU
      MENUITEM "Tarjetas/Cup.   "
      MENU
         MENUITEM "Proyeccion de Deuda     " ACTION menu1pr(6051)
         MENUITEM "Cupones por liquidación " ACTION menu1pr(6053)
         MENUITEM "Retenciones a Comercios " ACTION menu1pr(60551)
         MENUITEM "Ordenes de Pagos a Com. " ACTION menu1pr(6056)
         MENUITEM "Ordenes de Pagos a Pagar" ACTION menu1pr(6058)
         MENUITEM "Ordenes de Pagos(Carga) " ACTION menu1pr(60581)
         MENUITEM "Ord.Sin Abonar S/Cheques" ACTION menu1pr(60582)
         MENUITEM "Tarjetas Vencidas       " ACTION menu1pr(6059)
         MENUITEM "Resumen Cupones x liq   " ACTION menu1pr(60511)
         MENUITEM "Listado de Tarjetas     " ACTION menu1pr(60512)
         MENUITEM "Inven.de Tarjetas Leg." ACTION menu1pr(60356)
         MENUITEM "Tarjetas que no operan" ACTION menu1pr(100001)
      ENDMENU
      MENUITEM "Autorizaciones  "
      MENU
         MENUITEM "Créditos  " ACTION menu1pr(6041)
         MENUITEM "Tarjetas  " ACTION menu1pr(6042)
      ENDMENU
      MENUITEM "Débitos         "
      MENU
         MENUITEM "por Titular        " ACTION menu1pr(6062)
         MENUITEM "Bajas de Debitos   " ACTION menu1pr(6064)
      ENDMENU
      MENUITEM "Boletín         "
      MENU
         MENUITEM "Alta/Baja/Consulta   (ALT+F2) " ACTION menu1pr(5068)
         MENUITEM "Abm de: Boletín               " ACTION menu1pr(113)
         MENUITEM "Control de Cambios    " ACTION menu1pr(6071)
         MENUITEM "Impresión             " ACTION menu1pr(6072)
         MENUITEM "Listado por motivo    " ACTION menu1pr(6073)
         MENUITEM "Pagina Web            " ACTION menu1pr(6074)
         MENUITEM "Posibles Altas y Bajas" ACTION menu1pr(6075)
      ENDMENU
      MENUITEM "Legales         "
      MENU
         MENUITEM "Tarjetas en legal dgi" ACTION menu1pr(608711)
         MENUITEM "Créditos en legal dgi" ACTION menu1pr(608721)
         MENUITEM Cup.en Juicio   " ACTION menu1pr(60822)
      ENDMENU
      MENUITEM "IVA Ventas      "
      MENU
         MENUITEM "Creditos Cart.Activa " ACTION menu1pr(60831)
         MENUITEM "Creditos C.Act.Deta. " ACTION menu1pr(60331)
         MENUITEM "Legales (Cred.y F.C.)" ACTION menu1pr(60832)
         MENUITEM "Legales (Detallado)  " ACTION menu1pr(60833)
         MENUITEM "Cupones Financiacion " ACTION menu1pr(60834)
         MENUITEM "Resumenes Facil Card " ACTION menu1pr(60841)
         MENUITEM "Ord. de Pagos (IVA)  " ACTION menu1pr(6057)
         MENUITEM Sellados            " ACTION menu1pr(6084)
      ENDMENU
      MENUITEM "Tarjetas Mora       "
      MENU
         MENUITEM "Tarjetas Cart.Activa " ACTION menu1pr(60851)
         MENUITEM "Tarjetas en Legales  " ACTION menu1pr(60852)
      ENDMENU
      MENUITEM Créditos Mora       " ACTION menu1pr(6086)
      MENUITEM Cred.x Empresas     " ACTION menu1pr(60861)
      MENUITEM Cred.x Emp.x Per    " ACTION menu1pr(60862)
      MENUITEM Liq.Cobrador        " ACTION menu1pr(6087)
      MENUITEM Lis.Emp.Publicos    " ACTION menu1pr(6088)
      MENUITEM Conf.Pendientes     " ACTION menu1pr(6089)
      MENUITEM Creditos Pendientes " ACTION menu1pr(60891)
      MENUITEM Vto Contr.Trab. " ACTION menu1pr(6090)
   ENDMENU
   MENUITEM "Debitos"
   MENU
      MENUITEM "Liquidación      "
      MENU
      MENUITEM "Baja de liquidación" ACTION menu1pr(7022)
      ENDMENU
   ENDMENU
   MENUITEM "Otros"
   MENU
      MENUITEM "Mensajes              "
      MENU
         MENUITEM "Abm de: Mensajes  (F5)" ACTION menu1pr(801)
         MENUITEM "Promesas de Pago (Alt+F5)" ACTION menu1pr(8011)
         MENUITEM "Listado de Mensajes   " ACTION menu1pr(802)
         MENUITEM "Listado de Promesas   " ACTION menu1pr(803)
         MENUITEM "Baja de Mensajes II   " ACTION menu1pr(805)
      ENDMENU
      MENUITEM "Movimientos de Caja   "
      MENU
         MENUITEM "Carga de Ingr./Egr.   " ACTION menu1pr(826)
         MENUITEM "Canje de Valores      " ACTION menu1pr(8261)
         MENUITEM "Pases entre Cajas     " ACTION menu1pr(8262)
         MENUITEM "Carga de Vales        " ACTION menu1pr(8264)
         MENUITEM "Confirmacion de Vales " ACTION menu1pr(8265)
         MENUITEM "Conf.Ord.Pago         " ACTION menu1pr(832)
         MENUITEM "Conf.Debitos          " ACTION menu1pr(843)
         MENUITEM "Ord.Pago Gastos       " ACTION menu1pr(831)
         MENUITEM "Ord.Pago Gastos Jud.  " ACTION menu1pr(834)
         MENUITEM "Ord.Pago Cambio Ch.Pr." ACTION menu1pr(846)
         MENUITEM "Abm de: Proveedores       "  ACTION menu1pr(10001)
         MENUITEM "Compras                   "  ACTION menu1pr(10002)
         MENUITEM "Pagos en Cta.Cte          "  ACTION menu1pr(10003)
         MENUITEM "Comisiones Cobro Express  "  ACTION menu1pr(10020)
         MENUITEM "Cobro Comisiones Cob.Exp. "  ACTION menu1pr(10021)
      ENDMENU
      MENUITEM "Anulacion y Modificaciones de Caja"
      MENU
         MENUITEM "Anulacion de O.Pago   " ACTION menu1pr(842)
         MENUITEM "Anulacion Mov.Varios  " ACTION menu1pr(853)
         MENUITEM "Modifica Tira O.Pago  " ACTION menu1pr(8531)
         MENUITEM "Modifica Imputa O.Pago" ACTION menu1pr(85311)
         MENUITEM "Anulacion de Compras      "  ACTION menu1pr(10004)
         MENUITEM "Modificacion de NºFactura "  ACTION menu1pr(100041)
      ENDMENU
      MENUITEM "Informes de Caja      "
      MENU
         MENUITEM "Movimientos Varios    " ACTION menu1pr(830)
         MENUITEM "Ingresos/Egresos      " ACTION menu1pr(10009)
         MENUITEM "Detalle de Gastos     " ACTION menu1pr(837)
         MENUITEM "Detalle de Ingresos   " ACTION menu1pr(838)
         MENUITEM "Detalle de Egresos    " ACTION menu1pr(839)
         MENUITEM "Detalle de Debitos    " ACTION menu1pr(845)
         MENUITEM "O.Pago sin confirmar " ACTION menu1pr(844)
         MENUITEM "Compras en Cta.Cte.  "  ACTION menu1pr(10005)
         MENUITEM "Cta.Cte. de Proveed. "  ACTION menu1pr(10008)
         MENUITEM "Resumen Cta.Cte. Prov"  ACTION menu1pr(10011)
         MENUITEM "Libro IVA Compras    "  ACTION menu1pr(10006)
         MENUITEM "Reimpresion de O.P.  "  ACTION menu1pr(10007)
         MENUITEM "Reimprime Pase        " ACTION menu1pr(8263)
         MENUITEM "Reimprime Tiras       " ACTION menu1pr(82631)
      ENDMENU
      MENUITEM    "Cheques de Terceros "
      MENU
         MENUITEM "Ord.Pago Op.A3        " ACTION menu1pr(829)
         MENUITEM "Ord.Pago Dev.Fondo Gar" ACTION menu1pr(8291)
         MENUITEM "Cheques Devueltos     " ACTION menu1pr(833)
         MENUITEM "Egreso Ch.Terceros.   " ACTION menu1pr(835)
         MENUITEM "Modif.Egreso Ch.Ter.  " ACTION menu1pr(836)
         MENUITEM "Informe de Ch.Terc.   " ACTION menu1pr(841)
         MENUITEM "Informe Plazos Fijos  " ACTION menu1pr(8412)
         MENUITEM "Recibo de Ch.Terc.    " ACTION menu1pr(847)
         MENUITEM "Cambio Estado Ch.Terc." ACTION menu1pr(8471)
         MENUITEM "Vencimientos          " ACTION menu1pr(848)
         MENUITEM "Consulta Ch.Terceros  " ACTION menu1pr(849)
         MENUITEM "Auditoria Ch.Terceros " ACTION menu1pr(8492)
      ENDMENU
      MENUITEM    "Banco "
      MENU
         MENUITEM "Depos/Extr. Efect. " ACTION menu1pr(827)
         MENUITEM "Carga Plazo Fijo   " ACTION menu1pr(905)
         MENUITEM "Cobranza Plazo Fijo" ACTION menu1pr(906)
         MENUITEM "Cheques por Cred.  " ACTION menu1pr(904)
         MENUITEM "Debitos y Creditos " ACTION menu1pr(901)
         MENUITEM "Cta.Cte. Bancaria  " ACTION menu1pr(902)
         MENUITEM "Conciliacion Banc. " ACTION menu1pr(903)
         MENUITEM "Consulta Ch.Propios   " ACTION menu1pr(8491)
         MENUITEM "Deposito Cobro Express" ACTION menu1pr(84911)
         MENUITEM "Listar Dep.Cob.Express" ACTION menu1pr(84912)
         MENUITEM Ver Firma             " ACTION menu1pr(804)
         MENUITEM Cambio Tasa BCRA      " ACTION menu1pr(8041)
         MENUITEM Cambio de Venc.Cred.  " ACTION menu1pr(806)
      ENDMENU
      MENUITEM "Cobrador              "
      MENU
         MENUITEM "Carga de Cobrador     " ACTION menu1pr(812)
         MENUITEM "Carga de Info.Cob.    " ACTION menu1pr(8122)
         MENUITEM "Listado              " ACTION menu1pr(60878)
         MENUITEM "Imprime Formulario    " ACTION menu1pr(8123)
         MENUITEM "Mantenimiento Cobrador" ACTION menu1pr(8124)
      ENDMENU
      MENUITEM "Reloj                 "
      MENU
         MENUITEM "Ctrl. de Reloj        " ACTION menu1pr(814)
         MENUITEM "Horas menusales       " ACTION menu1pr(815)
         MENUITEM "Borrar Reloj          " ACTION menu1pr(8151)
         MENUITEM "Arregla Reloj         " ACTION menu1pr(8152)
      ENDMENU
      MENUITEM "Bases de Datos        "
      MENU
         MENUITEM "Listado de Base Datos " ACTION menu1pr(816)
         MENUITEM "Clientes sin Fec.Nac. " ACTION menu1pr(817)
         MENUITEM "Listado de Cumpleaños " ACTION menu1pr(813)
         MENUITEM "ABM Tipos de Listas   " ACTION menu1pr(820)
         MENUITEM "Listas de Clientes    " ACTION menu1pr(818)
         MENUITEM "Listados de Listas Cl " ACTION menu1pr(819)
         MENUITEM "Mujeres Casadas       " ACTION menu1pr(8191)
if upper(alltrim(lnetname()))$"^:1.0^:10.0^"
         MENUITEM "Cambio de clave." ACTION menu1pr(823)
endif
      ENDMENU
      MENUITEM "Seguro de Vida "
      MENU
         MENUITEM "Consulta Seguro de Vida      " ACTION menu1pr(85211)
         MENUITEM "Cambia Estado Seguro de Vida " ACTION menu1pr(8521)
         MENUITEM "Listado de Seguro de Vida " ACTION menu1pr(85212)
         MENUITEM "Carga de Persona Fallecida " ACTION menu1pr(85213)
      ENDMENU
      MENUITEM "Incentivos            "
      MENU
         MENUITEM "Comisiones                " ACTION menu1pr(9991)
         MENUITEM "Autoriza Cred.            " ACTION menu1pr(9992)
         MENUITEM "Tabla de Porc.            " ACTION menu1pr(9994)
         MENUITEM "Tarj.Entregadas Promotoras" ACTION menu1pr(9995)
         MENUITEM Control de Celulares" ACTION menu1pr(8888)
      ENDMENU
      MENUITEM "Mantenimiento         "
      MENU
         MENUITEM "Puertos de Impresoras " ACTION menu1pr(998)
         MENUITEM "Requerimientos." ACTION menu1pr(854)
         MENUITEM "Pendientes.    " ACTION menu1pr(855)
         MENUITEM "Confirmacion   " ACTION menu1pr(856)
         MENUITEM "Test boletin   " ACTION menu1pr(990)
         MENUITEM "Control EJ     " ACTION menu1pr(9990)
         MENUITEM "test pt        " ACTION menu1pr(992)
         MENUITEM "SMS " ACTION menu1pr(1)
      ENDMENU
   ENDMENU
ENDMENU

return omenu

//----------------------------------------------------------------------------//

STATIC FUNCTION BmpTiled( hDC, oWnd, oBmp )

   local nWidth := oWnd:nWidth(), nHeight := oWnd:nHeight()
   local nRow := 0, nCol := 0, n
   local nBmpWidth  := oBmp:nWidth(),  nBmpHeight := oBmp:nHeight()

   if oBmp:hBitmap == 0
      return nil
   endif

   while nRow < nHeight
      nCol = 0
      while nCol < nWidth
         PalBmpDraw( hDC, nRow, nCol, oBmp:hBitmap )
         nCol += nBmpWidth
      end
      nRow += nBmpHeight
   end

return nil

//----------------------------------------------------------------------------//

procedure AppSys  // Alaska XBase++ requirement

return
