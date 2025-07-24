#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions

**********
Function menu2Pr(op)
local Scr:= SaveScreen()
MenuTit("Menu General")
While .T.
  // MODIFICAR PARA QUE NO SE CIERREN LAS BASES MAS USADAS
  dbCommitAll()
  dbUnLockAll()
  Close Data
  DispKey()
  Do Case
  // Archivos      
  Case op==50901
    MenuTit("Llamados a mora por teleprom Creditos")
    crllamadas()
  Case op==509011
    MenuTit("Llamados a mora por teleprom Tarjetas")
    trllamadas()
  Case op==8041
    MenuTit("Cambio de Tasa BCRA")
    CAMBIOTASA()
  Case op==50902
    MenuTit("Grabar Llamados")
    grabollamadas()
  Case op==50903
    MenuTit("Listado de Llamados")
    LogLlamadas()
  Case op==50904
    MenuTit("Whatsapp Creditos")
    WspLlamadas()
  Case op==50905
    MenuTit("Whatsapp Listados")
    LogWsp()
  Case op==50712
    MenuTit("Proceso de SEVEN completo")
    SevenCompleto()
  Case op==50711
    MenuTit("Proceso de SEVEN Actualizacion de Morosos")
    CambiaMorosos(.f.)
  Case op==5071
    MenuTit("Altas al SEVEN CREDITOS")
    Altas_Seven()
  Case op==507111
    MenuTit("SEVEN ALQUILER")
    SevenALQ()
  Case op==5072
    MenuTit("Altas al SEVEN TARJETAS")
    Altas_SBlue()
  Case op==5073
    MenuTit("Altas al SEVEN CREDITOS A.Judicial")
    Altas_JSeven()
  Case op==5074
    MenuTit("Altas al SEVEN TARJETAS A.Judicial")
    Altas_BJSeven()
  Case op==5075
    MenuTit("Listado de Altas al SEVEN")
//    Lis_Altas()
    lisSeven("A")
  Case op==5076
    MenuTit("Bajas del SEVEN CREDITOS")
    Bajas_Seven()
  Case op==5077
    MenuTit("Bajas del SEVEN TARJETAS")
    Bajas_SBlue()
  Case op==5078
    MenuTit("Bajas del SEVEN A.JUDICIAL CREDITOS")
    Bajas_JSeven()
  Case op==5079
    MenuTit("Bajas del SEVEN A.JUDICIAL TARJETAS")
    Bajas_SJBlue()
  Case op==5080
    MenuTit("Listado de Bajas al SEVEN")
    //Lis_Bajas()
    lisSeven("B")
  Case op==5081
    MenuTit("Disco de SEVEN")
    Carga_Disco()
  Case op==5082
    MenuTit("Listados de Cancel. en SEVEN")
    cance_seven()
  Case op==5083
    MenuTit("Listados de Incob. no SEVEN")
    inco_nosev()
  Case op==5084
    MenuTit("Mantenimientos de Altas SEVEN")
    //ABM_ASEVEN()
  Case op==5085
    MenuTit("Mantenimientos de Bajas SEVEN")
    //ABM_BSEVEN()
  Case op==5086
    MenuTit("Mantenimientos de SEVEN")
    ABM_ABSEVEN()
  Case op==5087
    MenuTit("Cambios de Estado")
    CambioEstado()
  Case op==50871
    MenuTit("Actualizacion de Base de Datos")
    ModiMoroso()
  Case op==50872
    MenuTit("Control de Archivos")
    reSeven()
  Case op==50873
    MenuTit("Mail")
    mailseven(.f.)
  Case op==60341
    MenuTit("Informe de Actas Canceladas")
    ActasCanc()
  Case op==20311
    MenuTit("Recibos de Honorarios")
    CargaHono()
  Case op==20312
    MenuTit("Anulacion de Recibos de Honorarios")
    AnulaHono()
  Case op==608715
    MenuTit("Informe de Cuentas por Abogado")
    LstCtasxAbo()
  Case op==608716
    MenuTit("Informe de Cuentas por Juzgado")
    CredxJuz()
  Case op==608717
    MenuTit("Saldo de Honorarios")
    LstSaldoHono()
  Case op==608718
    MenuTit("Incobrables")
    LstIncob()
  Case op==608719
    MenuTit("Sacados de Incobrables")
    LstSacaIncob()
  Case op==608720
    MenuTit("Adriana Blanco")
    CtrlAdrianaBlanco()
  Case op==608723
    MenuTit("Estado de Creditos Traspasados a Abogado")
    cuadrocred()
  Case op==60342
    MenuTit("Informe de Actas Sin Firmar")
    LstActSF()
  Case op==60343
    MenuTit("Informe Actas Vencidas")
    lstMoraActas()
  Case op==1081
    MenuTit("Consultas de Tarjetas de Cr‚dito")
    abm_Tarjetas()
  Case op==1082
    MenuTit("Modificaciones de Tarjetas de Cr‚dito")
    abm_Tarj(.f.)
  Case op==10821
    MenuTit("Recibe resumen de Tarjeta")
    RecibeResumen()
  Case op==10822
    MenuTit("Gastos de Emision de resumen de Tarjeta")
    GtoRes()
  Case op==2032
    MenuTit("Acta de Cancelacion de Creditos en Dolares")
    Acuerdo120()
  Case op==2033
    MenuTit("Recibo de Diferencia de Actualizacion.")
    Recibo120()
  Case op==20331
    MenuTit("Anulacion Recibo de Diferencia de Actualizacion.")
    AnuRecActa()
  Case op==1083
    MenuTit("Altas de Tarjetas de Cr‚dito")
    Alta_Tarj()
  Case op==10831
    MenuTit("Altas de Tarjetas de Cr‚dito Provisorias")
    TarjProv()
  Case op==1084
    MenuTit("Modificaciones de Vencimientos de Tarjetas de Cr‚dito")
    abm_Tarj(.t.)
  Case op==1085
    MenuTit("Control de Cambios de Tarjetas de Cr‚dito")
    ctrl_Cambios_Tarj()
  Case op==1086
    MenuTit("Carga de Tarjetas de Cr‚dito (Nuevas)")
    Tar_Nue()
  Case op==1087
    MenuTit("Carga de Disco de Tarjetas de Cr‚dito (Nuevas)")
    Disco_Tarj()
  Case op==10871
    MenuTit("Listado de Disco de Tarjetas de Cr‚dito (Nuevas)")
    LstDisco_Tarj()
  Case op==1088
    MenuTit("Control de Tarjetas de Cr‚dito (Nuevas)")
    Listado_Tarj()
  Case op==1089
    MenuTit("Abm de Planes Especiales de Tarjetas de Credito.")
    ABM_PlanEsp()
  Case op==10891
    MenuTit("Abm de Planes Gral de Tarjetas de Credito.")
    PlanGral()
  Case op==1090
    MenuTit("Listado de Tarjetas Sin Limites Cargados.")
    ListaSL()
  Case op==1091
    MenuTit("Solicitud/Renovacion de Tarjeta.")
    GestionTarjeta()
  Case op==10914
    MenuTit("Recepcion de Plasticos.")
    RecePlast()
  Case op==10911
    MenuTit("Control de Solicitud de Tarjeta.")
    CtrlST()
  Case op==10912
    MenuTit("Anular de Solicitud de Tarjeta.")
    AnulaSolicitud()
  Case op==10913
    MenuTit("Carga de Limites.")
    CargoLimites()
  Case op==1092
    MenuTit("Cambios de N§ Solicitud.")
    CambiarSol()
  Case op==1097
    MenuTit("Repedido de tarjeta.")
    RePedido()
  Case op==10971
    MenuTit("Anula Pedido de tarjeta.")
    AnulaPedTarj()
  Case op==10972
    MenuTit("Autoriza Pedido de tarjeta.")
    AutorizaPedidoTarj()
  Case op==1093
    MenuTit("Entrega de Plasticos.")
    LstEntregaTar()
  Case op==1098
    MenuTit("Tarjetas sin Activar.")
    LstTarSinAct()
  Case op==1099
    MenuTit("Solicitudes sin Activar.")
    LstSolSinAct()
  Case op==1100
    MenuTit("Solicitudes sin Activar.")
    LstTarjAct()
  Case op==1101
    MenuTit("Control de Movimientos de Tarjetas.")
    CtrlCodSol()
  Case op==1102
    MenuTit("Activaciones de Tarjetas.")
    LstTActxFec()
  Case op==1103
    MenuTit("Solicitudes Pendientes.")
    Lst_SolPend()
  Case op==1104
    MenuTit("Tarjetas Sin Gastos de Resumen.")
    LstTSinGtos()
  Case op==1105
    MenuTit("Listado de Solicitudes Alfabetico.")
    LstSolic()
  Case op==1094
    MenuTit("Recibo de Tarjetas.")
    RecTarj()
  Case op==1095
    MenuTit("Cartas de Recepcion no enviadas.")
    lstCartasNoEnt()
  Case op==1096
    MenuTit("Listado de Tarjetas para entregar.")
    lstTSE()
  Case op==10961
    MenuTit("Entrega de Tarjetas.")
    RetiraTarj()
  Case op==10962
    MenuTit("Devuelve de Tarjetas.")
    DevuelveTarj()
  Case op==10963
    MenuTit("Listado de Tarjetas en Transito.")
    LstTarjenRep()
  Case op==10964
    MenuTit("Listado de Tarjetas que no tienen el archivo WAB.")
    WavSinGrabar()
  Case op==109
    MenuTit("Abm de Motivos de Cambio de Tarjetas de Cr‚dito")
    abm_Motivos()
  Case op==110
    MenuTit("Abm de Feriados Nacionales")
    abm_Feriados()
  Case op==111
    MenuTit("Abm de Fechas de Cierre de Tarjetas de Cr‚dito")
    abm_Cierres()
  Case op==112
    MenuTit("Abm de Fechas de servicios con d‚bitos autom ticos.")
    abm_Servicio()
  Case op==113
    MenuTit("Abm de Bolet¡n Protectivo.")
    abm_Boletin()
  Case op==114
    MenuTit("Abm de Abogados.")
    abm_Abogados()
  Case op==115
    MenuTit("Abm de Cobradores.")
    abm_Cobrador()
  Case op==116
    MenuTit("Abm de Motivos de Gastos.")
    abm_MotGast()
  Case op==117
    MenuTit("Abm de Rechazos de Cartas.")
    ABM_MotDev()
  Case op==118
    MenuTit("Abm de Tipos de Cartas.")
    ABM_TipoCarta()
  Case op==119
    MenuTit("Abm de Tipos de Gastos.")
    ABM_TipoGas()
  Case op==1191
    MenuTit("Abm de Carpetas.")
    ABMcarpeta()
  Case op==101
    MenuTit("Abm de Clientes")
    abm_Cli()
  Case op==1011
    MenuTit("Abm de Clientes")
    abm_CliTel()
  Case op==102
    MenuTit("Abm de Barrios")
    abm_Barrios()
  Case op==1022
    MenuTit("Abm de Localidades")
    abm_localidad()
  Case op==1021
    MenuTit("Abm de Zonas")
    abm_zonas()
  Case op==103
    MenuTit("Abm de Comercios")
    abm_Comercios()
  Case op==120
    MenuTit("Abm de Circulares.")
    CargaCircular()
  Case op==121
    MenuTit("Abm de Accion a Seguir en Legales")
    abm_accion()
  Case op==1032
    MenuTit("Abm de Comercios BC")
    ABM_BComercios()
  Case op==1031
    MenuTit("Abm de Tipos de Comercios")
    ABM_TipoComerc()
  Case op==104
    MenuTit("Abm de Empresas")
    //ABM_CasaCentral()
    abm_Empresas()
  Case op==1041
    MenuTit("Abm de Rubros")
    abm_Rubros()
  Case op==106
    MenuTit("Abm de Estados de Cr‚dito")
    abm_Estados()
  Case op==107
    MenuTit("Abm de C¢digos de Operaci¢n")
    abm_CodOper()
  Case op==1071
    MenuTit("Abm de Preguntas Frecuentes")
    abm_PreguntasFrecuentes()  
  Case op==826
    MenuTit("Ingresos/Egresos Varios.")
    IngEgr()
  Case op==8261
    MenuTit("Canje de Valores")
    CambioMoneda()
  Case op==8262
    MenuTit("Pases entre Cajas")
    TransfVal()
  Case op==827
    MenuTit("Depositos en Efectivo.")
    CargaDepos()
  Case op==8271
    MenuTit("Transferencias entre cuentas propias")
    CargaTransf()
  Case op==828
    MenuTit("Diferencia Moneda Ext.")
    DifMoneda()
  Case op==832
    MenuTit("Conf.Ord.Pago")
    ConfOPago()
  Case op==829
    MenuTit("Ordenes de Pago Op.A3")
    OPA3()
  Case op==8291
    MenuTit("Ordenes de Pago Dev.Fondos de Garantia")
    OPFondoGar()
  Case op==831
    MenuTit("Ordenes de Pago Gastos")
    OPGastos()
  Case op==834
    MenuTit("Ord.Pago de Gastos Judiciales.")
    OPGasAbo()
  Case op==8341
    MenuTit("Ord.Pago de Gastos Judiciales de Cheques.")
    OPGasAboEGJ(.f.)
  Case op==83411
    MenuTit("Ord.Pago de Gastos Judiciales de Alquileres.")
    OPGasAboEGJ(.t.)
  Case op==846
    MenuTit("Ord.Pago por cambio de Ch.Prop.")
    OPCambioCh()
  Case op==847
    MenuTit("Recibo de Cheques de Terceros")
    IngCh()
  Case op==8471
    MenuTit("Cambio de Estado de Cheques de Terceros")
    ChCambEst()
  Case op==848
    MenuTit("Vencimientos de Cheques de Terceros")
    ModiVto()
  Case op==849
    MenuTit("Consulta de Cheques de Terceros")
    consucht(,.f.)
  Case op==8490
    MenuTit("Eliminar Cheques de Terceros")
    consucht(,.t.)
  Case op==849999
    MenuTit("Anulacion de Pagos a Cuenta Cheq.Terc.")
    anulapagacta()
  Case op==84999
    MenuTit("Consulta de Agenda de Cheques de Terceros")
    AgendaCht()
  Case op==8499999
    MenuTit("Actualiza datos de Clientes de Cheques de Terceros")
    ActuBaseCHT()
  Case op==8491
    MenuTit("Consulta de Cheques Propios")
    consuchp()
  Case op==84910
    MenuTit("Modificacion de Cheques Propios")
    modichp()
  Case op==849101
    MenuTit("Modificacion de Depositos")
    AnulaDepoEfe()
  Case op==84911
    MenuTit("Deposito de Cobro Express")
    GraboDepCE()
  Case op==84912
    MenuTit("Deposito de Cobro Express")
    ListarDepCE()    
  Case op==8492
    MenuTit("Auditoria de Cheques de Terceros")
    LstAudiCH()
  Case op==835
    MenuTit("Egreso de Ch.Terceros.")
    opBanco()
  Case op==836
    MenuTit("Modificacion Egreso de Ch.Terceros.")
    ConfopBanco()
  Case op==837
    MenuTit("Detalle de Gastos.")
    DetaGasVar()
  Case op==838
    MenuTit("Detalle de Ingresos.")
    InfIngresos()
  Case op==839
    MenuTit("Detalle de Egresos.")
    InfEgresos()
  Case op==845
    MenuTit("Detalle de Debitos Autom.")
    InfDebitos()
  Case op==833
    MenuTit("Cheq.Devueltos.")
    chDev()
  Case op==830
    MenuTit("Informe de Movimientos Varios")
    InfMovVarios()
  Case op==840
    MenuTit("Control de Caja")
    CtrlCaja()
  Case op==841
    MenuTit("Informe de Cheques de Terceros")
    LstCheq()
  Case op==8412
    MenuTit("Informe de Plazos Fijos")
    LstCheq(.f.)
  Case op==842
    MenuTit("Anulacion de Orden de Pago")
    AnulaOP()
  Case op==853
    MenuTit("Anulacion de Movimientos Varios")
    AnulaMov()
  Case op==8531
    MenuTit("Modifica Tira O.Pago")
    ModiTiraOP()
  Case op==85311
    MenuTit("Modifica Imputacion O.Pago")
    ModiImputaOP()
  Case op==854
    MenuTit("Carga de Requerimientos")
    Pedidos()
  Case op==843
    MenuTit("Confirmacion de Debitos")
    ConfDeb()
  Case op==844
    MenuTit("Ordenes de Pago sin Confirmar")
    InfOPSC()
  Case op==901
    MenuTit("Debitos y Creditos Bancarios")
    GastosBanc()
  Case op==902
    MenuTit("Informe de Cta.Bancaria")
    LstBanco()
  Case op==903
    MenuTit("Conciliacion de Cta.Bancaria")
    ConcBco()
  Case op==904
    MenuTit("Cheques por creditos")
    RegistraCh()
  Case op==905
    MenuTit("Carga de Plazo Fijo")
    CargaPlazoFijo()
  Case op==9053
    MenuTit("Carga de Plazo Fijo")
	plazofijoonline()
  Case op==9051
    MenuTit("Modifica de Plazo Fijo")
    CargaPlazoFijo(.t.)
  Case op==906
    MenuTit("Cobranza de Plazo Fijo")
    CobrPlazoFijo()
  Case op==10001
    MenuTit("Altas, bajas y modificaciones de Proveedores.")
    abm_entidad()
  Case op==10002
    MenuTit("Facturas de Compras." )
    cargacompras()
  Case op==10003
    MenuTit("Pagos en Cta.Cte." )
    PagosCtaCte()
  Case op==10004
    MenuTit("Anulacion de Compras de Cta.Cte." )
    AnulaFact()
  Case op==100041
    MenuTit("Modificacion de Numeros de Factura." )
    ModiFact()
  Case op==10005
    MenuTit("Saldos de Compras en Cta.Cte." )
    lstCtaCte()
  Case op==10006
    MenuTit("Iva Compras" )
    lst_ivacompras()
  Case op==10007
    MenuTit("Reimpresion de O.P." )
    ImpOP()
  Case op==10008
    MenuTit("Cta.Cte. de Proveedores" )
    InfCtaCte()
  Case op==10009
    MenuTit("Informes de Ingresos y Egresos" )
    InfIngEgr()
  Case op==10010
    MenuTit("Cobro de Alquileres" )
    Alquiler()
  Case op==10011
    MenuTit("Resumen de Cuenta Corrientes de Proveedores")
    ResCtaCte()
  Case op==814
    MenuTit("Reloj")
    lstReloj()
  Case op==815
    MenuTit("Reloj")
    lstHorasMens()
  Case op==8151
    MenuTit("Borrar Reloj")
    BorraReloj()
  Case op==8152
    MenuTit("Arregla Reloj")
    ArreglaReloj()
  Case op==5068
    MenuTit("Preparacion de ExtraJudiciales")
    PrepJud()
  Case op==5069
    MenuTit("Listado de Preparacion de ExtraJudiciales")
    LstPrepJud()
  Case op==408
    MenuTit("Preparacion de Cupones para Abogado")
    CupSL()
  Case op==217
    MenuTit("Carga Rechazos de Creditos")
    RegistraRechazos()
  Case op==60900
    MenuTit("Control de Gastos de Iniciacion de Juicio")
    LstGIJ()
  Case op==8243
    MenuTit("Cartas de Creditos en Dolares.")
    Cartadolar()
  Case op==8249
    MenuTit("Listado de Cartas.")
    LisCtrl(1)
  Case op==82493
    MenuTit("Listado de Cartas de Efrain.")
    LisCtrl(2)
  Case op==82492
    MenuTit("Listado de Cartas de SerCor.")
    LisCtrl(3)
  Case op==82491
    MenuTit("Curso de Carta.")
    CursoCarta()
  Case op==8244
    MenuTit("Listado Cartas de Creditos en Dolares.")
    LstCarDolar()
  Case op==82441
    MenuTit("Listado Cartas de Creditos Hipotecarios.")
    LstCarHipo()
  Case op==8245
    MenuTit("Cartas de Creditos Hipotecarios.")
    CarHipo()
  Case op==82451
    MenuTit("Vivienda Unica.")
    InfoHipo()
  Case op==81132
    MenuTit("Control de Saldos de Abogado.")
    LstCtrlCreJud()
  Case op==8081
    MenuTit("Renuncia")
    CarAbo()
  EndCase
  exit
EndDo
dbCommitAll()
dbUnLockAll()
Close Data
Restore Screen From scr
Return
