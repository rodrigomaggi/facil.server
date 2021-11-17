#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions

/*
    //CambiaRecDol()
    //CargarRecibos()
    //ipc()
    //InfAntiCta()
    //arretot()
    //ArreglaLI()
    //CargaGastosAdm()
    //CEJ()
    //SacoCER()
    //ArreIPAC()
    //CCred()
    //MandoCarMora()
    //proccardolar()
    //prochipoteca()
    //SaldoActas()
    //MoraInc()
    //TarjCpaSev()
    //dia2madre()
    //diamadre()
    //CartaGastos()
    //arresue()


*/

**********
Function menu1Pr(op)
local Scr
local ok1:= SetKey(K_F1)
local ok2:= SetKey(K_F2)
local ok3:= SetKey(K_F3)
local ok4:= SetKey(K_F4)
local ok5:= SetKey(K_F5)
local ok6:= SetKey(K_F6)
local ok7:= SetKey(K_F7)
local ok8:= SetKey(K_F8)
local ok9:= SetKey(K_F9)
local ok10:= SetKey(K_F10)
local ok11:= SetKey(K_F11)
local ok12:= SetKey(K_F12)
Scr:= SaveScreen()
MenuTit("Menu General")
While .T.
  // MODIFICAR PARA QUE NO SE CIERREN LAS BASES MAS USADAS
  dbCommitAll()
  dbUnLockAll()
  Close Data
  StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(myDate())))+' de '+Str(year(myDate()),4)+'.'
  DispKey()
  Do Case
  Case op==1
    //MenuTit("Cartas Tarjetas sin activar X promociones")
    //CartasFaltaPapel()
    //lstCtrlTarjBsDias()
    //lstCtrlCanc()
    //PremioNaipe()
    //nh53()
    //borracaja()
    //oper_tarj()
    //CtrlSaldosTL()
    //CEJ()
    //cartapp1()
    //arreliq()
    //sendsms()
    //borraliq()
    //ControlDifTar()
    //controlsev()
    //controlppc()
    //testfifa()
    //auxsaldoseg()
    //arreglaeq()
    //puntosxdni()
    //agrupa60()
    //ControlPPC()
    //arrectacte()
    //cartanavidad()
    //SaldoChGJ()
    //ctrlchterc()
    //ChequesSeven()
    //ActuBaseCHT()
    //sinmail()
    //mailTarj()
    //crmail()
    //rctrlimpu()
    //MailTarjNoOpera()
    //caminotti()
    //mora3mail()
    //lisinco()
    //reimprerectar()  
    //trmoramail()
    //empleosxcliente(20369434)
    //ctrlentgj()
    //importaadrian()
    //error("testqpr")
    //testqpr()
    //presumoratoria()
    //arrelt()
    //arrebole()
    //testliq()
    //est_tarjetas()
    //importakaplan()
    //ctrlbb1()
    //mailmoraalq()
    //ajusellados()
    //recibofiscal()
    //info2Creditosomas()
    //ReciboFiscalAbog()
    //bcra_ajuLiq()
    //arrebcra()
    //retrasmitirop()
    //archretenciones()
    //ic()
    //creditosgv()
    //ReciboFE()
    //citi_ventas()
    //arre_cae()
    //print_cierre()
    //InfoTarjetaActivas()
    //InfoTarjetaOpera2017()
    //Adel_Imp_2017()
    //CuponesxComercio_2017()
    //cargalimapartirsalario()
    //cobranzaintegrada()
    //ziptransferencia("10000258",fstday(date())-1,"N")
    //FactInd()
	//ctrl_cambioabog()
	//coblegalesnuevo()
	//newlismoracred()
	//carga_judic_new()
	//arrefoto()
	//ctrlincob()
	//citiventas2()
	//mailscobranzas()
	//plazofijoonline()

	/*
  xrecibo:= "B2-463925     "
  xfecha:= ctod("10/09/2021")
  cobdni:= 5698136
  while .t.
    print_recibo(xrecibo,xfecha,cobdni)
    xrecibo:= rec_fac->recibo
    xfecha:= rec_fac->fecha
    cod := rec_fac->codop
    cre := rec_fac->nrocred
    mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
    cobdni:= mae_cred->codsolic
  enddo
	*/

  Case op==998822
    MenuTit("Tiras")
	lsttiras()
  Case op==50673
    MenuTit("Estaditicas de Mailing")
	EstMailing()
  Case op==998811
    MenuTit("Planilla de Depositos")
	planilla_depositos()
  Case op==123446
    MenuTit("Coeficientes Moratorias")
    ABM_coef_moratoria()
  Case op==113311
    MenuTit("Depositos/Transferencias de Clientes")
	grilla_depositos()
  Case op==5008
    MenuTit("Transparencias Tarifario Nomenclado TARIFARIOA.TXT")
    transp2()
  Case op==50071
    MenuTit("Reimprime factura electronica")
    reimprime_fe()
  Case op==500712
	servidores_afip(.t.)
  Case op==1106
    MenuTit("Imprime Solicitud de Tarjeta")
    ImprimeSolTarj()
  Case op==20001
    archretenciones()
  Case op==60651
    MenuTit("Historico de Plazos Fijos")
    ProyPF()
  Case op==82633
    MenuTit("Resumen de Gastos")
    cuadrogastos()
  Case op==826331
    MenuTit("Movimientos Caja 2")
    caja2()
  Case op==8499991
    MenuTit("Control de Cheques de Terceros")
    infochter()
  Case op==55002
    MenuTit("Cuadro de Creditos en Abogado")
    cuadrocred()
    
  Case op==55001
    MenuTit("Cuadro de Creditos Otorgados")
    vendxcred()

  Case op==123444
    MenuTit("Actualiza Email")
    buscamail()
  Case op==123445
    MenuTit("Contactos Varios")
    abm_mails()
  Case op==6002
    MenuTit("Consulta Factura de Compras")
    ConsuFactProv()
  Case op==6001
    MenuTit("Parametros")
    ConfParametros()
  Case op==555
    MenuTit("Consulta de Cheques de Terceros por proveedor")
    conschxprov()
  Case op==556
    MenuTit("Tasas BCRA para tarjeta")
    tasasbcra()
  Case op==557
    MenuTit("Tasas BCRA para tarjeta")
    tasatransp()
  
  Case op==99910
    MenuTit("Anulacion de Debitos y Creditos Bancarios")
    AnulaDCBco()
  Case op==99901
    MenuTit("ABM Promociones")
    promos()
  Case op==99902
    MenuTit("ABM Premios")
    premios()
  Case op==99903
    MenuTit("Listado de Promociones")
    lstpromos()
  Case op==99904
    MenuTit("Listado de Promociones")
    testpremio()

  Case op==2
    MenuTit("Cupones de mas de 3000 pesos")
    cuponesafip()
  Case op==8493
    MenuTit("Cta Cte. Cliente de Cheques de Terceros")
    CuadroCliCHT()
  Case op==5007
    MenuTit("Listado de Procesos")
    LstProceso()
  Case op==5006
    MenuTit("Enviar SMS")
    sendsms()
  Case op==50061
    MenuTit("Cancelar IF")
    cancelaif()
  Case op==50062
    MenuTit("Cierre X")
    cierre_xz("X")
  Case op==50063
    MenuTit("Cierre Z")
    cierre_xz("Z")
  Case op==50064
    MenuTit("Reimprime Ultimo Comprobante Fiscal")
    reimprime_cf()
  Case op==50065
    MenuTit("Reporte por fecha")
    reporte_if_fec()
  Case op==50066
    MenuTit("Nota de Credito")
    nota_credito_if()
  Case op==50067
    MenuTit("Buscar Comprobante Fiscal")
    buscafactura_if()
  Case op==50068
    MenuTit("Desbloquea Controlador Fiscal")
    desbloquea_if()
  Case op==500681
    MenuTit("Desbloquea Factura Electronica")
    desbloquea_fe()
  Case op==50069
    MenuTit("Facturacion de Varios Controlador Fiscal")
    factura_vs()
  Case op==50070
    MenuTit("Conecta/Desconecta Controlador Fiscal")
    sinfiscal()
  Case op==50072
    MenuTit("Conecta/Desconecta Sistema de Internet")
    sininternet()
  Case op==8082
    MenuTit("Paramtetros de Gastos Judiciales")
    pargasjud()
  Case op==8051
    MenuTit("Entrega de Pagares")
    EntregaPagares()
  Case op==8052
    MenuTit("Destruccion de Pagares")
    DestruPag()
  Case op==8053
    MenuTit("Anula Destruccion de Pagares")
    ArrePag()

  Case op==5005
    MenuTit("Boletin x DNI")
    infbolexdni()
  Case op==5004
    MenuTit("Arqueo parcial")
    arqparcial()
  Case op==5001
    //MenuTit("Cupones por comercio")
    //infocupxcom()
    MenuTit("Transparencias")
    transparencias()
    
  Case op==5002
    MenuTit("Financiamiento con tarjetas de credito")
    ftc()
  Case op==5003
    MenuTit("Sistema de Deudores")
    armarcd()
  Case op==50031
    MenuTit("Mail a Nosis Sistema de Deudores")
    mailnosisbcra()
  Case op==10872
    MenuTit("Bloquear Desbloquear Pedido de Tarjetas")
    BloqTarj()
  Case op==10020
    MenuTit("Comisiones Cobro Express")
    FactCE()
  Case op==10021
    MenuTit("Cobro de Comisiones Cobro Express")
    CobroCE()
  Case op==10022
    MenuTit("Cta Cte Cobro Express")
    CtaCteCE()
  Case op==81133
    MenuTit("Cobranza por abogados")
    InfCobAbo()
  Case op==8888
    MenuTit("Listado de Control de Celulares")
    LstCelu()
    
  Case op==8521
    MenuTit("Cambia Estado Seguro de Vida")
    SegVida()
  Case op==85211
    MenuTit("Consulta Seguro de Vida")
    ConsSegVida()
  Case op==85212
    MenuTit("Listado de Seguro de Vida")
    LstSegVida()
  Case op==85213
    MenuTit("Carga de Personas Fallecidas")
    SegVidaFallecido()
  Case op==852131
    MenuTit("Carga de Personas Fallecidas")
    CargaFallecido() //sin seguro de vida
  Case op==85214
    MenuTit("Listado de Seguro de Vida")
    ControlSegVida()
  Case op==8522
    MenuTit("Carta Seguro de Vida")
    CartaSeg()
  Case op==997
    MenuTit("Gestion de Archivos")
    cargocajas()
  Case op==9971
    MenuTit("ABM TIPO DE UNIDADES")
    abm_tipouni()
  Case op==9972
    MenuTit("ABM QUIEBRAS")
    abm_quiebras()
  Case op==9973
    MenuTit("ABM UIF")
    abm_UIF()
  Case op==991
    MenuTit("XXX")
    cuadabog()
  Case op==990
    MenuTit("TEST BOLETIN")
    testbole()
  Case op==998
    MenuTit("PUERTOS DE IMPRESORAS")
    abm_puertos()
  Case op==992
    MenuTit("TEST PROCE")
    lstTarjSinVarLimite()
  Case op==59991
    MenuTit("REACTIVACIONES DE TARJETAS")
    lstReactivaTarj()
  Case op==59992
    MenuTit("TARJETAS SIN COMPRAS FUTURAS")
    lstTarjSCF()
  Case op==59993
    MenuTit("CONTROL DE TARJETAS EN TRANSITO")
    CTRLTARJREP()
  Case op==9990
    MenuTit("CONTROL EJ")
    lstCtrlEJ()
  Case op==9991
    MenuTit("CONTROL COMISIONES")
    lstComi()
  Case op==9994
    MenuTit("ABM COMISIONES")
    abm_comis()
  Case op==9992
    MenuTit("AUTORIZACION DE CREDITOS")
    CRAutoriza()
  Case op==9993
    MenuTit("Test de Napies")
    TestNaipe()
  Case op==9995
    MenuTit("Test de Napies")
    LstComiPT()
  Case op==8263
    MenuTit("Reimprime Pase")
    ReImpTranVal()
  Case op==82631
    MenuTit("Reimprime Tiras")
    ReimprimeMov()
  Case op==82632
    MenuTit("Buscar Factura de Ventas")
    BuscaFact()
  Case op==8264
    MenuTit("Carga de Vales")
    MovVales()
  Case op==8265
    MenuTit("Confirmacion de Vales")
    ConfVales()

  // Creditos       ³³³
  Case op==201
    MenuTit("Carga de Cr‚ditos")
    carga()
  Case op==2011
    MenuTit("Carga de Cr‚ditos Express")
    carga(.t.)
  Case op==4081
    MenuTit("Fecha de Pago de Cupones")
    VerFechaPres()
  Case op==202
    MenuTit("Consulta de Cr‚ditos")
    consulta()
  Case op==2021
    MenuTit("Cobranza Integrada")
    cobranzaintegrada()
  Case op==203
    MenuTit("Cuenta Corriente de un Crédito")
    Listados("CC")
  Case op==2031
    MenuTit("Recibos Abogado Interno")
    CobLegales()
  Case op==20314
    MenuTit("Recibos Tarjeta Abogado")
    CobTLegales()
  Case op==204
    MenuTit("Anulación de Recibos")
    Anula_Rec()
  Case op==205
    MenuTit("Anulación de Créditos")
    Anula_Cred()
  Case op==206
    MenuTit("Modificacion de Datos de Clientes")
    MClientes()
  Case op==207
    MenuTit("Modificacion de Datos de Creditos")
    ModiCred()
  Case op==2071
    MenuTit("Modificacion de Contratos")
    ModifContr()
  Case op==208
    MenuTit("Impresion de Recibo de Mutuales")
    PrintRecMut()
  Case op==209
    MenuTit("Reimpresión de Recibos de Abogados Creditos")
    ImpAbog()
  Case op==210
    MenuTit("Modificacion de Bonos")
    modiCecor()
  Case op==211
    MenuTit("Créditos Exentos")
    creditoExento()
  Case op==212
    MenuTit("Ingreso/Egreso de Mutual")
    SacodeMutual()
  Case op==213
    MenuTit("Mutual Garante")
    GaranMutual()
  Case op==214
    MenuTit("Confirmacion de Datos")
    ConfDatos()
  Case op==2141
    MenuTit("Confirmacion de InfoCome")
    ConfInfoCome()
  Case op==2143
    MenuTit("Informes para Cobrador (Creditos Nuevos)")
    totprnCobr()
  Case op==2142
    MenuTit("Consulta SEVEN")
    verBCRA()
  Case op==21422
    MenuTit("Consulta BCRA")
    consuBCRA()
  Case op==215
    MenuTit("Listado de Confirmacion de Datos")
    LstConfDat()
  Case op==216
    MenuTit("Distribucion de Capital e Interes")
    DistCapInt()
  Case op==216999
    MenuTit("Sellados de Pagare")
    LstSellados()

  // Autorizaciones ³³³
  Case op==301
    MenuTit("Carga de Autorizaciones de Créditos y Tarjetas")
    Autoxx()
  Case op==302
    MenuTit("Anulacion de Autorizaciones de Tarjetas")
    AnulaAutoTar()
  Case op==303
    MenuTit("Presupuesto de Creditos")
    Presupuesto()
  Case op==3031
    MenuTit("Presupuesto de Adelantos en Efectivo")
    PresAdel()
  Case op==3032
    MenuTit("Ver Cambio de Moneda")
    VerCam()
  Case op==304
    MenuTit("Listado de Autorizaciones")
    lAutoriz()
  Case op==305
    MenuTit("Listado Ventas por Vendedor")
    lstCredVend()

  // Cupones        ³³³
  Case op==401
    MenuTit("Carga de Cupones")
    Cupones()
  Case op==4021
    MenuTit("Emisión de Resúmenes")
    Emite_Liq()
  Case op==40211
    MenuTit("Carga de Gasto de Resumen")
    SetGtoRes()
  Case op==4022
    MenuTit("Impresión de Resúmenes")
    Imprime_Liq()
  Case op==40221
    MenuTit("Impresión de Resúmenes")
    Imprime_Liq(.t.)
  Case op==40222
    MenuTit("Envio de Resumenes x Mail")
    mailliq()
  Case op==40223
    MenuTit("Armado de Archivo para NOSIS")
    nosis()
  Case op==402231
    MenuTit("Referencias Comerciales para NOSIS")
    altas_nosis()

  Case op==4023
    MenuTit("Informe de Resúmenes")
    Res_Liq()
  Case op==40231
    MenuTit("Informe de Resúmenes")
    DetaRes_Liq()
  Case op==4024
    MenuTit("Impresi¢n de Res£menes Individuales")
    Imprime_1Liq()
  Case op==40241
    MenuTit("Impresi¢n de Res£menes Individuales")
    Imprime_1Liq(.t.)
  Case op==4025
    MenuTit("Resúmenes con saldo menor que 15 sin compras futuras")
    Res_LiqII()
  Case op==4026
    MenuTit("Pie del Resumen")
    PieResumen()
  Case op==4027
    MenuTit("Control de Envios de Tarjetas de Credito")
    CtrlResEnv()
  Case op==4028
    MenuTit("Sobres para envio de resumenes")
    Sobres_Liq()
  Case op==4029
    MenuTit("Sobres para envio de Folleto")
    Sobres_NoLiq()
  Case op==40291
    MenuTit("Vencimientos")
    lDeudores()
  Case op==403
    MenuTit("Cobro de Tarjetas")
    Consu_Tarj()
  Case op==404
    MenuTit("Informe de Cuentas Corrientes de Tarjetas de Credito")
    lCueTarj()
  Case op==4051
    MenuTit("Orden de Pago de Cupones a Comercios")
    OrdenPagoProvis()
  Case op==40511
    MenuTit("Orden de Pago de Creditos a Comercios")
    CROrdenPagoProvis()
  Case op==4052
    MenuTit("Anula Pagos de Cupones a Comercios")
    AnulaOrdenPagoProvis()
  Case op==4053
    MenuTit("Pagos a Comercios")
    Pagos_Reales()
  Case op==40533
    MenuTit("Resma de Cheques")
    CargaResma()
  Case op==40531
    MenuTit("Cheques a Comercios")
    ChequesCom()
  Case op==405313
    MenuTit("Cheques x Comercio")
    CheqIndCom()
  Case op==405312
    MenuTit("Reimpresion Cheques a Comercios")
    ReimprimoCh()
  Case op==40532
    MenuTit("Anulacion Cheques a Comercios")
    AnulaCheqCom()
  Case op==4054
    MenuTit("Cuenta Corriente de Comercios")
    CtaCteCom()
  Case op==4055
    MenuTit("Consulta de Cupones por orden de Pago")
    Cup_x_orden()
  Case op==4056
    MenuTit("Reimpresion de Ordenes de Pago")
    Reimprime()
  Case op==40561
    MenuTit("Consulta de Ordenes de Pago")
    consultaop()
  Case op==4057
    MenuTit("Modificacion de Forma de Pago")
    Mod_P_Reales()
  Case op==4058
    MenuTit("Listado de Comercios Adheridos")
    lstComerxTip()
  Case op==4059
    MenuTit("Listado de Comercios Adheridos")
    dskComerxTip()
  Case op==4060
    MenuTit("Listado Creditos por Comercios")
    lstCrexCom()

  Case op==406
    MenuTit("Modificación de Cupones")
    Modi_Cupones()
  Case op==407
    MenuTit("Consulta de Cupones")
    ConsuCup()

  // Varios         ³³³
  Case op==501
    MenuTit("Indexación")
    nIndices()
  Case op==502
    MenDesde()
    Close Data
    MenHasta()
    Cls
    ErrorLevel(2)
    Quit
  Case op==503
    MenuTit("Consultas de DNI")
    Dni()
  Case op==5030
    MenuTit("Cambio de Moneda")
    CambMon()
  Case op==504
    MenuTit("Tabla de cálculo de monto de cuotas")
    Listados("TC")
  Case op==5050
    MenuTit("Emisión Cartas de Tarjeta y Credito")
    Cartas_CT()
  Case op==50502
    MenuTit("Emisión Cartas de Invitacion a Credito")
    CartasCCD2()
  Case op==50503
    MenuTit("Emisión Cartas de Invitacion a Credito")
    LSTCartasCCD2()
  Case op==50501
    MenuTit("Listado de Cartas de Tarjeta y Credito")
    ListoCarCT()
  Case op==5051
    MenuTit("Emisión Cartas Mora 1")
    Cartas()
    //procCartaNueva()
  Case op==5052
    MenuTit("Impresión Cartas Mora 1")
    Cartas_II()
  Case op==5053
    MenuTit("Emisión Cartas FACIL CARD")
    Cartas_Blue()
  Case op==5054
    MenuTit("Impresión Cartas FACIL CARD")
    CartasBlue_II()
  Case op==5055
    MenuTit("Carga e Impresión Cartas FACIL CARD INDIVIDUAL")
    IndCartasBlue()
  Case op==5056
    MenuTit("Anular Carga de Cartas Mora 1 y 2")
    BorroCartas_II()
  Case op==5057
    MenuTit("Anular Carga de Cartas de FACIL Card")
    BorroBCartas_II()
  Case op==5058
    MenuTit("Listar Carga de Cartas de FACIL Card")
    ListoBCartas()
  Case op==5059
    MenuTit("Carga Cartas Independiente Crédito")
    carta_indep()
  Case op==5060
    MenuTit("Listar Carga de Cartas de Crédito")
    ListoCartas()
  Case op==5061
    MenuTit("Carga de pagos en Acción Judicial de FACIL Card")
    TAccion_Jud()
  Case op==50611
    MenuTit("Pases de Tarjetas a Legales")
    TPases()
  Case op==50612
    MenuTit("Reactivar Tarjetas de ExtraJudiciales")
    TReactiva()
  Case op==50613
    MenuTit("Cargar Creditos con Embargo Diligenciado")
    PaseCredGJ()
  Case op==50614
    MenuTit("Cargar Honorarios de Creditos")
    CargaHonoCred()
  Case op==506142
    MenuTit("Cargar Honorarios de Creditos 2")
    Carga2HonoCred()
  Case op==50615
    MenuTit("Cobrar creditos en Facil")
    CobroEnFacil()
  Case op==5063
    MenuTit("Carga de Créditos en Legales")
    CAccion_Jud()
  Case op==50631
    MenuTit("Imprime Carta por pase a ExtraJudicial Credito/Tarjeta")
    CEJ()
  Case op==5064
    MenuTit("Carga de Gastos en Créditos")
    Carga_Gastos()
  Case op==50642
    MenuTit("Carga de Gastos de Iniciacion de Juicios en Créditos")
    carga_judic()
  Case op==50643
    MenuTit("Carga de Gastos de Judiciales en Créditos")
    carga_gas_Leg()
  Case op==5067
    MenuTit("Anular Cartas de Créditos Individual")
    BorroIndCartas()
  Case op==50671
    MenuTit("Cartas a Empresas")
    ProcCartaTrab()
  Case op==50672
    MenuTit("Estadisticas de Cartas")
    CtrldeCartas()
  Case op==50641
    MenuTit("Carga de Gastos en Tarjetas.")
    Carga_Gasbc()
  Case op==50644
    MenuTit("Carga de Gastos de Iniciacion de Juicios en Tarjetas.")
    gas_ij_fc()
  Case op==5065
    MenuTit("Carga de Incobrables y ExtraJudiciales")
    InfLegTarj()
  Case op==5066
    MenuTit("Impresion de Resumenes")
    JPrnResu()
  Case op==509
    MenuTit("Consulta de Clientes")
    ConsultaDNI()
  Case op==510
    MenuTit("Control de Saldos")
    Control_Liq()
  Case op==511
    MenuTit("Control de Saldos no liquidados")
    No_Liq()

  Case op==512
    Exit

  // Informes       ³³³
  Case op==6011
    MenuTit("Pronósticos de cobranzas total")
    Cuadro_anual(.t.)
  Case op==6012
    MenuTit("Pronósticos de cobranzas parcial")
    Cuadro_anual(.f.)
  Case op==6013
    MenuTit("Deudores en Gestion Con Cuotas Impagas")
    CtaDecImpaga()
  Case op==6014
    MenuTit("Flujo de Fondos")
    cFlujoFondo()
  Case op==6015
    MenuTit("Flujo de Fondos Detallado")
    FlujoFondo()
  Case op==6016
    MenuTit("Control de Marketing")
    EstConocio()
  Case op==6031
    MenuTit("Créditos dados de Alta")
    Listados("CA")
  Case op==6032
    MenuTit("Saldos de Cuentas Corrientes")
    //Listados("SC") anterior 30/5/95
    listsaldcre()
  Case op==6033
    MenuTit("Informe de Recibos Emitidos")
    Listados("RE")
  Case op==60331
    MenuTit("Informe de Recibos Emitidos")
    Listados("REI")
  Case op==603311
    MenuTit("Informe de Recibos Emitidos")
    Listados("REM")
  Case op==6034
    MenuTit("Informe de Créditos Cancelados")
    Cred_Cance()
  Case op==6035
    MenuTit("Saldos de Tarjetas.")
    listsald()
  Case op==60355
    MenuTit("Saldos de Tarjetas en Legales.")
    SalDepLeg()
  Case op==60357
    MenuTit("Saldos de Mutuos.")
    SaldoMutuos()
  Case op==60356
    MenuTit("Inventario de Tarjetas en Legales.")
    InvDepLeg()
  Case op==6036
    MenuTit("Gastos de Créditos.")
    Lista_Gastos()
  Case op==60361
    MenuTit("Gastos de Tarjetas.")
    TLista_Gastos()
  Case op==60362
    MenuTit("Gastos de Cheques en Gestion.")
    lst_gastos_egj()
  Case op==6037
    MenuTit("Planilla de Mutuales.")
    //planimut()
    planillacred()
  Case op==60371
    MenuTit("Planilla para presentacion mutual 3 edad.")
    CredPorCodigo()
  Case op==6038
    MenuTit("Recibos Anulados.")
    ListaAnu()
  Case op==6039
    MenuTit("Creditos No Cancelados.")
    lstcreditos()
  Case op==60391
    MenuTit("Marcar Pagares Sellados.")
    MarcarPagSellados()
  Case op==6040
    MenuTit("Creditos En Legales.")
    consuImpu()
  Case op==6041
    MenuTit("Informe de Autorizaciones de Créditos")
    Listados("AC")
  Case op==6042
    MenuTit("Informe de Autorizaciones de Tarjetas de Créditos")
    Listados("AT")
  Case op==6051
    MenuTit("Proyección de Deudas de Tarjetas de Credito")
    Proye_Deuda()
  Case op==6052
    MenuTit("Informe de Cupones por Comercio")
    lCupCome()
  Case op==6053
    MenuTit("Cupones Procesados en una liquidación")
    Info_Cupones()
  Case op==6054
    MenuTit("Cupones Cargados en un día")
    Cupones_Dia()
  Case op==6055
    MenuTit("Pagos a comercios de un periodo")
    llPagosComer()
  Case op==60551
    MenuTit("Retenciones a Comercios de un periodo")
    lRetComerc()
  Case op==6056
    MenuTit("Ordenes de Pagos a comercios de un día")
    lPProvComer()
  Case op==6057
    MenuTit("IVA de las Ordenes de Pagos Por Fecha de Pago")
    lPProv2()
  Case op==60571
    MenuTit("IVA de los alquileres")
    ivaalq()
  Case op==60572
    MenuTit("LIBRO IVA CONTROLADOR FISCAL")
    libroiva()
  Case op==60573
    MenuTit("CITI VENTAS")
    citiventas()
  Case op==60574
    MenuTit("CITI COMPRAS")
    citicompras()
  Case op==6058
    MenuTit("Ordenes de Pagos Por Fecha de Pago")
    lPProv3()
  Case op==60581
    MenuTit("Ordenes de Pagos Por Fecha de Carga")
    CPProvComer()
  Case op==60582
    MenuTit("Ordenes de Pagos Sin Abonar Sin Cheques")
    CtrlOrdenes()
  Case op==6059
    MenuTit("Informe de Tarjetas Vencidas")
    tarj_venc()
  Case op==6060
    MenuTit("Informe de Cambios de Domicilio")
    LstCambDomi()
  Case op==60510
    MenuTit("Cobranzas de Tarjetas")
    Cob_Blue()
  Case op==60511
    MenuTit("Resumen Cupones Procesados en una liquidación")
    Resu_Cupones()
  Case op==60512
    MenuTit("Listado de Tarjetas")
    LstTarjetas()
  Case op==6061
    MenuTit("Informe de débitos, por Servicios.")
    LDebitos("S")
  Case op==6062
    MenuTit("Informe de débitos, por Titular.")
    LDebitos("T")
  Case op==6063
    MenuTit("Informe de débitos por entrar.")
    Print_DebAuto()
  Case op==6064
    MenuTit("Bajas de Débitos Automaticos.")
    lstBajaDA()
  Case op==6065
    MenuTit("Listado de Plazos Fijos.")
    lstPlazoFijo()
  Case op==6071
    MenuTit("Control de Cambios al Boletín")
    ControlBoletin()
  Case op==6072
    MenuTit("Impresión del Boletín Protectivo")
    ImpreBoletin()
  Case op==6073
    MenuTit("Listado por motivo")
    Lis_Motivos()
  Case op==6074
    MenuTit("Impresion de Boletin")
    WWWBoletin()
  Case op==6075
    MenuTit("Listado de Posibles Altas y Bajas")
    LstPAB()
  Case op==6081
    MenuTit("Planilla Resumen de Operaciones")
    lPlanOper()
  Case op==60811
    MenuTit("Planilla Resumen de Operaciones. Tarjetas")
    oper_tarj()
  Case op==6082
    MenuTit("Total de cupones presentados entre dos fechas")
    Estad_Cup()
  Case op==60821
    MenuTit("Total de cupones presentados entre dos fechas")
    vEstad_Cup()
  Case op==60822
    MenuTit("Total de cupones en Juicios")
    InvCupJud()
  Case op==60831
    MenuTit("IVA Ventas")
    Iva_Ventas()
  Case op==60832
    MenuTit("IVA Ventas de Legales")
    LIva_Ventas()
  Case op==608321
    MenuTit("Recibos Legales")
    LIva_VentasIIBB()
  Case op==60833
    MenuTit("IVA Detalle Legales")
    LDIva_Ventas()
  Case op==60834
    MenuTit("IVA Ventas Cupones/Plan Financiacion")
    CIva_Ventas()
  Case op==60835
    MenuTit("IVA Ventas Cuotas adelantadas")
    CuotAnti()
  Case op==6084
    MenuTit("Sellados.")
    lPagos_Tarj(2)
  Case op==60841
    MenuTit("Iva Facil Card")
    lPagos_Tarj(1)
  Case op==60851
    MenuTit("Tarjetas en Mora (Cartera Activa).")
    LisMoraBlue()
  Case op==60852
    MenuTit("Tarjetas en Mora (Legales).")
    LisJMoraBlue()
  Case op==6086
    MenuTit("Créditos en Mora.")
    LisMoraCred()
  Case op==60861
    MenuTit("Créditos por Empresas Sin Pagos.")
    CredxEmpSP()
  Case op==60862
    MenuTit("Créditos por Empresas por Periodo.")
    CredxEmpRep()
  Case op==6087
    MenuTit("Liquidación a Cobradores.")
    LiqCobrador()
  Case op==6088
    MenuTit("Listado de Empleados publicos.")
    lstEmpPub()
  Case op==6089
    MenuTit("Listado de Confirmacion de Datos pendientes de otrogamiento.")
    LstConfPend()
  Case op==60891
    MenuTit("Listado de Confirmacion de Datos pendientes de otrogamiento.")
    ConfPendCred()
  Case op==6090
    MenuTit("Listado de Vencimiento de Contratos de Trabajo.")
    LstVtoContr()
  Case op==60871
    MenuTit("Tarjetas en legales.")
    TrasLegTar()
  Case op==608712
    MenuTit("Tarjetas en ExtraJudicial.")
    InfoExJud(.t.)
  Case op==6087121
    MenuTit("Tarjetas en ExtraJudicial.")
    InfoExJud(.f.)
  Case op==608713
    MenuTit("Cartera ExtraJudicial.")
    CTExJud()
  Case op==608714
    MenuTit("Carta a Incobrables.")
    Carta2Incob()
  Case op==608711
    MenuTit("Tarjetas en legales.")
    DGILegTar()
  Case op==60872
    MenuTit("Créditos en legales.")
    TrasLegCre()
  Case op==608729
    MenuTit("Créditos en legales. Informe Especial")
    InfoEspTrasCre()
  Case op==608721
    MenuTit("Créditos en legales.")
    dgiLegCre()
  Case op==608722
    MenuTit("Requerimiento de Expedientes.")
    NotaParaAbogado()
  Case op==60873
    MenuTit("Listado de moratorias.")
    ListaMoratoria()
  Case op==60874
    MenuTit("Pagos de moratorias.")
    PagosMoratoria()
  Case op==60875
    MenuTit("Envio de Cartas de Moratorias.")
    LstCarMora()
  Case op==60876
    MenuTit("Pases de FACIL Card (Legales).")
    pasesTarj()
  Case op==60878
    MenuTit("Listado de clientes en Cobrador.")
    lstCobrador()
  Case op==60879
    MenuTit("Listado de creditos sin gastos.")
    CredSinGastos()
  Case op==608791
    MenuTit("Listado de tarjetas sin gastos.")
    TarjSinGastos()
  Case op==60880
    MenuTit("Listado de Creditos en Juicio Sin Pagos.")
    CredJudSP()
  Case op==60881
    MenuTit("Creditos en Juicio Sin Pagos en Mes Acutal y sin pagos mes ant.")
    CtrlJuiciosSP()
  Case op==60882
    MenuTit("Carga de Proyeccion de Cobranza.")
    ProyCob()
  Case op==60883
    MenuTit("Comparativa de Proyeccion de Cobranza.")
    InfoProy()
  Case op==60884
    MenuTit("Saldos en Cuentas Bancarias de Juicios.")
    SaldoDepJud()

// Debitos          ³³³
  Case op==701
    MenuTit("Carga de los debitos automáticos." )
    ABM_BenSer()
  Case op==702
    MenuTit("Carga de Disco de Family." )
    DiscoFamily()
  Case op==7021
    MenuTit("Generación Liquidación mensual de débitos automáticos.")
    GenLiqDeb()
  Case op==7022
    MenuTit("Baja de Liquidación mensual de débitos automáticos.")
    AnuLiqDeb()

  //otros
  Case op==801
    MenuTit("Alta de Mensajes.")
    alta_mensaje(0)
  Case op==80111
    MenuTit("Alta de Mensajes para abogados.")
    alta_mensaje(1)
  Case op==801111
    MenuTit("Notas para mensajes")
    alta_mensaje(2)
  Case op==8011
    MenuTit("Promesas de Pago.")
    PromesaPago()
  Case op==802
    MenuTit("Listado de Mensajes.")
    ListaMens()
  Case op==803
    MenuTit("Listado de Promesas.")
    ListaPromesa()
  Case op==805
    MenuTit("Baja de Mensajes.")
    borrarmensajes()
  Case op==804
    MenuTit("Ver Firma.")
    verfirma()
  Case op==8049
    MenuTit("Ver Fotos.")
    verfotos()
  Case op==806
    MenuTit("Vencimiento de Créditos.")
    ABM_VtoCred()
  Case op==807
    MenuTit("Informes de Abogado.")
    AbmInfoAbog()
  Case op==808
    MenuTit("Cuadro de Validacion de Informes de Abogado.")
    CuadroValida()
  Case op==809
    MenuTit("Abm Juzgados.")
    ABM_Juzgados()
  Case op==810
    MenuTit("Cuentas sin Informe de Abogado.")
    LstInfxCred()
  Case op==811
    MenuTit("Listado de Carga de Informes")
    LstInfAbog()
    //LstxFecInfo()
  Case op==860
    MenuTit("Anexo UNO")
    CambAbog()
  Case op==861
    MenuTit("Caratula para Anexo UNO")
    Caratula()
  Case op==8111
    MenuTit("Ctas.Bancarias Para Depositos Judiciales")
    DepJudCtaBan()
  Case op==8114
    MenuTit("Carga de Informes de Depositos Judiciales")
    DepJud()
  Case op==8112
    MenuTit("Ctas.Bancarias Para Depositos Judiciales")
    //DepJudSinPag()
    BcoPedSalDepJud()
  Case op==8113
    MenuTit("Ctrl.de Cargas Ctas.Bancarias Para Depositos Judiciales")
    CtrlDepJud()
  Case op==81131
    MenuTit("Ctrl.de Rendiciones de Abogado de Saldos de Ctas.Bancarias")
    CtrlRendDepJud()
  Case op==812
    MenuTit("Carga de Clientes Al Cobrador")
    AltasCobrador()
  Case op==8121
    MenuTit("Carga de Garantias Al Cobrador")
    AltaGarCob()
  Case op==8122
    MenuTit("Carga de Informes del Cobrador")
    CargaInfo()
  Case op==8123
    MenuTit("Imprime Formulario del Cobrador")
    prnInfoCob()
  Case op==8124
    MenuTit("Mantenimiento de Cobrador")
    Cobrador()
  Case op==81241
    MenuTit("Control de Cobrador")
    CtrlCob()
  Case op==813
    MenuTit("Cumpleaños")
    LCumple()
  Case op==8191
    MenuTit("Mujeres Casadas")
    lstMujCasadas()
  Case op==816
    MenuTit("Listado de Base de Datos")
    lstBaseDatos()
  Case op==817
    MenuTit("Listado de Base de Datos Sin Fecha de Nacim.")
    lstSinCumple()
  Case op==818
    MenuTit("Listas de Clientes.")
    abm_Listas()
  Case op==819
    MenuTit("Listados de Listas de Clientes.")
    LstListas()
  Case op==820
    MenuTit("Tipos de Listas de Clientes.")
    abm_TListas()
  Case op==821
    MenuTit("Pedido de Premios.")
    Premio()
  Case op==8211
    MenuTit("Entrega de Premios.")
    EntregaPremio()
  Case op==8212
    MenuTit("Listado de Premios sin entregar.")
    LstPremSE()
  Case op==822
    MenuTit("Carga Inicial de Tarjetas.")
    CargaSolIni()
  Case op==823
    MenuTit("Cambio de clave.")
    CambioClave()
  Case op==824
    MenuTit("Cartas devueltas.")
    DevCarta()
  Case op==8241
    MenuTit("Recepcion de Cartas de Seven.")
    RecepSeven()
  Case op==508731
    MenuTit("No controla seven.")
    nocontrolaseven()
  Case op==82411
    MenuTit("Promocion dia de la Madre.")
    //promodiamadre()
    cartadiamadre()
  Case op==8242
    MenuTit("Listado de Cartas no Recibidas.")
    LstCartasSeven()
  Case op==825
    MenuTit("Reactivar envio de Cartas.")
    ReactCarta()
  Case op==850
    MenuTit("Ventas de monopatin CONTADO")
    VtaContado()
  Case op==851
    MenuTit("Anulacion Ventas de monopatin CONTADO")
    AnulaVtaCdo()
  Case op==852
    MenuTit("Ver Stock de Monopatin")
    VerStockMP()
  Case op==100001
    MenuTit("Tarjetas que no operan")
    LstTarjNoOper()
  Case op==100002
    MenuTit("Cuentas en Incobrables que no registran pagos")
    lstCTIncSPag()
  Case op==100003
    MenuTit("Creditos que no operan")
    LstCredNoOper()
  Case op==100004
    MenuTit("Creditos RM")
    CtaRM()
  Case op==100005
    MenuTit("Anticipo de Clientes")
    CtrlGCA()
  Case op==100201
    MenuTit("Investigaciones de Posibles Domicilios y Empleos")
    InvPosibDom()
  Case op==100202
    MenuTit("Impresion de Investigaciones de Posibles Domicilios y Empleos")
    prninvestiga()
  Case op==100203
    MenuTit("Carga de Informes de Investigaciones de Posibles Domicilios y Empleos")
    CargaInfoInvestiga()
  Case op==100204
    MenuTit("Listado de Investigaciones Iniciadas")
    lstinvestigaciones()
  OtherWise
    menu2pr(op)
  EndCase
  exit
EndDo
SetKey(K_F1,ok1)
SetKey(K_F2,ok2)
SetKey(K_F3,ok3)
SetKey(K_F4,ok4)
SetKey(K_F5,ok5)
SetKey(K_F6,ok6)
SetKey(K_F7,ok7)
SetKey(K_F8,ok8)
SetKey(K_F9,ok9)
SetKey(K_F10,ok10)
SetKey(K_F11,ok11)
SetKey(K_F12,ok12)
dbCommitAll()
dbUnLockAll()
Close Data
Restore Screen From scr
Return
