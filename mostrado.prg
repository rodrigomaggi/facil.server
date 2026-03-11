#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
REQUEST DBFNTXAX

Procedure Prestamo(param1)
Local Op:=0

Private _UltDni:= 0

AX_SetRdd("DBFNTXAX")

Private Gstation:=Right(Netname(),8)
tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
If Param1==NIL
   Param1:=""
endif
NOPROPIO  := "NF"
Carred(.f.)
empresa   := EmpDat("EMPRESA")
Telef     := EmpDat("TELEFONO")
Direcc    := EmpDat("DOMICILIO")
mcuit     := EmpDat("CUIT")
mingbru   := EmpDat("INGBR")
Competencia:= EmpDat("COMPETENCIA")
FecIniAct:= EmpDat("FECINIACT")
StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(date())))+' de '+Str(year(date()),4)+'.'
Colores()
BorraAux()
Setfec()
Setcal()
SetKey(K_ALT_F8,{|| SendMsg()})
*SetBlankScr()
Set Confirm ON
@ 0,0,maxrow(),maxcol() Box Replicate('²',9) Color nGetColor(8)
if empty(val(getEnv("SUC")))
   Error("Estaci¢n no valida para operar","verifique!!!")
   Cls
   Return
endif
If "/I"$Upper(param1)
  nIndices()
Endif
Close Data
addmenubar("Archivos")
/*
addmenuitem("Abm de: >/Clientes              ",101,"Altas, bajas y modificaciones de Clientes.")
addmenuitem("Abm de: >/Barrios               ",102,"Altas, bajas y modificaciones de Barrios." )
addmenuitem("Abm de: C>/omercios             ",103,"Altas, bajas y modificaciones de Comercios." )
*/
addmenuitem("Abm de: E>/mpresas              ",104,"Altas, bajas y modificaciones de Empresas." )
addmenuitem("Abm de: >/Tarjetas de Cr‚dito   ",  0,"Altas, bajas y modificaciones de Tarjetas de Cr‚dito." )
   addSubmenuitem(">/Consulta               ",1081,"Consulta de Tarjetas de Cr‚dito.")
   addSubmenuitem(">/Modificaciones         ",1082,"Modificaciones de Tarjetas de Cr‚dito.")
   addSubmenuitem(">/Altas                  ",1083,"Agregar Tarjetas de Cr‚dito.")
   addSubmenuitem(">/Vencimientos           ",1084,"Modificaciones de Vencimientos de Tarjetas de Cr‚dito.")
   addSubmenuitem("Ca>/mbios                ",1085,"Control de Cambios de Tarjetas de Cr‚dito.")
   addSubmenuitem(">/Tarjetas Nuevas        ",1086,"Carga de tarjetas para enviar a confeccionar.")
   addSubmenuitem(">/Disco Tarjetas         ",1087,"Carga de disco de tarjetas.")
   addSubmenuitem(">/Control Tarjeta Nuevas ",1088,"Control de tarjetas nuevas.")
   addSubmenuitem(">/Planes Especiales      ",1089,"Altas, bajas y modificaciones de planes especiales de tarjetas.")
*   addSubmenuitem(">/Sin Limites Cargados   ",1090,"Listado de Tarjetas sin limites cargados.")
/*
addmenuitem("Abm de: C>/ajas                 ",105,"Altas, bajas y modificaciones de Cajas de Jubilaci¢n." )
addmenuitem("Abm de: E>/stados               ",106,"Altas, bajas y modificaciones de Estados de Cr‚dito." )
addmenuitem("Abm de: C¢>/digos de Operaci¢n  ",107,"Altas, bajas y modificaciones de C¢digos de Operaci¢n." )
addmenuitem("Abm de: Mot>/ivos Tarjetas      ",109,"Altas, bajas y modificaciones de Motivos de Cambio de Tarjetas de Cr‚dito." )
addmenuitem("Abm de: >/Feriados              ",110,"Altas, bajas y modificaciones de feriados.")
addmenuitem("Abm de: Fechas de Cie>/rre      ",111,"Altas, bajas y modificaciones de fechas de cierre de tarjetas.")
addmenuitem("Abm de: S>/ervicios (Deb.Autom.)",112,"Altas, bajas y modificaciones de servicios con d‚bito autom tico.")
addmenuitem("Abm de: Bo>/let¡n               ",113,"Altas, bajas y modificaciones de bolet¡n protectivo.")
addmenuitem("Abm de: Ab>/ogados              ",114,"Altas, bajas y modificaciones de abogados.")
addmenuitem("Abm de: Co>/bradores            ",115,"Altas, bajas y modificaciones de cobradores.")
addmenuitem("Abm de: >/Motivos de Gastos     ",116,"Altas, bajas y modificaciones de motivos de gastos.")
*/


addmenubar("Cr‚ditos")
addmenuitem(">/Carga (F6)              ",201,"Carga de Cr‚ditos.",K_F6)
addmenuitem(">/Recibos (F8)            ",202,"Consulta de Cr‚ditos y Emisi¢n de recibos.",K_F8)
addmenuitem("C>/uenta Corriente        ",203,"Estado de la Cuenta Corriente de un cr‚dito.")
addmenuitem(">/Anulaci¢n Recibos       ",204,"Anulaci¢n de Recibos de Cr‚ditos y Blue Card.")
addmenuitem("A>/nulaci¢n Facturas      ",205,"Anulaci¢n de Facturas (Cr‚ditos).")
addmenuitem("M>/odificaci¢n Clientes   ",206,"Modificacion de Datos de Clientes.")
addmenuitem(">/Modificaci¢n Creditos   ",207,"Modificacion de Datos de Creditos.")
addmenuitem(">/Recibo de Mutuales (Imp)",208,"Impresi¢n de recibos de mutuales.")
addmenuitem(">/Recibo de Abogados (Imp)",209,"Impresi¢n de recibos de abogados.")
addmenuitem(">/Modifica Bonos          ",210,"Modificaci¢n de Bonos.")
addmenuitem(">/Cr‚ditos Exentos        ",211,"Cr‚ditos Exentos.")
addmenuitem(">/Mutuales Ingreso/Egreso ",212,"Cr‚ditos en mutuales Ingreso/Egreso.")
addmenuitem(">/Mutuales Garante (3Edad)",213,"Mutual 3 Edad garantia de creditos.")

addmenubar("Autorizaciones")
addmenuitem(">/Carga        (F3) ",301,"Carga de Autorizaciones de Cr‚ditos a Comercios y Tarjetas de Cr‚dito.",K_F3)
addmenuitem(">/Anulacion Tarjetas",302,"Anulacion de Autorizaciones Tarjetas de Cr‚dito.")
addmenuitem(">/Presupuesto       ",303,"Presupuesto de Creditos.")

addmenubar("Cupones")
addmenuitem(">/Carga         (F7) ",401,"Carga de Cupones de Tarjetas de Cr‚ditos.",K_F7)
addmenuitem(">/Res£menes          ",   ,"Generaci¢n e Impresi¢n de Res£menes de Tarjetas de Cr‚dito.")
addSubmenuitem(">/Generaci¢n ",4021,"Generaci¢n de Res£menes de Tarjetas de Cr‚dito.")
addSubmenuitem(">/Impresi¢n  ",4022,"Impresi¢n de Res£menes de Tarjetas de Cr‚dito.")
addSubmenuitem(">/Res£men    ",4023,"Informe de Res£menes de Tarjetas de Cr‚dito.")
addSubmenuitem("I>/mpres.Ind.",4024,"Impresi¢n de Res£menes de Tarjetas de Cr‚dito (Individual).")
addSubmenuitem("R>/es£men II ",4025,"Impresi¢n de Res£menes con saldo menor a uno sin compras futuras.")
addmenuitem("C>/obros        (F9) ",403,"Cobros de Tarjetas de Cr‚dito.",K_F9)
addmenuitem("C>/uenta Corriente   ",404,"Informe de Cuentas Corrientes de Tarjetas de Cr‚ditos.")
addmenuitem("Co>/mercios          ",  0,"Emisi¢n Orden de Pago de Cupones a Comercios.")
   addsubmenuitem(">/Orden de Pago      ",4051,"Emisi¢n Orden de Pago de Cupones a Comercios.")
   addsubmenuitem(">/Anulaci¢n de Orden ",4052,"Anulaci¢n de Orden de Pago de Cupones a Comercios.")
   addsubmenuitem(">/Pagos a Comercios  ",4053,"Pagos a Comercios.")
   addsubmenuitem(">/Cuenta Corriente   ",4054,"Cuenta Corriente de Comercios.")
   addsubmenuitem(">/Cons.Cup.x Ord.Pag.",4055,"Consulta de Cupones por Orden de Pago.")
   addsubmenuitem(">/Reimpresi¢n Or.Pag.",4056,"Reimpresion de Orden de Pago.")
   addsubmenuitem(">/Modif.Forma Pago   ",4057,"Modificaci¢n de Forma de Pago.")
addmenuitem(">/Modif. Cupones     ",406,"Moificaci¢n y Bajas de Cupones.")
addmenubar("Varios")
/*
addmenuitem(">/SEVEN                    ",  0,"Menu de SEVEN.")
   addsubmenuitem(">/Altas al seven CREDITOS  ",5071,"Altas al SEVEN Cr‚ditos")
   addsubmenuitem("A>/ltas al seven BLUE CARD ",5072,"Altas al SEVEN Tarjetas")
   addsubmenuitem("Al>/tas al seven A.J.CREDI.",5073,"Altas al SEVEN Cr‚ditos en A.Judicial")
   addsubmenuitem("Alta>/s al seven A.J.TARJ. ",5074,"Altas al SEVEN Tarjetas en A.Judicial")
   addsubmenuitem("L>/istado de Altas         ",5075,"Listado de Altas al SEVEN")
   addsubmenuitem(">/Bajas al seven CREDITOS  ",5076,"Bajas al SEVEN Cr‚ditos")
   addsubmenuitem("B>/ajas al seven BLUE CARD ",5077,"Bajas al SEVEN Tarjetas")
   addsubmenuitem("B>/ajas al seven A.J. CRED ",5078,"Bajas al SEVEN A.Judicial de Cr‚ditos")
   addsubmenuitem("B>/ajas al seven A.J. BLUE ",5079,"Bajas al SEVEN A.Judicial de Tarjetas")
   addsubmenuitem("Li>/stado de Bajas         ",5080,"Listado de Bajas al SEVEN")
   addsubmenuitem(">/Disco de SEVEN           ",5081,"Disco de Seven")
   addsubmenuitem("Mantenimiento >/Altas      ",5084,"Mantenimiento de Altas al Seven")
   addsubmenuitem("Mantenimiento >/Bajas      ",5085,"Mantenimiento de Bajas al Seven")
   addsubmenuitem("Mantenimiento >/Nuevo      ",5086,"Mantenimiento de Altas y Bajas al Seven nuevo")
*/
addmenuitem(">/Indexaci¢n               ",501,"Reorganizaci¢n de Indices.")
addmenuitem(">/Consultas (F2)           ",503,"Consultas de documentos.",K_F2)
/*
addmenuitem("C>/artas de mora           ",  0,"Emisi¢n de Cartas de Mora.")
   addsubmenuitem(">/Carga de Mora 1, 2 y 3         ",5051,"Carga de Cartas de Mora 1, 2 y 3")
   addsubmenuitem(">/Impresi¢n de Mora 1, 2 y 3     ",5052,"Impresi¢n de Cartas de Mora 1, 2 y 3")
   addsubmenuitem("Ca>/rga Morosos de BLUE          ",5053,"Emisi¢n de Cartas de Mora 1 Blue Card")
   addsubmenuitem("Impr>/esi¢n Morosos de BLUE      ",5054,"Impresi¢n de Cartas de Mora 1 Blue Card")
   addsubmenuitem("Car>/tas de BLUE Individual      ",5055,"Carga e Impresi¢n de Cartas de Mora 1 Blue Card INDIVIDUAL")
   addsubmenuitem(">/Anular cartas de mora 1, 2 y 3 ",5056,"Anular Cartas de Mora 1, 2 y 3")
   addsubmenuitem(">/Anular cartas de Blue Card     ",5057,"Anular Cartas de Blue Card")
   addsubmenuitem(">/Listar cartas de Blue Card     ",5058,"Listar Cartas de Blue Card")
   addsubmenuitem(">/Carga Carta Indep. Cr‚dito     ",5059,"Carga Independiente Cartas de Cr‚ditos")
   addsubmenuitem(">/Listar cartas de Creditos      ",5060,"Listar Cartas de Creditos")
   addsubmenuitem(">/Anular cartas de Creditos Indi.",5067,"Anular Cartas de Creditos Individual")
*/
addmenuitem("Acci¢n >/Judicial          ",  0,"Creditos en Acci¢n Judicial.")
   addsubmenuitem(">/Carga de Acci¢n Judicial FACIL",5061,"Carga de Pagos de Tarjetas de Cr‚ditos en Acci¢n Judicial")
   addsubmenuitem(">/Pases a Legales Nuevo         ",50611,"Carga de Pagos de Tarjetas de Cr‚ditos en Acci¢n Judicial")
   addsubmenuitem("C>/arga de Cr‚ditos             ",5063,"Carga de Legales de Cr‚dito")
   addsubmenuitem("G>/astos varios Cr‚ditos        ",5064 ,"Carga de Gastos Varios Cr‚ditos")
   addsubmenuitem("G>/astos varios Tarjetas        ",50641,"Carga de Gastos Varios Tarjetas")
   addsubmenuitem("Ca>/rga de Incobrables y Ex.Jud.",5065,"Carga de Incobrables y Extrajudicial de Tarjetas")
   addsubmenuitem(">/Resumenes en Legales          ",5066,"Impresion de Resumenes")
addmenuitem(">/Tabla de cuotas          ",504,"Tabla de Monto de Cuota seg£n Capital.")
addmenuitem("Consulta >/Detallada",509,"Consulta de Cliente.")
addmenuitem("Listado >/Canc.A.J.  SEVEN ",5082,"Listado de Cancelados de Acci¢n judicial en Seven")
addmenuitem("Listado Incobr. >/no SEVEN ",5083,"Listado de Incobrables que no figuren en SEVEN")
*addmenuitem(">/Control Tarjetas         ",510,"Diferencias entre saldo resumen+proy.compras y saldo cta.cte.")
*addmenuitem(">/Control Tarjetas II      ",511,"Importes no liquidados en el periodo xx.")
addmenuitem(">/Cecor                    ",   ,"Mennu general de bonos cecor.")
   addsubmenuitem(">/Arqueo de Cecor          ",513,"Arqueo de Bonos Cecor.")
   addsubmenuitem(">/Buscar Bonos             ",514,"Busqueda de Bonos Cecor.")

addmenuitem(">/Salida    (F10)   ",512,"Fin del trabajo.",K_F10)

addmenubar("Informes")
*addmenuitem(">/Pron¢sticos   ",   ,"Pron¢sticos de Cobranzas.")
*   addsubmenuitem("Pron¢stico >/Total   ",6011,"Pron¢sticos de Cobranzas de todos los c¢digos.")
*   addsubmenuitem("Pron¢stico >/Parcial ",6012,"Pron¢sticos de Cobranzas de un c¢digo.")
*   addsubmenuitem(">/Ctas.Decl.Impagas  ",6013,"Deudores en Gestion. Cuotas Declaradas en IVA y no cobradas.")
addmenuitem(">/Cr‚ditos      ",   ,"Informes sobre Cr‚ditos.")
   addSubmenuitem(">/Altas Cr‚ditos        ",6031,"Informes de cr‚ditos otorgados en un per¡odo.")
   addSubmenuitem(">/Saldos Cr‚ditos       ",6032,"Informe resumen de las Cuentas Corrientes.")
   addSubmenuitem(">/Recibos               ",6033,"Informe de Recibos emitidos.")
*   addSubmenuitem(">/Cancelados            ",6034,"Informe de Cr‚ditos Cancelados.")
*   addSubmenuitem(">/Saldo de Tarjetas     ",6035,"Informes de Saldos de Tarjetas por C¢digo.")
   addSubmenuitem(">/Gastos de Cr‚ditos    ",6036,"Informes de Gastos de Cr‚ditos.")
   addSubmenuitem(">/Gastos de Tarjetas    ",60361,"Informes de Gastos de Cr‚ditos.")
*   addSubmenuitem(">/Planilla de Mutuales  ",6037,"Planilla de Mutuales.")
*   addSubmenuitem(">/Mutual 3 Edad (Credit)",60371,"Planilla Para Presentacion de Creditos de Mutual 3 Edad.")
*   addSubmenuitem(">/Recibos Anulados      ",6038,"Recibos Anulados.")
*   addSubmenuitem(">/Creditos no Cancelados",6039,"Creditos No Cancelados.")
   addSubmenuitem(">/Informe de Legales    ",6040,"Creditos En Legales.")

addmenuitem(">/Tarjetas/Cup. ",   ,"Informe de Tarjetas de Cr‚ditos y Cupones.")
   addSubmenuitem(">/Proyeccion de Deuda     ",6051,"Proyecci¢n de Deudas de Tarjetas de Cr‚ditos.")
   addSubmenuitem("Cupones por C>/omercio    ",6052,"Informe de los Cupones de uno o de todos los Comercios.")
   addSubmenuitem(">/Cupones por liquidaci¢n ",6053,"Informe de los Cupones procesados en una liquidaci¢n.")
   addSubmenuitem("Cupones C>/argados        ",6054,"Informe de los Cupones Cargados en un dia.")
   addSubmenuitem("Pa>/gos a Comercios       ",6055,"Informe de los pagos a comercios de un periodo.")
   addSubmenuitem(">/Ordenes de Pagos a Com. ",6056,"Informe de las ordenes de pagos a comercios de cupones presentados en xx dia.")
   addSubmenuitem("O>/rdenes de Pagos (IVA)  ",6057,"Informe del iva de las ordenes de pagos a comercios de cupones por fecha de pago ")
   addSubmenuitem("Or>/denes de Pagos a Pagar",6058,"Informe de las ordenes de pagos a comercios de cupones por fecha de pago ")
   addSubmenuitem("Or>/denes de Pagos(Carga) ",60581,"Informe de las ordenes de pagos a comercios de cupones por fecha de carga ")
*   addSubmenuitem(">/Tarjetas Vencidas       ",6059,"Informe de Tarjetas vencidas en un determinado per¡odo ")
*   addSubmenuitem(">/Totales de Cobranzas    ",60510,"Totales de Cobranzas de Tarjetas por per¡odo ")
   addSubmenuitem(">/Resumen Cupones x liq   ",60511,"Resumen Informe de los Cupones procesados en una liquidaci¢n.")
addmenuitem(">/Autorizaciones",   ,"Informes sobre Autorizaciones.")
   addSubmenuitem(">/Cr‚ditos  ",6041,"Informe de Autorizaciones de Cr‚ditos a Comercios.")
   addSubmenuitem(">/Tarjetas  ",6042,"Informe de Autorizaciones de Tarjetas de Cr‚dito.")
addmenuitem(">/D‚bitos       ",  ,"Informes de los d‚bitos autom ticos.")
   addSubmenuitem("por >/Servicios      ",6061,"Informe de los d‚bitos agrupados por Servicio.")
   addSubmenuitem("por >/Titular        ",6062,"Informe de los d‚bitos servidos a un Titular.")
   addSubmenuitem(">/Debitos por entrar ",6063,"D‚bitos autom ticos por entrar en proxima liquidaci¢n.")
addmenuitem(">/Bolet¡n       ",  ,"Bolet¡n Protectivo.")
   addsubmenuitem(">/Control de Cambios",6071,"Informe de cambios efectuados al Bolet¡n Protectivo.")
   addsubmenuitem(">/Impresi¢n         ",6072,"Impresi¢n del Bolet¡n Protectivo.")
*   addsubmenuitem(">/Listado por motivo",6073,"Listado de tarjetas en Bol.Protectivo.")
addmenuitem(">/Legales       ",,"Listado de legales.")
   addsubmenuitem(">/Tarjetas en legales  ",60871,"Listado de tarjetas en legales.")
   addsubmenuitem(">/Tarjetas en legal dgi",608711,"Listado de tarjetas en legales.")
   addsubmenuitem(">/Cr‚ditos en legales  ",60872,"Listado de cr‚ditos en legales.")
   addsubmenuitem(">/Cr‚ditos en legal dgi",608721,"Listado de cr‚ditos en legales.")
   addsubmenuitem(">/Listado de moratorias",60873,"Listado de moratorias.")
   addsubmenuitem(">/Pagos de moratorias  ",60874,"Listado de pagos de moratorias.")
   addsubmenuitem(">/Gastos B.Card (Legal)",60875,"Listado de Gastos de Blue Card (Legales)")
   addsubmenuitem(">/Pases B.Card  (Legal)",60876,"Listado de Pases a legales de Blue Card")
   addsubmenuitem(">/Cobrador (Creditos)  ",60878,"Listado de Creditos en Cobrador")
   addsubmenuitem(">/Cobrador (Tarjetas)  ",60879,"Listado de Tarjetas en Cobrador")
*addmenuitem(">/Operaciones   ",6081,"Emisi¢n de la Planilla de Resumen Diario de Operaciones.")
addmenuitem(">/Total Cupones ",6082,"Total de Cupones Presentados entre dos fechas.")
*addmenuitem(">/IVA Ventas    ",,"IVA Ventas.")
*   addsubmenuitem(">/Creditos Cart.Activa ",60831,"Iva ventas de creditos Cartera Activa.")
*   addsubmenuitem(">/Legales (Cred.y B.C.)",60832,"Iva ventas de legales (creditos y Blue Card).")
*   addsubmenuitem(">/Legales (Detallado)  ",60833,"Iva ventas de legales (creditos y Blue Card).")
*   addsubmenuitem(">/Cupones Financiacion ",60834,"Iva ventas de cupones con financiacion propia.")
addmenuitem(">/Sellados      ",6084,"Sellados.")
*addmenuitem("Tar>/jetas Mora ",    ,"Tarjetas en mora.")
*   addsubmenuitem(">/Tarjetas Cart.Activa ",60851,"Tarjetas en Mora (Cartera Activa).")
*   addsubmenuitem(">/Tarjetas en Legales  ",60852,"Tarjetas en Mora (Legales).")
*addmenuitem("Cr‚ditos >/Mora ",6086,"Cr‚ditos en mora.")
*addmenuitem(">/Liq.Cobrador  ",6087,"Liquidaci¢n a Cobradores.")

addmenubar("D‚bitos")
addmenuitem(">/Carga de Debitos ",701,"Carga de los debitos autom ticos.")
addmenuitem(">/Liquidaci¢n      ",  ,"Liquidaci¢n mensual de los d‚bitos autom ticos.")
addSubmenuitem(">/Gen. de liquidaci¢n",7021,"Generaci¢n Liquidaci¢n mensual de d‚bitos autom ticos.")
addSubmenuitem(">/Baja de liquidaci¢n",7022,"Baja de Liquidaci¢n mensual de d‚bitos autom ticos.")

/*
addmenubar("Otros")
addmenuitem("Abm de: >/Mensajes    ",801,"Altas, bajas y modificaciones de mensajes de clientes.",K_F5)
addmenuitem(">/Listado de Mensajes ",802,"Listado de Mensajes.")
*addmenuitem(">/Baja de Mensajes    ",803,"Baja de Mensajes.")
addmenuitem(">/Baja de Mensajes II ",805,"Baja de Mensajes sin promesas de pago.")
addmenuitem(">/Ver Firma           ",804,"Ver firmas.")
addmenuitem(">/Cambio de Venc.Cred.",806,"Cambio de Vencimientos de cr‚ditos")
addmenuitem(">/Informes de Abogado ",807,"Informes de abogado.")
addmenuitem(">/Cuadro de Validacion",808,"Cuadro de Validacion de Informes de abogado.")
//addmenuitem(">/Juzgados            ",809,"ABM de Juzgados.")
addmenuitem(">/Lista Sin Informe   ",810,"Listado de cr‚ditos y/o tarjetas sin informe de Abogado.")
addmenuitem(">/Lista de Informes   ",811,"Listado de Informes de Abogado x Fecha.")
addmenuitem(">/Carga de Cobrador   ",812,"Carga de Creditos al Cobrador.")
*/

addmenubar("Otros")
addmenuitem(">/Mensajes              ",  0,"Menu de Mensajes.")
   addsubmenuitem("Abm de: >/Mensajes      ",801,"Altas, bajas y modificaciones de mensajes de clientes.",K_F5)
   addsubmenuitem(">/Listado de Mensajes   ",802,"Listado de Mensajes.")
   addsubmenuitem(">/Baja de Mensajes II   ",805,"Baja de Mensajes sin promesas de pago.")
addmenuitem(">/Ver Firma             ",804,"Ver firmas.")
addmenuitem(">/Cambio de Venc.Cred.  ",806,"Cambio de Vencimientos de cr‚ditos")
addmenuitem(">/Informes de Abogado   ",  0,"Menu de Informes de Abogado.")
   addsubmenuitem(">/Informes de Abogado   ",807,"Informes de abogado.")
   addsubmenuitem(">/Cuadro de Validacion  ",808,"Cuadro de Validacion de Informes de abogado.")
   addsubmenuitem(">/Lista Sin Informe     ",810,"Listado de cr‚ditos y/o tarjetas sin informe de Abogado.")
   addsubmenuitem(">/Lista de Informes     ",811,"Listado de Informes de Abogado x Fecha.")
addmenuitem(">/Carga de Cobrador     ",812,"Carga de Creditos al Cobrador.")
addmenuitem(">/Bases de Datos        ",  0,"Bases de Datos.")
   addsubmenuitem(">/Listas de Clientes    ",818,"Listado de Clientes.")


menuPrin(@op)

MenDesde()
Close Data
MenHasta()
Cls
Return

**********
Function menuPrin(op)
local Scr:= SaveScreen()
MenuTit("Menu General")
While .T.
  // MODIFICAR PARA QUE NO SE CIERREN LAS BASES MAS USADAS
  *Close Data
  for i:= 1 to 255
     vDB:= upper(allTrim(alias(i)))
     if !empty(vDB) .and. vDB!="BASES"
        if bases->(dbSeek(vDB,.f.))
           if bases->cerrar
              (i)->(nUse())
            endif
        else
           (i)->(nUse())
        endif
     endif
  endfor
  DispKey()
  ActiveMenuBar(4,.t.,.t.,0)
  If Lastkey()==K_ESC
    Op:=0
  Else
    Op:=GetCurValue()
  EndIf
  Do Case

  // Archivos       ÛÛÛ
  /*
  Case op==101
    MenuTit("Abm de Clientes")
    abm_Cli()
  Case op==102
    MenuTit("Abm de Barrios")
    abm_Barrios()
  Case op==103
    MenuTit("Abm de Comercios")
    abm_Comercios()
  */
  Case op==104
    MenuTit("Abm de Empresas")
    abm_Empresas()
  /*
  Case op==105
    MenuTit("Abm de Cajas")
    abm_Cajas()
  Case op==106
    MenuTit("Abm de Estados de Cr‚dito")
    abm_Estados()
  Case op==107
    MenuTit("Abm de C¢digos de Operaci¢n")
    abm_CodOper()
  */
  Case op==1081
    MenuTit("Consultas de Tarjetas de Cr‚dito")
    abm_Tarjetas()
  Case op==1082
    MenuTit("Modificaciones de Tarjetas de Cr‚dito")
    abm_Tarj(.f.)
  Case op==1083
    MenuTit("Altas de Tarjetas de Cr‚dito")
    Alta_Tarj()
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
  Case op==1088
    MenuTit("Control de Tarjetas de Cr‚dito (Nuevas)")
    Listado_Tarj()
  Case op==1089
    MenuTit("Abm de Planes Especiales de Tarjetas de Credito.")
    ABM_PlanEsp()
*  Case op==1090
*    MenuTit("Listado de Tarjetas Sin Limites Cargados.")
*    ListaSL()
  /*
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
  */

  // Creditos       ÛÛÛ
  Case op==201
    MenuTit("Carga de Cr‚ditos")
    carga()
  Case op==202
    MenuTit("Consulta de Cr‚ditos")
    consulta()
  Case op==203
    MenuTit("Cuenta Corriente de un Cr‚dito")
    Listados("CC")
  Case op==204
    MenuTit("Anulaci¢n de Recibos")
    Anula_Rec()
  Case op==205
    MenuTit("Anulaci¢n de Cr‚ditos")
    Anula_Cred()
  Case op==206
    MenuTit("Modificacion de Datos de Clientes")
    MClientes()
  Case op==207
    MenuTit("Modificacion de Datos de Creditos")
    ModiCred()
  Case op==208
    MenuTit("Impresion de Recibo de Mutuales")
    PrintRecMut()
  Case op==209
    MenuTit("Reimpresi¢n de Recibos de Abogados Creditos")
    ImpAbog()
  Case op==210
    MenuTit("Modificacion de Bonos")
    modiCecor()
  Case op==211
    MenuTit("Cr‚ditos Exentos")
    creditoExento()
  Case op==212
    MenuTit("Ingreso/Egreso de Mutual")
    SacodeMutual()
  Case op==213
    MenuTit("Mutual Garante")
    GaranMutual()

  // Autorizaciones ÛÛÛ
  Case op==301
    MenuTit("Carga de Autorizaciones de Cr‚ditos y Tarjetas")
    Autoxx()
  Case op==302
    MenuTit("Anulacion de Autorizaciones de Tarjetas")
    AnulaAutoTar()
  Case op==303
    MenuTit("Presupuesto de Creditos")
    Presupuesto()

  // Cupones        ÛÛÛ
  Case op==401
    MenuTit("Carga de Cupones")
    Cupones()
  Case op==4021
    MenuTit("Emisi¢n de Res£menes")
    Emite_Liq()
  Case op==4022
    MenuTit("Impresi¢n de Res£menes")
    Imprime_Liq()
  Case op==4023
    MenuTit("Informe de Res£menes")
    Res_Liq()
  Case op==4024
    MenuTit("Impresi¢n de Res£menes Individuales")
    Imprime_1Liq()
  Case op==4025
    MenuTit("Res£menes con saldo menor que uno sin compras futuras")
    Res_LiqII()
  Case op==403
    MenuTit("Cobro de Tarjetas")
    Consu_Tarj()
  Case op==404
    MenuTit("Informe de Cuentas Corrientes de Tarjetas de Credito")
    lCueTarj()
  Case op==4051
    MenuTit("Orden de Pago de Cupones a Comercios")
    OrdenPagoProvis()
  Case op==4052
    MenuTit("Anula Pagos de Cupones a Comercios")
    AnulaOrdenPagoProvis()
  Case op==4053
    MenuTit("Pagos a Comercios")
    Pagos_Reales()
  Case op==4054
    MenuTit("Cuenta Corriente de Comercios")
    CtaCteCom()
  Case op==4055
    MenuTit("Consulta de Cupones por orden de Pago")
    Cup_x_orden()
  Case op==4056
    MenuTit("Reimpresion de Ordenes de Pago")
    Reimprime()
  Case op==4057
    MenuTit("Modificacion de Forma de Pago")
    Mod_P_Reales()

  Case op==406
    MenuTit("Modificaci¢n de Cupones")
    Modi_Cupones()

  // Varios         ÛÛÛ
  Case op==501
    MenuTit("Indexaci¢n")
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
  Case op==504
    MenuTit("Tabla de c lculo de monto de cuotas")
    Listados("TC")
  /*
  Case op==5051
    MenuTit("Emisi¢n Cartas Mora 1")
    Cartas()
  Case op==5052
    MenuTit("Impresi¢n Cartas Mora 1")
    Cartas_II()
  Case op==5053
    MenuTit("Emisi¢n Cartas BLUE CARD")
    Cartas_Blue()
  Case op==5054
    MenuTit("Impresi¢n Cartas BLUE CARD")
    CartasBlue_II()
  Case op==5055
    MenuTit("Carga e Impresi¢n Cartas BLUE CARD INDIVIDUAL")
    IndCartasBlue()
  Case op==5056
    MenuTit("Anular Carga de Cartas Mora 1 y 2")
    BorroCartas_II()
  Case op==5057
    MenuTit("Anular Carga de Cartas de Blue Card")
    BorroBCartas_II()
  Case op==5058
    MenuTit("Listar Carga de Cartas de Blue Card")
    ListoBCartas()
  Case op==5059
    MenuTit("Carga Cartas Independiente Cr‚dito")
    carta_indep()
  Case op==5060
    MenuTit("Listar Carga de Cartas de Cr‚dito")
    ListoCartas()
  */
  Case op==5061
    MenuTit("Carga de pagos en Acci¢n Judicial de BLUE Card")
    TAccion_Jud()
  Case op==5061
    MenuTit("Pases a Legales")
    TPases()
  Case op==5063
    MenuTit("Carga de Cr‚ditos en Legales")
    CAccion_Jud()
  Case op==5064
    MenuTit("Carga de Gastos en Cr‚ditos")
    Carga_Gastos()
  /*
  Case op==5067
    MenuTit("Anular Cartas de Cr‚ditos Individual")
    BorroIndCartas()
  */
  Case op==50641
    MenuTit("Carga de Gastos en Tarjetas.")
    Carga_Gasbc()
  Case op==5065
    MenuTit("Carga de Incobrables y ExtraJudiciales")
    InfLegTarj()
  Case op==5066
    MenuTit("Impresion de Resumenes")
    JPrnResu()
  /*
  Case op==5071
    MenuTit("Altas al SEVEN CREDITOS")
    Altas_Seven()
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
    ABM_ASEVEN()
  Case op==5085
    MenuTit("Mantenimientos de Bajas SEVEN")
    ABM_BSEVEN()
  Case op==5086
    MenuTit("Mantenimientos de SEVEN nuevo")
    ABM_ABSEVEN()
  */
  Case op==509
    MenuTit("Consulta de Clientes")
    ConsultaDNI()
*  Case op==510
*    MenuTit("Control de Saldos")
*    Control_Liq()
*  Case op==511
*    MenuTit("Control de Saldos no liquidados")
*    No_Liq()
  Case op==513
    MenuTit("Arqueo de Bonos Cecor")
    arqbono()
  Case op==514
    MenuTit("Buscar Bonos Cecor")
    busbono()

  Case op==512
    Exit

  // Informes       ÛÛÛ
*  Case op==6011
*    MenuTit("Pron¢sticos de cobranzas total")
*    Cuadro_anual(.t.)
*  Case op==6012
*    MenuTit("Pron¢sticos de cobranzas parcial")
*    Cuadro_anual(.f.)
*  Case op==6013
*    MenuTit("Deudores en Gestion Con Cuotas Impagas")
*    CtaDecImpaga()
  Case op==6031
    MenuTit("Cr‚ditos dados de Alta")
    Listados("CA")
*  Case op==6032
*    MenuTit("Saldos de Cuentas Corrientes")
*    //Listados("SC") anterior 30/5/95
*    listsaldcre()
  Case op==6033
    MenuTit("Informe de Recibos Emitidos")
    Listados("RE")
*  Case op==6034
*    MenuTit("Informe de Cr‚ditos Cancelados")
*    Cred_Cance()
*  Case op==6035
*    MenuTit("Saldos de Tarjetas por C¢digo.")
*    listsald()
  Case op==6036
    MenuTit("Gastos de Cr‚ditos.")
    Lista_Gastos()
  Case op==60361
    MenuTit("Gastos de Tarjetas.")
    TLista_Gastos()
*  Case op==6037
*    MenuTit("Planilla de Mutuales.")
*    planillacred()
*  Case op==60371
*    MenuTit("Planilla para presentacion mutual 3 edad.")
*    CredPorCodigo()
*  Case op==6038
*    MenuTit("Recibos Anulados.")
*    ListaAnu()
*  Case op==6039
*    MenuTit("Creditos No Cancelados.")
*    lstcreditos()
  Case op==6040
    MenuTit("Creditos En Legales.")
    consuImpu()
  Case op==6041
    MenuTit("Informe de Autorizaciones de Cr‚ditos")
    Listados("AC")
  Case op==6042
    MenuTit("Informe de Autorizaciones de Tarjetas de Cr‚ditos")
    Listados("AT")
  Case op==6051
    MenuTit("Proyecci¢n de Deudas de Tarjetas de Credito")
    Proye_Deuda()
  Case op==6052
    MenuTit("Informe de Cupones por Comercio")
    lCupCome()
  Case op==6053
    MenuTit("Cupones Procesados en una liquidaci¢n")
    Info_Cupones()
  Case op==6054
    MenuTit("Cupones Cargados en un d¡a")
    Cupones_Dia()
  Case op==6055
    MenuTit("Pagos a comercios de un periodo")
    llPagosComer()
  Case op==6056
    MenuTit("Ordenes de Pagos a comercios de un d¡a")
    lPProvComer()
  Case op==6057
    MenuTit("IVA de las Ordenes de Pagos Por Fecha de Pago")
    lPProv2()
  Case op==6058
    MenuTit("Ordenes de Pagos Por Fecha de Pago")
    lPProv3()
  Case op==60581
    MenuTit("Ordenes de Pagos Por Fecha de Carga")
    CPProvComer()
*  Case op==6059
*    MenuTit("Informe de Tarjetas Vencidas")
*    tarj_venc()
*  Case op==60510
*    MenuTit("Cobranzas de Tarjetas")
*    Cob_Blue()
  Case op==60511
    MenuTit("Resumen Cupones Procesados en una liquidaci¢n")
    Resu_Cupones()
  Case op==6061
    MenuTit("Informe de d‚bitos, por Servicios.")
    LDebitos("S")
  Case op==6062
    MenuTit("Informe de d‚bitos, por Titular.")
    LDebitos("T")
  Case op==6063
    MenuTit("Informe de d‚bitos por entrar.")
    Print_DebAuto()
  Case op==6071
    MenuTit("Control de Cambios al Bolet¡n")
    ControlBoletin()
  Case op==6072
    MenuTit("Impresi¢n del Bolet¡n Protectivo")
    ImpreBoletin()
*  Case op==6073
*    MenuTit("Listado por motivo")
*    Lis_Motivos()
*  Case op==6081
*    MenuTit("Planilla Resumen de Operaciones")
*    lPlanOper()
  Case op==6082
    MenuTit("Total de cupones presentados entre dos fechas")
    Estad_Cup()
*  Case op==60831
*    MenuTit("IVA Ventas")
*    Iva_Ventas()
*  Case op==60832
*    MenuTit("IVA Ventas de Legales")
*    LIva_Ventas()
*  Case op==60833
*    MenuTit("IVA Detalle Legales")
*    LDIva_Ventas()
*  Case op==60834
*    MenuTit("IVA Ventas Cupones/Plan Financiacion")
*    CIva_Ventas()
  Case op==6084
    MenuTit("Sellados.")
    lPagos_Tarj()
*  Case op==60851
*    MenuTit("Tarjetas en Mora (Cartera Activa).")
*    LisMoraBlue()
*  Case op==60852
*    MenuTit("Tarjetas en Mora (Legales).")
*    LisJMoraBlue()
*  Case op==6086
*    MenuTit("Cr‚ditos en Mora.")
*    LisMoraCred()
*  Case op==6087
*    MenuTit("Liquidaci¢n a Cobradores.")
*    LiqCobrador()
  Case op==60871
    MenuTit("Tarjetas en legales.")
    TrasLegTar()
  Case op==608711
    MenuTit("Tarjetas en legales.")
    DGILegTar()
  Case op==60872
    MenuTit("Cr‚ditos en legales.")
    TrasLegCre()
  Case op==608721
    MenuTit("Cr‚ditos en legales.")
    dgiLegCre()
  Case op==60873
    MenuTit("Listado de moratorias.")
    ListaMoratoria()
  Case op==60874
    MenuTit("Pagos de moratorias.")
    PagosMoratoria()
  Case op==60875
    MenuTit("Gastos Blue Card (Legales).")
    GastosJBlue()
  Case op==60876
    MenuTit("Pases de Blue Card (Legales).")
    pasesTarj()
  Case op==60878
    MenuTit("Listado de creditos en Cobrador.")
    lstCobrador()
  Case op==60879
    MenuTit("Listado de tarjetas en Cobrador.")
    lsttCobrador()

// Debitos          ÛÛÛ
  Case op==701
    MenuTit("Carga de los debitos autom ticos." )
    ABM_BenSer()
  Case op==7021
    MenuTit("Generaci¢n Liquidaci¢n mensual de d‚bitos autom ticos.")
    GenLiqDeb()
  Case op==7022
    MenuTit("Baja de Liquidaci¢n mensual de d‚bitos autom ticos.")
    AnuLiqDeb()

  //otros
  Case op==801
    MenuTit("Alta de Mensajes.")
    alta_mensaje()
  Case op==802
    MenuTit("Listado de Mensajes.")
    ListaMens()
*  Case op==803
*    MenuTit("Baja de Mensajes.")
*    BajaMens()
  Case op==805
    MenuTit("Baja de Mensajes sin promesa.")
    borramens()
  Case op==804
    MenuTit("Ver Firma.")
    verfirma()
  Case op==806
    MenuTit("Vencimiento de Cr‚ditos.")
    ABM_VtoCred()
  Case op==807
    MenuTit("Informes de Abogado.")
    AbmInfoAbog()
  Case op==808
    MenuTit("Cuadro de Validacion de Informes de Abogado.")
    CuadroValida()
/*  Case op==809
    MenuTit("Abm Juzgados.")
    ABM_Juzgados()
*/
  Case op==810
    MenuTit("Cuentas sin Informe de Abogado.")
    LstInfxCred()
  Case op==811
    MenuTit("Listado de Carga de Informes")
    LstxFecInfo()
  Case op==812
    MenuTit("Carga de Creditos Al Cobrador")
    AltasCobrador()
  Case op==818
    MenuTit("Listas de Clientes.")
    abm_Listas()
  EndCase
EndDo
Restore Screen From scr
Return

Function DispKey()
Local aKey:= {{'F2' ,'DNI'     },;
              {'F3' ,'Autoriz.'},;
              {'F5' ,'Fecha'   },;
              {'F6' ,'Cr‚d.'   },;
              {'F7' ,'Cupones' },;
              {'F8' ,'Cobros'  },;
              {'F9' ,'Cob.Tar.'},;
              {'F10' ,'Salir'  }}
Local I
SetPos(maxRow()-1,0)
For I:= 1 to Len(aKey)
   @ row(),col() Say aKey[i,1]     Color nGetColor(5)
   @ row(),col() Say '-'+aKey[i,2]+' ' Color nGetColor(6)
EndFor
Return

Function SendMsg()
Local Scr:= SaveScreen()
Local Destino:=  Space(10)
Local Estacion:= 0
Local Mensaje:= Space(60)
Local cmd:= "",xuser:= xSt:= 0
SetKey(K_ALT_F8,nil)
nRecu(5,5,10,70,"MENSAJES")
@ 8,6 Say "Mensaje:" Get Mensaje Picture "@!"
@ 9,6 Say "Destino:" Get Destino Picture "@!"
@10,6 Say "Estacion:" Get Estacion Picture "999"
Read
if lastkey()!=27
   if Estacion==0
      xSt:= ''
   else
      xSt:= 'STATION '+AllTrim(Str(Estacion))
   endif
   if Empty(Destino)
      xUser:= ''
   else
      xuser:= 'USER '+AllTrim(Destino)
   endif
   cmd:= AllTrim('SEND "'+AllTrim(Mensaje)+'" TO '+xuser+' '+xst)
   Error(cmd)
   SwpRunCmd(cmd,0,"","")
endif
Restore Screen From Scr
SetKey(K_ALT_F8,{|| SendMsg()})
Return

Function EmpDat(dato)
do case
case Upper(dato)=="EMPRESA"
   Return "FACIL S.A."
case Upper(dato)=="DOMICILIO"
   Return "Olmos 20 2§ SS. - Cba."
case Upper(dato)=="TELEFONO"
   Return "Rotativas 351-5551330"
case Upper(dato)=="CUIT"
   Return "30-69429167-4"
case Upper(dato)=="INGBR"
   Return "27003881-6"
case Upper(dato)=="COMPETENCIA"
   Return "CREDIT RAPID"
case Upper(dato)=="FECINIACT"
   Return ctod('19/04/1999')
otherwise
   Return dato
endcase
