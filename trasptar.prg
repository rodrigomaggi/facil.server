#INCLUDE "print.ch"

*************************
Function TTarj()
//Traspaso de tarjetas
Local xFec1:= xFec2:= mydate()
Local i,xDeuda,xPunit,xPagCta,xFecPagCta,xGastos

xFecCorte:= ctod('')

nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
@ 13,11 Say "Fecha corte:" Get xFecCorte
Read
if LastKey()==27
   Return
endif
Select caj_tarj
While !Eof()
   if abogado==xabog .and. (Rangos(fec2,xFec1,xFec2) .or. Rangos(fecabog,xFec1,xFec2)) .and. Empty(cancela)
      //grabo.
      tarjetas->(cmpreturn(caj_tarj->titular,,2,.f.))
      xDeuda:= 0
      fCierre:= ctod('')
      if !empty(caj_Tarj->fec2)
         fecjuicio:= caj_tarj->fec2
      else
         if !empty(caj_Tarj->fecabog)
            fecjuicio:= caj_tarj->fecabog
         else
            fecjuicio:= mydate()
	 endif
      endif
      if !empty(xFecCorte)
         CalcuTarj(@fCierre,@xDeuda,xFecCorte)
      else
         CalcuTarj(@fCierre,@xDeuda,fecjuicio)
      endif
      cuentas->(ndbAppend())
      replace cuentas->ABOGADO with xabog
      replace cuentas->FECENV with mydate()
      replace cuentas->ORIGEN with 2
      replace cuentas->CUENTA with caj_tarj->ntarj
      replace cuentas->PLANILLA with StrTran(Right(Str(year(fCierre),4),2)+Str(month(fCierre),2),' ','0')
      replace cuentas->MONEDA with .t.
      replace cuentas->SALDO with xDeuda
      mae_cli->(cmpReturn(tarjetas->titular,,1,.f.))
      personas->(ndbAppend())
      replace personas->ABOGADO with xabog
      replace personas->FECENV with mydate()
      replace personas->ORIGEN with 2
      replace personas->CUENTA with caj_tarj->ntarj
      replace personas->TIPO with .t.
      replace personas->TIPODOC with "DNI"
      replace personas->DOCUMENTO with tarjetas->titular
      replace personas->APEYNOM   with mae_cli->nombre
      replace personas->SEXO with "?"
      replace personas->DOMICILIO with mae_cli->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
      replace personas->C_POSTAL  with mae_cli->codpost
      replace personas->LOCALIDAD with mae_cli->localidad
      replace personas->PROVINCIA with "CORDOBA"
      replace personas->TELEFONO  with mae_cli->Telefono
      if mae_Cli->emprecod>0
         empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
         e_nombre:= empresas->nombre
         e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
         e_cp    := empresas->codpost
         e_te    := empresas->Telefono
         e_local := empresas->Localidad
      else
         e_nombre:= mae_cli->TRAB
         e_domic := mae_cli->DIRT
         e_cp    := mae_cli->CODT
         e_te    := mae_cli->TELT
         e_local := "CORDOBA"
      endif
      replace personas->EMPRESA  with e_nombre
      replace personas->DOMEMP   with e_domic
      replace personas->C_POSEMP with e_cp
      replace personas->LOCAEMP  with e_local
      replace personas->PROVEMP  with "CORDOBA"
      replace personas->TELEMP   with e_te
      if tarjetas->Garante>0
         mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
         personas->(ndbAppend())
         replace personas->ABOGADO with xabog
         replace personas->FECENV with mydate()
         replace personas->ORIGEN with 2
         replace personas->CUENTA with caj_tarj->ntarj
         replace personas->TIPO with .f.
         replace personas->TIPODOC with "DNI"
         replace personas->DOCUMENTO with tarjetas->garante
         replace personas->APEYNOM   with mae_cli->nombre
         replace personas->SEXO with "?"
         replace personas->DOMICILIO with mae_cli->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
         replace personas->C_POSTAL  with mae_cli->codpost
         replace personas->LOCALIDAD with mae_cli->localidad
         replace personas->PROVINCIA with "CORDOBA"
         replace personas->TELEFONO  with mae_cli->Telefono
         if mae_Cli->emprecod>0
            empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
            e_nombre:= empresas->nombre
            e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
            e_cp    := empresas->codpost
            e_te    := empresas->Telefono
            e_local := empresas->Localidad
         else
            e_nombre:= mae_cli->TRAB
            e_domic := mae_cli->DIRT
            e_cp    := mae_cli->CODT
            e_te    := mae_cli->TELT
            e_local := "CORDOBA"
         endif
         replace personas->EMPRESA  with e_nombre
         replace personas->DOMEMP   with e_domic
         replace personas->C_POSEMP with e_cp
         replace personas->LOCAEMP  with e_local
         replace personas->PROVEMP  with "CORDOBA"
         replace personas->TELEMP   with e_te
      endif
      Tarjetas->(dbSetOrder(2))
      While Tarjetas->(!Eof() .and. Titular==caj_tarj->titular)
         if tarjetas->dni!=caj_tarj->titular
            mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
            personas->(ndbAppend())
            replace personas->ABOGADO with xabog
            replace personas->FECENV with mydate()
            replace personas->ORIGEN with 2
            replace personas->CUENTA with caj_tarj->ntarj
            replace personas->TIPO with .f.
            replace personas->TIPODOC with "DNI"
            replace personas->DOCUMENTO with tarjetas->dni
            replace personas->APEYNOM   with mae_cli->nombre
            replace personas->SEXO with "?"
            replace personas->DOMICILIO with mae_cli->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
            replace personas->C_POSTAL  with mae_cli->codpost
            replace personas->LOCALIDAD with mae_cli->localidad
            replace personas->PROVINCIA with "CORDOBA"
            replace personas->TELEFONO  with mae_cli->Telefono
            if mae_Cli->emprecod>0
               empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
               e_nombre:= empresas->nombre
               e_domic := empresas->(AllTrim(domicilio)+" "+AllTrim(Barrios(barrio)))
               e_cp    := empresas->codpost
               e_te    := empresas->Telefono
               e_local := empresas->Localidad
            else
               e_nombre:= mae_cli->TRAB
               e_domic := mae_cli->DIRT
               e_cp    := mae_cli->CODT
               e_te    := mae_cli->TELT
               e_local := "CORDOBA"
            endif
            replace personas->EMPRESA  with e_nombre
            replace personas->DOMEMP   with e_domic
            replace personas->C_POSEMP with e_cp
            replace personas->LOCAEMP  with e_local
            replace personas->PROVEMP  with "CORDOBA"
            replace personas->TELEMP   with e_te
         endif
	 dbunlockall()
	 dbcommitall()
         Tarjetas->(dbSkip())
      EndDo
   endif
   Work()
   Skip
EndDo

Return

Function CalcuTarj(fCierre,xDeuda,fecjuicio)
// para calcular los pagos a cuenta
// y para calcular la fecha de cierre del ultimo mov. cupon o pago
local fultpagoe:=fultpago:= fultcupon:= xFec:= ctod(''),xSaldo:= 0,fv,fc,ccav:= .f.,aStru:= {},tmp,nArea,ca:= select()
   claus:= .f.
   sencl:= .f.
   aStru:={}
   aAdd(aStru,{"fecha","D",8,0})
   aAdd(aStru,{"codint","N",2,0})
   aAdd(aStru,{"debe","N",12,2})
   aAdd(aStru,{"haber","N",12,2})
   aAdd(aStru,{"saldo","N",12,2})
   aAdd(aStru,{"nrocupon","N",7,0})
   aAdd(aStru,{"cuota","N",2,0})
   aAdd(aStru,{"ncuota","N",2,0})
   tmp:= GetNomDbfAux("cta")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.,.t.)
   nArea:= select()
   index on dtos(fecha)+str(codint(codint),3)+str(nrocupon)+str(cuota) to (left(tmp,8))
   aj_tarj->(dbSeek(Str(tarjetas->titular),.f.))
   While aj_tarj->(!Eof() .and. titular==tarjetas->titular)
      if aj_tarj->codint==2
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with aj_tarj->fecmov
         replace (narea)->codint with 50
         replace (narea)->haber  with aj_tarj->haber
      endif
      aj_tarj->(dbSkip())
   EndDo
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(2))
   cta_tarj->(dbSeek(Str(tarjetas->titular),.f.))
   While cta_tarj->(!Eof() .and. titular==tarjetas->titular)
      do case
         case cta_tarj->codint==1
         case cta_tarj->codint==2
            (nArea)->(ndbAppend())
            replace (narea)->fecha  with cta_Tarj->fecalt
            replace (narea)->codint with 2
            replace (narea)->haber  with cta_tarj->haber
         case cta_tarj->codint==11
            exit
         case cta_tarj->codint!=11
            (nArea)->(ndbAppend())
            replace (narea)->fecha  with cta_Tarj->fecalt
            replace (narea)->codint with cta_Tarj->codint
            replace (narea)->haber  with cta_tarj->haber
            replace (narea)->debe  with cta_tarj->debe
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   if fstday(cierres->fecCierre)==fstday(FecJuicio)
      cierres->(dbSkip(-1))
   else
      cierres->(dbSkip(-2))
   endif
   ful:= cierres->feccierre
   cierres->(dbSetOrder(1))
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(3))
   cup_item->(dbSeek(str(tarjetas->titular),.f.))
   while cup_item->(!Eof() .and. titular==tarjetas->titular)
      cupones->(dbSeek(cup_item->nrocupon,.f.))
      if cierres->(dbSeek(cup_item->(str(ano)+str(mes)),.f.))
         cierres->(dbSkip(-1))
         fc:= cierres->feccierre
         if fc>min(ful,FecJuicio)
            fc:= min(ful,FecJuicio)
         endif
      else
         fc:= min(ful,FecJuicio)
      endif
      (nArea)->(ndbAppend())
      replace (narea)->fecha    with fc
      replace (narea)->codint   with 99
      replace (narea)->debe     with cupones->impCuota
      replace (narea)->nrocupon with cupones->nrocupon
      replace (narea)->cuota    with cup_item->cuota
      replace (narea)->ncuota   with cupones->cuotas
      if cierres->feccierre < fecjuicio
         sencl:= .t.
      endif
      cup_item->(dbskip())
   endDo
   xsaldo:= 0
   fultliq:= ctod('')
   //busco ultima liquidacion
   select (narea)
   go top
   while !eof()
      if str(codint)$"^ 3^ 4^ 5^ 7^"
         if fecha>fultliq
            fultliq:= fecha
         endif
      endif
      skip
   endDo
   go top
   while !eof() .and. fecha<=fultliq
      xsaldo+= debe-haber
      skip
   endDo
   ///// en este punto xsaldo tiene el saldo del ultimo resumen que sale por sistema de FACIL
   ///// ahora tengo que incorporar los resumenes hasta el pase a judiciales
   fliq:= fultliq
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fliq,.f.))
   cierres->(dbSkip())
   While cierres->(!Eof() .and. feccierre<ful)
      // sumar intereses, sellados
      dfeccierre:= min(cierres->feccierre,FecJuicio)
      cierres->(dbSkip(-1))
      if cierres->(!bof())
         xCierreAnt:= cierres->FECCIERRE
         xVencAnt:=   cierres->FECVENC
         cierres->(dbSkip())
         if cierres->FECCIERRE > fecjuicio
            xvenctope:=  xVencAnt
         else
            xvenctope:=  xVencAnt+1
         endif
      else
         xCierreAnt:= ctod('')
         xVencAnt:=   ctod('')
         xvenctope:=  ctod('')
      endif
      xPagosAnt:= 0
      xSald_ant:= xSaldo
      xIntCob:= 0
      xOtrosGastos:= 0
      xDescuTarj:= 0
      xAjuste:= 0
      xCompras:= 0
      xInter:= 0
      Select (nArea)
      dbSeek(dtos(xCierreAnt+1),.t.)
      fultpago:= xCierreAnt
      aDat:= {}
      While (nArea)->(!Eof() .and. fecha<=dFecCierre)
         do case
            case codint==2 .or. codint==10 .or. codint==50 //pagos
               Inter:= 0
               if (fecha>xVencAnt .and. Round(xSaldo,2)>0) .and. (xVencAnt<xvenctope)
                  xdias:= fecha-fUltPago
                  Inter:=Round(xSaldo*(getTasaTar(fecha)/30*xDias),2)
                  xSaldo+=Inter
                  fUltPago:= Fecha
                  xInter+= Inter
               endif
               xSaldo-= Round(Haber-Debe,2)
               if Inter<>0
                  aAdd(aDat,{fecha,Inter,6})
               EndIf
            case CodInt==8 //gastos
               xOtrosGastos+=Round(Debe-Haber,2)
               xSaldo+= Round(Debe-Haber,2)
            case codint==99
               xCompras+= Round(Debe-Haber,2)
               xSaldo+= Round(Debe-Haber,2)
            OtherWise
               xSaldo+= Round(Debe-Haber,2)
         endcase
         Skip
      EndDo
      Inter:= 0
      if (Round(xSaldo,2)>0 .and. xVencAnt<=mydate()) .and. (xVencAnt<xvenctope)
         xdias:= min(dFecCierre,mydate())-fUltPago
         Inter:= Round(xSaldo*(getTasaTar(min(dFecCierre,mydate()))/30*xdias),2)
         xInter+= Inter
         xSaldo+= Inter
      endif
      if dFecCierre < fecjuicio
         hSellados:= Round((xCompras+xInter+xOtrosGastos)*param->sellado,2)
      else
         hSellados:= 0
      endif
      xSaldo+= hSellados
      //agregar los datos en la cuenta corriente
      For I:= 1 to len(aDat)
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with aDat[i,1]
         replace (narea)->codint with aDat[i,3]
         replace (narea)->debe   with aDat[i,2]
      EndFor
      if hSellados<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 3
         replace (narea)->debe   with hSellados
      endif
      if Inter<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 7
         replace (narea)->debe   with Inter
      endif
      cierres->(dbSkip())
   EndDo
   //busco ultimo pago
   //ultimo cupon
   fultpago:= ctod('')
   fultcupon:= ctod('')
   fultliq:= ctod('')
   Select (nArea)
   dbgoTop()
   While !Eof()
      if codint==99
         //compras
         fultcupon:= fecha
      endif
      if codint==2 .or. codint==50 .or. codint==10
         fultpago:= fecha
      endif
      if str(codint)$"^ 3^ 4^ 5^ 7^"
         fultliq:= fecha
      endif
      dbskip()
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   if fstday(cierres->fecCierre)==fstday(FecJuicio)
      cierres->(dbSkip(-1))
   else
      cierres->(dbSkip(-2))
   endif
   ultres:= cierres->fecCierre
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fultcupon+1,.t.))
   fultcupon:= cierres->feccierre
   fultop:= max(fultcupon,fultpago)
   cierres->(dbSeek(fultop,.t.))
   cierres->(dbSkip(2))
   if ultres>=cierres->fecCierre
      ultres:= cierres->fecCierre
   else
      //ultres:= FecJuicio  //cambiado el 01/08/02
   endif
   fultop:= ultRes
   xSaldo:= 0
   Select (nArea)
   dbgoTop()
   While !Eof() .and. fecha<=fultop
      xSaldo+= debe-haber
      dbskip()
   EndDo
   fCierre:= ultres
   xDeuda:= xSaldo
   //
   //sacado el 23/05/2002
   /*
   startPrint(,1)
   (nArea)->(dbGoTop())
   h:= 1
   xultsaldo:= 0
   xxxsaldo:= 0
   ppp:= .t.
   qqq:= .t.
   pvez:= .t.
   while (nArea)->(!Eof())
         if pvez
            cierres->(dbSetOrder(2))
            ffff:= (nArea)->fecha
            cierres->(dbSeek(ffff,.t.))
            ffff:= cierres->fecCierre
            pvez:= .f.
         endif
         if (narea)->fecha>ffff
            ppp2:= .f.
            ffff:= (nArea)->fecha
            cierres->(dbSeek(ffff,.t.))
            ffff:= cierres->fecCierre
            if cierres->fecCierre < fecjuicio
               qqq:= .f.
               ?? "",xxxsaldo
               ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            endif
            xTituRes(@h,.f.,xxxsaldo,cierres->fecvenc,fecjuicio,cierres->feccierre)
         endif
         if (narea)->fecha>fultop .and. ppp
            qqq:= .f.
            ?? "",xxxsaldo
            ? "ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ"
            ppp:= .f.
            exit
         endif
         qqq:= .t.
         xTituRes(@h,.f.,xxxsaldo,cierres->fecvenc,fecjuicio,cierres->feccierre)
         xxxsaldo+= (narea)->(debe-haber)
         xultsaldo:= xxxsaldo
         if claus
            if (narea)->codint==99 .or. (narea)->codint==3
               //cupones o sellados
               if sencl
                  sencl:= .f.
                  ? nNegrita("     CUOTAS VENCIDAS POR APLICAR CLAUSULA NUMERO DECIMOQUINTA")
               endif
               ? Space(8),DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
            else
               ? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
            endif
         else
            ? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
         endif
      (nArea)->(dbSkip())
   endDo
   if qqq
      ?? "",xultsaldo
   endif
   eject
   endprint()
   */
   (nArea)->(nUse())
   fErase(tmp)
   fErase(left(tmp,8)+'.ntx')
   select (ca)
Return

Function codint(x)
local rta
do case
   case x==3
      rta:= 200
   case x==4
      rta:= 100
   otherwise
      rta:= x
endCase
Return rta

Function DescCodint(x,narea)
rta:= space(20)
do case
   case x==50
      rta:= "Pago en Legales"
   case x==99
      rta:= "Cupon "+Str((nArea)->nrocupon)+"("+AllTrim(Str((nArea)->cuota))+"/"+AllTrim(Str((nArea)->ncuota))+")"
   case x==10
      rta:= "Rec.Gastos"
   case x==2
      rta:= "Pago en Facil"
   case x==9
      rta:= "Saldo Inicial"
   case x==3
      rta:= "Sellados"
   case x==4
      rta:= "Exceso"
   case x==5
      rta:= "Int. Punitorios"
   case x==7
      rta:= "Int. Punitorios"
   case x==6
      rta:= "Int. Punitorios"
   case x==8
      rta:= "Gastos"
endCase
Return PadR(rta,20,'.')

Function LstTarj()
Local xFec1:= xFec2:= mydate()
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
Read
if LastKey()==27
   Return
endif
StartPrn(,1)
h:= 1
Select Cuentas
Set Filter to Origen==2 .and. Abogado==xAbog
dbSeek(Dtos(xFec1),.t.)
xFecAux:= Cuentas->FecEnv
While !Eof() .and. FecEnv<=xFec2
   titTarj(@h)
   xKey:= Cuentas->(Dtos(FecEnv)+Str(Origen)+Cuenta)
   ? Replicate("Í",80)
   ? cuentas->Origen,cuentas->Cuenta,cuentas->Planilla,if(cuentas->Moneda," $ ","U$S"),;
     cuentas->Saldo
   Personas->(dbSeek(xKey,.f.))
   While Personas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
      titTarj(@h)
      SetComp(.t.)
      ? "   ",If(Personas->Tipo,"SOL.","GAR."),;
        Personas->TipoDoc,Personas->Documento,Personas->ApeyNom,Personas->Sexo
      ? "      DOM.:",personas->DOMICILIO,"C.P.:",personas->C_POSTAL,"LOC.:",personas->LOCALIDAD,"TE.:",personas->Telefono
      ? "      EMPRESAS:",personas->Empresa
      ? "      DOM.:",personas->DOMEMP,"C.P.:",personas->C_POSEMP,"LOC.:",personas->LOCAEMP,"TE.:",personas->TelEmp
      SetComp(.f.)
      Personas->(dbSkip())
   EndDo
   Skip
EndDo
Set Filter To
Eject
EndPrn()
Return

Function titTarj(h)
   if h==1 .or. prow()>55 .or. xFecAux!=Cuentas->FecEnv
      xFecAux:= Cuentas->FecEnv
      if h>1
         eject
      endif
      ? "FACIL S.A.                           HOJA:",Str(h,3)
      ?
      ? "TRASPASO DE TARJETAS A "+cabog+"    ",xFecAux
      ?
      h++
   endif
   Return

Function AnulaTar()
Local xFec1:= xFec2:= mydate()
nRecu(10,10,20,70)
@ 11,11 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
@ 12,11 Say "Fecha hasta:" Get xFec2 Valid xFec2>=xFec1
Read
if LastKey()==27
   Return
endif
Select Cuentas
Set Filter to Origen==2 .and. Abogado==xAbog
dbSeek(Dtos(xFec1),.t.)
xFecAux:= Cuentas->FecEnv
While !Eof() .and. FecEnv<=xFec2
   Cuentas->(nrLock())
   xKey:= Cuentas->(Dtos(FecEnv)+Str(Origen)+Cuenta)
   Personas->(dbSeek(xKey,.f.))
   While Personas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
      Personas->(nrLock())
      Personas->(dbDelete())
      Personas->(dbSkip())
   EndDo
   Cuentas->(dbDelete())
   Skip
EndDo
Set Filter To
Return

*************
Function InteresTar(titu,dCierreAnt,dCierreAct,dVencAnt,dtasa,dpagos,dSaldo,xIntCob,xOtrosGastos,xDescu,xAjuste)
Local rta:= 0,xpagos:= 0,xSaldo:= dSaldo,xUltPago:= dCierreAnt,xdias,xDescuTarj:= 0
Local po:= Cta_Tarj->(IndexOrd())
xIntCob:= 0
xfecaux:= dCierreAnt+1
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Titu .and. fecmov<=dCierreAct)
   do case
   Case cta_tarj->codint==2 .or. cta_tarj->codint==10
      if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
         xdias:= Cta_Tarj->fecmov-xUltPago
         rta+= Round(xSaldo*(dTasa*xdias),2)
         xSaldo+=Round(xSaldo*(dTasa*xDias),2)
         xUltPago:= Cta_Tarj->FecMov
      endif
      xPagos+= Round(Cta_Tarj->(Haber-Debe),2)
      xSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
   Case Cta_Tarj->CodInt==6 // punitorios
      xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
   Case Cta_Tarj->CodInt==8 // gastos
      xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
      xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
   Case Cta_Tarj->CodInt==12 // descuentos
      xDescuTarj+=Round(Cta_Tarj->(Haber-Debe),2)
      xSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
   Case Cta_Tarj->CodInt==13 // AJUSTE
      xAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
      xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
   EndCase
   xFecAux:= Cta_tarj->fecmov
   Cta_Tarj->(dbSkip())
EndDo
//ver en extra FACIL
aj_Tarj->(ordSetFocus(1))
aj_Tarj->(cmpReturn(Str(Titu,8)+DToS(xFecAux),,1,.t.))
While aj_Tarj->(!Eof() .and. Titular==Titu .and. fecmov<=dCierreAct)
   do case
   Case aj_tarj->codint==2
      if aj_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
         xdias:= aj_Tarj->fecmov-xUltPago
         rta+= Round(xSaldo*(dTasa*xdias),2)
         xIntCob+= Round(xSaldo*(dTasa*xdias),2)
         xSaldo+=Round(xSaldo*(dTasa*xDias),2)
         xUltPago:= aj_Tarj->FecMov
      endif
      xPagos+= Round(aj_Tarj->(Haber-Debe),2)
      xSaldo-= Round(aj_Tarj->(Haber-Debe),2)
   EndCase
   aj_Tarj->(dbSkip())
EndDo
//
if Round(xSaldo,2)>0 .and. mydate()>dVencAnt
   xdias:= dCierreAct-xUltPago
   rta+= Round(xSaldo*(dTasa*xdias),2)
endif
//xSaldo+= xAjuste
xDescu:= xDescuTarj
rta-= Round(xIntCob,2)
dPagos:= xPagos
Cta_Tarj->(ordSetFocus(po))
Return rta

Function ModiTar()
Local xFec1:= mydate(),xCuenta:=Space(20)
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(02,10,23,70)
   @ 03,11 Say "Fecha:"   Get xFec1 Valid !Empty(xFec1)
   @ 04,11 Say "Tarjeta:" Get xCuenta Valid !Empty(xCuenta)
   Read
   if LastKey()==27
      Exit
   endif
   Select Cuentas
   if dbSeek(Dtos(xFec1)+'  2'+xCuenta,.f.)
      xFecAux:= Cuentas->FecEnv
      Cuentas->(nrLock())
      @ 05,11 Say "PLANILLA:" Get Cuentas->PLANILLA
      @ 06,11 Say "SALDO...:" Get Cuentas->SALDO
      Read
      Cuentas->(dbunLock())
      Cuentas->(dbCommit())
      if lastkey()==27
         Loop
      endif
      xKey:= Cuentas->(Dtos(FecEnv)+Str(Origen)+Cuenta)
      Personas->(dbSeek(xKey,.f.))
      While Personas->(!Eof() .and. Dtos(FecEnv)+Str(Origen)+Cuenta==xKey)
         Personas->(nrLock())
         @ 07,11 Say "NOMBRE...:" Get Personas->APEYNOM   picture "@!"
         @ 08,11 Say "DOMICILIO:" Get Personas->DOMICILIO picture "@!"
         @ 09,11 Say "C.POSTAL.:" Get Personas->C_POSTAL  picture "9999999999"
         @ 10,11 Say "LOCALIDAD:" Get Personas->LOCALIDAD picture "@!"
         @ 11,11 Say "PROVINCIA:" Get Personas->PROVINCIA picture "@!"
         @ 12,11 Say "TELEFONO.:" Get Personas->TELEFONO  picture "@!"
         @ 13,11 Say "EMPRESA..:" Get Personas->EMPRESA   picture "@!"
         @ 14,11 Say "DOMICILIO:" Get Personas->DOMEMP    picture "@!"
         @ 15,11 Say "C.POSTAL.:" Get Personas->C_POSEMP  picture "9999999999"
         @ 16,11 Say "LOCALIDAD:" Get Personas->LOCAEMP   picture "@!"
         @ 17,11 Say "PROVINCIA:" Get Personas->PROVEMP   picture "@!"
         @ 18,11 Say "TELEFONO.:" Get Personas->TELEMP    picture "@!"
         Read
         Personas->(dbUnLock())
         Personas->(dbCommit())
         if lastkey()==27
            Exit
         endif
         Personas->(dbSkip())
      EndDo
      if lastkey()==27
         Loop
      endif
   else
      Error("cuenta no traspasada","verfique!!")
   endif
EndDo
Return

Function getTasaTar(fecha)
if fecha==nil
   rta:= param->tasa_tar
else
   if fecha<ctod('21/05/97')
      rta:= 0.10
   else
      rta:= param->tasa_tar
   endif
endif
Return rta

Function xTituRes(h,forzado,xsaldo,xvenc,xfecjuicio,xfeccierre)
if h==1 .or. prow()>50 .or. forzado
   if xfeccierre < xfecjuicio
      if h>1 .or. forzado
         eject
      endif
      mae_cli->(cmpReturn(tarjetas->titular,,1,.f.))
      ? "CLIENTE:",mae_cli->nombre
      ? "DNI....:",tarjetas->titular
      ? "TARJETA:",tarjetas->ntarj
      ? "DOMICILIO:",mae_cli->domicilio
      ? "BARRIO   :",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "C.POSTAL :",mae_cli->codpost
      ?
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "  FECHA    DESCRIPCION              IMPORTE        SALDO              "
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "          SALDO ANTERIOR                     ",str(xsaldo,10,2)
      h++
   else
      claus:= .t.
   endif
endif
Return
