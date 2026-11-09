#include "print.ch"
#include "inkey.ch"
*****************************************
* PAGOS A COMERCIOS (TARJETAS DE CREDITO)
*
*
Procedure OrdenPagoProvis()

local Scr:= saveScreen(),cont,li

Private DComercio:=0,dFecIni:=myDate(),aCupones:={},dnroPago:=0,dNroFact:= 0,;
        CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "},;
        xPlan:= 0,eCom:= {98,99,100,101,103,106,3000,3001} //excepciones de orden de pago

if !n_Login()
   Return
endif
While .t.
   xMoneda:= "P"
   xPlan:= 0
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA PRESENTACION......:" Color nGetColor(6) Get DFecIni Valid !Empty(DFecIni)
   @ 12,11 Say "COMERCIO.(99999 - TODOS):" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),12,45),xx}
   @ 13,11 Say "PLAN.(99 - TODOS).......:" Color nGetColor(6) Get xPlan Picture "99" Valid xPlan==99 .or. PlanTarj->(DbSeek(Str(dComercio,5)+Str(xPlan,2),.T.)) .or. ValiCtaPG(xplan)
   @ 14,11 Say "MONEDA.............[D/P]:" Color nGetColor(6) Get xMoneda Picture "!" Valid xMoneda$"DP"
   Read
   oplpt:= pLaser
   If lastkey()=27
      Restore Screen From Scr
      Return
   Endif
   If dComercio!=99999 .and. Empty(Comercio->Condiva)
      Error("Este comercio no tiene condici¢n de","I.V.A. definido.","Verifique...!")
      Restore Screen From Scr
      Return
   Endif
   if dComercio==99999
      aComercios:= {}
      cupones->(ordSetFocus(4))
      cupones->(dbSeek(dtos(dFecIni),.t.))
      While cupones->(!Eof() .and. FecPres==dFecIni)
        amoneda:= cupones->moneda
        if empty(amoneda)
           amoneda:= "P"
        endif
        if aMoneda==xmoneda
           if aScan(eCom,Cupones->Comercio)==0 .and. Empty(Cupones->NroPago) .and. (xplan==99 .or. Cupones->Cuotas==xPlan)
              if aScan(aComercios,Cupones->Comercio)==0
                 aAdd(aComercios,Cupones->Comercio)
                 cupones->(dbSeek(dtos(dFecIni)+Str(Cupones->Comercio+1,5),.t.))
                 Cupones->(dbSkip(-1))
              EndIf
           endif
        endif
        Cupones->(dbSkip())
        work()
      EndDo
      cupones->(ordSetFocus(1))
   else
      if aScan(eCom,dComercio)==0
         aComercios:= {dComercio}
      endif
   endif
   For iii:= 1 to len(aComercios)
      dComercio:= aComercios[iii]
      Comercio->(cmpReturn(dComercio,,1,.f.))
      tmp:= getnomdbfaux("pca",".ntx")
      li:= cupones->(indexlst())
      aAdd(li,tmp)
      select cupones
      cupones->(ordSetFocus(4))
      cupones->(dbSeek(dtos(dFecIni)+Str(dComercio,5),.f.))
      auxi:= "'"+dtos(dFecIni)+"'"
      auxi2:= alltrim(str(dComercio))
      if xplan==99
         auxi3:= "cuotas"
      else
         auxi3:= alltrim(str(xplan))
      endif
      auxi4:= '"'+xmoneda+'"'
      index on plan+str(cuotas)+tipoplan+formapago+ctabanc to (tmp) ;
         While dtos(FecPres)==&auxi. .and. Comercio==&auxi2 ;
         For Empty(NroPago) .and. cuotas==&auxi3 .and. (moneda==&auxi4. .or. (empty(moneda) .and. xmoneda=="P"))
      cupones->(ordListClear())
      For cont:=1 to len(li)
        cupones->(ldbSetIndex(li[cont]))
      endFor
      cupones->(dbSetOrder(len(li)))
      cupones->(dbGoTop())
      While cupones->(!Eof())
         aCupones:={}
         dTotal:= 0
         dTotComi:= 0
         dFecPago:= ctod('')
         dPlan:= cupones->plan
         dCuotas:= cupones->cuotas
         dTipoPlan:= cupones->tipoplan
         dFormaPago:= cupones->formapago
         dCtaBanc:= cupones->ctabanc
         While cupones->(!Eof() .and. plan==dPlan .and. cuotas==dCuotas .and. tipoplan==dTipoPlan .and. formapago==dFormaPago .and. ctabanc==dctabanc)
            if Cupones->Comercio==dComercio .and. Empty(Cupones->NroPago) //esta pregunta es por si acaso
               dFecPago:= cupones->FecPago
               aAdd(aCupones,Cupones->NroCupon)
               if empty(dPlan)
                  dTotal+=Cupones->MontoBase
                  dTotComi+=Cupones->(MontoBase*(Comision/100))
               else
                  dTotal+=Round(Cupones->(Total/(1+comision)),2)
                  dTotComi+= 0
               endif
            EndIf
            Cupones->(dbSkip())
            work()
         EndDo
         dImpuCh:= 0
         dComiAdel:= 0
         dTotComi:= Round(dTotComi,2)
         if Comercio->pagoadel <> 0
            //sumar al total de comision un porcentaje por pago adelantado
            xivacomi:= 0
            If Comercio->CondIva<3
               xivacomi+= Round(dTotComi*nII(myDate()),2)
               If Comercio->CondIva=2
                  xivacomi+=  Round(dTotComi*nINI(myDate()),2)
               Endif
            else
               xivacomi+=  Round(dTotComi*nII(myDate()),2)
            EndIf
            dComiAdel:= round((dTotal-(dTotComi+xivacomi))*(((Comercio->pagoadel/30)*(dFecPago-(myDate()+1)))/100),2)
            if dComiAdel<1
               dComiAdel:= 1
            endif
            dTotComi:= dTotComi+dComiAdel
            dTotComi:= Round(dTotComi,2)
            dFecPago:= myDate()+1
         endif
         dTotal:= Round(dTotal,2)
         If len(aCupones)<>0
            xplanesp:= .f.
            auxplan:= ""
            ptgral(DCOMERCIO,DCUOTAS,@xplanesp,@auxplan,dtipoplan)
            if xplanesp
               dcheques:= plantarj->cheques
            else
               dcheques:= plangral->cheques
            endif
            Start_TTS()
            lpt:= ""
            tprn:= 1
            dnroPago:= ActRecurso(9,@lpt,@tprn) // tomo numerador pagos provisorios
            if Comercio->CondIva<=2
               dnroFact:= ActRecurso(79) // tomo numerador de facturas de pagos provisorios
               dprefijo:= "A-1-"
            else
               dnroFact:= ActRecurso(80) // tomo numerador de facturas de pagos provisorios
               dprefijo:= "B-1-"
            endif
            lpt:= pLaser
            tprn:= 1
            //Graba pago provisorio al proveedor
            Pagos->(ndbAppend())
            replace Pagos->UserID     with n_UserId()
            replace Pagos->moneda     with xmoneda
            replace Pagos->TipoOp     with "T"
            Replace Pagos->Comercio   with dComercio
            Replace Pagos->NroPago    with dnroPago
            Replace Pagos->NroFact    with dnroFact
            Replace Pagos->FecPres    with dFecIni
            Replace Pagos->FecPago    with dFecPago
            Replace Pagos->Total      with dTotal
            Replace Pagos->Comision   with dTotComi
            Replace Pagos->CantCup    with Len(aCupones)
            Replace Pagos->CondIva    with Comercio->CondIva
            Replace Pagos->TipoPlan   with dTipoPlan
            Replace Pagos->cheques    with dCheques
            Replace Pagos->PagoAdel   with comercio->pagoAdel
            Replace Pagos->ComiAdel   with dComiAdel
            Replace Pagos->CtaBanc    with dCtaBanc
            If Comercio->CondIva<3
               Replace Pagos->IvaInsc    with Round(dTotComi*nII(myDate()),2)
               If Comercio->CondIva=2
                  Replace Pagos->IvaNoInsc  with Round(dTotComi*nINI(myDate()),2)
               Endif
            else
               Replace Pagos->IvaInsc    with Round(dTotComi*nII(myDate()),2)
            EndIf
            Replace Pagos->FecEmision with myDate()
            /* cambiado el 28/04/2016 por conta
            do case
              case Comercio->CondIva==2
                 if lRetGan() .and. Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)>param->BR_GAN_NI
                    Replace Pagos->RETEN_GAN  with Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)*(param->R_GAN_NI/100)
                 Endif
                 Replace Pagos->BASE_GAN   with param->BR_GAN_NI
                 Replace Pagos->PROCEN_GAN with param->R_GAN_NI
                 if lRetIva() .and. Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)>param->BR_IVA_NI
                    Replace Pagos->RETEN_IVA  with Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)*(param->R_IVA_NI/100)*(Comercio->pRetIva/100)
                 Endif
                 Replace Pagos->BASE_IVA   with param->BR_IVA_NI
                 Replace Pagos->PROCEN_IVA with param->R_IVA_NI
                 if lRetIBR() .and. Round(Pagos->(Total-Comision),2)>param->BR_IBR_NI
                    Replace Pagos->RETEN_IBR  with Round(Pagos->(Total-Comision),2)*(param->R_IBR_NI/100)
                 Endif
                 Replace Pagos->BASE_IBR   with param->BR_IBR_NI
                 Replace Pagos->PROCEN_IBR with param->R_IBR_NI
              Case Comercio->CondIva==1
                 if lRetGan() .and. Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)>param->BR_GAN_INS
                    Replace Pagos->RETEN_GAN  with Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)*(param->R_GAN_INS/100)
                 Endif
                 Replace Pagos->BASE_GAN   with param->BR_GAN_INS
                 Replace Pagos->PROCEN_GAN with param->R_GAN_INS
                 if lRetIva() .and. Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)>param->BR_IVA_INS
                    Replace Pagos->RETEN_IVA  with Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc),2)*(param->R_IVA_INS/100)*(Comercio->pRetIva/100)
                 Endif
                 Replace Pagos->BASE_IVA   with param->BR_IVA_INS
                 Replace Pagos->PROCEN_IVA with param->R_IVA_INS
                 if lRetIBR() .and. Round(Pagos->(Total-Comision),2)>param->BR_IBR_INS
                    Replace Pagos->RETEN_IBR  with Round(Pagos->(Total-Comision),2)*(param->R_IBR_INS/100)
                 Endif
                 Replace Pagos->BASE_IBR   with param->BR_IBR_INS
                 Replace Pagos->PROCEN_IBR with param->R_IBR_INS
              Case Comercio->CondIva==5
                 //MONOTRIBUTO
                 if lRetIBR() .and. Round(Pagos->(Total-Comision),2)>param->BR_IBR_INS
                    Replace Pagos->RETEN_IBR  with Round(Pagos->(Total-Comision),2)*(param->R_IBR_INS/100)
                 Endif
                 Replace Pagos->BASE_IBR   with param->BR_IBR_INS
                 Replace Pagos->PROCEN_IBR with param->R_IBR_INS
            EndCase
            */
            do case
              case Comercio->CondIva==2
                 if lRetGan() 
                    Replace Pagos->RETEN_GAN  with Round(Pagos->Comision*param->R_GAN_NI/100,2)
                 Endif
                 Replace Pagos->BASE_GAN   with param->BR_GAN_NI
                 Replace Pagos->PROCEN_GAN with param->R_GAN_NI
                 if lRetIva() 
                    Replace Pagos->RETEN_IVA  with Round(Pagos->Comision*param->R_IVA_NI/100,2)
                 Endif
                 Replace Pagos->BASE_IVA   with param->BR_IVA_NI
                 Replace Pagos->PROCEN_IVA with param->R_IVA_NI
                 if lRetIBR()
                    Replace Pagos->RETEN_IBR  with Round(Pagos->Comision*param->R_IBR_NI/100,2)
                 Endif
                 Replace Pagos->BASE_IBR   with param->BR_IBR_NI
                 Replace Pagos->PROCEN_IBR with param->R_IBR_NI
              Case Comercio->CondIva==1
                 if lRetGan() 
                    if Round(Pagos->Comision*param->R_GAN_INS/100,2)>param->BR_GAN_INS
                       Replace Pagos->RETEN_GAN  with Round(Pagos->Comision*param->R_GAN_INS/100,2)
		    endif
                 Endif
                 Replace Pagos->BASE_GAN   with param->BR_GAN_INS
                 Replace Pagos->PROCEN_GAN with param->R_GAN_INS
                 if lRetIva() 
		    if Round(Pagos->Comision*param->R_IVA_INS/100,2)>param->BR_IVA_INS
                	Replace Pagos->RETEN_IVA  with Round(Pagos->Comision*param->R_IVA_INS/100,2)
		    endif
                 Endif
                 Replace Pagos->BASE_IVA   with param->BR_IVA_INS
                 Replace Pagos->PROCEN_IVA with param->R_IVA_INS
                 if lRetIBR() 
                    Replace Pagos->RETEN_IBR  with Round(Pagos->Comision*param->R_IBR_INS/100,2)
                 Endif
                 Replace Pagos->BASE_IBR   with param->BR_IBR_INS
                 Replace Pagos->PROCEN_IBR with param->R_IBR_INS
              Case Comercio->CondIva==5
                 //MONOTRIBUTO
                 if lRetIBR() 
                    Replace Pagos->RETEN_IBR  with Round(Pagos->Comision*param->R_IBR_INS/100,2)
                 Endif
                 Replace Pagos->BASE_IBR   with param->BR_IBR_INS
                 Replace Pagos->PROCEN_IBR with param->R_IBR_INS
            EndCase
            if dFormaPago=="CH" // .or. (Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_gan-Reten_iva-Reten_IBR),2)>1000 .and. dFormaPago=="EF")
               if comercio->impuch<>"N"
                  dImpuCh:= round(Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_gan-Reten_iva-Reten_IBR),2)*(12/1000),2)
               endif
               dFormaPago:= "CH"
            endif
            Replace Pagos->FormaPago  with dFormaPago
            Replace Pagos->ImpuCheq with dImpuCh
            if dFormaPago=="MM"
               auxtotal := Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_gan-Reten_iva-Reten_IBR-ImpuCheq),2)
               auxbonos := round(int(auxtotal / 2),2)
               auxpesos := round(auxtotal-auxbonos,2)
               Replace Pagos->Bonos with auxbonos
               Replace Pagos->Pesos with auxpesos
               Replace Pagos->numtira with -1
            endif
            Pagos->(ndbunlock())
            Pagos->(dbCommit())
            crr:= cupones->(recno())
            xcuo:= 0
            For I:= 1 to Len(aCupones)
              if Cupones->(cmpReturn(aCupones[i],,2,.f.))
                 cupones->(nRLock())
                 Replace cupones->NroPago with dnroPago
                 xcuo:= cupones->cuotas
                 cupones->(ndbunlock())
                 cupones->(dbCommit())
              else
                 Error("Error en cupon N§",Str(aCupones[i],7),"Posible problema de indices")
              endif
            EndFor
            End_TTS()
            cupones->(ordSetFocus(len(li)))
            cupones->(dbGoTo(crr))
            RetIva:= Round(Pagos->RETEN_IVA,2)
            RetGan:= Round(Pagos->RETEN_GAN,2)
            RetIBR:= Round(Pagos->RETEN_IBR,2)
            //Imprime_Pago(@oplpt,tprn,dNroFact,Len(aCupones),xCuo,"T",{},xmoneda,dtipoplan,dComiAdel,aCupones)
            cupones->(ordSetFocus(len(li)))
            cupones->(dbGoTo(crr))
            //Imprime_Pago(@oplpt,tprn,dNroFact,Len(aCupones),xCuo,"T",{},xmoneda,dtipoplan,dComiAdel,aCupones)
            xfactura:= ""
	    op_fiscal(@xFactura,Len(aCupones),xCuo,"T",{},xmoneda,dtipoplan,dComiAdel,aCupones)
	    if !empty(xFactura)
		pagos->(nrlock())
		pagos->fiscal:= xfactura
		pagos->(dbunlock())
		pagos->(dbcommit())
	    else
		pagos->(nrlock())
		pagos->fiscal:= "ERROR"
		pagos->(dbunlock())
		pagos->(dbcommit())
		Error("Error en factura","Anular o Reimprimir",str(Pagos->NroPago))
	    endif
            cupones->(ordSetFocus(len(li)))
            cupones->(dbGoTo(crr))
         Endif
      EndDo
      cupones->(ordListClear())
      For cont:=1 to len(li)-1
        cupones->(ldbSetIndex(li[cont]))
      endFor
      cupones->(ordSetFocus(1))
      ferase(tmp)
   EndFor
EndDo
Return

Function ValiCtaPG(dcuotas)
local rta:= .f.
local rn:= plangral->(recno())
if planGral->(cmpReturn(Str(DCUOTAS,2),,1,.f.))
   while planGral->(!eof() .and. cuotas==dcuotas)
      if planGral->Habilitado
         rta:= .t.
	 exit
      endif
      plangral->(dbSkip())
   enddo
endif
plangral->(dbgoto(rn))
return rta


Function lretiva()
local rta
if empty(comercio->fretiva)
   rta:= comercio->lretiva
else
   if comercio->fretiva<=myDate()
      rta:= comercio->lretiva
   else
      rta:= !comercio->lretiva
   endif
endif
Return rta

Function lretgan()
local rta
if empty(comercio->fretgan)
   rta:= comercio->lretgan
else
   if comercio->fretgan<=myDate()
      rta:= comercio->lretgan
   else
      rta:= !comercio->lretgan
   endif
endif
Return rta

Function lretibr()
local rta
if empty(comercio->fretibr)
   rta:= comercio->lretibr
else
   if comercio->fretibr<=myDate()
      rta:= comercio->lretibr
   else
      rta:= !comercio->lretibr
   endif
endif
Return rta

Function Reimprime()

local Scr:= saveScreen()

Private DComercio:=0,dFecIni:=myDate(),aCupones:={},dnroPago:=0,dNroFact:= 0,;
        CondicionIva:={"RESPONSABLE INSCRIPTO   ",;
                       "RESPONSABLE NO INSCRIPTO",;
                       "EXENTO                  ",;
                       "CONSUMIDOR FINAL        ",;
                       "MONOTRIBUTO             "},;
        xPlan:= 0,eCom:= {98,99,100,101,103,106,3000,3001} //excepciones de orden de pago

if !GetClave("R99")
   Return
endif
While .t.
   xPlan:= 0
   nRecu(10,10,20,70)
   @ 11,11 Say "ORDEN DE PAGO:" Color nGetColor(6) Get DNroPago Picture "9999999999" Valid pagos->(cmpreturn(dnropago,,1,.f.))
   read
   if lastkey()==27
      exit
   endif
   dfecini:= Pagos->FecPres
   dComercio:= Pagos->Comercio
   dNroFact:= Pagos->NroFact
   dFecPago:= Pagos->FecPago
   Comercio->(cmpreturn(dComercio,,1,.f.))
   dTotComi:= Pagos->Comision
   dTotal:= Pagos->Total
   xMoneda:= Pagos->moneda
   if empty(xmoneda)
      xmoneda:= "P"
   endif
   aCreditos:= {}
   dtipoPlan:= Pagos->tipoplan
   if Pagos->TipoOp=="T"
      cupones->(ordSetFocus(5))
      cupones->(dbSeek(dNroPago,.f.))
      xPlan:= cupones->cuotas
      while cupones->(!eof() .and. nropago==dnropago)
         aAdd(aCupones,cupones->nrocupon)
         cupones->(dbskip())
      enddo
   else
      xPlan:= 0
      mae_cred->(dbSetOrder(4))
      mae_cred->(dbSeek(dtos(dfecini),.t.))
      while mae_cred->(!eof() .and. fecalta<=dfecini)
         if mae_Cred->nropago==dnropago
            aAdd(aCreditos,{mae_Cred->codop,mae_Cred->nrocred,mae_cred->(recno())})
         endif
         mae_cred->(dbSkip())
      enddo
   endif
   xCantCup:= Pagos->CantCup
   RetIva:= Round(Pagos->RETEN_IVA,2)
   RetGan:= Round(Pagos->RETEN_GAN,2)
   RetIBR:= Round(Pagos->RETEN_IBR,2)
   dImpuCh:= Round(Pagos->IMPUCHEQ,2)
   if pagos->tipoop=="C" .and. pagos->comision==0
      SCImprime_Pago(pLaser,1,aCreditos)
   else
      if pagos->condiva<=2
         dPrefijo:= "A-1-"
      else
         dPrefijo:= "B-1-"
      endif
      //Imprime_Pago(pLaser,1,dNroFact,xCantCup,xPlan,Pagos->TipoOp,aCreditos,xMoneda,dtipoplan,pagos->ComiAdel,acupones)
	if empty(pagos->fiscal) .or. alltrim(pagos->fiscal)=="ERROR"
    	    xfactura:= ""
    	    op_fiscal(@xFactura,xCantCup,xPlan,Pagos->TipoOp,aCreditos,xMoneda,dtipoplan,pagos->ComiAdel,acupones)
    	    if !empty(xfactura)
		pagos->(nrlock())
		pagos->fiscal:= xfactura
		pagos->(dbunlock())
		pagos->(dbcommit())
	    endif
    	    Error(xFactura)
        endif
   endif
EndDo
Restore Screen From Scr
Return

**********

Function Imprime_Pago(lpt,tprn,xFactura,cantCup,xCuotas,crtr,aCreditos,xmoneda,dtipoplan,dComiAdel,aCupones)
local aComp:= {"ORIGINAL","DUPLICADO","TRIPLICADO","CUADRUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0,copi:= 3
//Error("INSERTE FACTURA "+dPrefijo+AllTrim(Str(xfactura,8)),"EN LA LASER")
do case
case lpt=="laser"
   xxop:= 1
case lpt=="E260dn"
   xxop:= 2
case lpt=="brother"
   xxop:= 3
otherwise
   xxop:= 2
endcase

xxop:= confirm("INSERTE FACTURA "+dPrefijo+AllTrim(Str(xfactura,8))+" EN",{"HP 5M","E260dn","BROTHER"},,,,,xxop)
do case
case xxop==1
   lpt:= "laser"
case xxop==2
   lpt:= "E260dn"
case xxop==3
   lpt:= "brother"
otherwise
   lpt:= "E260dn"
endcase
StartPrint(lpt,tprn)
for i:= 1 to copi
   ? Space(57),nNegrita(dtoc(myDate()))
   ? Space(57),nNegrita(dPrefijo+AllTrim(Str(xfactura,8)))
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                   "+Str(Comercio->Comercio))
   ? nNegrita("                   "+Comercio->Nombre)
   ? nNegrita(PadR("                   "+Comercio->Responsab,48)+" LIQUIDACION:   "+AllTrim(Str(dnroPago)))
   ? nNegrita("                   "+Comercio->Domicilio)
   ? nNegrita(PadR("                   "+Comercio->Cuit,48)+" FECHA DE PAGO: "+DtoC(dFecPago))
   ?
   ? nNegrita("                   "+CondicionIva[Pagos->CondIva])
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   if crtr=="T"
      ? nNegrita("     Cupones en un pago presentados")
   else
      ? nNegrita("     Creditos en un pago presentados")
   endif
   ?
   if comercio->condiva>=3
      ? nNegrita("     en la fecha "+DtoC(dFecIni)+": "+Str(CantCup,5)+Space(19)+" "+Str(dTotal,12,2)+" "+Str(dTotComi*(1+nII()),11,2))
   else
      ? nNegrita("     en la fecha "+DtoC(dFecIni)+": "+Str(CantCup,5)+Space(19)+" "+Str(dTotal,12,2)+" "+Str(dTotComi,11,2))
   endif
   ?
   if crtr=="T"
      ? nNegrita("     Plan...: "+Str(xCuotas,2)+"  "+if(xmoneda=="D","U$S","$"))
      ?
      ? nNegrita("      Codigo: "+alltrim(dtipoplan))
      ?
      setnegrita(.t.)
      ? "     Cupones procesados en esta liquidacion: "
      For qq:= 1 to len(aCupones)
          ?? alltrim(str(aCupones[qq],10))+" - "
	  if pcol()>=53
             ? "     "
	  endif     
      EndFor
      setnegrita(.f.)
   else
      ?
   endif

   For xcr:= 1 to len(aCreditos)
       mae_cred->(dbGoto(aCreditos[xcr,3]))
       mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
       xcrlin:= padr(mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))+": ")+mae_cli->nombre,55)+"  "+str(mae_cred->capital,10,2)
       ? nNegrita("       "+xcrlin)
   endfor

   while prow()<=39
      ?
   enddo

   ? nNegrita("                        ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
   ? nNegrita("                            Firma y Aclaraci¢n    ")
   ?
   ?
   ? nNegrita("     Recib¡ de Conformidad el importe de la presen-")
   ? nNegrita("     te factura.                                   ")
   ?
   do Case
   case pagos->FormaPago=="CH"
      ?
      //if !empty(pagos->ctabanc)
      //   ? nNegrita("     Forma de Pago: Cheque Propio/Deposito en: "+alltrim(pagos->ctabanc))
      //else
         ? nNegrita("     Forma de Pago: Cheque Propio                  ")
      //endif
   case pagos->FormaPago=="EF"
         ?
         ? nNegrita("     Forma de Pago: Efectivo                       ")
   case pagos->FormaPago=="MM"
         ? nNegrita("     Forma de Pago: Efectivo.....: "+Str(pagos->pesos,10,2))
         ? nNegrita("     Forma de Pago: Lecop Cordoba: "+Str(pagos->bonos,10,2))
   case pagos->FormaPago=="CC"
         ?
         ? nNegrita("     Forma de Pago: Deposito en: "+alltrim(pagos->ctabanc))
   otherwise
         ?
         ? nNegrita("     Forma de Pago: Cheque Propio                  ")
   endcase
   if Round(dComiAdel,2)<>0
      ? nNegrita("     Comisi¢n por adelanto: "+Str(dComiAdel,10,2))
   else
      ?
   endif
   ?
   ?
   if Round(dImpuCh,2)<>0
      ? nNegrita("     Impuesto al Cheque: "+Str(dImpuCh,10,2))
   else
      ?
   endif
   ?
   ?
   ?
   if comercio->condiva>=3
      ? nNegrita("                                                     "+Str(dTotal,11,2)+" "+Str(dTotComi*(1+nII()),11,2))
      ? nNegrita("                              Ret.Ing.Brutos Dec.484 "+Str(RetIBR  ,11,2))
   else
      ? nNegrita("                                                                 "+Str(dTotComi,11,2))
      ? nNegrita("                                          Ret.Ing.Brutos Dec.484 "+Str(RetIBR  ,11,2))
   endif
   ?
   xivains:= 0
   xivanoins:= 0
   xtotal:= 0
   do case
      case Comercio->CondIva=1
         xivains:= Round(dTotComi*nII(myDate()),2)
         xTotal := Round(dTotal-dTotComi-xivains-retgan-retiva-retibr-dImpuCh,2)
      case Comercio->CondIva=2
         xivains:= Round(dTotComi*nII(myDate()),2)
         xivanoins:= Round(dTotComi*nINI(myDate()),2)
         xTotal := Round(dTotal-dTotComi-xivains-xivanoins-retgan-retiva-retibr-dImpuCh,2)
      case Comercio->CondIva>=3
         xivains:= Round(dTotComi*nII(myDate()),2)
         xtotal:= round(dtotal-dTotComi-xivains-retibr-dImpuCh,2)
   EndCase
   if comercio->condiva>=3
      ? nNegrita("                                                                "+Str(xTotal,13,2))
   else
      ?
      ?
      ? nNegrita(" "+Str(dTotal,10,2)+" "+Str(dTotComi,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(retIva,8,2)+" "+Str(retGan,8,2)+" "+Str(xTotal,13,2))
   endif
   Eject
endfor
EndPrint()
Return

Function op_fiscal(xFactura,cantCup,xCuotas,crtr,aCreditos,xmoneda,dtipoplan,dComiAdel,aCupones)
local xivains:= xivanoins:= xtotal:= 0
local cmd:= ""
local xsigno:= 1
Local atc:= {"I","N","E","C","M"}
local xletra:= "A"
local xtc:= 0
local xneto:= 0

trete:= pagos->reten_iva
tretib:= pagos->reten_ibr
tretga:= pagos->reten_gan
dImpuCh:= Pagos->IMPUCHEQ

xdoc:= alltrim(strtran(strtran(comercio->cuit,"-","")," ",""))
xtd:= "C"
xtc:= pagos->condiva
if xtc<=2
    xletra:="A"
else
    xletra:="B"
endif

//comercio ya esta posicionado

cmd+= ifcmd({"b",alltrim(str(pagos->comercio))+"-"+alltrim(comercio->nombre),xdoc,aTC[xtc],xtd,alltrim(comercio->Domicilio)})

cmd+= ifcmd({chr(147),"1","LIQ:"+alltrim(str(pagos->nropago))+"-"+dtoc(pagos->fecpago)})

xtipo:= nil
//es factura
if xtipo<>nil
    if xtipo=="C"
	//es nota de credito
        xsigno:= -1
	cmd+= ifcmd({"€",if(xletra=="A","R","S"),"S",""})
    else
	cmd+= ifcmd({"@",xletra,"S"})
    endif
else
    cmd+= ifcmd({"@",xletra,"S"})
endif


xneto:= pagos->comision

xtotal:= pagos->(comision+ivainsc+ivanoinsc+reten_gan+reten_iva+reten_ibr+impucheq)

if crtr=="T"

    cmd+= ifcmd({"A","CUPONES PRESENTADOS "+dtoc(pagos->fecpres)+" "+alltrim(str(xcuotas))+"P "+alltrim(pagos->tipoplan),"0"})

    xlin:= ""
    For qq:= 1 to len(aCupones)
	xcc:= alltrim(str(aCupones[qq],10))
	if len(xlin+xcc)<50
	    xlin+=xcc+"-"
	else
	    cmd+= ifcmd({"A",xlin,"0"})
	    xlin:= xcc+"-"
	endif
    EndFor
    if !empty(xlin)
	cmd+= ifcmd({"A",xlin,"0"})
    endif
    doble:= chr(244)
    cmd+= ifcmd({"A",doble+"MONTO PRESENTADO: "+alltrim(str(pagos->total)),"0"})

    cmd+= ifcmd({"B","COMISION DESCONTADA","1.000",alltrim(str(xneto,12,2)),"21.00","M","0.00","0","B"})

    if trete<>0
	cmd+= ifcmd({"B","RETENCION DE IVA","1.000",alltrim(str(trete,12,2)),"0.00","M","0.00","0","B"})
    endif
    if tretib<>0
	cmd+= ifcmd({"B","RET. II.BB AG.RET. 40000379","1.000",alltrim(str(tretib,12,2)),"0.00","M","0.00","0","B"})
    endif
    if tretga<>0
	cmd+= ifcmd({"B","RETENCION SICORE GANANCIA","1.000",alltrim(str(tretga,12,2)),"0.00","M","0.00","0","B"})
    endif
    if dimpuch<>0
	cmd+= ifcmd({"B","IMPUESTO AL CHEQUE","1.000",alltrim(str(dimpuch,12,2)),"0.00","M","0.00","0","B"})
    endif

    cmd+= ifcmd({"A",doble+"NETO A PAGAR "+alltrim(str(pagos->total-xtotal,14,2)),"0"})
    cmd+= ifcmd({"A","RECIBI DE CONFORMIDAD LA SUMA DE PESOS "+alltrim(str(pagos->total-xtotal,14,2)),"0"})
    cmd+= ifcmd({"A",".","0"})
    cmd+= ifcmd({"A","________________________________________________","0"})
    cmd+= ifcmd({"B","               FIRMA Y ACLARACION               ","1.000",alltrim(str(pagos->total-xtotal,14,2)),"0.00","M","0.00","0","B"})
else
    //son creditos
    cmd+= ifcmd({"A","CANT. CREDITOS: "+alltrim(str(pagos->cantcup))+" TOT:"+alltrim(str(pagos->total))+" PAG:"+alltrim(str(pagos->total-xtotal,14,2)),"0"})


    xlin:= ""
    For xcr:= 1 to len(aCreditos)
	mae_cred->(dbGoto(aCreditos[xcr,3]))
	mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
	xcrlin:= padr(mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))+": ")+mae_cli->nombre,38)+" "+str(mae_cred->capital,10,2)
	cmd+= ifcmd({"A",xcrlin,"0"})
    endfor

    cmd+= ifcmd({"B","COMIS.CREDITOS EN UN PAGO PRESENTADOS EN: "+dtoc(pagos->fecpres),"1.000",alltrim(str(xneto,12,2)),"21.00","M","0.00","0","B"})

    if trete<>0
	cmd+= ifcmd({"B","RETENCION DE IVA","1.000",alltrim(str(trete,12,2)),"0.00","M","0.00","0","B"})
    endif
    if tretib<>0
	cmd+= ifcmd({"B","RET. II.BB AG.RET. 40000379","1.000",alltrim(str(tretib,12,2)),"0.00","M","0.00","0","B"})
    endif
    if tretga<>0
	cmd+= ifcmd({"B","RETENCION SICORE GANANCIA","1.000",alltrim(str(tretga,12,2)),"0.00","M","0.00","0","B"})
    endif
    if dimpuch<>0
	cmd+= ifcmd({"B","IMPUESTO AL CHEQUE","1.000",alltrim(str(dimpuch,12,2)),"0.00","M","0.00","0","B"})
    endif
    cmd+= ifcmd({"B","CAPITAL","1.000",alltrim(str(pagos->total-xtotal,14,2)),"0.00","M","0.00","0","B"})

endif

xtotal:= pagos->total

if round(xtotal,2)==0
    cmd+= ifcmd({"B","AJUSTE 1 CENTAVO","1.000","0.01","00.00","M","0.00","0","B"})
    cmd+= ifcmd({"D","Su Pago","0.01","T","0"})
else
    cmd+= ifcmd({"D","Su Pago",alltrim(str(xtotal,12,2)),"T","0"})
endif
cmd+= ifcmd({"E","3"})

xfactura:= ""
rta:= sndcmd(cmd,"COM",alltrim(str(pagos->nropago)),@xfactura)

Return rta



**********

Function AnulaOrdenPagoProvis()

local Scr:= saveScreen()

Private DComercio:=0,dFecIni:=myDate(),dnroPago:=0

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nRecu(10,7,20,72)
LineaHor(13,7,13,72)
While .t.
  @ 11,8 Say "COMERCIO.............:" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= ayuComercios(@DCOMERCIO),Say(COMERCIO->NOMBRE,11,38),xx}
  @ 12,8 Say "NUMERO ORDEN DE PAGO.:" Color nGetColor(6) Get DNROPAGO  Picture "9999999999"
  Read
  If lastkey()=27
    Restore Screen From Scr
    Return
  Endif
  If !Pagos->(DbSeek(DNROPAGO,.F.))
    Error("No se encontro el pago ingresado","Verifique....!")
    Loop
  Endif
  If Pagos->Comercio<>dComercio
    Error("El pago seleccionado se efectuo","a otro comercio.","Verifique....!")
    Loop
  Endif
  If Pagos->Anulado
    Error("El pago seleccionado esta","anulado.","Verifique....!")
    Loop
  Endif
  If !Empty(Pagos->codOp)
    Error("El pago corresponde a un credito",pagos->(codop+'-'+Str(nrocred)))
    Loop
  endif
  @ 14,8 Say "Fecha........: "+Dtoc(Pagos->FecPago)     Color nGetColor(6)
  @ 15,8 Say "Total........: "+Str(Pagos->Total,12,2)   Color nGetColor(6)
  @ 16,8 Say "Comisi¢n.....: "+Str(Pagos->Comision,12,2)Color nGetColor(6)
  @ 17,8 Say "Cant.Cupones.: "+Str(Pagos->CantCup,5)    Color nGetColor(6)
  If Confirm("Confirma la anulaci¢n",{"  NO  ","  SI  "})<>2
    @ 14,8 Say Space(60) Color nGetColor(6)
    @ 15,8 Say Space(60) Color nGetColor(6)
    @ 16,8 Say Space(60) Color nGetColor(6)
    @ 17,8 Say Space(60) Color nGetColor(6)
    Loop
  Endif
  Start_TTS()
  Pagos->(nRlock())
  Replace Pagos->Anulado With .T.
  Pagos->(ndbunlock())
  Pagos->(dbCommit())
  cupones->(ordSetFocus(4))
  cupones->(dbSeek(dtos(Pagos->FecPres)+Str(dComercio,5),.t.))
  dFecPago:= cupones->FecPago
  While cupones->(!Eof() .and. FecPres==Pagos->FecPres .and. Comercio==dComercio)
    If Cupones->NroPago==DNROPAGO
      Cupones->(nRlock())
      Replace Cupones->NroPago With 0
      Cupones->(ndbunlock())
      Cupones->(dbCommit())
    endif
    Cupones->(dbSkip())
  EndDo
  End_TTS()
Enddo
Return

Procedure CtrlOrdenes()
local Scr:= saveScreen()
Private dFecIni:=myDate(),dnroPago:=0,DIMPABONA:= 0,DTIPO:= " "
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Return
endif
h:= 1
startprn(,1)
? "Listado de Ordenes Sin Abonar Sin Cheques Emitidos   Hoja N§",str(h++,3)
? "Fecha de Emision:",myDate()
? "N§ O.Pago   Fecha   Fec.Pago    Importe"
aCheques:= {}
select pagos
dbSetOrder(2) // DTOS(FPAGO)+STR(COMERCIO)
dbGoTop()
auxntx:= getnomdbfaux("PAG",".NTX")
auxi:= "'"+dtos(myDate())+"'"
index on nropago to (auxntx) while empty(fpago) for !anulado .and. dtos(fecpago)<=&auxi.
dbGoTop()
While !Eof()
   if !cheqcom->(cmpreturn(str(pagos->nropago,10),,1,.f.))
      //es una orden con cheques
      if prow()>60
         eject
         ? "Listado de Ordenes Sin Abonar Sin Cheques Emitidos   Hoja N§",str(h++,3)
         ? "Fecha de Emision:",myDate()
         ? "N§ O.Pago   Fecha   Fec.Pago    Importe"
      endif
      ? nropago,fecemision,fecpago,str(Pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_gan-Reten_iva-Reten_IBR-ImpuCheq),10,2)
   else
      While cheqcom->(!Eof() .and. opago==pagos->nropago)
         xpos:= aScan(aCheques,{|x| x[1]==cheqcom->nrocheque})
         if xpos==0
            aAdd(aCheques,{cheqcom->nrocheque,cheqcom->importe,{cheqcom->opago}})
         else
            aCheques[xpos,2]+=cheqcom->importe
            aAdd(aCheques[xpos,3],cheqcom->opago)
         endif
         cheqcom->(dbSkip())
      enddo
   endif
   dbSkip()
enddo
?
? "Cheques Emitidos de Ordenes Sin Abonar"
?
aCheques:= aSort(aCheques,,,{|x,y| x[1] < y[1]})
For xpos:= 1 to len(aCheques)
   if prow()>60
      eject
      ? "Listado de Ordenes Sin Abonar Sin Cheques Emitidos   Hoja N§",str(h++,3)
      ? "Fecha de Emision:",myDate()
      ? "N§ O.Pago   Fecha   Fec.Pago    Importe"
   endif
   ? aCheques[xpos,1],str(aCheques[xpos,2],10,2),"OP:"
   For xpos2:= 1 to len(aCheques[xpos,3])
      ?? alltrim(str(aCheques[xpos,3,xpos2]))+"-"
   EndFor
endfor
pagos->(dbCloseArea())
ferase(auxntx)
eject
endprn()
Return

Function Pagos_Reales()
local Scr:= saveScreen()

Private DComercio:=0,dFecIni:=myDate(),dnroPago:=0,DIMPABONA:= 0,DTIPO:= " "

if !n_Login()
   Return
endif
nRecu(10,7,20,72)
While .t.
  DIMPABONA:= 0
  DTIPO:= " "
  DFPAGO:= CTOD("")
  @ 11,8 Say "COMERCIO......................:" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= ayuComercios(@DCOMERCIO),Say(COMERCIO->NOMBRE,11,38),xx}
  @ 12,8 Say "NUMERO ORDEN DE PAGO..........:" Color nGetColor(6) Get DNROPAGO  Picture "9999999999"
  @ 13,8 Say "IMPORTE NETO..................:" Color nGetColor(6) Get DIMPABONA Picture "9999999.99" valid DIMPABONA>0
  @ 14,8 Say "FECHA DE PAGO.................:" Color nGetColor(6) Get DFPAGO valid !EMPTY(DFPAGO)
  @ 15,8 Say "[E]FECTIVO/[C]HEQUE/[D]EPOSITO:" Color nGetColor(6) Get DTIPO     Picture "!" Valid DTIPO$"CED"
  Read
  If lastkey()=27
    Restore Screen From Scr
    Return
  Endif
  If !Pagos->(DbSeek(DNROPAGO,.F.))
    Error("No se encontro el pago ingresado","Verifique....!")
    Loop
  Endif
  If Pagos->Comercio<>dComercio
    Error("El pago seleccionado se efectuo","a otro comercio.","Verifique....!")
    Loop
  Endif
  If Pagos->Anulado
    Error("El pago seleccionado esta","anulado.","Verifique....!")
    Loop
  Endif
  xokpago:= .f.
  While Pagos->(!Eof() .and. nropago==dnropago)
     if pagos->fecpago == dfpago
        xokpago:= .t.
        exit
     endif
     Pagos->(dbSkip())
  enddo
  if !xokpago
     Error("la fecha de pago es incorrecta")
     Loop
  endif
  If !Empty(Pagos->ImpAbona) .or. !Empty(Pagos->FPago)
     Error("El pago ya fue realizado el d¡a:",dtoc(Pagos->FPago)+" Pesos:"+Str(Pagos->ImpAbona,10,2))
     Loop
  Endif
  If Round(DImpAbona,2) != Round(Pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_gan-Reten_iva-Reten_IBR-ImpuCheq),2)
     Error("La orden de pago no es de ese importe","Verifique!!!")
     Loop
  EndIf
  do case
  case DTipo=="E"
     xtipo:= "1"
     if pagos->formapago<>"MM"
        //aFP:= FormaPago(DIMPABONA,0,.t.,.t.,.f.,0,.t.)
        aFP:= {DIMPABONA,0,DIMPABONA,0,0,0,0,0,0,0,0,0,0,0,0}
        if empty(aFP)
           Loop
        endif
     endif
     if cheqcom->(cmpreturn(str(dnropago,10),,1,.f.))
        error("la orden de pago es con","CH"+Pagos->nrocheque)
        loop
     endif
  case DTipo=="C"
     xtipo:= "2"
     if !cheqcom->(cmpreturn(str(dnropago,10),,1,.f.)) //Empty(Pagos->nrocheque)
        error("la orden de pago no tiene cheques")
        loop
     endif
  case DTipo=="D"
     xtipo:= "3"
     if cheqcom->(cmpreturn(str(dnropago,10),,1,.f.))  //!Empty(Pagos->nrocheque)
        error("la orden de pago es con","CH"+Pagos->nrocheque)
        loop
     endif
  endcase
  comiant:= 0
  if DFPAGO>myDate()
     //recalcular si el pago es anticipado
     comiant:= round(DImpAbona*( (2.5/30*(DFPAGO-myDate()+1)) /100),2)
     if comiant<1
        comiant:= 1
     endif
     Error("El pago es un pago anticipado","Importe a pagar:"+str(dimpabona-comiant,10,2))
  endif
  If Confirm("Confirma el pago?",{"  NO  ","  SI  "})<>2
    Loop
  Endif
  Start_TTS()
  if comiant>0
     //registrar el ingreso por la comision
     movid:= ActRecurso(42)
     movcaja->(ndbAppend())
     movcaja->ID         := movid
     movcaja->CAJA       := __caja
     movcaja->TIPOGAS    := 60
     movcaja->FECHA      := myDate()
     movcaja->HORA       := time()
     movcaja->INGEGR     := "I"
     movcaja->NROCOMP    := alltrim(str(dnropago))
     movcaja->DESCRIP    := "COMERCIO: "+upper(COMERCIO->NOMBRE)
     movcaja->MONTO      := comiant
     movcaja->pesos := comiant
     movcaja->userid:= n_userid()
     aFPc:= {comiant,0,comiant,0,0,0,0,0,0,0,0,0,0,0,0}
     movcaja->numtira:= prntira(aFPc,alltrim(str(movcaja->id)),movcaja->fecha,alltrim(upper(COMERCIO->NOMBRE))+" ING:",,.t.,n_whoami(),2)
     movcaja->(dbunlock())
     movcaja->(dbCommit())
  endif

  Pagos->(nRLock())
  Replace Pagos->ImpAbona With DImpAbona
  Replace Pagos->FPago With myDate()
  Replace Pagos->Tipo With xtipo
  Replace Pagos->comisant with comiant
  if cheqcom->(cmpreturn(str(dnropago,10),,1,.f.)) //!Empty(Pagos->nrocheque)
     //confirmar el cheque
     cheqcom->(dbSetOrder(1))
     while cheqcom->(!Eof() .and. opago==dnropago)
        ctaban->(DbSetOrder(4))
        if ctaban->(dbSeek(cheqcom->ctaban+"CHC"+cheqcom->nrocheque,.f.))
           if empty(ctaban->fecconf)
              ctaban->(nrlock())
              ctaban->fecconf:= myDate()
              ctaban->(dbcommit())
              ctaban->(dbunlock())
           endif
        endif
        cheqcom->(dbSkip())
        work()
     enddo
  Endif
  if xtipo=="1"
     if pagos->formapago<>"MM"
        pagos->pesos := aFP[3]
        pagos->dolar := aFP[4]
        pagos->bonos := aFP[5]
        pagos->lecop := aFP[14]
        pagos->numtira:= prntira(aFP,AllTrim(str(dnropago)),myDate(),"PAGO A COM.:")
     endif
  endif
  Pagos->(ndbunlock())
  Pagos->(dbCommit())
  End_TTS()
Enddo
Return

Function Mod_P_Reales()
local Scr:= saveScreen()

Private DComercio:=0,dFecIni:=myDate(),dnroPago:=0,DIMPABONA:= 0,DTIPO:= " "

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Return
endif
nRecu(10,7,20,72)
While .t.
  DIMPABONA:= 0
  DTIPO:= " "
  @ 11,8 Say "COMERCIO.............:" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= ayuComercios(@DCOMERCIO),Say(COMERCIO->NOMBRE,11,38),xx}
  @ 12,8 Say "NUMERO ORDEN DE PAGO.:" Color nGetColor(6) Get DNROPAGO  Picture "9999999999"
  @ 13,8 Say "[E]FECTIVO/[C]HEQUE/[D]EPOSITO:" Color nGetColor(6) Get DTIPO     Picture "!" Valid DTIPO$"CED"
  Read
  If lastkey()=27
    Restore Screen From Scr
    Return
  Endif
  If !Pagos->(DbSeek(DNROPAGO,.F.))
    Error("No se encontro el pago ingresado","Verifique....!")
    Loop
  Endif
  If Pagos->Comercio<>dComercio
    Error("El pago seleccionado se efectuo","a otro comercio.","Verifique....!")
    Loop
  Endif
  If Pagos->Anulado
    Error("El pago seleccionado esta","anulado.","Verifique....!")
    Loop
  Endif
  If !Empty(Pagos->ImpAbona) .or. !Empty(Pagos->FPago)
     If Confirm("Confirma el cambio?",{"  NO  ","  SI  "})<>2
       Loop
     Endif
     Start_TTS()
     Pagos->(nRLock())
     do case
     case dtipo=="E"
        Replace Pagos->Tipo With "1"
     case dtipo=="C"
        Replace Pagos->Tipo With "2"
     case dtipo=="D"
        Replace Pagos->Tipo With "3"
     endcase
     Pagos->(ndbunlock())
     Pagos->(dbCommit())
     End_TTS()
  Else
    Error("El pago no fue realizado")
    Loop
  Endif
Enddo
Return

******************
Function lPagosComer()
local scr:= savescreen()
local dFecPago:= myDate()
local dComercio:= 0,xkey,li,h:= 1
local dcorte:= "N"
local detalla:= "N"
local ;
   TtotalE:= TcomisionE:= TivainscE:= TivaniE:= TimpabonaE:= TR_GanE:= TR_IBRE:= TR_ICHE:= TR_IvaE:= tCuponesE:=;
   TtotalC:= TcomisionC:= TivainscC:= TivaniC:= TimpabonaC:= TR_GanC:= TR_IBRC:= TR_ICHC:= TR_IvaC:= tCuponesC:=;
   dtotalE:= dcomisionE:= divainscE:= divaniE:= dimpabonaE:= dR_GanE:= dR_IBRE:= dR_ICHE:= dR_IvaE:= dCuponesE:=;
   dtotalC:= dcomisionC:= divainscC:= divaniC:= dimpabonaC:= dR_GanC:= dR_IBRC:= dR_ICHC:= dR_IvaC:= dCuponesC:=;
   xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IBRE:= xR_ICHE:= xR_IvaE:= xCuponesE:=;
   xtotalC:= xcomisionC:= xivainscC:= xivaniC:= ximpabonaC:= xR_GanC:= xR_IBRC:= xR_ICHC:= xR_IvaC:= xCuponesC:=0

if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE PAGO...........:" Color nGetColor(6) Get DFecPago Valid !Empty(DFecPago)
   @ 12,11 Say "COMERCIO.(99999 - TODOS):" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),12,45),xx}
   @ 13,11 Say "CORTE POR FECHA DE PRESENTACION [S/N]:" Color nGetColor(6) Get Dcorte Picture "!" valid dcorte$"SN"
   @ 14,11 Say "DETALLADO ..................... [S/N]:" Color nGetColor(6) Get Detalla Picture "!" valid detalla$"SN"
   Read
   if lastkey()==27
      exit
   endif
   xkey:= dtos(dFecPago)
   if dComercio!=99999
      xKey+=Str(dComercio,5)
   endif
   select pagos
   ordSetFocus(2)
   cmpreturn(xkey,,2,.f.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   if dcorte=="S"
      auxi:= "'"+dtos(dFecPago)+"'"
      if dcomercio==99999
         auxi2:= "comercio"
      else
         auxi2:= alltrim(str(dcomercio))
      endif
      index on dtos(fecpres)+str(comercio)+str(nropago) to (ntxaux) ;
          While pagos->(dtos(fpago)==&auxi. .and. comercio==&auxi2.)
   else
      auxi:= "'"+dtos(dFecPago)+"'"
      if dcomercio==99999
         auxi2:= "comercio"
      else
         auxi2:= alltrim(str(dcomercio))
      endif
      index on str(comercio)+str(nropago) to (ntxaux) ;
          While pagos->(dtos(fpago)==&auxi. .and. comercio==&auxi2.)
   endif
   go top
   TtotalE:= TcomisionE:= TivainscE:= TivaniE:= TimpabonaE:= TR_GanE:= TR_IvaE:= TR_IBRE:= TR_ICHE:= TCuponesE:= 0
   TtotalC:= TcomisionC:= TivainscC:= TivaniC:= TimpabonaC:= TR_GanC:= TR_IvaC:= TR_IBRC:= TR_ICHC:= TCuponesC:= 0
   TtotalD:= TcomisionD:= TivainscD:= TivaniD:= TimpabonaD:= TR_GanD:= TR_IvaD:= TR_IBRD:= TR_ICHD:= TCuponesD:= 0
   Startprn(,1)
   while !Eof()
      tpagos_com(dfecpago,@h,detalla)
      dtotalE:= dcomisionE:= divainscE:= divaniE:= dimpabonaE:= dR_GanE:= dR_IvaE:= dR_IBRE:= dR_ICHE:= dCuponesE:= 0
      dtotalC:= dcomisionC:= divainscC:= divaniC:= dimpabonaC:= dR_GanC:= dR_IvaC:= dR_IBRC:= dR_ICHC:= dCuponesC:= 0
      dtotalD:= dcomisionD:= divainscD:= divaniD:= dimpabonaD:= dR_GanD:= dR_IvaD:= dR_IBRD:= dR_ICHD:= dCuponesD:= 0
      xfecaux:= fecpres
      if dCorte=="S"
         ? nNegrita("            CUPONES PRESENTADOS EL DIA "+dtoc(xfecaux))
      endif
      while !eof() .and. if(dcorte=="S",fecpres==xfecaux,.t.)
         xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xR_ICHE:= xCuponesE:= 0
         xtotalC:= xcomisionC:= xivainscC:= xivaniC:= ximpabonaC:= xR_GanC:= xR_IvaC:= xR_IBRC:= xR_ICHC:= xCuponesC:= 0
         xtotalD:= xcomisionD:= xivainscD:= xivaniD:= ximpabonaD:= xR_GanD:= xR_IvaD:= xR_IBRD:= xR_ICHD:= xCuponesD:= 0
         xcomercio:= comercio
         tpagos_com(dfecpago,@h,detalla)
         ?
         ? nNegrita("     COMERCIO "+comercio->(CmpReturn(xComercio,{|| str(comercio)+'-'+nombre+' CUIT:'+cuit },1,.f.)))
         ?
         while !eof() .and. if(dcorte=="S",fecpres==xfecaux,.t.) .and. comercio==xcomercio
            tpagos_com(dfecpago,@h,detalla)
            if detalla=="S"
               setComp(.t.)
               ? fpago,nropago,total,comision,ivainsc,ivanoinsc,impabona,reten_iva,reten_gan,reten_ibr,ImpuCheq,str(cantcup,10),if(tipo=="1","EFECTIVO",if(tipo=="2"," CHEQUE "," CTA.BAN")),if(anulado,"ANULADO","       ")
               setComp(.f.)
            else
               ? nropago,impabona,if(tipo=="1","EFECTIVO",if(tipo=="2"," CHEQUE "," CTA.BAN")),if(anulado,"ANULADO","       ")
            endif
            if !anulado
               do case
               case tipo=="1"
                  xtotalE+= total
                  xcomisionE+= comision
                  xivainscE+= ivainsc
                  xivaniE+= ivanoinsc
                  ximpabonaE+=impabona
                  xR_IvaE+= Reten_Iva
                  xR_GanE+= Reten_Gan
                  xR_IBRE+= Reten_IBR
                  xR_ICHE+= ImpuCheq
                  xCuponesE+= CantCup
               case tipo=="2"
                  xtotalC+= total
                  xcomisionC+= comision
                  xivainscC+= ivainsc
                  xivaniC+= ivanoinsc
                  ximpabonaC+=impabona
                  xR_IvaC+= Reten_Iva
                  xR_GanC+= Reten_Gan
                  xR_IBRC+= Reten_IBR
                  xR_ICHC+= ImpuCheq
                  xCuponesC+= CantCup
               case tipo=="3"
                  xtotalD+= total
                  xcomisionD+= comision
                  xivainscD+= ivainsc
                  xivaniD+= ivanoinsc
                  ximpabonaD+=impabona
                  xR_IvaD+= Reten_Iva
                  xR_GanD+= Reten_Gan
                  xR_IBRD+= Reten_IBR
                  xR_ICHD+= ImpuCheq
                  xCuponesD+= CantCup
               endcase
            endif
            skip
         enddo
         ? replicate("Ä",70)
         if detalla=="S"
            setComp(.t.)
            ? "ST.EFECT. ",str(xtotalE,10,2),str(xcomisionE,10,2),str(xivainscE,10,2),str(xivaniE,10,2),str(ximpabonaE,10,2),str(xR_IvaE,10,2),str(xR_GanE,10,2),str(xR_IBRE,10,2),str(xR_ICHE,10,2),str(xCuponesE,10)
            ? "ST.CHEQUE.",str(xtotalC,10,2),str(xcomisionC,10,2),str(xivainscC,10,2),str(xivaniC,10,2),str(ximpabonaC,10,2),str(xR_IvaC,10,2),str(xR_GanC,10,2),str(xR_IBRC,10,2),str(xR_ICHC,10,2),str(xCuponesC,10)
            ? "ST.CT.BAN.",str(xtotalD,10,2),str(xcomisionD,10,2),str(xivainscD,10,2),str(xivaniD,10,2),str(ximpabonaD,10,2),str(xR_IvaD,10,2),str(xR_GanD,10,2),str(xR_IBRD,10,2),str(xR_ICHD,10,2),str(xCuponesD,10)
            setComp(.f.)
         else
            if !empty(ximpabonaE)
               ? "ST.EFECT. ",str(ximpabonaE,10,2)
            endif
            if !empty(ximpabonaC)
               ? "ST.CHEQUE.",str(ximpabonaC,10,2)
            endif
            if !empty(ximpabonaD)
               ? "ST.CT.BAN.",str(ximpabonaD,10,2)
            endif
         endif
         dtotalE+= xtotalE
         dcomisionE+= xcomisionE
         divainscE+= xivainscE
         divaniE+= xivaniE
         dimpabonaE+= ximpabonaE
         dR_IvaE+= xR_IvaE
         dR_GanE+= xR_GanE
         dR_IBRE+= xR_IBRE
         dR_ICHE+= xR_ICHE
         dCuponesE+= xCuponesE
         dtotalC+= xtotalC
         dcomisionC+= xcomisionC
         divainscC+= xivainscC
         divaniC+= xivaniC
         dimpabonaC+= ximpabonaC
         dR_IvaC+= xR_IvaC
         dR_GanC+= xR_GanC
         dR_IBRC+= xR_IBRC
         dR_ICHC+= xR_ICHC
         dCuponesC+= xCuponesC
         dtotalD+= xtotalD
         dcomisionD+= xcomisionD
         divainscD+= xivainscD
         divaniD+= xivaniD
         dimpabonaD+= ximpabonaD
         dR_IvaD+= xR_IvaD
         dR_GanD+= xR_GanD
         dR_IBRD+= xR_IBRD
         dR_ICHD+= xR_ICHD
         dCuponesD+= xCuponesD
      enddo
      if dcorte=="S"
         ? replicate("Ä",70)
         if detalla=="S"
            setComp(.t.)
            ? "ST.DIA EF.",str(dtotalE,10,2),str(dcomisionE,10,2),str(divainscE,10,2),str(divaniE,10,2),str(dimpabonaE,10,2),str(dR_IvaE,10,2),str(dR_GanE,10,2),str(dR_IBRE,10,2),str(dR_ICHE,10,2),str(dCuponesE,10)
            ? "ST.DIA CH.",str(dtotalC,10,2),str(dcomisionC,10,2),str(divainscC,10,2),str(divaniC,10,2),str(dimpabonaC,10,2),str(dR_IvaC,10,2),str(dR_GanC,10,2),str(dR_IBRC,10,2),str(dR_ICHC,10,2),str(dCuponesC,10)
            ? "ST.DIA CB.",str(dtotalD,10,2),str(dcomisionD,10,2),str(divainscD,10,2),str(divaniD,10,2),str(dimpabonaD,10,2),str(dR_IvaD,10,2),str(dR_GanD,10,2),str(dR_IBRD,10,2),str(dR_ICHD,10,2),str(dCuponesD,10)
            setComp(.f.)
         else
            if !empty(dimpabonaE)
               ? "ST.DIA EF.",str(dimpabonaE,10,2)
            endif
            if !empty(dimpabonaC)
               ? "ST.DIA CH.",str(dimpabonaC,10,2)
            endif
            if !empty(dimpabonaD)
               ? "ST.DIA CB.",str(dimpabonaD,10,2)
            endif
         endif
      endif
      ttotalE+= dtotalE
      tcomisionE+= dcomisionE
      tivainscE+= divainscE
      tivaniE+= divaniE
      timpabonaE+= dimpabonaE
      tR_IvaE+= dR_IvaE
      tR_GanE+= dR_GanE
      tR_IBRE+= dR_IBRE
      tR_ICHE+= dR_ICHE
      tCuponesE+= dCuponesE
      ttotalC+= dtotalC
      tcomisionC+= dcomisionC
      tivainscC+= divainscC
      tivaniC+= divaniC
      timpabonaC+= dimpabonaC
      tR_IvaC+= dR_IvaC
      tR_GanC+= dR_GanC
      tR_IBRC+= dR_IBRC
      tR_ICHC+= dR_ICHC
      tCuponesC+= dCuponesC
      ttotalD+= dtotalD
      tcomisionD+= dcomisionD
      tivainscD+= divainscD
      tivaniD+= divaniD
      timpabonaD+= dimpabonaD
      tR_IvaD+= dR_IvaD
      tR_GanD+= dR_GanD
      tR_IBRD+= dR_IBRD
      tR_ICHD+= dR_ICHD
      tCuponesD+= dCuponesD
   endDo
   ? replicate("Í",70)
   if detalla=="S"
      setComp(.t.)
      ? "TOT.EFECT.",str(ttotalE,10,2),str(tcomisionE,10,2),str(tivainscE,10,2),str(tivaniE,10,2),str(timpabonaE,10,2),str(tR_IvaE,10,2),str(tR_GanE,10,2),str(tR_IBRE,10,2),str(tR_ICHE,10,2),str(tCuponesE,10)
      ? "TOT.CHEQUE",str(ttotalC,10,2),str(tcomisionC,10,2),str(tivainscC,10,2),str(tivaniC,10,2),str(timpabonaC,10,2),str(tR_IvaC,10,2),str(tR_GanC,10,2),str(tR_IBRC,10,2),str(tR_ICHC,10,2),str(tCuponesC,10)
      ? "TOT.CT.BAN",str(ttotalD,10,2),str(tcomisionD,10,2),str(tivainscD,10,2),str(tivaniD,10,2),str(timpabonaD,10,2),str(tR_IvaD,10,2),str(tR_GanD,10,2),str(tR_IBRD,10,2),str(tR_ICHD,10,2),str(tCuponesD,10)
      setComp(.f.)
   else
      if !empty(timpabonaE)
         ? "TOT.EFECT.",str(timpabonaE,10,2)
      endif
      if !empty(timpabonaC)
         ? "TOT.CHEQUE",str(timpabonaC,10,2)
      endif
      if !empty(timpabonaD)
         ? "TOT.CT.BAN",str(timpabonaD,10,2)
      endif
   endif
   Eject
   EndPrn()
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return

********************
function tpagos_com(xfec,h,detalla)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? nExpande("PAGOS A COMERCIOS DEL DIA "+dtoc(xfec))
   ? space(50),"HOJA N§",str(h,3)
   if detalla=="S"
      setComp(.t.)
      ? "  FECHA    RESUMEN  TOTAL PAGO  COMISION   IVA INSC. IVA N.INS.    NETO    RETEN.IVA   RET.GAN.   RET.IBR.  IMP.CHEQ. CUPONES F.PAGO  OBS."
      setComp(.f.)
   else
      ? "  RESUMEN     NETO     F.PAGO  OBS."
   endif
   ? replicate("Í",70)
   h++
endif
return

///////////////////////////////////////
Function archretenciones()
local scr:= savescreen()
local dFecPago1:= dFecPago2:= myDate()
local xkey,li,h:= 1
local dcorte:= "N"
local detalla:= "N",xModoRet:= "A"
local ;
   TtotalE:= TcomisionE:= TivainscE:= TivaniE:= TimpabonaE:= TR_GanE:= TR_IvaE:= TR_IBRE:= TR_ICHE:= tCuponesE:=;
   TtotalC:= TcomisionC:= TivainscC:= TivaniC:= TimpabonaC:= TR_GanC:= TR_IvaC:= TR_IBRC:= TR_ICHC:= tCuponesC:=;
   dtotalE:= dcomisionE:= divainscE:= divaniE:= dimpabonaE:= dR_GanE:= dR_IvaE:= dR_IBRE:= dR_ICHE:= dCuponesE:=;
   dtotalC:= dcomisionC:= divainscC:= divaniC:= dimpabonaC:= dR_GanC:= dR_IvaC:= dR_IBRC:= dR_ICHC:= dCuponesC:=;
   xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xR_ICHE:= xCuponesE:=;
   xtotalC:= xcomisionC:= xivainscC:= xivaniC:= ximpabonaC:= xR_GanC:= xR_IvaC:= xR_IBRC:= xR_ICHC:= xCuponesC:=0

if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR") .OR. Autorizado("SUPLENTE"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
sp:= ","
dComercio:= 99999
While .t.
   h:= 1
   nRecu(10,10,20,70)
   dComercio:= 99999
   dCorte:= "N"
   dDetalla:= "S"
   xModoRet:= "R"
   @ 11,11 Say "FECHA DE PAGO DESDE.....:" Color nGetColor(6) Get DFecPago1 Valid !Empty(DFecPago1)
   @ 12,11 Say "FECHA DE PAGO HASTA.....:" Color nGetColor(6) Get DFecPago2 Valid DFecPago2>=dFecPago1
   Read
   if lastkey()==27
      exit
   endif
   xkey:= dtos(dFecPago1)
   select pagos
   ordSetFocus(2)
   cmpreturn(xkey,,2,.t.)
   if Eof()
   endif
   ntxaux:= getnomdbfaux("pag",".ntx")
   auxi:= "'"+dtos(dFecPago2)+"'"
   if dcomercio==99999
      auxi2:= "comercio"
   else
      auxi2:= alltrim(str(dcomercio))
   endif
   li:=IndexLst()
   index on str(comercio)+str(nropago) to (ntxaux) ;
        While pagos->(!eof() .and. dtos(fpago)<=&auxi.) ;
        For pagos->(comercio==&auxi2. .and. (!Empty(reten_ibr)))
   go top

   TtotalE:= TcomisionE:= TivainscE:= TivaniE:= TimpabonaE:= TR_GanE:= TR_IvaE:= TR_IBRE:= TR_ICHE:=TCuponesE:= 0
   TtotalC:= TcomisionC:= TivainscC:= TivaniC:= TimpabonaC:= TR_GanC:= TR_IvaC:= TR_IBRC:= TR_ICHC:=TCuponesC:= 0

    _rc:= chr(13)+chr(10)
   startprint('/srv/sistema/rete.txt',4)
   //addproceso("SUBD. PAGOS COM","SUBDIARIO PAGOS A COMERCIOS "+dtoc(dfecpago1)+"-"+dtoc(dfecpago2)+" "+alltrim(str(dcomercio))+"- CORTE FEC PRES."+dcorte+" - DETALLADO "+detalla+" RETENCIONES "+xModoRet)
   //_xp:= procesos->(recno())
    __r:= 1
   _xp:= 0
   while !Eof()
    if !anulado
		xcomercio:= comercio
    	comercio->(CmpReturn(xComercio,,1,.f.))
		_reten:= reten_ibr
		_alic:= procen_ibr
		_base:= _reten / (_alic / 100)
		?? strzero(__r++,5)+sp+"1"+sp+"1"+sp+"0"+sp+padr(left(alltrim(comercio->cuit),11),11)+sp+dtoc4(fpago)+sp+strzero(_base,12,2)+sp+strzero(_alic,6,2)+sp+strzero(_reten,12,2)+sp+"003"+sp+"904"+sp+"1"+sp+dtoc4(fpago)+sp+strtran(substr(fiscal,2),"-","")+sp+"0000000000"+_rc
    endif
    skip
   endDo

   cambioch->(dbsetorder(2))
   cambioch->(dbseek(dtos(dfecpago1),.t.))
   while cambioch->(!eof() .and. fecha<=dfecpago2)
     if !cambioch->anulada .and. cambioch->retib<>0
		_reten:= cambioch->retib
		_alic:= 3
		_base:= _reten / (_alic / 100)
		?? strzero(__r++,5)+sp+"1"+sp+"1"+sp+"0"+sp+padr(left(alltrim(strtran(cambioch->cuit,"-","")),11),11)+sp+dtoc4(cambioch->fecha)+sp+strzero(_base,12,2)+sp+strzero(_alic,6,2)+sp+strzero(_reten,12,2)+sp+"001"+sp+"904"+sp+"1"+sp+dtoc4(cambioch->fecha)+sp+strtran(substr(cambioch->fiscal,2),"-","")+sp+"0000000000"+_rc
     endif
     cambioch->(dbskip())
   enddo
   cambioch->(dbsetorder(1))
   proveed->(dbsetorder(1))
   ctaprov->(dbsetorder(2))
   opago->(dbsetorder(2))
   opago->(dbseek(dtos(dfecpago1),.t.))
   while opago->(!eof() .and. fecha<=dfecpago2)
      if opago->retiibb<>0 .and. !opago->anulada
         if opago->prov_id==0
            ctaprov->(dbseek(str(opago->id),.f.))
            proveed->(dbseek(ctaprov->prov_id,.f.))
         else
            proveed->(dbseek(opago->prov_id,.f.))
         endif
		_reten:= opago->retiibb
		 _alic:= 3
		 _base:= _reten / (_alic / 100)
		 ?? strzero(__r++,5)+sp+"1"+sp+"1"+sp+"0"+sp+padr(left(alltrim(strtran(proveed->cuit,"-","")),11),11)+sp+dtoc4(opago->fecha)+sp+strzero(_base,12,2)+sp+strzero(_alic,6,2)+sp+strzero(_reten,12,2)+sp+"001"+sp+"904"+sp+"1"+sp+dtoc4(opago->fecha)+sp+strzero(opago->id,12)+sp+"0000000000"+_RC
      endif
      opago->(dbskip())
   enddo
   opago->(dbsetorder(1))

   endprint()

    ferase("rete.txt")
    if file("rete.txt")
		Error("Error en borrar rete.txt")
    else
		copy file (getlstarch()) to "rete.txt"
		if file('/srv/sistema/rete.txt')
		    __run("chmod 777 rete.txt")
	    	__run('php -f /var/www/phpmailer/mailrete.php')
		    if _xp>0
    			endproceso(,_xp)
	    	endif      
		    error("Mail enviado a Estudio Contable")
		else
	    	error("Proceso no concluido",getlstarch())
		endif
    endif

   
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return


******************
Function llPagosComer()
local scr:= savescreen()
local dFecPago1:= dFecPago2:= myDate()
local xkey,li,h:= 1
local dcorte:= "N"
local detalla:= "N",xModoRet:= "A"
local ;
   TtotalE:= TcomisionE:= TivainscE:= TivaniE:= TimpabonaE:= TR_GanE:= TR_IvaE:= TR_IBRE:= TR_ICHE:= tCuponesE:=;
   TtotalC:= TcomisionC:= TivainscC:= TivaniC:= TimpabonaC:= TR_GanC:= TR_IvaC:= TR_IBRC:= TR_ICHC:= tCuponesC:=;
   dtotalE:= dcomisionE:= divainscE:= divaniE:= dimpabonaE:= dR_GanE:= dR_IvaE:= dR_IBRE:= dR_ICHE:= dCuponesE:=;
   dtotalC:= dcomisionC:= divainscC:= divaniC:= dimpabonaC:= dR_GanC:= dR_IvaC:= dR_IBRC:= dR_ICHC:= dCuponesC:=;
   xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xR_ICHE:= xCuponesE:=;
   xtotalC:= xcomisionC:= xivainscC:= xivaniC:= ximpabonaC:= xR_GanC:= xR_IvaC:= xR_IBRC:= xR_ICHC:= xCuponesC:=0

if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR") .OR. Autorizado("SUPLENTE"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xConP:= 'N'
dComercio:= 99999
dProveedor:= 99999
While .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE PAGO DESDE.....:" Color nGetColor(6) Get DFecPago1 Valid !Empty(DFecPago1)
   @ 12,11 Say "FECHA DE PAGO HASTA.....:" Color nGetColor(6) Get DFecPago2 Valid DFecPago2>=dFecPago1
   @ 13,11 Say "COMERCIO.(99999 - TODOS):" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),13,45),xx}
   @ 14,11 Say "PROVEEDOR(99999 - TODOS):" Color nGetColor(6) Get DPROVEEDOR Picture "99999" valid {|| xx:= (dproveedor==99999 .or. ayuProv(@DPROVEEDOR)),Say(if(dPROVEEDOR==99999,"TODOS LOS PROVEEDORES   ",PROVEED->NOMBRE),14,45),xx}
   @ 15,11 Say "CORTE POR FECHA DE PRESENTACION [S/N]:" Color nGetColor(6) Get Dcorte Picture "!" valid dcorte$"SN"
   @ 16,11 Say "DETALLADO ..................... [S/N]:" Color nGetColor(6) Get Detalla Picture "!" valid detalla$"SN"
   @ 17,11 Say "[R]etenciones/[S]in Ret./[A]mbos?     " Color nGetColor(6) Get xModoRet Picture "!" valid xModoRet$"RSA"
   @ 18,11 Say "CON P [S/N]:" Color nGetColor(6) Get xConP Picture "!" valid xConP$"SN"
   
   Read
   if lastkey()==27
      exit
   endif
if dproveedor==99999
   xkey:= dtos(dFecPago1)
   select pagos
   ordSetFocus(2)
   cmpreturn(xkey,,2,.t.)
   ntxaux:= getnomdbfaux("pag",".ntx")
   auxi:= "'"+dtos(dFecPago2)+"'"
   if dcomercio==99999
      auxi2:= "comercio"
   else
      auxi2:= alltrim(str(dcomercio))
   endif
   li:=IndexLst()
   do Case
      Case xModoRet=="A"
         if dcorte=="S"
            index on dtos(fecpres)+str(comercio)+str(nropago) to (ntxaux) While pagos->(!eof() .and. dtos(fpago)<=&auxi.) For pagos->(comercio==&auxi2.)
         else
            index on str(comercio)+str(nropago) to (ntxaux) ;
                While pagos->(!eof() .and. dtos(fpago)<=&auxi.) ;
                For pagos->(comercio==&auxi2.)
         endif
      Case xModoRet=="R"
         if dcorte=="S"
            index on dtos(fecpres)+str(comercio)+str(nropago) to (ntxaux) ;
                While pagos->(!eof() .and. dtos(fpago)<=&auxi.) ;
                For pagos->(comercio==&auxi2. .and. (!Empty(reten_iva+reten_gan+reten_ibr)))
         else
            index on str(comercio)+str(nropago) to (ntxaux) ;
                While pagos->(!eof() .and. dtos(fpago)<=&auxi.) ;
                For pagos->(comercio==&auxi2. .and. (!Empty(reten_iva+reten_gan+reten_ibr)))
         endif
      Case xModoRet=="S"
         if dcorte=="S"
            index on dtos(fecpres)+str(comercio)+str(nropago) to (ntxaux) ;
                While pagos->(!eof() .and. dtos(fpago)<=&auxi.) ;
                For pagos->(comercio==&auxi2. .and. (!Empty(reten_iva+reten_gan+reten_ibr)))
         else
            index on str(comercio)+str(nropago) to (ntxaux) ;
                While pagos->(!eof() .and. dtos(fpago)<=&auxi.) ;
                For pagos->(comercio==&auxi2. .and. (!Empty(reten_iva+reten_gan+reten_ibr)))
         endif
   EndCase
   go top
endif
   TtotalE:= TcomisionE:= TivainscE:= TivaniE:= TimpabonaE:= TR_GanE:= TR_IvaE:= TR_IBRE:= TR_ICHE:=TCuponesE:= 0
   TtotalC:= TcomisionC:= TivainscC:= TivaniC:= TimpabonaC:= TR_GanC:= TR_IvaC:= TR_IBRC:= TR_ICHC:=TCuponesC:= 0


   if xModoRet=="R" .and. Detalla=="S"
	   startprn(.f.,1)
   else
        Startprn(,1)
   endif
   if !PrDev()
	   addproceso("SUBD. PAGOS COM","SUBDIARIO PAGOS A COMERCIOS "+dtoc(dfecpago1)+"-"+dtoc(dfecpago2)+" "+alltrim(str(dcomercio))+"- CORTE FEC PRES."+dcorte+" - DETALLADO "+detalla+" RETENCIONES "+xModoRet)
	   _xp:= procesos->(recno())
   else
        _xp:= 0
   endif
if dproveedor==99999
   while !Eof()
      ttpagos_com(dfecpago1,dfecpago2,@h,detalla)
      dtotalE:= dcomisionE:= divainscE:= divaniE:= dimpabonaE:= dR_GanE:= dR_IvaE:= dR_IBRE:= dR_ICHE:= dCuponesE:= 0
      dtotalC:= dcomisionC:= divainscC:= divaniC:= dimpabonaC:= dR_GanC:= dR_IvaC:= dR_IBRC:= dR_ICHC:= dCuponesC:= 0
      xfecaux:= fecpres
      if dCorte=="S"
         ? nNegrita("            CUPONES PRESENTADOS EL DIA "+dtoc(xfecaux))
      endif
      while !eof() .and. if(dcorte=="S",fecpres==xfecaux,.t.)
         xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xR_ICHE:= xCuponesE:= 0
         xtotalC:= xcomisionC:= xivainscC:= xivaniC:= ximpabonaC:= xR_GanC:= xR_IvaC:= xR_IBRC:= xR_ICHC:= xCuponesC:= 0
         xcomercio:= comercio
         ttpagos_com(dfecpago1,dfecpago2,@h,detalla)
         ?
         ? nNegrita("     COMERCIO "+comercio->(CmpReturn(xComercio,{|| str(comercio)+'-'+nombre+' CUIT:'+cuit },1,.f.)))
         ? nNegrita("                                             ING.BRUTOS:"+comercio->ingbru)
         while !eof() .and. if(dcorte=="S",fecpres==xfecaux,.t.) .and. comercio==xcomercio
            ttpagos_com(dfecpago1,dfecpago2,@h,detalla)
            if detalla=="S"
               setComp(.t.)
               ? fpago,nropago,total,comision,ivainsc,ivanoinsc,impabona,reten_iva,reten_gan,reten_ibr,IMPUCHEQ,str(cantcup,10),if(tipo=="1","EFECTIVO",if(tipo=="2"," CHEQUE "," CTA.BAN")),if(anulado,"ANULADO","       ")
               setComp(.f.)
            else
               ? nropago,impabona,if(tipo=="1","EFECTIVO",if(tipo=="2"," CHEQUE "," CTA.BAN")),if(anulado,"ANULADO","       ")
            endif
            if !anulado
               if tipo=="1"
                  xtotalE+= total
                  xcomisionE+= comision
                  xivainscE+= ivainsc
                  xivaniE+= ivanoinsc
                  ximpabonaE+=impabona
                  xR_IvaE+= Reten_Iva
                  xR_GanE+= Reten_Gan
                  xR_IBRE+= Reten_IBR
                  xR_ICHE+= ImpuCheq
                  xCuponesE+= CantCup
               else
                  xtotalC+= total
                  xcomisionC+= comision
                  xivainscC+= ivainsc
                  xivaniC+= ivanoinsc
                  ximpabonaC+=impabona
                  xR_IvaC+= Reten_Iva
                  xR_GanC+= Reten_Gan
                  xR_IBRC+= Reten_IBR
                  xR_ICHC+= ImpuCheq
                  xCuponesC+= CantCup
               endif
            endif
            skip
         enddo
         ? replicate("Ä",70)
         if detalla=="S"
            setComp(.t.)
            ? "ST.EFECT. ",str(xtotalE,10,2),str(xcomisionE,10,2),str(xivainscE,10,2),str(xivaniE,10,2),str(ximpabonaE,10,2),str(xR_IvaE,10,2),str(xR_GanE,10,2),str(xR_IBRE,10,2),str(xR_ICHE,10,2),str(xCuponesE,10)
            ? "ST.CHEQUE.",str(xtotalC,10,2),str(xcomisionC,10,2),str(xivainscC,10,2),str(xivaniC,10,2),str(ximpabonaC,10,2),str(xR_IvaC,10,2),str(xR_GanC,10,2),str(xR_IBRC,10,2),str(xR_ICHC,10,2),str(xCuponesC,10)
            setComp(.f.)
         else
            if !empty(ximpabonaE)
               ? "ST.EFECT. ",str(ximpabonaE,10,2)
            endif
            if !empty(ximpabonaC)
               ? "ST.CHEQUE.",str(ximpabonaC,10,2)
            endif
         endif
         dtotalE+= xtotalE
         dcomisionE+= xcomisionE
         divainscE+= xivainscE
         divaniE+= xivaniE
         dimpabonaE+= ximpabonaE
         dR_IvaE+= xR_IvaE
         dR_GanE+= xR_GanE
         dR_IBRE+= xR_IBRE
         dCuponesE+= xCuponesE
         dtotalC+= xtotalC
         dcomisionC+= xcomisionC
         divainscC+= xivainscC
         divaniC+= xivaniC
         dimpabonaC+= ximpabonaC
         dR_IvaC+= xR_IvaC
         dR_GanC+= xR_GanC
         dR_IBRC+= xR_IBRC
         dCuponesC+= xCuponesC
      enddo
      if dcorte=="S"
         ? replicate("Ä",70)
         if detalla=="S"
            setComp(.t.)
            ? "ST.DIA EF.",str(dtotalE,10,2),str(dcomisionE,10,2),str(divainscE,10,2),str(divaniE,10,2),str(dimpabonaE,10,2),str(dR_IvaE,10,2),str(dR_GanE,10,2),str(dR_IBRE,10,2),str(dCuponesE,10)
            ? "ST.DIA CH.",str(dtotalC,10,2),str(dcomisionC,10,2),str(divainscC,10,2),str(divaniC,10,2),str(dimpabonaC,10,2),str(dR_IvaC,10,2),str(dR_GanC,10,2),str(dR_IBRC,10,2),str(dCuponesC,10)
            setComp(.f.)
         else
            if !empty(dimpabonaE)
               ? "ST.DIA EF.",str(dimpabonaE,10,2)
            endif
            if !empty(dimpabonaC)
               ? "ST.DIA CH.",str(dimpabonaC,10,2)
            endif
         endif
      endif
      ttotalE+= dtotalE
      tcomisionE+= dcomisionE
      tivainscE+= divainscE
      tivaniE+= divaniE
      timpabonaE+= dimpabonaE
      tR_IvaE+= dR_IvaE
      tR_GanE+= dR_GanE
      tR_IBRE+= dR_IBRE
      tCuponesE+= dCuponesE
      ttotalC+= dtotalC
      tcomisionC+= dcomisionC
      tivainscC+= divainscC
      tivaniC+= divaniC
      timpabonaC+= dimpabonaC
      tR_IvaC+= dR_IvaC
      tR_GanC+= dR_GanC
      tR_IBRC+= dR_IBRC
      tCuponesC+= dCuponesC
   endDo
endif
   ? replicate("Í",70)
   if detalla=="S"
      setComp(.t.)
      ? "TOT.EFECT.",str(ttotalE,10,2),str(tcomisionE,10,2),str(tivainscE,10,2),str(tivaniE,10,2),str(timpabonaE,10,2),str(tR_IvaE,10,2),str(tR_GanE,10,2),str(tR_IBRE,10,2),str(tCuponesE,10)
      ? "TOT.CHEQUE",str(ttotalC,10,2),str(tcomisionC,10,2),str(tivainscC,10,2),str(tivaniC,10,2),str(timpabonaC,10,2),str(tR_IvaC,10,2),str(tR_GanC,10,2),str(tR_IBRC,10,2),str(tCuponesC,10)
      setComp(.f.)
   else
      if !empty(timpabonaE)
         ? "TOT.EFECT.",str(timpabonaE,10,2)
      endif
      if !empty(timpabonaC)
         ? "TOT.CHEQUE",str(timpabonaC,10,2)
      endif
   endif
   totrete:= 0
   totretib:= 0
   if xModoRet$"RA"
		if dproveedor==99999
      ? replicate("Í",70)
      ? "RETENCIONES POR OPERACIONES A3"
      setComp(.t.)
      ? "FECHA    COMPROBANTE     PROVEEDOR                           CUIT          ING.BRUTOS          RET.GAN.   RET.II.BB."
      // 12/12/12 123456789012345 12345678901234567890123456789012345 12-12345678-1 123456789012345 123456789012 123456789012
      setComp(.f.)
      cambioch->(dbsetorder(2))
      cambioch->(dbseek(dtos(dfecpago1),.t.))
      while cambioch->(!eof() .and. fecha<=dfecpago2)
         if !cambioch->anulada .and. ((cambioch->rete<>0 .and. left(cambioch->compr,1)=="A") .or. (cambioch->retib<>0))
            if xConP=="S"
               _ok:= .t.
            else
               //aqui las que son facturas las p no tienen cae
               _ok:= !empty(cambioch->cae)
            endif
            if _ok
               setComp(.t.)
               ? cambioch->fecha,cambioch->compr,cambioch->nombre,cambioch->cuit,cambioch->ingbru,cambioch->rete,cambioch->retib
               setComp(.f.)
		         totrete+= cambioch->rete
		         totretib+= cambioch->retib
            endif
		 endif
         cambioch->(dbskip())
      enddo
      cambioch->(dbsetorder(1))
		endif
      ? replicate("Í",70)
      ? "RETENCIONES POR PAGOS A PROVEDORES"
      setComp(.t.)
      ? "FECHA       COMPROBANTE PROVEEDOR                           CUIT          ING.BRUTOS      RET.GAN. RET.II.BB."
      // 12/12/12 12345678901234 12345678901234567890123456789012345 12-12345678-1 123456789012345 12345678 1234567890
      setComp(.f.)
      proveed->(dbsetorder(1))
      ctaprov->(dbsetorder(2))
      opago->(dbsetorder(2))
      opago->(dbseek(dtos(dfecpago1),.t.))
      while opago->(!eof() .and. fecha<=dfecpago2)
         if (opago->reten<>0 .or. opago->retiibb<>0) .and. !opago->anulada
		    if opago->prov_id==0
		       ctaprov->(dbseek(str(opago->id),.f.))
	    	   proveed->(dbseek(ctaprov->prov_id,.f.))
		    else
		       proveed->(dbseek(opago->prov_id,.f.))
		    endif
			if dproveedor==99999 .or. dproveedor==proveed->id
	            setComp(.t.)
    	        ? opago->fecha,str(opago->id,14),proveed->nombre,proveed->cuit,proveed->ingbru,opago->reten,opago->retiibb
        	    setComp(.f.)
		    	totrete+= opago->reten
		    	totretib+= opago->retiibb
			endif
		 endif
         opago->(dbskip())
      enddo
      opago->(dbsetorder(1))
      setComp(.t.)
      ? "TOTAL DE RETENCIONES:",str(totrete,10,2)
      ? "TOTAL DE RETENCIONES II.BB.:",str(totretib,10,2)
      setComp(.f.)
   endif      
   Eject
   if xModoRet=="R" .and. Detalla=="S"
      ferase("retenciones.pdf")
      endprn(1,.f.,,,,,.t.,,"retenciones.pdf")
      if file("retenciones.pdf")
        __run("chmod 777 retenciones.pdf")
        __run("evince retenciones.pdf")
        if confirm("Envia mail de Retenciones PDF al Estudio Contable",{"Si","No"})==1
    	    __run('php -f /var/www/phpmailer/mailretepdf.php')
    	    error("Retenciones PDF enviado al Estudio Contable por mail","mailretepdf.php")
	endif
      endif
   else
      endprn(,,,,,pSubdiarios)
   endif
   if _xp>0
      endproceso(,_xp)
   endif      
   select pagos
   close index
	if dproveedor==99999
	   ferase(ntxaux)
	   for i:= 1 to len(li)
    	  ldbSetindex(li[i])
	   endfor
	endif
EndDo
Restore Screen From Scr
Return

********************
function ttpagos_com(xfec1,xFec2,h,detalla)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? nExpande("PAGOS A COMERCIOS "+dtoc(xfec1)+" - "+dtoc(xfec2))
   ? space(50),"HOJA N§",str(h,3)
   if detalla=="S"
      setComp(.t.)
      ? "  FECHA    RESUMEN  TOTAL PAGO  COMISION   IVA INSC. IVA N.INS.    NETO    RETEN.IVA   RET.GAN.   RET.IBR. CUPONES F.PAGO  OBS."
      setComp(.f.)
   else
      ? "  RESUMEN     NETO     F.PAGO  OBS."
   endif
   ? replicate("Í",70)
   h++
endif
return

//////////////////////////////////////

******************
Function lRetComerc()
local scr:= savescreen()
local dFecPago1:= dFecPago2:= myDate()
local xkey,li,h:= 1
local dcorte:= "N"
local detalla:= "S",xModoRet:= "R"
local ;
   xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xCuponesE:= 0

if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
dComercio:= 99999
While .t.
   dPeri:= space(7)
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "PERIODO:" Color nGetColor(6) Get dperi Picture "99/9999" Valid !Empty(ctod("01/"+dperi))
   @ 13,11 Say "COMERCIO.(99999 - TODOS):" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),13,45),xx}
   Read
   if lastkey()==27
      exit
   endif
   DFecPago1:= ctod("01/"+dperi)
   dFecPago2:= lstday(dFecPago1)
   cPeriodo:= tmes(dFecPago1)+" de "+str(year(dFecPago1),4)+".-"
   xkey:= dtos(dFecPago1)
   select pagos
   ordSetFocus(2)
   cmpreturn(xkey,,2,.t.)
   if Eof()
      Error("Sin datos para listar en ese periodo")
      Loop
   endif
   ntxaux:= getnomdbfaux("pag",".ntx")
   li:=IndexLst()
   auxi:= "'"+dtos(dFecPago2)+"'"
   if dcomercio==99999
      auxi2:= "comercio"
   else
      auxi2:= alltrim(str(dcomercio))
   endif
   index on str(comercio)+str(nropago) to (ntxaux) ;
       While pagos->(!Eof() .and. dtos(fpago)<=&auxi.) ;
       For pagos->(comercio==&auxi2. ;
           .and. (!Empty(reten_iva+reten_gan+Reten_IBR)) ;
           .and. !anulado .and. empty(nroreten))
   go top
   Startprn(.f.,1)
   while !eof()
      xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xCuponesE:= 0
      xcomercio:= comercio
      xNroRet:= ActRecurso(49) //NUMERADOR DE RETENCIONES
      ?
      ?
      ? nNegrita("                                        FACIL S.A.")
      ? nNegrita("                                        AV.OLMOS 20 2§ S.S. (5000) CBA.")
      ? nNegrita("                                        IVA RESPONSABLE INSCRIPTO")
      ? nNegrita("                                        C.U.I.T. "+mcuit)
      ? nNegrita("                                        AGENTE RET.I.BRUTOS "+EmpDat("AGTRET"))
      ?
      ? nNegrita("     Sres. "+comercio->(CmpReturn(xComercio,{|| nombre+"   C.U.I.T.: "+cuit },1,.f.)))
      ? nNegrita("     Domicilio: "+comercio->domicilio)
      ? nNegrita("        Barrio: "+getbarrio(comercio->barrio))
      ? nNegrita("     Localidad: "+comercio->localidad+" CP.:"+str(comercio->codpost))
      ?
      ? nNegrita("     CONSTANCIA UNICA DE RETENCIONES - R.G.796/2000 AFIP - N§ "+StrZero(xNroRet,8))
      ?
      ? nNegrita("     PERIODO:"+cPeriodo)
      ?
      ? "      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "        FECHA  FACTURA          RETEN.IVA   RET.GAN.  RET.I.BR."
      ? "      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      while !eof() .and. comercio==xcomercio

         if pagos->condiva<=2
            dPrefijo:= "A-0001-"
         else
            dPrefijo:= "B-0001-"
         endif
         cnrofact:= dPrefijo+strtran(str(nrofact,8)," ","0")

         ? space(5),pagos->fecemision,cnrofact,reten_iva,reten_gan,reten_ibr
         xR_IvaE+= Reten_Iva
         xR_GanE+= Reten_Gan
         xR_IBRE+= Reten_IBR

         dbskip()
         rn:= recno()
         dbskip(-1)
         nrlock()
         pagos->nroreten:= xnroret
         dbgoto(rn)
      enddo
      ?
      ? "                    TOTAL GRL.",str(xR_IvaE,10,2),str(xR_GanE,10,2)
      Eject
   enddo
   EndPrn()
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return


//////////////////////////////////////

******************
Function lPProvComer()
local scr:= savescreen()
local xkey,li,h:= 1
local xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_IBRE:= xR_GanE:= xR_IvaE:= xR_ICHE:= xCuponesE:= 0
Private dComercio:= 0
Private dFecPres:= dFecPres2:= dFecDes:= dFecHas:= myDate(),xfecpago:= ctod('')
if !n_Login()
   Return
endif
if !(Autorizado("INFORMES") .OR. Autorizado("SUPLENTE"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xFecPago:= myDate()
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE PRESENTACION...:" Color nGetColor(6) Get dFecPres   Valid !Empty(dFecPres)
   @ 12,11 Say "                HASTA...:" Color nGetColor(6) Get dFecPres2  Valid dFecPres<=dFecPres2
   Condi:='pagos->(FECPRES<=dFecPres2)'
   Condi1:= 'if(dcomercio==99999,.t.,comercio==dcomercio) .and. (fpago>xFecPago .or. empty(fpago))'
   @ 13,11 Say "COMERCIO.(99999 - TODOS):" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),12,45),xx}
   @ 14,11 Say "SIN PAGO HASTA EL:" Color nGetColor(6) Get xFecPago
   Read
   if lastkey()==27
      exit
   endif
   xkey:= dtos(dFecPres)
   Select Pagos
   Orden:=3
   ordSetFocus(Orden)
   cmpreturn(xkey,,Orden,.t.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   Index On Str(comercio)+str(nropago) to (ntxaux) While &Condi For &Condi1 Eval Work()
   go top
   xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_IBRE:= xR_GanE:= xR_IvaE:= xR_ICHE:= xCuponesE:= 0
   Startprn(,1)
   while !Eof()
      tpprov_com(dFecPres,dFecPres2,xFecpago,@h)
      xcomercio:= comercio
      ?
      ? nNegrita("     COMERCIO "+comercio->(CmpReturn(xComercio,{|| str(comercio)+'-'+nombre+' CUIT:'+cuit },1,.f.)))
      ?
      while !eof() .and. comercio==xcomercio
         tpprov_com(dFecPres,dFecPres2,xFecpago,@h)
         ?
         ? "  ORDEN DE PAGO N§ ",nExpande(STR(nropago))
         if !anulado
            if empty(pagos->tipoop) .or. pagos->tipoop=="T"
               cupones->(ordSetFocus(5))
               cupones->(cmpreturn(pagos->nropago,,5,.f.))
               while cupones->(!eof() .and. nropago==pagos->nropago)
                  tpprov_com(dFecPres,dFecPres2,xFecpago,@h)
                  ? nNegrita(str(cupones->nrocupon)),;
                    nComprime(mae_cli->(cmpreturn(cupones->dni,{|| nombre},1,.f.))),;
                    nComprime(cupones->ntarj),;
                    nNegrita(str(cupones->total)),;
                    nNegrita(str(cupones->cuotas)),;
                    nComprime(cupones->tipoplan),;
                    nComprime(" %"+str(cupones->comision))
                  cupones->(dbskip())
               enddo
               cupones->(ordSetFocus(1))
            else
               mae_cred->(dbSetOrder(4))
               mae_cred->(dbSeek(dtos(Pagos->FecPres),.t.))
               while mae_cred->(!eof() .and. fecalta<=Pagos->FecPres)
                  if mae_Cred->nropago==pagos->nropago
                     tpprov_com(dFecPres,dFecPres2,xFecpago,@h)
                     ? nNegrita("CR: "+mae_cred->(CodOp+" "+Str(nrocred))),;
                       nComprime(mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))),;
                       nNegrita(str(mae_cred->codsolic)),;
                       nNegrita(str(mae_cred->capital)),;
                       nNegrita(str(mae_cred->cuotas))
                  endif
                  mae_cred->(dbSkip())
               enddo
               mae_cred->(ordSetFocus(1))
            endif
            tpprov_com(dFecPres,dFecPres2,xFecpago,@h)
            ?
            ? SPACE(20),"TOTAL........:",total
            ? SPACE(20),"COMISION.....:",comision
            ? SPACE(20),"IVA INSCRIP..:",ivainsc
            ? SPACE(20),"IVA NO INSC..:",ivanoinsc
            IF !empty(reten_iva)
            ? SPACE(20),"RETENCION IVA:",reten_iva
            ENDIF
            IF !empty(reten_gan)
            ? SPACE(20),"RETENCION GAN:",reten_gan
            ENDIF
            IF !empty(reten_ibr)
            ? SPACE(20),"RETENCION IBR:",reten_ibr
            ENDIF
            IF !empty(IMPUCHEQ)
            ? SPACE(20),"IMP.CHEQUE...:",impucheq
            ENDIF
            ? SPACE(20),"NETO.........:",str(total-comision-ivainsc-ivanoinsc-reten_iva-reten_gan-reten_ibr-impucheq,10,2)
            ? SPACE(20),"CANTIDAD DE CUPONES:",str(cantcup,10)
            xtotalE+= total
            xcomisionE+= comision
            xivainscE+= ivainsc
            xivaniE+= ivanoinsc
            ximpabonaE+=round(total-comision-ivainsc-ivanoinsc-reten_iva-reten_gan-reten_ibr-impucheq,2)
            xR_IvaE+= Reten_Iva
            xR_GanE+= Reten_Gan
            xR_IBRE+= Reten_IBR
            xR_ICHE+= IMPUCHEQ
            xCuponesE+= CantCup
         else
            ?? nNegrita("  ANULADO ")
         endif
         skip
      enddo
      ? replicate("Ä",70)
   endDo
   ? replicate("Í",70)
   tpprov_com(dFecPres,dFecPres2,xFecpago,@h)
   ? "  TOTAL GENERAL"
   ?
   ? SPACE(30),"TOTAL........:",Str(xtotalE,10,2)
   ? SPACE(30),"COMISION.....:",Str(xcomisionE,10,2)
   ? SPACE(30),"IVA INSCRIP..:",Str(xivainscE,10,2)
   ? SPACE(30),"IVA NO INSC..:",Str(xivaniE,10,2)
   IF !empty(xR_IvaE)
      ? SPACE(30),"RETENCION IVA:",Str(xR_IvaE,10,2)
   ENDIF
   IF !empty(xR_GanE)
      ? SPACE(30),"RETENCION GAN:",Str(xR_GanE,10,2)
   ENDIF
   IF !empty(xR_IBRE)
      ? SPACE(30),"RETENCION IBR:",Str(xR_IBRE,10,2)
   ENDIF
   IF !empty(xR_ICHE)
      ? SPACE(30),"IMP.CHEQUE...:",Str(xR_ICHE,10,2)
   ENDIF
   ? SPACE(30),"NETO.........:",str(xtotalE-xComisionE-xivainscE-xivaniE-xR_IvaE-xR_GanE-xR_IBRE-xR_ICHE,10,2)
   ? SPACE(30),"CANTIDAD DE CUPONES:",str(xCuponesE,10)
   Eject
   EndPrn()
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return

********************
function tpprov_com(xfec,xfec1,xfecpago,h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? nNegrita("ORDENES DE PAGOS A COMERCIOS DE CUPONES PRESENTADOS ENTRE EL "+dtoc(xfec)+" "+dtoc(xfec1))
   ? nNegrita("SIN PAGOS HASTA EL: "+DTOC(XFECPAGO))
   ? space(50),"HOJA N§",str(h,3)
   ? replicate("Í",70)
   h++
endif
return

Function BuscaFact()
Local xLetra:= "A"
Local xSuc:= 1
Local xNum:= 0
Local xOpc:= 0
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Letra:" Get xLetra Picture "!" valid xletra$"AB"
   @ 7,6 Say "Prefijo:" Get xSuc Picture "9999" valid xSuc>0
   @ 8,6 Say "Numero:" Get xNum Picture "99999999" valid xNum>0
   Read
   if lastkey()==27
      exit
   endif
   Select Pagos //PAGOS A COMERCIOS
   dbgotop()
   xfound:= .f.
   if xletra=="A"
      locate for condiva<3 .and. nrofact==xNum
   else
      locate for condiva>2 .and. nrofact==xNum
   endif
   if found()
      xfound:= .t.
      Error("Es una factura de pagos a comercios. "+dtoc(fecemision),;
             comercio->(CmpReturn(pagos->Comercio,{|| nombre },1,.f.)),;
	     if(anulado,"ANULADA",""))
   endif

   Select CambioCh
   dbsetorder(1)
   if dbseek(padr(xLetra+"-"+alltrim(str(xsuc))+"-"+alltrim(str(xnum)),15),.f.)
      xfound:= .t.
      Error("Es una factura de cambio de cheques. "+dtoc(fecha),;
             nombre,;
	     if(anulada,"ANULADA","")+" Op:"+alltrim(str(nroop))+" "+fiscal)
      //mostrar cheques
      xopc:= confirm("ver cheques",{"Si","No","Detallado"})
      if xopc==1 .or. xopc==3
         startprn(,1)
		 cheq_ter->(dbsetorder(8))
		 cheq_ter->(dbseek(padr(xLetra+"-"+alltrim(str(xsuc))+"-"+alltrim(str(xnum)),12),.f.))
		 while cheq_ter->(!eof() .and. nrofactura==padr(xLetra+"-"+alltrim(str(xsuc))+"-"+alltrim(str(xnum)),12))
		    if xopc==3
	   	       consucht(cheq_ter->nrocheque)
		    else
		       ? cheq_ter->nrocheque,;
		         bancos->(cmpreturn(cheq_ter->CodBanco,{|| denombanco},1,.f.)),;
                 cheq_ter->VTOCHEQUE,;
				 padl("$"+alltrim(str(cheq_ter->importe_ch)),12)
		    endif
		    cheq_ter->(dbskip())
		 enddo
		 cheq_ter->(dbsetorder(1))
		 eject()
		 endprn()
      endif
	  if !empty(fiscal) .and. file("/srv/sistema/fe/"+alltrim(fiscal)+".pdf") .and. confirm("Ver factura "+fiscal,{"Si","No"})==1
			__run("evince /srv/sistema/fe/"+alltrim(fiscal)+".pdf")
	  endif
   endif
   Select recibocp
   dbsetorder(1)
   if dbseek(padr(xLetra+alltrim(str(xsuc))+"-"+alltrim(str(xnum)),14),.f.)
      xfound:= .t.
      credpren->(cmpreturn(recibocp->cred_id,,1,.f.))
      deudorcp->(cmpreturn(credpren->deudor,,1,.f.))

      Error("Es una factura de cobro de mutuos. "+dtoc(fecha),;
             deudorcp->nombre)
   endif
   if !xfound
      Error("Factura no encontrada")
   endif
enddo
Return

******************
Function lPProv22()
local scr:= savescreen()
local xkey,li,h:= 1
local xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xCuponesE:= 0
local dHoja:= 1
Private dComercio:= 0
Private dFecPres:= dFecDes:= dFecHas:= myDate()
CondicionIva:={"              "," INSCRIPTO    "," NO INSCRIPTO "," EXENTO       "," CONS.FINAL   "," MONOTRIBUTO  "}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
ALQ:= "/datos/sistema/alq/"
nUSE(ALQ+"personas",{ALQ+"persona1",ALQ+"persona2"},.T.,.T.,,"PALQ")
nUSE(ALQ+"contrato",{ALQ+"contrat1",ALQ+"contrat2",ALQ+"contrat3",ALQ+"contrat4",ALQ+"contrat5"},.T.,.T.,,"PCONT")

While .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE EMISION DESDE.....:" Color nGetColor(6) Get dFecDes    Valid !Empty(dFecDes)
   @ 12,11 Say "HASTA.....:" Color nGetColor(6) Get dFecHas    Valid !Empty(dFecHas)
   @ 13,11 Say "HOJA DESDE.................:" Color nGetColor(6) Get dHoja      Valid !Empty(dHoja)
   Read
   if lastkey()==27
      exit
   endif
   xxop:= 1 //Confirm("Formato ASCII Resol.3419?",{"No","Si"})
   if xxop==0
      Loop
   endif
      StartPrn(,1)
         tpprov2(DFecDes,@h,dFecHas,@dhoja)

   while lstday(dFecDes)<=lstday(dFecHas)
   dAno:= year(dFecDes)
   dMes:= month(dFecDes)
   dFec2:= lstday(dFecDes)
   Condi:='pagos->(FECEMISION>=dFecDes.and.FECEMISION<=dFec2)'
   
   xkey:= dtos(dFecDes)
   Select Pagos
   Orden:= 5
   ordSetFocus(Orden)
   cmpreturn(xkey,,Orden,.t.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   Index On dtos(fecemision)+str(nrofact) to (ntxaux) While &Condi For !empty(nrofact)
   go top
   xcomision:= xivainsc:= xivani:= xtotal:= 0
   acomision:= {0,0,0,0,0,0,0,0,0,0}
   aivainsc:= {0,0,0,0,0,0,0,0,0,0}
   aivani:= {0,0,0,0,0,0,0,0,0,0}
   atotal:= {0,0,0,0,0,0,0,0,0,0}
   aLI:= {}
   while !Eof()
      dPrefijo:= "A-0001-"
      if condiva>2
         dPrefijo:= "B-0001-"
      endif
      aAdd(aLI,{fecemision,dPrefijo+StrTran(str(nrofact,8),' ','0'),comercio->(CmpReturn(pagos->Comercio,{|| nombre+' '+cuit+condicionIva[condiva+1] },1,.f.)),Anulado,Comision,ivainsc,ivanoinsc,comercio->condiva,total})
      If !Anulado
         xComision+= Comision
         xivainsc+= ivainsc
         xivani+= ivanoinsc
	 xtotal+= total
         if condiva==0
            aComision[1]+= Comision
            aivainsc[1]+= ivainsc
            aivani[1]+= ivanoinsc
            atotal[1]+= total
         else
            aComision[condiva]+= Comision
            aivainsc[condiva]+= ivainsc
            aivani[condiva]+= ivanoinsc
            atotal[condiva]+= total
         endif
      EndIf
      skip
      work()
   endDo
   Select CambioCh
   dbSetOrder(2)
   dbSeek(dtos(dfecDes),.t.)
   while !Eof() .and. Fecha<=dFec2
      dPrefijo:= left(compr,1)+"-0001-"
      aAdd(aLI,{Fecha,dPrefijo+StrTran(str(val(substr(compr,5)),8),' ','0'),left(nombre,30)+' '+left(strtran(cuit,"-","")+space(12),12)+condicionIva[tipocont+1],Anulada,Neto,ivains,ivanoins,tipocont,capital})
      If !Anulada
	
         xComision+= Neto
         xivainsc+= ivains
         xivani+= ivanoins
	 xtotal+= capital
         if tipocont==0
            aComision[1]+= Neto
            aivainsc[1]+= ivains
            aivani[1]+= ivanoins
            atotal[1]+= capital
         else
            aComision[tipocont]+= Neto
            aivainsc[tipocont]+= ivains
            aivani[tipocont]+= ivanoins
            atotal[tipocont]+= capital
         endif
      EndIf
      skip
      work()
   endDo

   Select Ventas
   dbSetOrder(1)
   dbSeek(dtos(dfecDes),.t.)
   while !Eof() .and. Fecha<=dFec2
      if bolso>0
         dPrefijo:= left(Factura,1)+"-0002-"
         aAdd(aLI,{Fecha,dPrefijo+StrTran(str(val(substr(Factura,4)),8),' ','0'),left(mae_cli->(cmpreturn(ventas->titular,{|| nombre},1,.f.)),30)+' '+space(12)+condicionIva[5],.f.,Neto,iva,0,4})
      else
         dPrefijo:= left(Factura,1)+"-0001-"
         aAdd(aLI,{Fecha,dPrefijo+StrTran(str(val(substr(Factura,5)),8),' ','0'),left(mae_cli->(cmpreturn(ventas->titular,{|| nombre},1,.f.)),30)+' '+space(12)+condicionIva[5],.f.,Neto,iva,0,4})
      endif
      xComision+= Neto
      xivainsc+= iva
      aComision[4]+= Neto
      aivainsc[4]+= iva
      skip
      work()
   endDo

   Select recibocp
   dbsetorder(2)
   dbSeek(dtos(dfecDes),.t.)
   while !Eof() .and. Fecha<=dFec2
      if left(recibocp->recibo,1)$"AB"
         dPrefijo:= left(recibocp->recibo,1)+"-0001-"
      
         credpren->(cmpreturn(recibocp->cred_id,,1,.f.))
         deudorcp->(cmpreturn(credpren->deudor,,1,.f.))

         if recibocp->moneda==2      
	    xcap:= round(recibocp->(capital*dolar),2)
            xneto:= round(recibocp->(interes*dolar)/1.21,2)
            xiva:= recibocp->(interes*dolar)-xneto
         else
	    xcap:= round(recibocp->capital,2)
            xneto:= round(recibocp->interes/1.21,2)
            xiva:= recibocp->interes-xneto
         endif
	       
         aAdd(aLI,{Fecha,dPrefijo+strzero(val(substr(recibocp->recibo,4)),8),left(deudorcp->nombre,30)+' '+left(strtran(alltrim(str(deudorcp->cuit)),"-","")+space(12),12)+condicionIva[2],.f.,xneto,xiva,0,1,xcap})
	 xtotal+= xcap
         xComision+= xNeto
         xivainsc+= xiva
         aComision[1]+= xNeto
         aivainsc[1]+= xiva
         atotal[1]+= xCap
      endif	 

      skip
   endDo
   
   

   //alquileres
   select recibos
   dbgotop()
   while !eof()
      if fecha>=dfecDes .and. fecha<=dFec2 .and. left(recibo,3)=="B1-" 
         pcont->(cmpreturn(recibos->contrato,,1,.f.))
         auxnombre:= ""         
	 xneto:= 0 //round(alquiler/1.21,2)
	 xiva:= 0
	 if alquiler>1500 .and. "LOCAL"$pcont->depto_id
  	    xneto:= round(alquiler/1.21,2)
	    xiva:= alquiler-xneto
	 else
	    xneto:= alquiler
	 endif
	 if anulado
	    xneto:= 0
	    xiva:= 0
	 endif
	 palq->(cmpreturn(pcont->locador,,1,.f.))
         aAdd(aLI,{Fecha,"B-0001-"+strzero(val(substr(recibos->recibo,4)),8),left(palq->nombre,30)+' '+left(strtran(alltrim(str(palq->cuit)),"-","")+space(12),12)+condicionIva[5],.f.,xneto,xiva,0,1,0})
         xComision+= xNeto
         xivainsc+= xiva
         aComision[4]+= xNeto
         aivainsc[4]+= xiva
         atotal[4]+= 0
      endif
      dbskip()
   enddo

   aLi:= aSort(aLi,,,{|x,y| dtos(x[1])+x[2] < dtos(y[1])+y[2]})
   For ii:= 1 to len(aLi)
         ? aLi[ii,1],aLi[ii,2],aLi[ii,3]
         If !aLi[ii,4]
            ?? str(aLi[ii,5],10,2),str(aLi[ii,6],10,2),str(aLi[ii,7],10,2),str(aLi[ii,5]+aLi[ii,6]+aLi[ii,7],10,2),str(aLi[ii,9],10,2)
         Else
            ??'                A N U L A D O !!'
         EndIf
   EndFor
      ? space(81),;
        Str(xComision,10,2),Str(xIvainsc,10,2),Str(xIvani,10,2),Str(xComision+xivainsc+xivani,10,2),Str(xTotal,10,2)
      ?
      For ii:= 1 to len(CondicionIva)-1
      ? space(66),CondicionIva[ii+1],;
        Str(aComision[ii],10,2),Str(aIvainsc[ii],10,2),Str(aIvani[ii],10,2),Str(aComision[ii]+aivainsc[ii]+aivani[ii],10,2),Str(aTotal[ii],10,2)
      endfor
      ?
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
   dFecDes:= lstday(dFecDes)+1
   enddo
      EndPrn(,,,,,"./ivaop.txt")
EndDo
Restore Screen From Scr
Return


******************
Function lPProv2()
local scr:= savescreen()
local xkey,li,h:= 1
local xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xCuponesE:= 0
local dHoja:= 1
Private dComercio:= 0
Private dFecPres:= dFecDes:= dFecHas:= myDate()
CondicionIva:={"              "," INSCRIPTO    "," NO INSCRIPTO "," EXENTO       "," CONS.FINAL   "," MONOTRIBUTO  "}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
ALQ:= "/datos/sistema/alq/"
nUSE(ALQ+"personas",{ALQ+"persona1",ALQ+"persona2"},.T.,.T.,,"PALQ")
nUSE(ALQ+"contrato",{ALQ+"contrat1",ALQ+"contrat2",ALQ+"contrat3",ALQ+"contrat4",ALQ+"contrat5"},.T.,.T.,,"PCONT")

While .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE EMISION DESDE.....:" Color nGetColor(6) Get dFecDes    Valid !Empty(dFecDes)
   @ 12,11 Say "FECHA DE EMISION HASTA.....:" Color nGetColor(6) Get dFecHas    Valid !Empty(dFecHas)
   @ 13,11 Say "HOJA DESDE.................:" Color nGetColor(6) Get dHoja      Valid !Empty(dHoja)
   Read
   if lastkey()==27
      exit
   endif
   xxop:= Confirm("Formato ASCII Resol.3419?",{"No","Si"})
   if xxop==0
      Loop
   endif
   dAno:= year(dFecDes)
   dMes:= month(dFecDes)
   Condi:='pagos->(FECEMISION>=dFecDes.and.FECEMISION<=dFecHas)'
   
   xkey:= dtos(dFecDes)
   Select Pagos
   Orden:= 5
   ordSetFocus(Orden)
   cmpreturn(xkey,,Orden,.t.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   Index On dtos(fecemision)+str(nrofact) to (ntxaux) While &Condi For !empty(nrofact)
   go top
   xcomision:= xivainsc:= xivani:= xtotal:= 0
   acomision:= {0,0,0,0,0,0,0,0,0,0}
   aivainsc:= {0,0,0,0,0,0,0,0,0,0}
   aivani:= {0,0,0,0,0,0,0,0,0,0}
   atotal:= {0,0,0,0,0,0,0,0,0,0}
   aLI:= {}
   if xxop==1
      StartPrn(,1)
   else
      Set Console Off
      Set Print On
      Set Print to ("IV"+right(str(dAno,4),2)+left(tmes(dMes),3)+".COM")
      Set Device To Printer
      xcanreg:= 0
      ?? '001';
         +right(str(dAno,4),2)+strzero(dMes,2);
         +right(str(dAno,4),2)+strzero(dMes,2);
         +'30694291674';
         +'FACIL S.A.                    ';
         +'0001';
         +SPACE(164)
   endif
   while !Eof()
      dPrefijo:= "A-0001-"
      if condiva>2
         dPrefijo:= "B-0001-"
      endif
      aAdd(aLI,{fecemision,dPrefijo+StrTran(str(nrofact,8),' ','0'),comercio->(CmpReturn(pagos->Comercio,{|| nombre+' '+cuit+condicionIva[condiva+1] },1,.f.)),Anulado,Comision,ivainsc,ivanoinsc,comercio->condiva,total})
      If !Anulado
         xComision+= Comision
         xivainsc+= ivainsc
         xivani+= ivanoinsc
	 xtotal+= total
         if condiva==0
            aComision[1]+= Comision
            aivainsc[1]+= ivainsc
            aivani[1]+= ivanoinsc
	    atotal[1]+= total
         else
            aComision[condiva]+= Comision
            aivainsc[condiva]+= ivainsc
            aivani[condiva]+= ivanoinsc
	    atotal[condiva]+= total
         endif
      EndIf
      skip
      work()
   endDo
   Select CambioCh
   dbSetOrder(2)
   dbSeek(dtos(dfecDes),.t.)
   while !Eof() .and. Fecha<=dFecHas
      dPrefijo:= left(compr,1)+"-0001-"
      aAdd(aLI,{Fecha,dPrefijo+StrTran(str(val(substr(compr,5)),8),' ','0'),left(nombre,30)+' '+left(strtran(cuit,"-","")+space(12),12)+condicionIva[tipocont+1],Anulada,Neto,ivains,ivanoins,tipocont,capital})
      If !Anulada
	
         xComision+= Neto
         xivainsc+= ivains
         xivani+= ivanoins
	 xtotal+= capital
         if tipocont==0
            aComision[1]+= Neto
            aivainsc[1]+= ivains
            aivani[1]+= ivanoins
	    atotal[1]+= capital
         else
            aComision[tipocont]+= Neto
            aivainsc[tipocont]+= ivains
            aivani[tipocont]+= ivanoins
	    atotal[tipocont]+= capital
         endif
      EndIf
      skip
      work()
   endDo

   Select Ventas
   dbSetOrder(1)
   dbSeek(dtos(dfecDes),.t.)
   while !Eof() .and. Fecha<=dFecHas
      if bolso>0
         dPrefijo:= left(Factura,1)+"-0002-"
         aAdd(aLI,{Fecha,dPrefijo+StrTran(str(val(substr(Factura,4)),8),' ','0'),left(mae_cli->(cmpreturn(ventas->titular,{|| nombre},1,.f.)),30)+' '+space(12)+condicionIva[5],.f.,Neto,iva,0,4,0})
      else
         dPrefijo:= left(Factura,1)+"-0001-"
         aAdd(aLI,{Fecha,dPrefijo+StrTran(str(val(substr(Factura,5)),8),' ','0'),left(mae_cli->(cmpreturn(ventas->titular,{|| nombre},1,.f.)),30)+' '+space(12)+condicionIva[5],.f.,Neto,iva,0,4,0})
      endif
      xComision+= Neto
      xivainsc+= iva
      aComision[4]+= Neto
      aivainsc[4]+= iva
      skip
      work()
   endDo

   Select recibocp
   dbsetorder(2)
   dbSeek(dtos(dfecDes),.t.)
   while !Eof() .and. Fecha<=dFecHas
      if left(recibocp->recibo,1)$"AB"
         dPrefijo:= left(recibocp->recibo,1)+"-0001-"
      
         credpren->(cmpreturn(recibocp->cred_id,,1,.f.))
         deudorcp->(cmpreturn(credpren->deudor,,1,.f.))

         if recibocp->moneda==2      
	    xcap:= round(recibocp->(capital*dolar),2)
            xneto:= round(recibocp->(interes*dolar)/1.21,2)
            xiva:= recibocp->(interes*dolar)-xneto
         else
	    xcap:= round(recibocp->(capital),2)
            xneto:= round(recibocp->interes/1.21,2)
            xiva:= recibocp->interes-xneto
         endif
	       
         aAdd(aLI,{Fecha,dPrefijo+strzero(val(substr(recibocp->recibo,4)),8),left(deudorcp->nombre,30)+' '+left(strtran(alltrim(str(deudorcp->cuit)),"-","")+space(12),12)+condicionIva[2],.f.,xneto,xiva,0,1,xcap})
	 xtotal+= xcap
         xComision+= xNeto
         xivainsc+= xiva
         aComision[1]+= xNeto
         aivainsc[1]+= xiva
	 aTotal[1]+= xcap
      endif	 

      skip
   endDo
   
   

   //alquileres
   select recibos
   dbgotop()
   while !eof()
      if fecha>=dfecDes .and. fecha<=dFecHas .and. left(recibo,3)=="B1-" 
         pcont->(cmpreturn(recibos->contrato,,1,.f.))
         auxnombre:= ""         
	 xneto:= 0 //round(alquiler/1.21,2)
	 xiva:= 0
	 if alquiler>1500 .and. "LOCAL"$pcont->depto_id
   	    xneto:= round(alquiler/1.21,2)
	    xiva:= alquiler-xneto
	 endif
	 if anulado
	    xneto:= 0
	    xiva:= 0
	 endif
	 palq->(cmpreturn(pcont->locador,,1,.f.))
         aAdd(aLI,{Fecha,"B-0001-"+strzero(val(substr(recibos->recibo,4)),8),left(palq->nombre,30)+' '+left(strtran(alltrim(str(palq->cuit)),"-","")+space(12),12)+condicionIva[5],.f.,xneto,xiva,0,1,0})
         xComision+= xNeto
         xivainsc+= xiva
         aComision[4]+= xNeto
         aivainsc[4]+= xiva
      endif
      dbskip()
   enddo

   aLi:= aSort(aLi,,,{|x,y| dtos(x[1])+x[2] < dtos(y[1])+y[2]})
   For ii:= 1 to len(aLi)
      if xxop==1
         tpprov2(DFecDes,@h,dFecHas,@dhoja)
         SetComp(.t.)
         ? aLi[ii,1],aLi[ii,2],aLi[ii,3]
         If !aLi[ii,4]
            ?? str(aLi[ii,5],10,2),str(aLi[ii,6],10,2),str(aLi[ii,9]-(aLi[ii,5]+aLi[ii,6]+aLi[ii,7]),10,2),str(aLi[ii,5]+aLi[ii,6]+aLi[ii,7],10,2)
         Else
            ??'                A N U L A D O !!'
         EndIf
         SetComp(.f.)
      else
         If !aLi[ii,4]
            xCanReg++
            xFactura:= substr(aLi[ii,2],3,4)+substr(aLi[ii,2],8,8)
            xconiva:= 5
            do case
            case aLi[ii,8]==1
                xconiva:= 1  //INSCRIPTO
            case aLi[ii,8]==2
                xconiva:= 2  //NO INSCRIPTO
            case aLi[ii,8]==3
                xconiva:= 4  //EXENTO - NO RESPONSABLE
            case aLi[ii,8]==4
                xconiva:= 5  //CONS.FINAL
            case aLi[ii,8]==5
                xconiva:= 5  //MONOT - CONS.FINAL
            endcase
            ? '002';
             +Right(dtos(aLi[ii,1]),6);
             +iIf(left(aLi[ii,2],1)=='A','01','06');
             +xFactura;
             +'001';
             +Left(aLi[ii,3],30);
             +'80';
             +StrTran(substr(aLi[ii,3],32,11),' ','0');
             +StrZero((aLi[ii,5]+aLi[ii,6]+aLi[ii,7])*100,18);
             +StrZero(0,18);
             +StrZero(aLi[ii,5]*100,18);
             +StrZero((nII(CtoD('01/'+Str(dmes,2)+'/'+Str(dano,4)))*100)*100,4);
             +StrZero(aLi[ii,6]*100,18);
             +StrZero(aLi[ii,7]*100,18);
             +StrZero(0,18);
             +StrZero(0,18);
             +StrZero(xconiva,2);
             +'01';
             +StrZero(10000,10);
             +' ';
             +Iif(aLi[ii,6]+aLi[ii,7]==0,'E',' ');
             +Space(5)
         endif
      endif
   EndFor
   if xxop==1
      ? replicate("Í",70)
      SetComp(.t.)
      ? space(82),;
        Str(xComision,10,2),Str(xIvainsc,10,2),Str(xTotal-(xComision+xivainsc+xivani),10,2),Str(xComision+xivainsc+xivani,10,2)
      ?
      For ii:= 1 to len(CondicionIva)-1
      ? space(67),CondicionIva[ii+1],;
        Str(aComision[ii],10,2),Str(aIvainsc[ii],10,2),Str(aTotal[ii]-(aComision[ii]+aivainsc[ii]+aivani[ii]),10,2),Str(aComision[ii]+aivainsc[ii]+aivani[ii],10,2)
      endfor
      SetComp(.f.)
      Eject
      EndPrn(,,,,,pLaser)
   else
      ? '003';
        +right(str(dAno,4),2)+strzero(dMes,2);
        +right(str(dAno,4),2)+strzero(dMes,2);
        +strzero(xcanreg,18);
        +space(191)
      ?
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
      //EndPrint()
      Set Console Off
      Set Print On
      Set Print to ("TO"+right(str(dAno,4),2)+left(tmes(dMes),3)+".COM")
      Set Device To Printer
      ? replicate("Í",70)
      ? space(82),;
        Str(xComision,10,2),Str(xIvainsc,10,2),Str(xIvani,10,2),Str(xComision+xivainsc+xivani,10,2)
      ?
      For ii:= 1 to len(CondicionIva)-1
      ? space(67),CondicionIva[ii+1],;
        Str(aComision[ii],10,2),Str(aIvainsc[ii],10,2),Str(aIvani[ii],10,2),Str(aComision[ii]+aivainsc[ii]+aivani[ii],10,2)
      endfor
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
   endif
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return

********************
function tpprov2(xfec,h,xfec1,dhoja)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ?nExpande('LIBRO IVA VENTAS (COMISIONES)')
   ?nNegrita(Empresa)
   ?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
   ?'PERIODO:'+dtoc(xfec)+' - '+DtoC(xFec1)+space(20)+"HOJA N§",str(dHoja,5)
   ? replicate("Í",70)
   SetComp(.t.)
   ? " FECHA    COMPROBANTE   COMERCIO                       CUIT        CONTRIBUYENTE     NETO     IVA INSC.  CAPITAL      TOTAL  "
   SetComp(.f.)
   ? replicate("Í",70)
   h++
   dHoja++
endif
return

******************
Function lPProv3()
local scr:= savescreen()
local h:= 1
Private dFecPres:= dFecDes:= dFecHas:= myDate()
CondicionIva:={"              "," INSCRIPTO    "," NO INSCRIPTO "," EXENTO       "," CONS.FINAL   "," MONOTRIBUTO  "}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("SUPLENTE"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE PAGO DESDE.....:" Color nGetColor(6) Get dFecDes    Valid !Empty(dFecDes)
   //@ 12,11 Say "FECHA DE PAGO HASTA.....:" Color nGetColor(6) Get dFecHas    Valid !Empty(dFecHas)
   Read
   if lastkey()==27
      restore Screen From Scr
      exit
   endif
   dFecHas:= dFecDes
   Condi:='pagos->(FECPAGO>=dFecDes.and.FECPAGO<=dFecHas)'
   Select Pagos
   ordSetFocus(4)
   cmpreturn(dtos(dFecDes),,4,.t.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   //Index On GetPaguese(Comercio)+cheques+str(comercio)+Str(NroPago) to (ntxaux) While &Condi For Empty(FPago) Eval Work()
   Index On GetPaguese(Comercio)+str(comercio)+Str(NroPago) to (ntxaux) While &Condi For Empty(FPago) Eval Work()
   Dbgotop()
   Startprn(,1)
   tTotal:=0
   teTotal:=0
   tbTotal:=0
   tdTotal:=0
   while !Eof()
      ComAnt:=GetPaguese(Comercio)
      aPlazo:= {}
      plazoAnt:= cheques
      xrn:= recno()
      While !Eof() .and. GetPaguese(Comercio)==ComAnt
         xplazo:= cheques
         if empty(xplazo)
            xplazo:= "30"
         endif
         auxiplazo:= alltrim(xplazo)
         while !empty(auxiplazo)
            auxpos:= at(",",auxiplazo)
            if auxpos==0
               auxplazo:= val(auxiplazo)
               if aScan(aPlazo,auxplazo)==0
                  aAdd(aPlazo,auxplazo)
               endif
               auxiplazo:= ""
            else
               auxplazo:= val(left(auxiplazo,auxpos-1))
               auxiplazo:= substr(auxiplazo,auxpos+1)
               if aScan(aPlazo,auxplazo)==0
                  aAdd(aPlazo,auxplazo)
               endif
            endif
         enddo
         dbSkip()
      enddo
      dbGoto(xrn)
      aPlazo:= aSort(aPlazo)
      tPlazo:= afill(array(len(aplazo)),0)
      aCheques:= {}
      cTotal:=0
      eTotal:=0
      bTotal:=0
      dTotal:=0
      pTotal:=0
      pVez:=.t.
      xnrocom:= 0
      While !Eof() .and. GetPaguese(Comercio)==ComAnt
         tpprov3(DFecDes,@h,dFecHas)
         If pVez
            setcomp(.t.)
            ? padr("Cheques/Depositos/Pagos a nombre de: "+AllTrim(ComAnt),60)
            for i:= 1 to len(aPlazo)
               ?? "",str(aPlazo[i],5)+"  "
            endfor
            setcomp(.f.)
            pVez:=.f.
         EndIf
         setcomp(.t.)
         if xnrocom<>comercio
            ?Comercio,Comercio->(CmpReturn(pagos->Comercio,{|| nombre },1,.f.))+' '
            xnrocom:= comercio
         else
            ? space(37)
         endif
         ?? NroPago,If(Anulado,'Anulado !!',Transform(Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq,'@E 9999999.99'))
         ?? "",pagos->tipoop
         //armar la columna de los cheques
         If !Anulado
            cPlazo:= {}
            xplazo:= cheques
            if empty(xplazo)
               xplazo:= "30"
            endif
            auxiplazo:= alltrim(xplazo)
            while !empty(auxiplazo)
               auxpos:= at(",",auxiplazo)
               if auxpos==0
                  auxplazo:= val(auxiplazo)
                  if aScan(cPlazo,auxplazo)==0
                     aAdd(cPlazo,auxplazo)
                  endif
                  auxiplazo:= ""
               else
                  auxplazo:= val(left(auxiplazo,auxpos-1))
                  auxiplazo:= substr(auxiplazo,auxpos+1)
                  if aScan(cPlazo,auxplazo)==0
                     aAdd(cPlazo,auxplazo)
                  endif
               endif
            enddo
            auxplazo:= space(len(aPlazo)*8)
            auxval:= round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)/len(cPlazo),2)
            For i:= 1 to len(cPlazo)
               if len(cPlazo)==i
                  auxval:= round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)-(auxval*(len(cPlazo)-1)),2)
               endif
               auxpos:= aScan(aPlazo,cPlazo[i])
               if auxpos>0
                  tPlazo[auxpos]+= auxval
                  auxplazo:= stuff(auxplazo,((auxpos-1)*8)+1,7,str(auxval,7,2))
               endif
            endfor
            ?? "",auxplazo
            cTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
            tTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
            do case
            case pagos->FormaPago=="EF"
               eTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
               teTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
            case pagos->FormaPago=="MM"
               eTotal+= Pesos
               teTotal+= Pesos
               bTotal+= Bonos
               tbTotal+= Bonos
            case pagos->FormaPago=="CC"
               dTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
               tdTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
            endcase
            //array de cheques cheques utilizados en esta orden de pago
            cheqcom->(dbSeek(str(pagos->nropago,10),.f.))
            While cheqcom->(!Eof() .and. opago==pagos->nropago)
               aAdd(aCheques,{cheqcom->nrocheque,cheqcom->importe,cheqcom->opago,cheqcom->vto})
               cheqcom->(dbskip())
            enddo
            ?? "",pagos->formapago,alltrim(pagos->ctabanc)
         EndIf
         setcomp(.f.)
         DbSkip()
      EndDo
      setcomp(.t.)
      ?Space(28)+'Total del Comercio->'+Transform(CTotal,'@E 9999999.99')+"  "
      for i:= 1 to len(aPlazo)
         ?? "",str(tPlazo[i],7,2)
      endfor
      if eTotal<>0
         ?Space(28)+'Total en Efectivo ->'+Transform(ETotal,'@E 9999999.99')
      endif
      if bTotal<>0
         ?Space(28)+'Total en Bonos    ->'+Transform(bTotal,'@E 9999999.99')
      endif
      if dTotal<>0
         ?Space(28)+'Total en Banco    ->'+Transform(DTotal,'@E 9999999.99')
      endif
      if Round(cTotal-(eTotal+dTotal+btotal),2)<>0
         ?Space(28)+'Total en Cheque   ->'+Transform(cTotal-(eTotal+dTotal+btotal),'@E 9999999.99')
      endif
      setcomp(.f.)
      aSort(aCheques,,,{|x,y| x[1]<y[1]})
      xtotgral:= 0
      ich:= 1
      While ich <= len(aCheques)
         tpprov3(DFecDes,@h,dFecHas)
         xtotch:= 0
         xxpvez:= .t.
         auxch:= aCheques[ich,1]
         setcomp(.t.)
         ? "                               CH:",aCheques[ich,1],aCheques[ich,4]
         While ich <= len(aCheques) .and. auxch == aCheques[ich,1]
            xtotgral+= acheques[ich,2]
            xtotch+= acheques[ich,2]
            ich++
         enddo
         ?? " $",str(xtotch,10,2)
         setcomp(.f.)
      Enddo
      setcomp(.t.)
      if xtotgral<>0
         ?Space(30)+'Total de Cheques->'+Transform(xtotgral,'@E 9999999.99')
      endif
      setcomp(.f.)
   EndDo
   ? replicate("-",67)
   setcomp(.t.)
   ?Space(28)+'Total general--->'+Transform(tTotal,'@E 9999999999.99')
   ?Space(28)+'Total Efect. --->'+Transform(teTotal,'@E 9999999999.99')
   ?Space(28)+'Total Bonos. --->'+Transform(tbTotal,'@E 9999999999.99')
   ?Space(28)+'Total Depos. --->'+Transform(tdTotal,'@E 9999999999.99')
   ?Space(28)+'Total Cheque --->'+Transform(tTotal-(tETotal+tdTotal+tbtotal),'@E 9999999999.99')
   ? replicate("-",67)
   Eject
   EndPrn()
   dbunlockAll()
   dbCommitAll()
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return

********************
Function tpprov3(xfec,h,xfec1)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nNegrita("ORDENES A COMERCIOS   Fecha de Pago:"+DtoC(xfec))
   ? space(53),"HOJA N§",str(h,3)
   ? Replicate("-",80)
   ?"Nro.  Comercio                           N§Pago      Total Cr‚dito"
   ? Replicate("-",80)
   h++
EndIf
Return

Function CargaResma()
Local scr:= SaveScreen()
Local nCh1
Local nCh2
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Return
endif
While .t.
   nCH1:= GetRecurso(52)[1] //tomo el primer numero de chequera nueva
   nCH2:= GetRecurso(53)[1] //tomo el ultimo numero de chequera nueva
   nRecu(5,5,10,70)
   @ 6,6 Say "Primer numero de chequera actual: "+str(GetRecurso(50)[1]+1,10)
   @ 7,6 Say "Ultimo numero de chequera actual: "+str(GetRecurso(51)[1],10)
   @ 8,6 Say "Primer numero de chequera proxima:" Get nCh1 Picture "9999999999" valid nCh1>0
   @ 9,6 Say "Ultimo numero de chequera proxima:" Get nCh2 Picture "9999999999" valid nCh2>=nCh1
   Read
   if lastkey()==27
      exit
   endif
   if confirm("confirma datos",{"Si","No"})==1
      SetRecurso(52,nCh1) //pongo el primer numero de chequera nueva
      SetRecurso(53,nCh2) //pongo el ultimo numero de chequera nueva
      Error("Datos cargados","Primer numero:"+str(nCh1,10),"Ultimo numero:"+str(nCh2,10))
      Exit
   endif
endDo
Restore Screen From Scr
Return

******************
Function ChequesCom()
local scr:= savescreen()
local h:= 1
local rrr
local auxscr
Private dFecPres:= dFecDes:= dFecHas:= myDate()
CondicionIva:={"              "," INSCRIPTO    "," NO INSCRIPTO "," EXENTO       "," CONS.FINAL   "," MONOTRIBUTO  "}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("SUPLENTE"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xbanco:= space(10)
   nNroChe:= 0
   h:= 1
   nRecu(10,10,13,70)
   @ 11,11 Say "FECHA DE PAGO:" Color nGetColor(6) Get dFecDes    Valid !Empty(dFecDes)
   @ 11,11 Say "BANCO..:" get xbanco Picture "@!" valid ayuBancos(@xbanco)
   Read
   if lastkey()==27 .or. confirm("Confirma la emision de cheques?",{"Si","No"})<>1
      restore Screen From Scr
      exit
   endif
   menDesde("Grabando cheques")
   aCh:= {}
   dFecHas:= dFecDes
   Condi:="dtos(FECPAGO)=='"+dtos(dFecDes)+"'"
   comercio->(dbSetOrder(1))
   Select Pagos
   ordSetFocus(4)
   cmpreturn(dtos(dFecDes),,4,.t.)
   while Pagos->(!eof() .and. fecpago==dFecDes)
      pagos->(nrlock())
      pagos->cheq:= getPaguese(pagos->comercio)
      pagos->(dbunlock())
      pagos->(dbSkip())
   enddo
   pagos->(dbcommit())
   cmpreturn(dtos(dFecDes),,4,.t.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   Index On cheq+Str(NroPago) to (ntxaux) While &Condi For Empty(FPago) .and. !Anulado .and. (FormaPago=="CH")
   Dbgotop()
   tTotal:=0
   rrr:= recno()
   while !Eof()
      dbGoto(rrr)
      ComAnt:= GetPaguese(Comercio)
      xplazo:= pagos->cheques
      xPaguese:= Comercio->cheques
      xnomb:= Comercio->nombre
      aPlazo:= {}
      aRec:= {}
      cTotal:=0
      pVez:=.t.
      While !Eof() .and. GetPaguese(Comercio)==ComAnt
         if empty(pagos->nrocheque)
            cTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
            xplazo:= cheques
            if empty(xplazo)
               xplazo:= "30"
            endif
            if comiAdel<>0
               xplazo:= "00"
            endif
            tcta:= 1
            for i:= 1 to len(alltrim(xPlazo))
               if substr(xplazo,i,1)==","
                  tcta++
               endif
            endfor
            auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)/tcta,2)
            auxiplazo:= alltrim(xplazo)
            ncta:= 1
            while !empty(auxiplazo)
               if ncta==tcta
                  auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)-(auxval*(tcta-1)),2)
               endif
               auxpos:= at(",",auxiplazo)
               if auxpos==0
                  auxplazo:= val(auxiplazo)
                  xpos:= aScan(aPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(aPlazo,{auxplazo,auxval,0})
                  else
                     aPlazo[xpos,2]+= auxval
                  endif
                  auxiplazo:= ""
               else
                  auxplazo:= val(left(auxiplazo,auxpos-1))
                  auxiplazo:= substr(auxiplazo,auxpos+1)
                  xpos:= aScan(aPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(aPlazo,{auxplazo,auxval,0})
                  else
                     aPlazo[xpos,2]+= auxval
                  endif
               endif
               ncta++
            enddo
            aAdd(aRec,recno())
         endif
         DbSkip()
         Work()
      EndDo
      rrr:= recno()
      xError:= .f.
      aPlazo:= aSort(aPlazo,,,{|x,y| x[1]<y[1]})
      for i:= 1 to len(aPlazo)
          if nNroChe>0
             nNroChe++
          endif
          auxiplazo:= i
          montocta:= aPlazo[i,2]
          mae_bank->(dbSetOrder(2))
          nRecu(5,5,10,70)
          @ 6,6 Say "CHEQUE A NOMBRE DE: "+xpaguese
          @ 7,6 Say "VENCIMIENTO DEL CHEQUE: "+dtoc(dFecDes+aPlazo[i,1])
          @ 8,6 Say "IMPORTE DEL CHEQUE: "+Str(montocta,10,2)
          @ 9,6 Say "N§ DE CHEQUE:" GET nNroChe Picture "9999999999" valid nNroChe>0 .and. !mae_bank->(dbSeek(PadR(AllTrim(str(nNroChe)),10),.f.))
          Read
          if lastkey()==27
             xError:= .t.
             exit
          endif
          /*
          nNroChe:= ActRecurso(50)
          if nNroChe>GetRecurso(51)[1]
             While .t.
                nCH1:= GetRecurso(52)[1] //tomo el primer numero de chequera nueva
                nCH2:= GetRecurso(53)[1] //tomo el ultimo numero de chequera nueva
                if nCH2==GetRecurso(51)[1]
                  Error("No se ha cargado la chequera nueva","Por favor pida al supervisor que la cargue")
                  Loop
                endif
                exit
             enddo
             SetRecurso(50,nCH1)
             SetRecurso(51,nCH2)
             nNroChe:= nCH1
             Error("Ponga resma nueva","CH.N§"+str(nCh1,10))
          endif
          */
          aPlazo[auxiplazo,3]:= nNroChe
      endfor
      if len(aRec)>0 .and. !xError
         for i:= 1 to len(aRec)
            dbGoto(aRec[i])
            nRLock()
            xtotalop:= round(pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq),2)
            cPlazo:= {}
            xplazo:= cheques
            if empty(xplazo)
               xplazo:= "30"
            endif
            if comiAdel<>0
               xplazo:= "00"
            endif
            tcta:= 1
            for jj:= 1 to len(alltrim(xPlazo))
               if substr(xplazo,jj,1)==","
                  tcta++
               endif
            endfor
            auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)/tcta,2)
            auxiplazo:= alltrim(xplazo)
            ncta:= 1
            while !empty(auxiplazo)
               if ncta==tcta
                  auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)-(auxval*(tcta-1)),2)
               endif
               auxpos:= at(",",auxiplazo)
               if auxpos==0
                  auxplazo:= val(auxiplazo)
                  xpos:= aScan(cPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(cPlazo,{auxplazo,auxval,0})
                  else
                     cPlazo[xpos,2]+= auxval
                  endif
                  auxiplazo:= ""
               else
                  auxplazo:= val(left(auxiplazo,auxpos-1))
                  auxiplazo:= substr(auxiplazo,auxpos+1)
                  xpos:= aScan(cPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(cPlazo,{auxplazo,auxval,0})
                  else
                     cPlazo[xpos,2]+= auxval
                  endif
               endif
               ncta++
            enddo
            For hh:= 1 to len(cPlazo)
               xch:= aScan(aPlazo,{|x| x[1]==cPlazo[hh,1] })
               cheqcom->(ndbAppend())
               cheqcom->opago:= pagos->nropago
               cheqcom->nrocheque:= AllTrim(str(aPlazo[xch,3]))
               cheqcom->ctaban:= xbanco
               cheqcom->vto:= dFecDes+cPlazo[hh,1]
               cheqcom->importe:= cPlazo[hh,2]
               if hh==1
                  pagos->nrocheque:= AllTrim(str(aPlazo[xch,3]))
               endif
            endfor
         endfor
         For i:= 1 to len(aPlazo)
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := xbanco
            mae_bank->NROCHEQUE       := AllTrim(str(aPlazo[i,3]))
            mae_bank->VTOCHEQUE       := dFecDes+aPlazo[i,1]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aPlazo[i,2]
            mae_bank->FIRMA           := xpaguese
            ctaban->(ndbAppend())
            ctaban->detalle := xpaguese
            ctaban->ctabanc := xbanco
            ctaban->fecemis := myDate()
            ctaban->fecacre := dFecDes+aPlazo[i,1]
            ctaban->codmov  := "CHC"
            ctaban->compid  := AllTrim(str(aPlazo[i,3]))
            ctaban->haber   := aPlazo[i,2]
            aAdd(aCh,mae_bank->(recno()))
            //prncheq(xPaguese,cTotal,dFecDes+val(xplazo))
            //xnota:= "PAGO A COM. CH:"+mae_bank->nrocheque+"/"+alltrim(mae_bank->firma)
            xnota:= "CH:"+mae_bank->nrocheque+" /"+alltrim(mae_bank->firma)
            xnota2:= "PENDIENTE CH:"+mae_bank->nrocheque+"/"+alltrim(mae_bank->firma)
            nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,0,mae_bank->VTOCHEQUE,XNOTA2)
            CtaBan->NroInt := nInterno
         end for
      endif
      dbCommitAll()
      dbunlockAll()
   EndDo
   menhasta()
   /*
   //imprimo los cheques
   if len(aCh)>0
      mae_bank->(dbGoto(aCh[1]))
      xch1:= mae_bank->nrocheque
      mae_bank->(dbGoto(aCh[len(aCh)]))
      xch2:= mae_bank->nrocheque
      Error("coloque desde el cheque N§ "+xch1,"hasta el N§ "+xch2+" inclusive","en la impresora de Creditos")
      xmarg:= space(10)
      StartPrint(pRecLeg,0)
      chxh:= 0
      for i:= 1 to len(aCh)
         SetLPI(27)
         SetComp(.t.)
         SetNegrita(.t.)
         mae_bank->(dbGoto(aCh[i]))
         r1:= r2:= r3:= ""
         GETNUMLET(mae_bank->importeche,2,87,102,102,"*", @R1,@R2,@R3,"")
         ??"    //",space(64),StrTran(Str(mae_bank->importeche,12,2)," ","*")+".-"
         ? "   //"
         ? "  //"
         ? " //"
         ? "//",space(19),StrZero(day(myDate()),2),"     ",tMes(myDate()),"DE",str(year(myDate()),4)
         SetLPI(54)
         ? space(1),StrZero(day(mae_bank->vtocheque),2),"    ",padr(tMes(mae_bank->vtocheque),9),"             ",str(year(mae_bank->vtocheque),4),"           ",Padr(AllTrim(mae_bank->firma)+" ",51,"*")
         ? space(14),r1
         ? r2
         ?
         ?
         ?
         ?
         ?
         ?
         SetNegrita(.f.)
         SetComp(.f.)
      endfor
      EndPrint()
   else
      Error("NO SE GRABO NINGUN CHEQUE")
   endif
   */
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return

******************
Function CheqIndCom()
local scr:= savescreen()
local h:= 1
local rrr
local auxscr
Private dFecPres:= dFecDes:= dFecHas:= myDate()
CondicionIva:={"              "," INSCRIPTO    "," NO INSCRIPTO "," EXENTO       "," CONS.FINAL   "," MONOTRIBUTO  "}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("SUPLENTE"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xbanco:= space(10)
   dcomercio:= 0
   nNroChe:= 0
   h:= 1
   nRecu(10,10,17,70)
   //@ 11,11 Say "FECHA DE PAGO:" Color nGetColor(6) Get dFecDes    Valid !Empty(dFecDes)
   @ 12,11 Say "     COMERCIO:" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= ayuComercios(@DCOMERCIO),Say(COMERCIO->NOMBRE,12,45),xx}
   @ 13,11 Say "        BANCO:" Color nGetColor(6) Get xbanco Picture "@!" valid ayuBancos(@xbanco)
   Read
   if lastkey()==27 .or. confirm("Confirma la emision de cheques?",{"Si","No"})<>1
      restore Screen From Scr
      exit
   endif
   //menDesde("Grabando cheques")
  for dFecDes:= mydate() to mydate()+60
   aCh:= {}
   dFecHas:= dFecDes
   Condi:="dtos(FECPAGO)=='"+dtos(dFecDes)+"'"
   comercio->(dbsetorder(1))
   Select Pagos
   ordSetFocus(4)
   cmpreturn(dtos(dFecDes),,4,.t.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   Index On Str(NroPago) to (ntxaux) While &Condi For comercio==dComercio .and. Empty(FPago) .and. !Anulado
   Dbgotop()
   tTotal:=0
   rrr:= recno()
   while !Eof()
      dbGoto(rrr)
      ComAnt:= GetPaguese(Comercio)
      xplazo:= pagos->cheques
      xPaguese:= Comercio->cheques
      xnomb:= Comercio->nombre
      aPlazo:= {}
      aRec:= {}
      cTotal:=0
      pVez:=.t.
      While !Eof() .and. GetPaguese(Comercio)==ComAnt
         if empty(pagos->nrocheque)
            cTotal+=Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq
            xplazo:= "00"
            tcta:= 1
            for i:= 1 to len(alltrim(xPlazo))
               if substr(xplazo,i,1)==","
                  tcta++
               endif
            endfor
            auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)/tcta,2)
            auxiplazo:= alltrim(xplazo)
            ncta:= 1
            while !empty(auxiplazo)
               if ncta==tcta
                  auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)-(auxval*(tcta-1)),2)
               endif
               auxpos:= at(",",auxiplazo)
               if auxpos==0
                  auxplazo:= val(auxiplazo)
                  xpos:= aScan(aPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(aPlazo,{auxplazo,auxval,0,ctod("")})
                  else
                     aPlazo[xpos,2]+= auxval
                  endif
                  auxiplazo:= ""
               else
                  auxplazo:= val(left(auxiplazo,auxpos-1))
                  auxiplazo:= substr(auxiplazo,auxpos+1)
                  xpos:= aScan(aPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(aPlazo,{auxplazo,auxval,0,ctod("")})
                  else
                     aPlazo[xpos,2]+= auxval
                  endif
               endif
               ncta++
            enddo
            aAdd(aRec,recno())
         endif
         DbSkip()
         Work()
      EndDo
      rrr:= recno()
      xError:= .f.
      aPlazo:= aSort(aPlazo,,,{|x,y| x[1]<y[1]})
      for i:= 1 to len(aPlazo)
          auxiplazo:= i
          montocta:= aPlazo[i,2]
          nNroChe:= 0
          auxivto:= dFecDes
          mae_bank->(dbSetOrder(2))
          @ 14,11 Say "     CHEQUE:" Color nGetColor(6) Get nNroChe Picture "9999999999"valid nNroChe>0 .and. !mae_bank->(dbSeek(PadR(AllTrim(str(nNroChe)),10),.f.))
          @ 15,11 Say "    IMPORTE: "+Str(montocta,10,2)
          @ 16,11 Say "A NOMBRE DE: "+xpaguese
          @ 17,11 Say "        VTO:" Get auxivto valid !empty(auxivto)
          read
          if lastkey()==27
             xError:= .t.
          endif
          aPlazo[auxiplazo,3]:= nNroChe
          aPlazo[auxiplazo,4]:= auxivto
      endfor
      if len(aRec)>0 .and. !xError
         for i:= 1 to len(aRec)
            dbGoto(aRec[i])
            nRLock()
            xtotalop:= round(pagos->(Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq),2)
            cPlazo:= {}
            xplazo:= "00"
            tcta:= 1
            for jj:= 1 to len(alltrim(xPlazo))
               if substr(xplazo,jj,1)==","
                  tcta++
               endif
            endfor
            auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)/tcta,2)
            auxiplazo:= alltrim(xplazo)
            ncta:= 1
            while !empty(auxiplazo)
               if ncta==tcta
                  auxval:=round((Total-Comision-IvaInsc-IvaNoInsc-Reten_Gan-Reten_Iva-Reten_IBR-ImpuCheq)-(auxval*(tcta-1)),2)
               endif
               auxpos:= at(",",auxiplazo)
               if auxpos==0
                  auxplazo:= val(auxiplazo)
                  xpos:= aScan(cPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(cPlazo,{auxplazo,auxval,0})
                  else
                     cPlazo[xpos,2]+= auxval
                  endif
                  auxiplazo:= ""
               else
                  auxplazo:= val(left(auxiplazo,auxpos-1))
                  auxiplazo:= substr(auxiplazo,auxpos+1)
                  xpos:= aScan(cPlazo,{|x| x[1]==auxplazo})
                  if xpos==0
                     aAdd(cPlazo,{auxplazo,auxval,0})
                  else
                     cPlazo[xpos,2]+= auxval
                  endif
               endif
               ncta++
            enddo
            For hh:= 1 to len(cPlazo)
               xch:= aScan(aPlazo,{|x| x[1]==cPlazo[hh,1] })
               cheqcom->(ndbAppend())
               cheqcom->opago:= pagos->nropago
               cheqcom->nrocheque:= AllTrim(str(aPlazo[xch,3]))
               cheqcom->ctaban:= xbanco
               cheqcom->vto:= aPlazo[xch,4] //dFecDes+cPlazo[hh,1]
               cheqcom->importe:= cPlazo[hh,2]
               if hh==1
                  pagos->nrocheque:= AllTrim(str(aPlazo[xch,3]))
               endif
            endfor
         endfor
         For i:= 1 to len(aPlazo)
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := xbanco
            mae_bank->NROCHEQUE       := AllTrim(str(aPlazo[i,3]))
            mae_bank->VTOCHEQUE       := aPlazo[i,4] //dFecDes+aPlazo[i,1]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aPlazo[i,2]
            mae_bank->FIRMA           := xpaguese
            ctaban->(ndbAppend())
            ctaban->detalle := xpaguese
            ctaban->ctabanc := "810"
            ctaban->fecemis := myDate()
            ctaban->fecacre := aPlazo[i,4] //dFecDes+aPlazo[i,1]
            ctaban->codmov  := "CHC"
            ctaban->compid  := AllTrim(str(aPlazo[i,3]))
            ctaban->haber   := aPlazo[i,2]
            aAdd(aCh,mae_bank->(recno()))
            //prncheq(xPaguese,cTotal,dFecDes+val(xplazo))
            xnota:= "CH:"+mae_bank->nrocheque+" /"+alltrim(mae_bank->firma)
            xnota2:= "PENDIENTE CH:"+mae_bank->nrocheque+"/"+alltrim(mae_bank->firma)
            nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,0,mae_bank->VTOCHEQUE,XNOTA2)
            CtaBan->NroInt := nInterno
         endfor
      endif
      dbCommitAll()
      dbunlockAll()
   EndDo
   //menhasta()
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
  endfor 
EndDo
Restore Screen From Scr
Return

Procedure ReimprimoCh()

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
//imprimo los cheques
nch1:= 0
nch2:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Cheque Desde:" Get nch1 Picture "9999999999" valid nch1 > 0
   @ 7,6 Say "       Hasta:" Get nch2 Picture "9999999999" valid nch2 >= nch1
   Read
   if lastkey()==27
      exit
   endif
   StartPrint(pRecLeg,0)
   mae_bank->(dbSetOrder(2))
   mae_bank->(dbSeek(padr(alltrim(str(nch1,10)),10),.f.))
   while mae_bank->(!Eof() .and. val(nrocheque)<=nch2)
      xmarg:= space(10)
      chxh:= 0
      SetLPI(27)
      SetComp(.t.)
      SetNegrita(.t.)
      r1:= r2:= r3:= ""
      GETNUMLET(mae_bank->importeche,2,87,102,102,"*", @R1,@R2,@R3,"")
      ??"    //",space(64),StrTran(Str(mae_bank->importeche,12,2)," ","*")+".-"
      ? "   //"
      ? "  //"
      ? " //"
      ? "//",space(19),StrZero(day(mae_bank->FECEMISION),2),"     ",tMes(mae_bank->FECEMISION),"DE",str(year(mae_bank->FECEMISION),4)
      SetLPI(54)
      ? space(1),StrZero(day(mae_bank->vtocheque),2),"    ",padr(tMes(mae_bank->vtocheque),9),"             ",str(year(mae_bank->vtocheque),4),"           ",Padr(AllTrim(mae_bank->firma)+" ",51,"*")
      ? space(14),r1
      ? r2
      ?
      ?
      ?
      ?
      ?
      ?
      SetNegrita(.f.)
      SetComp(.f.)
      mae_bank->(dbSkip())
   EndDo
   EndPrint()
enddo
Return


******************
Function AnulaCheqCom()
local scr:= savescreen()
local h:= 1
local rrr
Private dFecPres:= dFecDes:= dFecHas:= myDate()
CondicionIva:={"              "," INSCRIPTO    "," NO INSCRIPTO "," EXENTO       "," CONS.FINAL   "," MONOTRIBUTO  "}
if !n_Login()
   Return
endif
if !(Autorizado("EXTRASUP"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nNroChe:= 0
   h:= 1
   nRecu(10,10,13,70)
   @ 11,11 Say "CHEQUE:" Color nGetColor(6) Get nNroChe    Valid nNroChe>0
   Read
   if lastkey()==27
      restore Screen From Scr
      exit
   endif
   xxerror:= 0
   cheqcom->(dbSetOrder(2)) //por numero de cheque
   if cheqcom->(dbSeek(PadR(AllTrim(Str(nNroChe)),10),.f.))
      while cheqcom->(!Eof() .and. nrocheque==PadR(AllTrim(Str(nNroChe)),10))
         rrr:= cheqcom->(recno())
         op:= cheqcom->opago
         pagos->(dbSetOrder(1))
         if pagos->(dbSeek(op,.f.))
            if !empty(pagos->fpago)
               xxerror:= 4
            endif
         else
            xxerror:= 3
         endif
         cheqcom->(dbSetOrder(1))
         cheqcom->(dbSeek(str(op,10),.f.))
         while cheqcom->(!Eof() .and. opago==op)
            if cheqcom->nrocheque<>PadR(AllTrim(Str(nNroChe)),10)
               //orden con multiples cheques
               //no se puede anular el cheque
               //hacer anulacion de orden de pago
               xxerror:= 1
               exit
            endif
            cheqcom->(dbSkip())
         enddo
         cheqcom->(dbSetOrder(2))
         cheqcom->(dbgoto(rrr))
         cheqcom->(dbSkip())
         if xxerror<>0
            exit
         endif
      enddo
   else
      xxerror:= 2
   endif
   if xxerror==1
      Error("Orden de pago con multiples cheques","No se puede anular el cheque")
      Loop
   endif
   if xxerror==2
      Error("Cheque no encontrado")
      Loop
   endif
   if xxerror==3
      Error("Orden de Pago no encontrada")
      Loop
   endif
   if xxerror==4
      Error("Orden de Pago ya pagada")
      Loop
   endif
   if confirm("Confirma Anulacion",{"Si","No"})<>1
      Loop
   endif
   cheqcom->(dbSetOrder(2))
   if cheqcom->(dbSeek(PadR(AllTrim(Str(nNroChe)),10),.f.))
      while cheqcom->(!Eof() .and. nrocheque==PadR(AllTrim(Str(nNroChe)),10))
         op:= cheqcom->opago
         pagos->(dbSetOrder(1))
         pagos->(dbSeek(op,.f.))
         pagos->(nrlock())
         mae_bank->(dbSetOrder(2))
         if mae_bank->(dbSeek(cheqcom->nrocheque,.f.))
            mae_bank->(nrlock())
            mae_bank->(dbDelete())
         endif
         ctaban->(DbSetOrder(4))
         if ctaban->(dbSeek(cheqcom->ctaban+"CHC"+cheqcom->nrocheque,.f.))
            ctaban->(nrlock())
            if !empty(ctaban->nroint)
               car_caja->(dbSetOrder("CAJA_RC")) // NRO_REC
               car_caja->(dbSeek(str(ctaban->nroint,8),.f.))
               While car_Caja->(!Eof() .and. nro_rec==str(ctaban->nroint,8))
                  codi:=car_caja->codigo
                  fechas:=car_caja->Fecha
                  Notas:="Anu.>"+car_caja->Nota
                  mNro_op:=car_caja->Nro_Op
                  mNro_Rec:=val(car_caja->Nro_Rec)
                  xxrn:= car_Caja->(recno())
                  ActuCaja(codi,fechas,0,0,Notas,mNro_op,mNro_Rec,.T.,.F.)
                  car_caja->(dbSetOrder("CAJA_RC")) // NRO_REC
                  car_Caja->(dbGoto(xxrn))
                  car_Caja->(dbSkip())
                  work()
               Enddo
               car_caja->(dbSetOrder(1))
            endif
            ctaban->(dbDelete())
         endif
         pagos->nrocheque:= ""
         cheqcom->(nrlock())
         cheqcom->(dbDelete())
         cheqcom->(dbSkip())
      enddo
   endif
   dbCommitAll()
   dbunlockAll()
EndDo
Restore Screen From Scr
Return

Function GetPaguese(xcom)
Comercio->(dbSeek(xcom,.f.))
Return Comercio->cheques

Function prncheq(xPaguese,cTotal,dFecha)
local xmarg:= space(51)
local r1:= r2:= r3:= ""
GETNUMLET(cTotal,2,48,30,30,"*", @R1,@R2,@R3,"")
startprint(,1)
SetOrientation(1)
SetLpi(4)
?? xmarg,space(46),StrTran(Str(cTotal,10,2)," ","*")+".-"
?
? xmarg,space(5),StrZero(day(myDate()),2)," ",tMes(myDate()),"     ",str(year(myDate()),4)
? xmarg,space(1),StrZero(day(dFecha),2)," ",tMes(dFecha),"      ",str(year(dFecha),4),"     ",AllTrim(xPaguese)+" ******************************"
? xmarg,space(12),r1
? xmarg,space(1),r2
SetLpi(6)
SetOrientation(0)
endprint()
Return


******************
Function CPProvComer()
local scr:= savescreen()
local xkey,li,h:= 1
local xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xCuponesE:= 0
Private dComercio:= 0
Private dFecEmi:= dFecEmi2:= dFecDes:= dFecHas:= myDate(),xfecpago:= ctod('')
if !n_Login()
   Return
endif
if !Autorizado("INFORMES")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xFecPago:= myDate()
   h:= 1
   xDeta:= "S"
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE CARGA:" Color nGetColor(6) Get dFecEmi   Valid !Empty(dFecEmi)
   @ 12,11 Say "         HASTA:" Color nGetColor(6) Get dFecEmi2  Valid dFecEmi<=dFecEmi2
   Condi:='pagos->(FecEmision<=dFecEmi2)'
   Condi1:= 'if(dcomercio==99999,.t.,comercio==dcomercio) .and. (fpago>xFecPago .or. empty(fpago))'
   @ 13,11 Say "COMERCIO.(99999 - TODOS):" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),12,45),xx}
   @ 14,11 Say "SIN PAGO HASTA EL:" Color nGetColor(6) Get xFecPago
   @ 15,11 Say "DETALLADO [S/N]:" Color nGetColor(6) Get xDeta Valid xDeta$"SN" Picture "!"
   Read
   if lastkey()==27
      exit
   endif
   xkey:= dtos(dFecEmi)
   Select Pagos
   Orden:=5
   ordSetFocus(Orden)
   cmpreturn(xkey,,Orden,.t.)
   ntxaux:= getnomdbfaux("pag",OrdBagExt())
   li:=IndexLst()
   Index On str(nropago) to (ntxaux) While &Condi For &Condi1
   go top
   xtotalE:= xcomisionE:= xivainscE:= xivaniE:= ximpabonaE:= xR_GanE:= xR_IvaE:= xR_IBRE:= xCuponesE:= 0
   Startprn(,1)
   while !Eof()
      tcpagos(dFecEmi,dFecEmi2,xFecpago,@h)
      xcomercio:= comercio
      if xDeta=="S"
         ? nNegrita(comercio->(CmpReturn(xComercio,{|| str(comercio)+'-'+nombre+' CUIT:'+cuit },1,.f.)))
         ?? "",nExpande(STR(nropago))
      endif
      if !anulado
         if xDeta=="S"
            ?? '',str(total-comision-ivainsc-ivanoinsc-reten_iva-reten_gan-reten_IBR-ImpuCheq,10,2)
            ?? '',fecpago
            if !empty(pagos->codop)
               ? nNegrita(pagos->(CodOp+" "+Str(nrocred)))
            endif
         endif
         ximpabonaE+=round(total-comision-ivainsc-ivanoinsc-reten_iva-reten_gan-reten_IBR-ImpuCheq,2)
      else
         if xDeta=="S"
            ?? nNegrita("  ANULADO ")
         endif
      endif
      skip
   endDo
   ? replicate("Í",70)
   ? "  TOTAL GENERAL:         ",str(ximpabonaE,10,2)
   Eject
   EndPrn()
   select pagos
   close index
   ferase(ntxaux)
   for i:= 1 to len(li)
      ldbSetindex(li[i])
   endfor
EndDo
Restore Screen From Scr
Return

********************
function tcpagos(xfec,xfec1,xfecpago,h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? nNegrita("ORDENES DE PAGOS A COMERCIOS CARGADAS ENTRE EL "+dtoc(xfec)+" "+dtoc(xfec1))
   ? nNegrita("SIN PAGOS HASTA EL: "+DTOC(XFECPAGO))
   if dComercio==99999
      ? "TODOS LOS COMERCIOS"
   else
      ? "ALGUNOS COMERCIOS  "
   endif
   ?? space(30),"HOJA N§",str(h,3)
   ? replicate("Í",70)
   if xDeta=="S"
      ? "COMERCIO                             N§ ORDEN     IMPORTE  FECHA CREDITO"
   endif
   h++
endif
return

*******************************************
Procedure CROrdenPagoProvis()

local Scr:= saveScreen(),cont,li

Private DComercio:=0,dFecIni:=myDate(),aCreditos:={},dnroPago:=0,dNroFact:= 0,;
        CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "},;
        xPlan:= 0

if !n_Login()
   Return
endif
While .t.
   xPlan:= 0
   CONCOM:= " "
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA PRESENTACION......:" Color nGetColor(6) Get DFecIni Valid !Empty(DFecIni)
   @ 12,11 Say "COMERCIO.(99999 - TODOS):" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),12,45),xx}
   @ 13,11 Say "CON COMISION ......[S/N]:" Color nGetColor(6) Get CONCOM Picture "!" valid CONCOM$"SN"
   Read
   If lastkey()=27
      Restore Screen From Scr
      Return
   Endif
   If dComercio!=99999 .and. Empty(Comercio->Condiva)
      Error("Este comercio no tiene condici¢n de","I.V.A. definido.","Verifique...!")
      Restore Screen From Scr
      Return
   Endif
   If concom=="S"
      bcomi:= {|| mae_cred->comision<>0}
   else
      bcomi:= {|| mae_cred->comision==0}
   endif
   if dComercio==99999
      aComercios:= {}
      mae_cred->(ordSetFocus(4))
      mae_cred->(dbSeek(dtos(dFecIni),.t.))
      While mae_cred->(!Eof() .and. FecAlta==dFecIni)                                 //comercio al que no se le hacen orden de pago
        if Empty(mae_cred->NroPago) .and. eval(bcomi) .and. mae_cred->comercio<>0 .and. mae_cred->comercio<>213
           if aScan(aComercios,mae_cred->Comercio)==0
              aAdd(aComercios,mae_cred->Comercio)
           EndIf
        endif
        mae_cred->(dbSkip())
        work()
      EndDo
      mae_cred->(ordSetFocus(1))
   else
      aComercios:= {dComercio}
   endif
   For iii:= 1 to len(aComercios)
      dComercio:= aComercios[iii]
      Comercio->(cmpReturn(dComercio,,1,.f.))
      tmp:= getnomdbfaux("pca",".ntx")
      li:= mae_cred->(indexlst())
      aAdd(li,tmp)
      select mae_cred
      mae_cred->(ordSetFocus(4))
      mae_cred->(dbSeek(dtos(dFecIni),.f.))
      auxi:= "'"+dtos(dFecIni)+"'"
      auxi2:= alltrim(str(dcomercio))
      if concom=="S"
         index on codop+Str(nrocred) to (tmp) While dtos(FecAlta)==&auxi For Comercio==&auxi2 .and. Empty(NroPago) .and. comision<>0
      else
         index on codop+Str(nrocred) to (tmp) While dtos(FecAlta)==&auxi For Comercio==&auxi2 .and. Empty(NroPago) .and. comision==0
      endif
      mae_cred->(ordListClear())
      For cont:=1 to len(li)
        mae_cred->(ldbSetIndex(li[cont]))
      endFor
      mae_cred->(dbSetOrder(len(li)))
      mae_cred->(dbGoTop())
      dfecPago:= dFecIni
      While dow(dFecPago)!=4
         dFecPago++
      EndDo
      dFecPago+=2
      aCreditos:={}
      dTotal:= 0
      dTotComi:= 0
      While mae_cred->(!Eof())
         aAdd(aCreditos,{mae_Cred->codop,mae_Cred->nrocred,mae_cred->(recno())})
         dTotal+=mae_Cred->capital
         dTotComi+=mae_cred->(capital*(Comision/100))
         mae_Cred->(dbSkip())
         work()
      enddo
      dTotComi:= Round(dTotComi,2)
      dTotal:= Round(dTotal,2)
      If len(aCreditos)<>0
         Start_TTS()
         lpt:= ""
         tprn:= 1
         dnroPago:= ActRecurso(9,@lpt,@tprn) // tomo numerador pagos provisorios
         if concom=="S"
            if Comercio->CondIva<=2
               dnroFact:= ActRecurso(79) // tomo numerador de facturas de pagos provisorios
               dprefijo:= "A-1-"
            else
               dnroFact:= ActRecurso(80) // tomo numerador de facturas de pagos provisorios
               dprefijo:= "B-1-"
            endif
         else
            dnroFact:= 0
         endif
         lpt:= pLaser //pLaser
         tprn:= 1
         //Graba pago provisorio al proveedor
         Pagos->(ndbAppend())
         replace Pagos->UserID     with n_UserId()
         replace Pagos->TipoOp     with "C"
         Replace Pagos->Comercio   with dComercio
         Replace Pagos->NroPago    with dnroPago
         Replace Pagos->NroFact    with dnroFact
         Replace Pagos->FecPres    with dFecIni
         Replace Pagos->FecPago    with dFecPago
         Replace Pagos->Total      with dTotal
         Replace Pagos->Comision   with dTotComi
         Replace Pagos->CantCup    with Len(aCreditos)
         Replace Pagos->CondIva    with Comercio->CondIva
         Replace Pagos->cheques    with "30"
         Replace Pagos->formapago  with "CH"
         If Comercio->CondIva<3
            Replace Pagos->IvaInsc    with Round(dTotComi*nII(myDate()),2)
            If Comercio->CondIva=2
               Replace Pagos->IvaNoInsc  with Round(dTotComi*nINI(myDate()),2)
            Endif
         EndIf
         Replace Pagos->FecEmision with myDate()
         Pagos->(ndbunlock())
         Pagos->(dbCommit())
         crr:= mae_cred->(recno())
         xcuo:= 0
         For I:= 1 to Len(aCreditos)
           mae_Cred->(dbGoto(aCreditos[i,3]))
           mae_cred->(nRLock())
           Replace mae_Cred->NroPago with dnroPago
           mae_cred->(ndbunlock())
           mae_cred->(dbCommit())
         EndFor
         End_TTS()
         mae_cred->(ordSetFocus(len(li)))
         mae_cred->(dbGoTo(crr))
         RetIva:= Round(Pagos->RETEN_IVA,2)
         RetGan:= Round(Pagos->RETEN_GAN,2)
         RetIBR:= Round(Pagos->RETEN_IBR,2)
         dImpuCh:= Round(Pagos->IMPUCHEQ,2)
         if concom=="S"
            Imprime_Pago(lpt,tprn,dNroFact,Len(aCreditos),xCuo,"C",aCreditos,,"","")
         else
            SCImprime_Pago(lpt,tprn,aCreditos)
         endif
         mae_cred->(ordSetFocus(len(li)))
         mae_cred->(dbGoTo(crr))
      Endif
      mae_cred->(ordListClear())
      For cont:=1 to len(li)-1
        mae_cred->(ldbSetIndex(li[cont]))
      endFor
      mae_Cred->(ordSetFocus(1))
      ferase(tmp)
   EndFor
EndDo
Return

***********************
Function SCImprime_Pago(lpt,tprn,aCreditos)
local aComp:= {"ORIGINAL","DUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0
LOCAL CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "}
StartPrint(lpt,tprn)
Comercio->(cmpReturn(Pagos->Comercio,,1,.f.))
for i:= 1 to 2
   ?
   ?
   ?
   ?
   ? Space(52),nNegrita(aComp[i])
   ?
   ? Space(48),nNegrita("FECHA:         "+dtoc(myDate()))
   ?
   ? Space(48),nNegrita("LIQUIDACION:   "+AllTrim(Str(dnroPago)))
   ? Space(48),nNegrita("FECHA DE PAGO: "+DtoC(Pagos->FecPago))
   ?
   ? nNegrita("ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿")
   ? nNegrita("³"+PadR("ADHERENTE N§:      "+Str(Comercio->Comercio)         ,75)+"³")
   ? nNegrita("³"+PadR("RAZON SOCIAL:      "+Comercio->Nombre                ,75)+"³")
   ? nNegrita("³"+PadR("RESPONSABLE:       "+Comercio->Responsab             ,75)+"³")
   ? nNegrita("³"+PadR("DOMICILIO:         "+Comercio->Domicilio             ,75)+"³")
   ? nNegrita("³"+PadR("C.U.I.T.:          "+Comercio->Cuit                  ,75)+"³")
   ? nNegrita("³"+PadR("CARACTER IVA:      "+CondicionIva[Comercio->CondIva] ,75)+"³")
   ? nNegrita("ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´")
   ? nNegrita("³ LIQUIDACION VENTAS Y FACTURACION SERVICIOS                                ³")
   ? nNegrita("ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´")
   ? nNegrita("³                                                       ³                   ³")
   ? nNegrita("³ CREDITO         NOMBRE                                ³  IMPORTE VENTA    ³")
   ? nNegrita("ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´")
   ? nNegrita("³    Creditos en un pago presentados                    ³                   ³")
   ? nNegrita("³    en la fecha "+DtoC(pagos->FecPres)+": "+Str(Pagos->CantCup,5)+"                        ³       "+Str(Pagos->Total,12,2)+"³")
   ? nNegrita("³                                                       ³                   ³")
   For xcr:= 1 to len(aCreditos)
       mae_cred->(dbGoto(aCreditos[xcr,3]))
       mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
       xcrlin:= padr(mae_cred->(alltrim(codop)+"/"+alltrim(str(nrocred))+": ")+mae_cli->nombre,55)+"³"+str(mae_cred->capital,10,2)
       ? nNegrita("³"+xcrlin+"         ³")
   endfor
   while prow()<50
      ? nNegrita("³                                                       ³                   ³")
   enddo
   ? nNegrita("³                                                       ³                   ³")
   ? nNegrita("³                                                       ³                   ³")
   ? nNegrita("³                       ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ      ³                   ³")
   ? nNegrita("³                           Firma y Aclaraci¢n          ³                   ³")
   ? nNegrita("³                                                       ³                   ³")
   ? nNegrita("³                                                       ³                   ³")
   ? nNegrita("³    Recib¡ de Conformidad el importe de la presen-     ³                   ³")
   ? nNegrita("³    te factura.                                        ³                   ³")
   ? nNegrita("ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄ´")
   ? nNegrita("³AUTORIZADO POR:                                                ³"+Str(pagos->total,11,2)+"³")
   ? nNegrita("ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÙ")
   Eject
endfor
EndPrint()
Return
